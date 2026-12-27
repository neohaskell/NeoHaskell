module Service.CommandExecutor.TH (
  deriveCommand,
  deriveCommandFor,
  command,
  deriveKnownHash,
) where

import Control.Monad.Fail qualified as MonadFail
import Appendable ((++))
import Basics -- HOOK-ALLOW: Core reexports these markers, so TH must use the lower-level prelude.
import Maybe (Maybe (..))
import Data.Hashable qualified as Hashable
import Data.List qualified as GhcList
import GHC.Base (String)
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH.Ppr qualified as THPpr
import Language.Haskell.TH.Syntax qualified as THSyntax
import Service.TH.Boilerplate (emitDirectJsonAndDerivingBoilerplate)
import Service.TH.Schema (emitToSchema)


data MultiTenancyMode
  = MustHaveUuid
  | MustNotHaveUuid
  deriving (Eq, Show)


data FunctionInfo = FunctionInfo
  { functionName :: String,
    thName :: THSyntax.Name,
    expectedSignatureWithUuid :: String,
    expectedSignatureWithoutUuid :: String
  }
  deriving (Generic)


determineMultiTenancyMode :: Maybe THSyntax.Name -> THSyntax.Q MultiTenancyMode
determineMultiTenancyMode maybeMultiTenancy = do
  case maybeMultiTenancy of
    Just multiTenancyName -> do
      multiTenancyInfo <- THSyntax.reify multiTenancyName
      let isMultiTenancyTrue = case multiTenancyInfo of
            THSyntax.TyConI (THSyntax.TySynD _ _ (THSyntax.PromotedT trueName)) ->
              THSyntax.nameBase trueName == "True"
            _ -> False
      if isMultiTenancyTrue
        then pure MustHaveUuid
        else pure MustNotHaveUuid
    Nothing -> pure MustNotHaveUuid


checkTypeContainsUuidParam :: String -> Bool
checkTypeContainsUuidParam typeStr = do
  -- Split by "->" to get parts of the function signature
  let parts = typeStr |> splitOn "->"
  -- Check if Uuid appears in any part BEFORE the last part (which is the return type)
  -- We want to check if Uuid is a parameter, not in the return type
  case parts of
    [] -> False
    [_] -> False -- No arrows, so no parameters
    _ -> do
      -- Get all parts except the last one (return type)
      let parameterParts = parts |> GhcList.init
      -- Check if any parameter part contains "Uuid"
      parameterParts
        |> GhcList.any (\part -> "Uuid" `isInfixOf` part)


-- Extract the return type from a function signature
extractReturnType :: String -> String
extractReturnType typeStr = do
  let parts = typeStr |> splitOn "->"
  case parts of
    [] -> ""
    _ -> parts |> GhcList.last |> GhcList.words |> GhcList.unwords


-- Normalize a type string by removing module qualifiers (e.g., "GHC.Maybe.Maybe" -> "Maybe")
normalizeTypeString :: String -> String
normalizeTypeString t =
  t
    |> GhcList.words
    |> GhcList.map (\w -> w |> splitOn "." |> GhcList.last)
    |> GhcList.unwords


-- Check if the return type matches the expected entity ID type
checkReturnTypeMatches :: String -> String -> Bool
checkReturnTypeMatches typeStr expectedIdType = do
  let returnType = extractReturnType typeStr
  -- The return type should be "Maybe <EntityIdType>"
  -- We normalize both by removing module prefixes for comparison
  let expectedReturn = "Maybe " ++ expectedIdType
  normalizeTypeString returnType == normalizeTypeString expectedReturn


-- Helper function to split string by a delimiter
splitOn :: String -> String -> [String]
splitOn delimiter str = do
  let go acc current remaining =
        case remaining of
          [] -> GhcList.reverse (GhcList.reverse current : acc)
          c : rest -> do
            if GhcList.take (GhcList.length delimiter) remaining == delimiter
              then go (GhcList.reverse current : acc) [] (GhcList.drop (GhcList.length delimiter) remaining)
              else go acc (c : current) rest
  go [] [] str


-- Helper function to check if a string is an infix of another
isInfixOf :: String -> String -> Bool
isInfixOf needle haystack = do
  let go [] _ = True
      go _ [] = False
      go n h@(_ : hs) =
        (GhcList.take (GhcList.length n) h == n) || go n hs
  go needle haystack


buildErrorMessage ::
  String ->
  String ->
  String ->
  MultiTenancyMode ->
  String
buildErrorMessage functionName expectedSig currentSig mode = do
  let modeDescription :: String
      modeDescription = case mode of
        MustHaveUuid ->
          "When MultiTenancy is set to True"
        MustNotHaveUuid ->
          "When MultiTenancy is False or undefined"
  let additionalHelp :: String
      additionalHelp = case mode of
        MustHaveUuid ->
          [fmt|Please update your #{functionName} function to accept a Uuid tenant ID as the first argument.|]
        MustNotHaveUuid ->
          [fmt|The function should NOT have Uuid as a parameter when MultiTenancy is False.
If you need multi-tenancy, define: type MultiTenancy = True|]
  [fmt|
ERROR: '#{functionName}' has incorrect signature.

#{modeDescription}:
Expected signature:
  #{expectedSig}

Current signature:
  #{currentSig}

#{additionalHelp}
|]


validateFunctionSignature ::
  FunctionInfo ->
  MultiTenancyMode ->
  String ->
  String ->
  THSyntax.Q ()
validateFunctionSignature funcInfo mode expectedEntityIdType _commandName = do
  functionInfo <- THSyntax.reify funcInfo.thName
  case functionInfo of
    THSyntax.VarI _ functionType _ -> do
      let typeStr = THPpr.pprint functionType
      let hasUuidParam = checkTypeContainsUuidParam typeStr

      -- Check multi-tenancy parameter requirement
      let paramValid = case mode of
            MustHaveUuid -> hasUuidParam
            MustNotHaveUuid -> not hasUuidParam

      -- Check return type matches (only for getEntityId, not decide)
      let returnTypeValid =
            (funcInfo.functionName != "getEntityId") || checkReturnTypeMatches typeStr expectedEntityIdType

      if paramValid && returnTypeValid
        then pure ()
        else do
          let expectedSig = case mode of
                MustHaveUuid -> funcInfo.expectedSignatureWithUuid
                MustNotHaveUuid -> funcInfo.expectedSignatureWithoutUuid

          if not returnTypeValid
            then do
              let actualReturn = extractReturnType typeStr |> normalizeTypeString
              let expectedReturn = "Maybe " ++ expectedEntityIdType
              let funcName = funcInfo.functionName
              MonadFail.fail
                [fmt|
ERROR: '#{funcName}' has incorrect return type.

Expected return type:
  #{expectedReturn}

Current return type:
  #{actualReturn}

The return type must be 'Maybe #{expectedEntityIdType}' because EntityIdType
defaults to Uuid for your entity type.

If you want to use a different entity ID type, define it in your Entity instance:
  instance Entity YourEntityType where
    type EntityIdType YourEntityType = YourIdType
    ...
|]
            else do
              let funcName = funcInfo.functionName
              let normalizedSig = typeStr |> normalizeTypeString
              let errorMsg = buildErrorMessage funcName expectedSig normalizedSig mode
              MonadFail.fail errorMsg
    _ -> pure ()


-- | Derives a KnownHash instance for a given string at compile time.
-- This generates: instance KnownHash "yourString" where hashVal _ = <computed hash>
deriveKnownHash :: String -> THLib.DecsQ
deriveKnownHash nameStr = do
  let orError errMsg mVal =
        case mVal of
          Just x -> pure x
          Nothing -> MonadFail.fail errMsg

  -- Generate KnownHash instance for the string
  knownHashClassName <-
    THSyntax.lookupTypeName "KnownHash"
      >>= orError
        [fmt|
ERROR: KnownHash type class not found.

Please ensure you have `import Core` at the top of your module.
|]

  let nameLit = THSyntax.LitT (THSyntax.StrTyLit nameStr)

  -- Compute hash at compile time using hashable
  let nameHash = Hashable.hash nameStr

  -- Generate: instance KnownHash "nameStr" where
  --             hashVal _ = <computed hash>
  let knownHashInstance =
        THSyntax.InstanceD
          Nothing
          []
          (THSyntax.ConT knownHashClassName `THSyntax.AppT` nameLit)
          [ THSyntax.FunD
              (THSyntax.mkName "hashVal")
              [ THSyntax.Clause
                  [THSyntax.WildP]
                  (THSyntax.NormalB (THSyntax.LitE (THSyntax.IntegerL (fromIntegral nameHash))))
                  []
              ]
          ]

  pure [knownHashInstance]
{-# INLINE deriveKnownHash #-}


-- | Derive the command instances from its decision and routing declarations.
deriveCommand :: THSyntax.Name -> THLib.DecsQ
deriveCommand = command
{-# INLINE deriveCommand #-}


command :: THSyntax.Name -> THLib.DecsQ
command someName = do
  entityType <- resolveCommandEntity someName
  deriveCommandFor someName entityType


resolveCommandEntity :: THSyntax.Name -> THSyntax.Q THSyntax.Name
resolveCommandEntity someName = do
  let commandNameStr = THSyntax.nameBase someName
  -- Try to resolve the EntityOf type instance for this command
  -- We use reifyInstances to check if there's a type instance defined
  entityTypeFamilyName <- THSyntax.lookupTypeName "EntityOf"
  entityTypeInstances <-
    case entityTypeFamilyName of
      Nothing ->
        MonadFail.fail
          [fmt|
ERROR: EntityOf type family not found.

Please ensure you have `import Core` at the top of your module.
|]
      Just typeFamilyName -> THSyntax.reifyInstances typeFamilyName [THSyntax.ConT someName]

  case entityTypeInstances of
      [] ->
        MonadFail.fail
          [fmt|
ERROR: Missing EntityOf type instance for command '#{commandNameStr}'.

Commands need to specify which entity type they operate on. This allows the command
handler to fetch the current state of the entity before deciding whether to accept
or reject the command.

Please add the following type instance to your module:

  type instance EntityOf #{commandNameStr} = YourEntityType

For more information on what commands and entities are, take a look at the docs: FIXME: ADD DOCS
|]
      (THSyntax.TySynInstD (THSyntax.TySynEqn _ _ entityTypeExpr) : _) ->
        case entityTypeExpr of
          THSyntax.ConT name -> pure name
          _ ->
            MonadFail.fail
              [fmt|
ERROR: EntityOf type instance for '#{commandNameStr}' must be a concrete type.

The EntityOf type instance should map to a specific entity type, not a type variable
or complex type expression.

Current definition resolves to: #{THPpr.pprint entityTypeExpr}

Please ensure your type instance uses a concrete entity type:

  type instance EntityOf #{commandNameStr} = YourEntityType
|]
      _ ->
        MonadFail.fail
          [fmt|
ERROR: Unexpected EntityOf type instance format for '#{commandNameStr}'.

Please ensure your type instance follows this format:

  type instance EntityOf #{commandNameStr} = YourEntityType
|]


-- | Build command instances for an explicitly selected entity.
deriveCommandFor :: THSyntax.Name -> THSyntax.Name -> THLib.DecsQ
deriveCommandFor someName entityType = do
  let orError errMsg mVal =
        case mVal of
          Just x -> pure x
          Nothing -> MonadFail.fail errMsg

  let commandNameStr = THSyntax.nameBase someName

  maybeGetEntityId <- THSyntax.lookupValueName "getEntityId"
  maybeDecide <- THSyntax.lookupValueName "decide"

  let entityTypeStr = THSyntax.nameBase entityType

  -- Try to resolve the EntityIdType type instance for this entity
  -- EntityIdType is an associated type family in the Entity class
  -- Look up EntityIdType associated type family
  entityIdTypeFamilyName <- THSyntax.lookupTypeName "EntityIdType"

  entityIdTypeInstances <-
    case entityIdTypeFamilyName of
      Nothing ->
        -- If we can't find EntityIdType, default to Uuid
        pure []
      Just typeFamilyName -> THSyntax.reifyInstances typeFamilyName [THSyntax.ConT entityType]

  entityIdType <-
    case entityIdTypeInstances of
      [] -> do
        -- No instance defined, use the default type Uuid
        maybeUuidType <- THSyntax.lookupTypeName "Uuid"
        case maybeUuidType of
          Just uuidType -> pure uuidType
          Nothing ->
            MonadFail.fail
              [fmt|
ERROR: Uuid type not found and no EntityIdType instance defined.

Please ensure you have `import Core` at the top of your module.
|]
      (THSyntax.TySynInstD (THSyntax.TySynEqn _ _ entityIdTypeExpr) : _) ->
        case entityIdTypeExpr of
          THSyntax.ConT name -> pure name
          _ ->
            MonadFail.fail
              [fmt|
ERROR: EntityIdType for entity '#{entityTypeStr}' must be a concrete type.

The EntityIdType should be a specific type, not a type variable or complex type expression.

Current definition resolves to: #{THPpr.pprint entityIdTypeExpr}

Please ensure your EntityIdType uses a concrete type like Uuid or Text.
|]
      _ ->
        MonadFail.fail
          [fmt|
ERROR: Unexpected EntityIdType instance format for entity '#{entityTypeStr}'.
|]

  let entityIdTypeStr = THSyntax.nameBase entityIdType

  getEntityId <-
    maybeGetEntityId
      |> orError
        [fmt|
ERROR: Missing 'getEntityId' function for command '#{commandNameStr}'.

The 'getEntityId' function extracts the entity identifier from your command.
This ID is used to fetch the current state of the entity from the event store.

Please add the following function to your module:

  getEntityId :: #{commandNameStr} -> Maybe #{entityIdTypeStr}
  getEntityId command = ...

If your command creates a new entity (no existing ID), return Nothing:
  getEntityId _ = Nothing


For more information on what commands and entities are, take a look at the docs: FIXME: ADD DOCS
|]

  decide <-
    maybeDecide
      |> orError
        [fmt|
ERROR: Missing 'decide' function for command '#{commandNameStr}'.

The 'decide' function contains your business logic. It receives the command and
the current entity state (if it exists), and returns a Decision to either accept
or reject the command.

Please add the following function to your module:

  decide :: #{commandNameStr} -> Maybe YourEntityType -> Decision YourEventType
  decide command maybeEntity = ...

Example implementations:

  -- For creating a new entity:
  decide _ entity = do
    case entity of
      Just _ -> Decision.reject "Cart already exists"
      Nothing -> Decision.acceptNew [CartCreated]

  -- For updating an existing entity:
  decide cmd entity = do
    case entity of
      Nothing -> Decision.reject "Cart not found"
      Just existingEntity -> Decision.acceptExisting [CartRenamed]

For more information on what commands and entities are, take a look at the docs: FIXME: ADD DOCS
|]

  maybeMultiTenancy <- THSyntax.lookupTypeName "MultiTenancy"
  multiTenancyMode <- determineMultiTenancyMode maybeMultiTenancy

  let getEntityIdFuncInfo =
        FunctionInfo
          { functionName = "getEntityId",
            thName = getEntityId,
            expectedSignatureWithUuid = "getEntityId :: Uuid -> " ++ commandNameStr ++ " -> Maybe " ++ entityIdTypeStr,
            expectedSignatureWithoutUuid = "getEntityId :: " ++ commandNameStr ++ " -> Maybe " ++ entityIdTypeStr
          }

  let decideFuncInfo =
        FunctionInfo
          { functionName = "decide",
            thName = decide,
            expectedSignatureWithUuid =
              "decide :: Uuid -> " ++ commandNameStr ++ " -> Maybe " ++ entityTypeStr ++ " -> Decision event",
            expectedSignatureWithoutUuid = "decide :: " ++ commandNameStr ++ " -> Maybe " ++ entityTypeStr ++ " -> Decision event"
          }

  validateFunctionSignature getEntityIdFuncInfo multiTenancyMode entityIdTypeStr commandNameStr
  validateFunctionSignature decideFuncInfo multiTenancyMode entityIdTypeStr commandNameStr

  let multiTenancyDecl = case maybeMultiTenancy of
        Just multiTenancyType ->
          [ THSyntax.TySynInstD
              (THSyntax.TySynEqn Nothing (THSyntax.ConT (THSyntax.mkName "IsMultiTenant") `THSyntax.AppT` THSyntax.ConT someName) (THSyntax.ConT multiTenancyType))
          ]
        Nothing -> []

  -- Generate NameOf type instance
  nameOfTypeFamilyName <-
    THSyntax.lookupTypeName "NameOf"
      >>= orError
        [fmt|
ERROR: NameOf type family not found.

Please ensure you have `import Core` at the top of your module.
|]

  -- Lookup Command class for instance generation
  commandClassName <-
    THSyntax.lookupTypeName "Command"
      >>= orError
        [fmt|
ERROR: Command type class not found.

Please ensure you have `import Core` at the top of your module.
|]

  -- Lookup ToSchema class for automatic schema derivation
  toSchemaClassName <-
    THSyntax.lookupTypeName "ToSchema"
      >>= orError
        [fmt|
ERROR: ToSchema type class not found.

Please ensure you have `import Core` at the top of your module.
|]

  -- NameOf uses the actual type name (e.g., "CreateCart") for command dispatch matching
  -- Kebab-case conversion for HTTP URLs is handled by the transport layer
  let commandNameLit = THSyntax.LitT (THSyntax.StrTyLit commandNameStr)

  -- Generate: type instance NameOf CommandName = "CreateCart"
  let nameOfInstance =
        THSyntax.TySynInstD
          (THSyntax.TySynEqn Nothing (THSyntax.ConT nameOfTypeFamilyName `THSyntax.AppT` THSyntax.ConT someName) commandNameLit)

  -- Generate KnownHash instance using type name (same as NameOf)
  knownHashInstance <- deriveKnownHash commandNameStr

  -- Look up optional user-defined 'canAccess' function.
  -- If present, bind it to 'canExecuteImpl'; otherwise the typeclass
  -- default ('authenticatedAccess') applies.
  maybeCanAccess <- THSyntax.lookupValueName "canAccess"

  let canAccessBinding = case maybeCanAccess of
        Just canAccessName ->
          -- User defined a top-level 'canAccess' function: wire it into the
          -- typeclass method 'canExecuteImpl'.  GHC type-checks the body and
          -- will report a mismatch against 'canAccess' if the type is wrong.
          [THSyntax.ValD (THSyntax.VarP (THSyntax.mkName "canExecuteImpl")) (THSyntax.NormalB (THSyntax.VarE canAccessName)) []]
        Nothing ->
          -- No user-defined canAccess; typeclass default ('authenticatedAccess') applies.
          []

  let commandInstance =
        THSyntax.InstanceD
          Nothing
          []
          (THSyntax.ConT commandClassName `THSyntax.AppT` THSyntax.ConT someName)
          ( multiTenancyDecl
              ++ [ THSyntax.ValD (THSyntax.VarP (THSyntax.mkName "getEntityIdImpl")) (THSyntax.NormalB (THSyntax.VarE getEntityId)) [],
                   THSyntax.ValD (THSyntax.VarP (THSyntax.mkName "decideImpl")) (THSyntax.NormalB (THSyntax.VarE decide)) []
                 ]
              ++ canAccessBinding
          )

  toSchemaDecls <- emitToSchema toSchemaClassName someName
  boilerplateDecls <- emitDirectJsonAndDerivingBoilerplate someName
  pure
    ( [nameOfInstance, commandInstance]
        ++ toSchemaDecls
        ++ knownHashInstance
        ++ boilerplateDecls
    )
{-# INLINE command #-}
