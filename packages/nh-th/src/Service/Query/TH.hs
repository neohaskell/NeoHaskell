module Service.Query.TH (
  deriveQuery,
) where

import Control.Monad.Fail qualified as MonadFail
import Appendable ((++))
import Basics -- HOOK-ALLOW: Core reexports these markers, so TH must use the lower-level prelude.
import Maybe (Maybe (..))
import Data.Hashable qualified as Hashable
import Data.List qualified as GhcList
import GHC.Base (String)
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH.Syntax qualified as THSyntax
import Service.TH.Boilerplate (emitDirectJsonAndDerivingBoilerplate)
import Service.TH.Schema (emitToSchema)


-- | Derive Query-related instances for a query type.
--
-- Usage:
--
-- @
-- -- Define auth functions in your query module
-- canAccess :: Maybe UserClaims -> Maybe AccessError
-- canAccess = authenticatedAccess
--
-- canView :: Maybe UserClaims -> CartSummary -> Maybe AccessError
-- canView = ownerOnly (.ownerId)
--
-- deriveQuery ''CartSummary [''CartEntity]
-- @
--
-- Generates:
--
-- * @type instance NameOf CartSummary = "CartSummary"@
-- * @type instance EntitiesOf CartSummary = '[CartEntity]@
-- * @instance Query CartSummary where canAccessImpl = canAccess; canViewImpl = canView@
-- * @instance KnownHash "CartSummary"@
-- * Missing 'Show', 'Generic', 'Json.FromJSON', 'Json.ToJSON', and 'ToSchema'
--   instances. Each is generated only when the query type does not already
--   have that instance.
--
-- Note: You must define 'canAccess' and 'canView' functions in your module.
-- You must also manually implement 'QueryOf' instances for each
-- entity-query relationship, as these contain business logic.
deriveQuery :: THSyntax.Name -> [THSyntax.Name] -> THLib.DecsQ
deriveQuery queryTypeName entityTypeNames = do
  let queryTypeStr = THSyntax.nameBase queryTypeName

  -- Lookup required type families and classes
  nameOfTypeFamilyName <- lookupOrFail "NameOf"
  entitiesOfTypeFamilyName <- lookupOrFail "EntitiesOf"
  queryClassName <- lookupOrFail "Query"

  -- Generate: type instance NameOf QueryType = "QueryType"
  -- Uses the actual type name for dispatch matching (kebab-case is only for HTTP URLs)
  let nameOfInstance =
        THSyntax.TySynInstD
          ( THSyntax.TySynEqn
              Nothing
              (THSyntax.ConT nameOfTypeFamilyName `THSyntax.AppT` THSyntax.ConT queryTypeName)
              (THSyntax.LitT (THSyntax.StrTyLit queryTypeStr))
          )

  -- Generate: type instance EntitiesOf QueryType = '[Entity1, Entity2]
  let entityTypeList =
        GhcList.foldr
          (\entityName acc -> THSyntax.PromotedConsT `THSyntax.AppT` THSyntax.ConT entityName `THSyntax.AppT` acc)
          THSyntax.PromotedNilT
          entityTypeNames
  let entitiesOfInstance =
        THSyntax.TySynInstD
          ( THSyntax.TySynEqn
              Nothing
              (THSyntax.ConT entitiesOfTypeFamilyName `THSyntax.AppT` THSyntax.ConT queryTypeName)
              entityTypeList
          )

  -- Generate: instance Query QueryType where
  --             canAccessImpl = canAccess
  --             canViewImpl = canView
  -- Use lookupValueName to ensure canAccess/canView are defined locally
  -- (not accidentally imported from elsewhere)
  canAccessName <-
    THSyntax.lookupValueName "canAccess"
      >>= orError
        [fmt|
ERROR: Missing 'canAccess' function for query '#{queryTypeStr}'.

The 'canAccess' function defines who can access this query type.
It is checked BEFORE fetching any data from storage.

Please add the following function to your module:

  canAccess :: Maybe UserClaims -> Maybe AccessError
  canAccess = authenticatedAccess  -- Secure default: requires login

Available helpers from Service.AccessControl:
  - authenticatedAccess    -- Requires valid JWT token (RECOMMENDED DEFAULT)
  - requirePermission "x"  -- Requires specific permission
  - publicAccess           -- Anyone can access (use only for truly public data)
|]

  canViewName <-
    THSyntax.lookupValueName "canView"
      >>= orError
        [fmt|
ERROR: Missing 'canView' function for query '#{queryTypeStr}'.

The 'canView' function defines who can view each instance of this query.
It is checked AFTER fetching data, allowing instance-level authorization.

Please add the following function to your module:

  canView :: Maybe UserClaims -> #{queryTypeStr} -> Maybe AccessError
  canView = ownerOnly (.ownerId)  -- Secure default: only owner can view

Available helpers from Service.AccessControl:
  - ownerOnly (.ownerId)   -- Only the owner can view (RECOMMENDED for user data)
  - publicView             -- Anyone can view (use only after canAccess check)
|]

  -- Optionally look up maxResults :: Int for per-query pagination cap.
  -- If defined, wire it to maxResultsImpl. If not, the default applies.
  maybeMaxResultsName <- THSyntax.lookupValueName "maxResults"

  let maxResultsBinding = case maybeMaxResultsName of
        Just maxResultsName ->
          [ THSyntax.FunD
              (THSyntax.mkName "maxResultsImpl")
              [THSyntax.Clause [] (THSyntax.NormalB (THSyntax.VarE maxResultsName)) []]
          ]
        Nothing -> []

  let queryInstance =
        THSyntax.InstanceD
          Nothing
          []
          (THSyntax.ConT queryClassName `THSyntax.AppT` THSyntax.ConT queryTypeName)
          ( [ THSyntax.FunD
                (THSyntax.mkName "canAccessImpl")
                [THSyntax.Clause [] (THSyntax.NormalB (THSyntax.VarE canAccessName)) []],
              THSyntax.FunD
                (THSyntax.mkName "canViewImpl")
                [THSyntax.Clause [] (THSyntax.NormalB (THSyntax.VarE canViewName)) []]
            ]
              ++ maxResultsBinding
          )

  -- Generate KnownHash instance
  knownHashInstances <- deriveKnownHash queryTypeStr

  -- Lookup ToSchema for queries (new — ADR-0057)
  toSchemaClassName <- lookupOrFail "ToSchema"

  boilerplateDecls <- emitDirectJsonAndDerivingBoilerplate queryTypeName
  toSchemaDecls <- emitToSchema toSchemaClassName queryTypeName
  pure
    ( [nameOfInstance, entitiesOfInstance, queryInstance]
        ++ knownHashInstances
        ++ boilerplateDecls
        ++ toSchemaDecls
    )


-- | Derives a KnownHash instance for a given string at compile time.
-- This generates: instance KnownHash "yourString" where hashVal _ = <computed hash>
deriveKnownHash :: String -> THLib.DecsQ
deriveKnownHash nameStr = do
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


lookupOrFail :: String -> THSyntax.Q THSyntax.Name
lookupOrFail name = do
  result <- THSyntax.lookupTypeName name
  case result of
    Just n -> pure n
    Nothing ->
      MonadFail.fail
        [fmt|Could not find type: #{name}. Ensure you have `import Core` at the top of your module.|]


orError :: String -> Maybe a -> THSyntax.Q a
orError errMsg mVal =
  case mVal of
    Just x -> pure x
    Nothing -> MonadFail.fail errMsg
