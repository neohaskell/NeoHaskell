-- | Derive entity plumbing while keeping its state transition in application code.
--
-- Define @initialState@, @update@, and @getEventEntityId@ before calling
-- @deriveEntity ''CartEntity ''CartEvent@. Existing instances take precedence;
-- companions are required only for the corresponding missing business instances.
-- A missing 'Default.Default' delegates to the entity's initial state.
--
-- Unlike event and command derivation, entity derivation does not require Show.
--
-- >>> THSyntax.nameBase (THSyntax.mkName "Cart")
-- "Cart"
module Service.Entity.TH (deriveEntity, deriveEntityState) where

import Appendable ((++))
import Basics (Generic, (==), fmt, pure) -- HOOK-ALLOW: TH.Q compiler support below Core; Task cannot replace this Applicative.
import Char (Char)
import Control.Monad.Fail qualified as MonadFail -- HOOK-ALLOW: TH.Q reports compile-time errors through MonadFail; not a runtime Task.
import Default (Default)
import Default qualified
import Json qualified
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH.Syntax qualified as THSyntax
import Maybe (Maybe (..))
import Service.Command.Core qualified as CommandCore
import Service.Entity.Core (Entity)
import Service.Entity.Core qualified as EntityCore
import Service.TH.Boilerplate (emitEmptyInstance, emitInstanceIfMissing, emitStockDeriving)


-- | Derive Generic, JSON, naming, entity/event associations, Default, Entity,
-- and event routing. Existing custom names, encodings, identifier types, and
-- instances are preserved. Incompatible event/entity associations fail early.
deriveEntity :: THSyntax.Name -> THSyntax.Name -> THLib.DecsQ
deriveEntity entityName eventName = do
  stateDeclarations <- deriveState entityName (emitEntityInstance entityName)
  eventOfDeclarations <- emitCheckedFamily ''EntityCore.EventOf entityName eventName
  entityOfDeclarations <- emitCheckedFamily ''EntityCore.EntityOf eventName entityName
  routingDeclarations <-
    emitInstanceIfMissing ''EntityCore.Event eventName (emitRoutingInstance eventName)
  pure (stateDeclarations ++ eventOfDeclarations ++ entityOfDeclarations ++ routingDeclarations)


-- | Bind the state record to hooks in the declaration group following its generated event sum.
deriveEntityState :: THSyntax.Name -> THLib.DecsQ
deriveEntityState entityName = do
  let hooks =
        [ methodDeclaration 'EntityCore.initialStateImpl (THSyntax.mkName "initialState")
        , methodDeclaration 'EntityCore.updateImpl (THSyntax.mkName "update")
        ]
  deriveState entityName (pure [instanceDeclaration ''Entity entityName hooks])


deriveState :: THSyntax.Name -> THLib.DecsQ -> THLib.DecsQ
deriveState entityName entityMethods = do
  nameDeclarations <- emitNameIfMissing entityName
  genericDeclarations <- emitStockDeriving ''Generic entityName
  fromJsonDeclarations <- emitEmptyInstance ''Json.FromJSON entityName
  toJsonDeclarations <- emitEmptyInstance ''Json.ToJSON entityName
  entityDeclarations <-
    emitInstanceIfMissing ''Entity entityName entityMethods
  defaultDeclarations <-
    emitInstanceIfMissing ''Default entityName (emitDefaultInstance entityName)
  pure (nameDeclarations ++ genericDeclarations ++ fromJsonDeclarations ++ toJsonDeclarations ++ entityDeclarations ++ defaultDeclarations)


-- | Emit the entity name mapping when the application has not supplied one.
emitNameIfMissing :: THSyntax.Name -> THLib.DecsQ
emitNameIfMissing entityName = do
  existing <- THSyntax.reifyInstances ''CommandCore.NameOf [THSyntax.ConT entityName]
  case existing of
    [] -> do
      let nameValue = THSyntax.LitT (THSyntax.StrTyLit (THSyntax.nameBase entityName))
      pure [familyDeclaration ''CommandCore.NameOf entityName nameValue] -- HOOK-ALLOW: THSyntax.Q declaration generation.
    _ -> pure [] -- HOOK-ALLOW: THSyntax.Q declaration generation.


-- | Emit or validate a type-family mapping required by entity derivation.
emitCheckedFamily :: THSyntax.Name -> THSyntax.Name -> THSyntax.Name -> THLib.DecsQ
emitCheckedFamily familyName argumentName expectedName = do
  existing <- THSyntax.reifyInstances familyName [THSyntax.ConT argumentName]
  case existing of
    [] ->
      pure [familyDeclaration familyName argumentName (THSyntax.ConT expectedName)] -- HOOK-ALLOW: THSyntax.Q declaration generation.
    [THSyntax.TySynInstD (THSyntax.TySynEqn _ _ existingType)] ->
      checkExistingMapping familyName argumentName expectedName existingType
    _ -> conflictingFamily familyName argumentName expectedName


-- | Confirm that an existing type-family mapping matches the marker arguments.
checkExistingMapping :: THSyntax.Name -> THSyntax.Name -> THSyntax.Name -> THSyntax.Type -> THLib.DecsQ
checkExistingMapping familyName argumentName expectedName existingType = do
  actual <- resolveNullaryAliases existingType
  expected <- resolveNullaryAliases (THSyntax.ConT expectedName)
  if actual == expected
    then pure [] -- HOOK-ALLOW: THSyntax.Q declaration generation.
    else conflictingFamily familyName argumentName expectedName


-- | Build a type-family declaration for a derived entity relationship.
familyDeclaration :: THSyntax.Name -> THSyntax.Name -> THSyntax.Type -> THSyntax.Dec
familyDeclaration familyName argumentName resultType =
  THSyntax.TySynInstD
    ( THSyntax.TySynEqn
        Nothing
        (THSyntax.ConT familyName `THSyntax.AppT` THSyntax.ConT argumentName)
        resultType
    )


-- | Report an incompatible existing entity relationship at compile time.
conflictingFamily :: THSyntax.Name -> THSyntax.Name -> THSyntax.Name -> THLib.DecsQ
conflictingFamily familyName argumentName expectedName =
  MonadFail.fail
    [fmt|deriveEntity: existing #{THSyntax.nameBase familyName} mapping for '#{THSyntax.nameBase argumentName}' must resolve to '#{THSyntax.nameBase expectedName}'. Make the marker arguments and the existing type-family equation agree.|]


-- Only expand ordinary nullary synonyms; do not attempt to evaluate arbitrary
-- type-family applications. GHC already rejects cyclic type synonyms.
resolveNullaryAliases :: THSyntax.Type -> THSyntax.Q THSyntax.Type
resolveNullaryAliases originalType =
  case originalType of
    THSyntax.ConT name -> do
      information <- THSyntax.reify name
      resolveReifiedAlias originalType information
    _ -> pure originalType -- HOOK-ALLOW: THSyntax.Q type inspection.


-- | Resolve a reified nullary type synonym without evaluating type families.
resolveReifiedAlias :: THSyntax.Type -> THSyntax.Info -> THSyntax.Q THSyntax.Type
resolveReifiedAlias originalType information =
  case information of
    THSyntax.TyConI (THSyntax.TySynD _ [] expandedType) -> resolveNullaryAliases expandedType
    _ -> pure originalType -- HOOK-ALLOW: THSyntax.Q type inspection.


-- | Emit the application-owned state and update methods for an entity.
emitEntityInstance :: THSyntax.Name -> THLib.DecsQ
emitEntityInstance entityName = do
  initialStateName <- lookupCompanion entityName "initialState"
  updateName <- lookupCompanion entityName "update"
  let methods =
        [ methodDeclaration 'EntityCore.initialStateImpl initialStateName
        , methodDeclaration 'EntityCore.updateImpl updateName
        ]
  pure [instanceDeclaration ''Entity entityName methods] -- HOOK-ALLOW: THSyntax.Q declaration generation.


-- | Emit the default value instance from the entity's initial state.
emitDefaultInstance :: THSyntax.Name -> THLib.DecsQ
emitDefaultInstance entityName = do
  let methods = [methodDeclaration 'Default.def 'EntityCore.initialStateImpl]
  pure [instanceDeclaration ''Default entityName methods] -- HOOK-ALLOW: THSyntax.Q declaration generation.


-- | Emit event-to-entity routing from the application companion function.
emitRoutingInstance :: THSyntax.Name -> THLib.DecsQ
emitRoutingInstance eventName = do
  routingName <- lookupCompanion eventName "getEventEntityId"
  let methods = [methodDeclaration 'EntityCore.getEventEntityIdImpl routingName]
  pure [instanceDeclaration ''EntityCore.Event eventName methods] -- HOOK-ALLOW: THSyntax.Q declaration generation.


-- | Find a required application companion or report an actionable error.
lookupCompanion :: THSyntax.Name -> [Char] -> THSyntax.Q THSyntax.Name
lookupCompanion typeName companion = do
  found <- THSyntax.lookupValueName companion
  case found of
    Just name -> pure name -- HOOK-ALLOW: THSyntax.Q name lookup.
    Nothing ->
      MonadFail.fail
        [fmt|deriveEntity: missing '#{companion}' companion for '#{THSyntax.nameBase typeName}'. Define the application function before the deriveEntity marker, or provide the corresponding Entity/Event instance before it. The marker does not invent state transitions or routing rules.|]


-- | Build an instance declaration from its class, type, and methods.
instanceDeclaration :: THSyntax.Name -> THSyntax.Name -> [THSyntax.Dec] -> THSyntax.Dec
instanceDeclaration className typeName methods =
  THSyntax.InstanceD
    Nothing
    []
    (THSyntax.ConT className `THSyntax.AppT` THSyntax.ConT typeName)
    methods


-- | Build a method declaration that delegates to an application function.
methodDeclaration :: THSyntax.Name -> THSyntax.Name -> THSyntax.Dec
methodDeclaration methodName implementationName =
  THSyntax.FunD methodName [THSyntax.Clause [] (THSyntax.NormalB (THSyntax.VarE implementationName)) []]
