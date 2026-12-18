-- | Shared TH primitives for concept-marker boilerplate emission.
--
-- Used by the command, query, and event markers to emit the JSON and
-- @deriving stock@ instances every command, event, and query type
-- needs, while remaining a no-op when an instance is already in scope
-- (so consumers can declare custom encodings before the marker call).
module Service.TH.Boilerplate (
  emitInstanceIfMissing,
  emitStockDeriving,
  emitEmptyInstance,
  emitJsonAndDerivingBoilerplate,
  emitDirectJsonAndDerivingBoilerplate,
  emitMethodInstanceIfMissing,
  resolveAliasDatatype,
) where

import Appendable ((++))
import Basics -- HOOK-ALLOW: Core reexports these markers, so TH must use the lower-level prelude.
import Maybe (Maybe (..))
import Control.Monad.Fail qualified as MonadFail
import Data.Aeson qualified as Aeson
import Data.Aeson.TH qualified as JsonTH
import LinkedList qualified
import Language.Haskell.TH.Datatype qualified as Datatype
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH qualified as TH


-- | Emit a class instance only when it is not already in scope.
--
-- Checks via 'TH.reifyInstances' whether @className \@typeName@ exists.
-- Returns the @fallbackDecl@ when the instance is absent, or an empty list
-- when it is already present.
emitInstanceIfMissing ::
  TH.Name ->
  TH.Name ->
  THLib.DecsQ ->
  THLib.DecsQ
emitInstanceIfMissing className typeName fallbackDecl = do
  instances <- TH.reifyInstances className [TH.ConT typeName]
  case instances of
    [] -> fallbackDecl
    _ : _ -> pure []
{-# INLINE emitInstanceIfMissing #-}


-- | Emit a @deriving stock instance Class Type@ declaration when the
-- class instance is not already in scope.  Used for 'Show' and 'Generic'.
emitStockDeriving :: TH.Name -> TH.Name -> THLib.DecsQ
emitStockDeriving className typeName =
  emitInstanceIfMissing className typeName do
    pure
      [ TH.StandaloneDerivD
          (Just TH.StockStrategy)
          []
          (TH.ConT className `TH.AppT` TH.ConT typeName)
      ]
{-# INLINE emitStockDeriving #-}


-- | Emit an empty-body @instance Class Type@ declaration when the class
-- instance is not already in scope. Used for event codecs with Generic defaults.
emitEmptyInstance :: TH.Name -> TH.Name -> THLib.DecsQ
emitEmptyInstance className typeName =
  emitInstanceIfMissing className typeName do
    pure
      [ TH.InstanceD
          Nothing
          []
          (TH.ConT className `TH.AppT` TH.ConT typeName)
          []
      ]
{-# INLINE emitEmptyInstance #-}


-- | Emit the four-class boilerplate every concept marker shares:
-- 'Show', 'Generic', 'Aeson.FromJSON', 'Aeson.ToJSON'.  Each is emitted
-- only when not already in scope.
--
-- Use this for event codecs, which use Aeson's Generic defaults.
emitJsonAndDerivingBoilerplate :: TH.Name -> THLib.DecsQ
emitJsonAndDerivingBoilerplate typeName = do
  showDecls <- emitStockDeriving ''Show typeName
  genericDecls <- emitStockDeriving ''Generic typeName
  fromJsonDecls <- emitEmptyInstance ''Aeson.FromJSON typeName
  toJsonDecls <- emitEmptyInstance ''Aeson.ToJSON typeName
  pure (showDecls ++ genericDecls ++ fromJsonDecls ++ toJsonDecls)
{-# INLINE emitJsonAndDerivingBoilerplate #-}


-- | Add an instance with a single generated method, preserving any existing instance.
emitMethodInstanceIfMissing :: TH.Name -> TH.Name -> TH.Name -> TH.Q TH.Exp -> THLib.DecsQ
emitMethodInstanceIfMissing className typeName methodName buildBody =
  emitInstanceIfMissing className typeName do
    body <- buildBody
    pure
      [ TH.InstanceD
          Nothing
          []
          (TH.ConT className `TH.AppT` TH.ConT typeName)
          [TH.FunD methodName [TH.Clause [] (TH.NormalB body) []]]
      ]


-- | Generate direct Aeson codecs. Keep the public Generic instance and Aeson's
-- default toEncoding, which encodes the Value from toJSON.
emitDirectJsonAndDerivingBoilerplate :: TH.Name -> THLib.DecsQ
emitDirectJsonAndDerivingBoilerplate typeName = do
  showDecls <- emitStockDeriving ''Show typeName
  genericDecls <- emitStockDeriving ''Generic typeName
  fromJsonDecls <-
    emitMethodInstanceIfMissing ''Aeson.FromJSON typeName 'Aeson.parseJSON do
      sourceName <- jsonDatatypeName typeName
      case sourceName of
        Just name -> JsonTH.mkParseJSON Aeson.defaultOptions name
        Nothing -> [|\_ -> MonadFail.fail "Attempted to parse empty type"|]
  toJsonDecls <-
    emitMethodInstanceIfMissing ''Aeson.ToJSON typeName 'Aeson.toJSON do
      sourceName <- jsonDatatypeName typeName
      case sourceName of
        Just name -> JsonTH.mkToJSON Aeson.defaultOptions name
        Nothing -> do
          value <- TH.newName "value"
          pure (TH.LamE [TH.VarP value] (TH.CaseE (TH.VarE value) []))
  pure (showDecls ++ genericDecls ++ fromJsonDecls ++ toJsonDecls)


jsonDatatypeName :: TH.Name -> TH.Q (Maybe TH.Name)
jsonDatatypeName typeName = do
  information <- TH.reify typeName
  case information of
    TH.TyConI (TH.TySynD _ _ _) -> do
      (sourceName, _) <- resolveAliasDatatype typeName
      pure sourceName
    _ -> pure (Just typeName)


-- | Find the constructor declaration behind an alias, keeping its concrete type
-- arguments for schema fields. A nonempty family instance is identified by its constructor.
resolveAliasDatatype :: TH.Name -> TH.Q (Maybe TH.Name, TH.Type)
resolveAliasDatatype aliasName = do
  resolvedType <- Datatype.resolveTypeSynonyms (TH.ConT aliasName)
  (typeName, arguments) <- datatypeApplication resolvedType []
  information <- TH.reify typeName
  sourceName <- case information of
    TH.FamilyI (TH.DataFamilyD {}) _ -> familyConstructorName aliasName typeName arguments
    _ -> pure (Just typeName)
  let appliedType = LinkedList.foldl (\argument applied -> TH.AppT applied argument) (TH.ConT typeName) arguments
  pure (sourceName, appliedType)


datatypeApplication :: TH.Type -> [TH.Type] -> TH.Q (TH.Name, [TH.Type])
datatypeApplication resolvedType arguments =
  case resolvedType of
    TH.AppT function argument -> datatypeApplication function (argument : arguments)
    TH.AppKindT function _ -> datatypeApplication function arguments
    TH.SigT inner _ -> datatypeApplication inner arguments
    TH.ConT name -> pure (name, arguments)
    TH.TupleT arity -> pure (TH.tupleTypeName arity, arguments)
    TH.ListT -> pure (''[], arguments)
    _ -> MonadFail.fail [fmt|Cannot find a datatype declaration for #{TH.pprint resolvedType}.|]


familyConstructorName :: TH.Name -> TH.Name -> [TH.Type] -> TH.Q (Maybe TH.Name)
familyConstructorName aliasName typeName arguments = do
  let unsupported = MonadFail.fail [fmt|Cannot resolve a concrete data family instance for #{TH.nameBase aliasName}.|]
  instances <- TH.reifyInstances typeName arguments
  case instances of
    [declaration] -> do
      datatypeInfo <- Datatype.normalizeDec declaration
      case Datatype.datatypeCons datatypeInfo of
        constructor : _ -> pure (Just (Datatype.constructorName constructor))
        [] -> pure Nothing
    _ -> unsupported
