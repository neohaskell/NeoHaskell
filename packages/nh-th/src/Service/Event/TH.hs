-- | Template Haskell markers for event payloads and entity event sums.
--
-- The 'deriveEvent' marker emits Show, Generic, Json.FromJSON, and Json.ToJSON
-- instances for the named type, skipping any that are already in scope.
--
-- Usage:
--
-- > data CartCreated = CartCreated { cartId :: Uuid }
-- >
-- > deriveEvent ''CartCreated
--
-- CONVENTION — \"marker last\":  Any custom instance you wish to write
-- (e.g. a hand-crafted 'Json.ToJSON') must be declared /before/ the
-- @deriveEvent@ call.  Declaring it after produces a GHC \"Duplicate instance\"
-- error because the marker will have already emitted the derived version.
module Service.Event.TH (
  deriveEvent,
  deriveEntityEvents,
  deriveOwnedEvents,
  event,
) where

import Appendable ((++))
import Basics
import Control.Monad qualified as Monad
import Control.Monad.Fail qualified as MonadFail
import EventVariantOf (EventVariantOf)
import EventVariantOf qualified
import Json qualified
import LinkedList qualified
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH.Ppr qualified as THPpr
import Language.Haskell.TH.Syntax qualified as THSyntax
import Maybe (Maybe (..))
import Service.Entity.Core qualified as EntityCore
import Service.TH.Boilerplate (emitInstanceIfMissing, emitJsonAndDerivingBoilerplate)
import Text qualified


-- | Derive Show, Generic, Json.FromJSON, and Json.ToJSON for an event type.
--
-- Each class is emitted only when it is not already in scope (idempotent).
deriveEvent :: THSyntax.Name -> THLib.DecsQ
deriveEvent = emitJsonAndDerivingBoilerplate
{-# INLINE deriveEvent #-}


-- | Generate an entity's event sum from an explicit, nonempty payload list.
--
-- Each payload must already map to the entity. The generated sum routes
-- through payload 'EntityCore.Event' instances, which may follow the marker.
--
-- @
-- deriveEntityEvents ''Proposal [''ProposalCreated, ''PdfUploaded]
-- @
deriveEntityEvents :: THSyntax.Name -> [THSyntax.Name] -> THLib.DecsQ
deriveEntityEvents = buildEventSum ExistingPayloads


-- | Declare payload ownership and route each payload by entityId or an explicit hook.
-- Wire tags use the payload type name independently of the generated constructor prefix.
deriveOwnedEvents :: THSyntax.Name -> [THSyntax.Name] -> [(THSyntax.Name, THSyntax.Name)] -> THLib.DecsQ
deriveOwnedEvents entityName payloadNames overrides = do
  Monad.mapM_ (\(payload, _) ->
    Monad.unless (LinkedList.member payload payloadNames)
      (MonadFail.fail [fmt|derive: event ID override for unlisted payload '#{THSyntax.nameBase payload}'.|])) overrides
  Monad.when (hasDuplicate (LinkedList.map (\(name, _) -> name) overrides))
    (MonadFail.fail "derive: multiple ID overrides for one event payload.")
  buildEventSum (OwnedPayloads overrides) entityName payloadNames


data PayloadOwnership = ExistingPayloads | OwnedPayloads [(THSyntax.Name, THSyntax.Name)]


buildEventSum :: PayloadOwnership -> THSyntax.Name -> [THSyntax.Name] -> THLib.DecsQ
buildEventSum ownership entityName payloadNames = do
  let entityBase = THSyntax.nameBase entityName
  let entityText = Text.fromLinkedList entityBase
  let eventPrefix =
        if Text.endsWith "Entity" entityText
          then Text.dropRight 6 entityText
          else entityText
  let eventBase = Text.toLinkedList eventPrefix ++ "Event"
  let eventName = THSyntax.mkName eventBase
  let constructorNames =
        payloadNames
          |> LinkedList.map (\payloadName -> THSyntax.mkName (eventBase ++ THSyntax.nameBase payloadName))
  validatePayloadNames entityName eventName payloadNames constructorNames
  validateAbsentEventMapping entityName
  ownershipDeclarations <- case ownership of
    ExistingPayloads -> do
      Monad.mapM_ (validatePayloadOwnership entityName) payloadNames
      pure []
    OwnedPayloads overrides ->
      fmap LinkedList.concat (Monad.mapM (declareOwnedPayload entityName overrides) payloadNames)
  let constructors =
        LinkedList.map2
          (\constructorName payloadName -> THSyntax.NormalC constructorName [(THSyntax.Bang THSyntax.NoSourceUnpackedness THSyntax.NoSourceStrictness, THSyntax.ConT payloadName)])
          constructorNames
          payloadNames
  let eventDeclaration =
        THSyntax.DataD
          []
          eventName
          []
          Nothing
          constructors
          [THSyntax.DerivClause (Just THSyntax.StockStrategy) [THSyntax.ConT ''Show, THSyntax.ConT ''Generic]]
  let eventOfDeclaration = familyDeclaration ''EntityCore.EventOf entityName eventName
  let entityOfDeclaration = familyDeclaration ''EntityCore.EntityOf eventName entityName
  let routingInstance = eventRouting eventName constructorNames
  let variantInstances = LinkedList.map2 (variantInstance eventName) constructorNames payloadNames
  let jsonOptions =
        THSyntax.RecUpdE
          (THSyntax.VarE 'Json.defaultOptions)
          (('Json.tagSingleConstructors, THSyntax.ConE 'True) : tagOptions)
      tagOptions = case ownership of
        ExistingPayloads -> []
        OwnedPayloads _ ->
          [('Json.constructorTagModifier, THSyntax.VarE 'LinkedList.drop `THSyntax.AppE` THSyntax.LitE (THSyntax.IntegerL (fromIntegral (LinkedList.length eventBase))))]
  let jsonInstances =
        [ THSyntax.InstanceD
            Nothing
            []
            (THSyntax.ConT ''Json.FromJSON `THSyntax.AppT` THSyntax.ConT eventName)
            [THSyntax.FunD 'Json.parseJSON [THSyntax.Clause [] (THSyntax.NormalB (THSyntax.VarE 'Json.genericParseJSON `THSyntax.AppE` jsonOptions)) []]]
        , THSyntax.InstanceD
            Nothing
            []
            (THSyntax.ConT ''Json.ToJSON `THSyntax.AppT` THSyntax.ConT eventName)
            [THSyntax.FunD 'Json.toJSON [THSyntax.Clause [] (THSyntax.NormalB (THSyntax.VarE 'Json.genericToJSON `THSyntax.AppE` jsonOptions)) []]]
        ]
  pure
    ( [eventDeclaration, eventOfDeclaration, entityOfDeclaration]
        ++ [routingInstance]
        ++ ownershipDeclarations
        ++ variantInstances
        ++ jsonInstances
    )


declareOwnedPayload :: THSyntax.Name -> [(THSyntax.Name, THSyntax.Name)] -> THSyntax.Name -> THLib.DecsQ
declareOwnedPayload entityName overrides payload = do
  existing <- THSyntax.reifyInstances ''EntityCore.EntityOf [THSyntax.ConT payload]
  ownership <- case existing of
    [] -> pure [familyDeclaration ''EntityCore.EntityOf payload entityName]
    _ -> do
      validatePayloadOwnership entityName payload
      pure []
  let value = THSyntax.mkName "payload"
      override = LinkedList.find (\(target, _) -> target == payload) overrides
      routing = case override of
        Just (_, hook) -> THSyntax.VarE hook `THSyntax.AppE` THSyntax.VarE value
        Nothing -> THSyntax.GetFieldE (THSyntax.VarE value) "entityId"
      instanceHead = THSyntax.ConT ''EntityCore.Event `THSyntax.AppT` THSyntax.ConT payload
      routeId = THSyntax.FunD 'EntityCore.getEventEntityIdImpl [THSyntax.Clause [THSyntax.VarP value] (THSyntax.NormalB routing) []]
      generateRoute = pure [THSyntax.InstanceD Nothing [] instanceHead [routeId]]
  routes <- case override of
    Just _ -> generateRoute
    Nothing -> emitInstanceIfMissing ''EntityCore.Event payload generateRoute
  pure (ownership ++ routes)


validatePayloadNames :: THSyntax.Name -> THSyntax.Name -> [THSyntax.Name] -> [THSyntax.Name] -> THSyntax.Q ()
validatePayloadNames entityName eventName payloadNames constructorNames = do
  Monad.when (LinkedList.isEmpty payloadNames)
    (MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase entityName}' needs at least one event payload.|])
  Monad.when (hasDuplicate payloadNames)
    (MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase entityName}' lists an event payload twice. List each payload once.|])
  Monad.when (hasDuplicate constructorNames)
    (MonadFail.fail [fmt|deriveEntityEvents: two payloads for '#{THSyntax.nameBase entityName}' would generate the same constructor. Rename one payload type.|])
  existingEvent <- THSyntax.lookupTypeName (THSyntax.nameBase eventName)
  case existingEvent of
    Just _ -> MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase eventName}' already exists. Choose an entity name with a distinct event type name.|]
    Nothing -> pure ()
  Monad.mapM_ validateConstructorName constructorNames
  Monad.mapM_ validatePayloadType payloadNames


hasDuplicate :: (Eq value) => [value] -> Bool
hasDuplicate values = case values of
  [] -> False
  value : remaining -> LinkedList.member value remaining || hasDuplicate remaining


validateConstructorName :: THSyntax.Name -> THSyntax.Q ()
validateConstructorName constructorName = do
  existing <- THSyntax.lookupValueName (THSyntax.nameBase constructorName)
  case existing of
    Just _ -> MonadFail.fail [fmt|deriveEntityEvents: constructor '#{THSyntax.nameBase constructorName}' already exists. Rename the payload or its entity.|]
    Nothing -> pure ()


validatePayloadType :: THSyntax.Name -> THSyntax.Q ()
validatePayloadType payloadName = do
  information <- THSyntax.reify payloadName
  case information of
    THSyntax.TyConI (THSyntax.DataD _ _ [] _ _ _) -> pure ()
    THSyntax.TyConI (THSyntax.NewtypeD _ _ [] _ _ _) -> pure ()
    _ -> MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase payloadName}' must be a concrete event payload type without type parameters.|]


validateAbsentEventMapping :: THSyntax.Name -> THSyntax.Q ()
validateAbsentEventMapping entityName = do
  existing <- THSyntax.reifyInstances ''EntityCore.EventOf [THSyntax.ConT entityName]
  case existing of
    [] -> pure ()
    _ -> MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase entityName}' already has an EventOf mapping. Remove the old event declaration or use a different entity type.|]


validatePayloadOwnership :: THSyntax.Name -> THSyntax.Name -> THSyntax.Q ()
validatePayloadOwnership entityName payloadName = do
  existing <- THSyntax.reifyInstances ''EntityCore.EntityOf [THSyntax.ConT payloadName]
  case existing of
    [] -> MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase payloadName}' needs an EntityOf mapping to '#{THSyntax.nameBase entityName}'. Define it before the marker.|]
    [THSyntax.TySynInstD (THSyntax.TySynEqn _ _ ownerType)] -> do
      resolvedOwner <- resolveNullaryAlias ownerType
      if resolvedOwner == THSyntax.ConT entityName
        then pure ()
        else MonadFail.fail [fmt|deriveEntityEvents: '#{THSyntax.nameBase payloadName}' has EntityOf '#{THPpr.pprint ownerType}', not '#{THSyntax.nameBase entityName}'. Use payloads owned by the same entity.|]
    _ -> MonadFail.fail [fmt|deriveEntityEvents: cannot verify EntityOf for '#{THSyntax.nameBase payloadName}'. Use a concrete entity type in that mapping.|]


resolveNullaryAlias :: THSyntax.Type -> THSyntax.Q THSyntax.Type
resolveNullaryAlias typeValue = case typeValue of
  THSyntax.ConT name -> do
    information <- THSyntax.reify name
    case information of
      THSyntax.TyConI (THSyntax.TySynD _ [] expandedType) -> resolveNullaryAlias expandedType
      _ -> pure typeValue
  _ -> pure typeValue


familyDeclaration :: THSyntax.Name -> THSyntax.Name -> THSyntax.Name -> THSyntax.Dec
familyDeclaration familyName argumentName resultName =
  THSyntax.TySynInstD
    (THSyntax.TySynEqn Nothing (THSyntax.ConT familyName `THSyntax.AppT` THSyntax.ConT argumentName) (THSyntax.ConT resultName))


eventRouting :: THSyntax.Name -> [THSyntax.Name] -> THSyntax.Dec
eventRouting eventName constructorNames = do
  let eventValue = THSyntax.mkName "eventValue"
  let payloadValue = THSyntax.mkName "payloadValue"
  let branches =
        constructorNames
          |> LinkedList.map (\constructorName ->
              THSyntax.Match
                (THSyntax.ConP constructorName [] [THSyntax.VarP payloadValue])
                (THSyntax.NormalB (THSyntax.VarE 'EntityCore.getEventEntityIdImpl `THSyntax.AppE` THSyntax.VarE payloadValue))
                []
            )
  THSyntax.InstanceD
    Nothing
    []
    (THSyntax.ConT ''EntityCore.Event `THSyntax.AppT` THSyntax.ConT eventName)
    [ THSyntax.FunD
        'EntityCore.getEventEntityIdImpl
        [THSyntax.Clause [THSyntax.VarP eventValue] (THSyntax.NormalB (THSyntax.CaseE (THSyntax.VarE eventValue) branches)) []]
    ]


variantInstance :: THSyntax.Name -> THSyntax.Name -> THSyntax.Name -> THSyntax.Dec
variantInstance eventName constructorName payloadName = do
  let payloadValue = THSyntax.mkName "payloadValue"
  let eventValue = THSyntax.mkName "eventValue"
  THSyntax.InstanceD
    Nothing
    []
    (THSyntax.ConT ''EventVariantOf `THSyntax.AppT` THSyntax.ConT eventName `THSyntax.AppT` THSyntax.ConT payloadName)
    [ THSyntax.FunD
        'EventVariantOf.fromVariant
        [THSyntax.Clause [THSyntax.VarP payloadValue] (THSyntax.NormalB (THSyntax.ConE constructorName `THSyntax.AppE` THSyntax.VarE payloadValue)) []]
    , THSyntax.FunD
        'EventVariantOf.toVariant
        [ THSyntax.Clause
            [THSyntax.VarP eventValue]
            ( THSyntax.NormalB
                ( THSyntax.CaseE
                    (THSyntax.VarE eventValue)
                    [ THSyntax.Match
                        (THSyntax.ConP constructorName [] [THSyntax.VarP payloadValue])
                        (THSyntax.NormalB (THSyntax.ConE 'Just `THSyntax.AppE` THSyntax.VarE payloadValue))
                        []
                    , THSyntax.Match THSyntax.WildP (THSyntax.NormalB (THSyntax.ConE 'Nothing)) []
                    ]
                )
            )
            []
        ]
    ]


-- | Compatibility name for 'deriveEvent'.
event :: THSyntax.Name -> THLib.DecsQ
event = deriveEvent
{-# INLINE event #-}
