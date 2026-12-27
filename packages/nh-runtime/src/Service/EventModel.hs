-- Select the event payload with a type application to onEvent.
{-# LANGUAGE AllowAmbiguousTypes #-}
-- Resolve event type families in EventPart and RuleEventPart instances.
{-# LANGUAGE UndecidableInstances #-}

-- | Build a named Event Model from source-local Features.
-- Export Feature actions from their owning modules and compose them in 'features'.
module Service.EventModel (
  EventModel,
  ValidatedEventModel,
  validate,
  Feature,
  Chapter,
  Slice,
  FeatureAction,
  EventModelAction,
  modelName,
  modelFeatures,
  featureName,
  featureChapters,
  chapterName,
  chapterSlices,
  sliceName,
  sliceKind,
  sliceEventTypes,
  sliceCommandTargets,
  sliceEventSources,
  sourceSubscription,
  sliceRuleNames,
  sampleSliceRules,
  sampleRuleName,
  sampleRuleHistory,
  sampleRuleWhen,
  sampleRuleOutcome,
  expectedEventValue,
  verifyViewObservation,
  RuleSample (..),
  RuleAction,
  SliceContext (..),
  RuleCase (..),
  HistoricalEvent (..),
  WhenValue (..),
  ExpectedOutcome (..),
  CommandExpectation (..),
  ExpectedEvent (..),
  QuerySnapshot (..),
  QueryDiff (..),
  ViewObservation (..),
  eventModel,
  appName,
  features,
  feature,
  chapter,
  slice,
  entity,
  command,
  produces,
  query,
  only,
  QueryRoute (..),
  readsFrom,
  onEvent,
  outboundIntegration,
  inboundIntegration,
  triggersCommand,
  onTargetEntity,
  rule,
  requestValue,
  given,
  givenNothing,
  when,
  therefore,
  event,
  rejected,
  rejectedWith,
  rejectedMatches,
  regex,
  acceptedWithNoEvents,
  updatedTo,
  deleted,
  noOp,
) where

import Array qualified
import Basics
import Control.Monad.Trans.Writer.Strict (Writer)
import Control.Monad.Trans.Writer.Strict qualified as Strict
import Data.Dynamic (Dynamic)
import Data.Dynamic qualified as Dynamic
import Data.Proxy (Proxy (..))
import Default (Default)
import EventVariantOf (EventVariantOf (..))
import GHC.TypeLits qualified as TypeLits
import Integration qualified
import Json qualified
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Map qualified
import Maybe (Maybe (..))
import Result (Result (..))
import Schema qualified
import Service.Command.Core (Command, NameOf)
import Service.Entity.Core (Entity (..), EntityOf, Event (..), EventOf)
import Service.Event.StreamId qualified as StreamId
import Service.Event.EntityName (EntityName (..))
import Service.EventModel.Types (
  Chapter (..),
  CommandExpectation (..),
  CommandRoot (..),
  CommandTarget (..),
  CommandTargetFor (..),
  ValidatedEventModel (..),
  EventRef (..),
  ExpectedEvent (..),
  ExpectedOutcome (..),
  Feature (..),
  HistoricalEvent (..),
  InboundPart (..),
  ModelPart (..),
  OutboundPart (..),
  OutcomePart (..),
  Primary (..),
  Produced (..),
  QueryDiff (..),
  QuerySnapshot (..),
  QuerySourceMember,
  ReadSource (..),
  Rule (..),
  RuleAction (..),
  RuleCase (..),
  RulePart (..),
  RuleSample (..),
  Slice (..),
  SliceContext (..),
  SlicePart (..),
  ViewObservation (..),
  WhenValue (..),
 )
import Service.EventModel.Types qualified as Types
import Service.InboundIntegration.Core (InboundIntegration (..))
import Service.OutboundIntegration.Core (OutboundIntegration (..))
import Service.Query.Core (EntitiesOf, Query, QueryAction (..), QueryOf)
import Service.Query.Definition (EventSubscription (..), QueryRoute (..), WireEntities, defaultQueryRoutes)
import Service.ServiceDefinition.Core (RunnableCommand (..))
import Text (Text)
import Text qualified
import Type.Reflection (Typeable)
import Type.Reflection qualified as Reflection
import TypeName qualified
import Uuid (Uuid)
import Prelude qualified


-- | Export one of these actions from a component's Feature module.
type FeatureAction = Writer [([Text], Feature)] ()


type EventModelAction = Writer [ModelPart] ()


modelName :: ValidatedEventModel -> Text
modelName model = model.modelName


modelFeatures :: ValidatedEventModel -> [Feature]
modelFeatures model = model.modelFeatures


featureName :: Feature -> Text
featureName selected = selected.featureName


featureChapters :: Feature -> [Chapter]
featureChapters selected = selected.featureChapters


chapterName :: Chapter -> Text
chapterName selected = selected.chapterName


chapterSlices :: Chapter -> [Slice]
chapterSlices selected = selected.chapterSlices


sliceName :: Slice -> Text
sliceName (Slice name _ _) = name


sliceRuleNames :: Slice -> [Text]
sliceRuleNames (Slice _ _ rules) = [selected.ruleName | selected <- rules]


-- | Supply one ordered value list per rule and materialize each case.
-- The test runner owns how those values are generated and isolated.
sampleSliceRules :: [[Dynamic]] -> Slice -> [Result Text RuleSample]
sampleSliceRules valueLists (Slice name primary rules) =
  if Prelude.length valueLists Prelude./= Prelude.length rules
    then [Err [fmt|Slice "#{name}" requires one value list per rule|]]
    else sampleRules primary (Prelude.zip valueLists rules)


sampleRules :: Primary context -> [([Dynamic], Rule context)] -> [Result Text RuleSample]
sampleRules primary suppliedRules = case primary of
  StateChange entityProxy (CommandRoot commandProxy _) ->
    [ do
        selectedCase <- sampleRule values selected
        Ok (ChangeSample entityProxy commandProxy selected.ruleName selectedCase)
    | (values, selected) <- suppliedRules
    ]
  StateView queryProxy sources _ ->
    [ do
        selectedCase <- sampleRule values selected
        validateViewSubscription selected.ruleName sources selectedCase
        Ok (ViewSample queryProxy sources selected.ruleName selectedCase)
    | (values, selected) <- suppliedRules
    ]
  OutboundTranslation _ _ -> []
  InboundTranslation _ _ -> []


sampleRule :: [Dynamic] -> Rule context -> Result Text (RuleCase context)
sampleRule values selected = do
  (_, unused, parts) <- runRuleAction values selected.ruleScript
  let name = selected.ruleName
  if Prelude.null unused
    then Ok ()
    else Err [fmt|Rule "#{name}" received unused values|]
  ruleCase name parts


runRuleAction ::
  forall context value. [Dynamic] -> RuleAction context value -> Result Text (value, [Dynamic], [RulePart context])
runRuleAction values action = case action of
  RuleDone value -> Ok (value, values, [])
  RuleBind first next -> do
    (intermediate, remaining, firstParts) <- runRuleAction values first
    (result, finalValues, nextParts) <- runRuleAction remaining (next intermediate)
    Ok (result, finalValues, firstParts Prelude.++ nextParts)
  RuleRequest (proxy :: Proxy requested) -> do
    let requestedName = Types.typeName proxy
    case values of
      [] -> Err [fmt|Rule value request for #{requestedName} has no supplied value|]
      supplied : rest -> case Dynamic.fromDynamic @requested supplied of
        Just value -> Ok (value, rest, [])
        Nothing -> Err [fmt|Rule value request for #{requestedName} received another type|]
  RuleRecord part -> Ok ((), values, [part])


sampleRuleName :: RuleSample -> Text
sampleRuleName sample = case sample of
  ChangeSample _ _ name _ -> name
  ViewSample _ _ name _ -> name


sampleRuleHistory :: RuleSample -> [Dynamic]
sampleRuleHistory sample = case sample of
  ChangeSample _ _ _ selected -> [Dynamic.toDyn payload | HistoricalEvent _ payload <- selected.ruleHistory]
  ViewSample _ _ _ selected -> [Dynamic.toDyn payload | HistoricalEvent _ payload <- selected.ruleHistory]


sampleRuleWhen :: RuleSample -> Dynamic
sampleRuleWhen sample = case sample of
  ChangeSample _ _ _ selected -> case selected.ruleWhen of
    CommandWhen value -> Dynamic.toDyn value
  ViewSample _ _ _ selected -> case selected.ruleWhen of
    EventWhen value -> Dynamic.toDyn value


sampleRuleOutcome :: RuleSample -> Dynamic
sampleRuleOutcome sample = case sample of
  ChangeSample _ _ _ selected -> case selected.ruleExpected of
    CommandExpected expected -> Dynamic.toDyn expected
  ViewSample _ _ _ selected -> case selected.ruleExpected of
    ViewExpected _ expected -> Dynamic.toDyn expected


expectedEventValue :: ExpectedEvent entity -> Dynamic
expectedEventValue (ExpectedEvent value) = Dynamic.toDyn value


-- | Compare the action and every row before and after one query update.
-- The caller supplies the query row ID; it need not match the event entity ID.
verifyViewObservation :: forall query. (Eq query) => Uuid -> QueryAction query -> ViewObservation query -> Bool
verifyViewObservation queryId expected observed = do
  let QuerySnapshot before = observed.diff.before
  let QuerySnapshot after = observed.diff.after
  let expectedDiff = case expected of
        Update value -> after == Map.set queryId value before
        Delete -> case Map.get queryId before of
          Just _ -> after == Map.remove queryId before
          Nothing -> False
        NoOp -> after == before
  observed.action == expected && expectedDiff


validateViewSubscription :: Text -> [ReadSource query] -> RuleCase ('View query) -> Result Text ()
validateViewSubscription name sources selected = case selected.ruleWhen of
  EventWhen (_ :: payload) -> do
    let declared =
          [ Reflection.SomeTypeRep (Reflection.typeRep @eventPayload)
          | ReadSource _ events <- sources,
            EventRef (_ :: Proxy eventPayload) <- events
          ]
    let incoming = Reflection.SomeTypeRep (Reflection.typeRep @payload)
    if Prelude.elem incoming declared
      then Ok ()
      else
        Err
          [fmt|Rule "#{name}" when payload #{Types.typeName (Proxy @payload)} is not listed by the query's onEvent subscriptions|]


-- | An application declaration whose structure is checked before it starts.
newtype EventModel = EventModel EventModelAction


-- | Describe an application without starting resources or losing builder diagnostics.
eventModel :: EventModelAction -> EventModel
eventModel = EventModel


-- | Check a declaration before inspecting its topology or registering workers.
validate :: EventModel -> Result Text ValidatedEventModel
validate (EventModel builder) =
  let parts = Strict.execWriter builder
      names = [name | ModelName name <- parts]
      featureResults = Prelude.concat [found | ModelFeatures found <- parts]
      featureProblems = [problem | (problems, _) <- featureResults, problem <- problems]
      validFeatures = [selected | (_, selected) <- featureResults]
  in  case names of
        [name] ->
          let model = ValidatedEventModel {modelName = name, modelFeatures = validFeatures}
              modelProblems = case validateModel model of
                Ok _ -> []
                Err problem -> [problem]
              problems = featureProblems Prelude.++ modelProblems
          in  case problems of
                [] -> Ok model
                _ -> Err (Text.joinWith "\n" (Array.fromLinkedList problems))
        _ -> Err (Text.joinWith "\n" (Array.fromLinkedList ("eventModel requires exactly one appName" : featureProblems)))


appName :: Text -> EventModelAction
appName name = Strict.tell [ModelName name]


features :: FeatureAction -> EventModelAction
features builder = Strict.tell [ModelFeatures (Strict.execWriter builder)]


feature :: Text -> Writer [([Text], Chapter)] () -> FeatureAction
feature name builder = do
  let found = Strict.execWriter builder
  let problems = [[fmt|Feature "#{name}", #{problem}|] | (chapterProblems, _) <- found, problem <- chapterProblems]
  let empty = if Prelude.null found then [[fmt|Feature "#{name}" requires a Chapter|]] else []
  let chapters = [selected | (_, selected) <- found]
  Strict.tell [(empty Prelude.++ problems, Feature {featureName = name, featureChapters = chapters})]


chapter :: Text -> Writer [Result Text Slice] () -> Writer [([Text], Chapter)] ()
chapter name builder = do
  let found = Strict.execWriter builder
  let (sliceProblems, slices) = collectResults found
  let problems = [[fmt|Chapter "#{name}", #{problem}|] | problem <- sliceProblems]
  let empty = if Prelude.null found then [[fmt|Chapter "#{name}" requires a Slice|]] else []
  Strict.tell [(empty Prelude.++ problems, Chapter {chapterName = name, chapterSlices = slices})]


collectResults :: [Result Text value] -> ([Text], [value])
collectResults results =
  let failures = [problem | Err problem <- results]
      values = [value | Ok value <- results]
  in  (failures, values)


-- | Add one inline Slice with exactly one primary declaration.
-- The model entry point reports a named error if the block has zero or several primaries.
slice :: Text -> Writer [SlicePart context] () -> Writer [Result Text Slice] ()
slice name builder = do
  let parts = Strict.execWriter builder
  let primaries = [primary | SlicePrimary primary <- parts]
  let rules = [selected | SliceRule selected <- parts]
  let primaryCount = Prelude.length primaries
  let result = case primaries of
        [primary] -> Ok (Slice name primary rules)
        _ ->
          Err
            [fmt|Slice "#{name}" requires exactly one primary; found #{primaryCount}: #{Text.joinWith ", " (Array.fromLinkedList (Prelude.map Types.primaryKind primaries))}|]
  Strict.tell [result]


entity ::
  forall entity command.
  (Entity entity, Typeable entity) => CommandRoot entity command -> Writer [SlicePart ('Change entity command)] ()
entity root = Strict.tell [SlicePrimary (StateChange (Proxy @entity) root)]


command ::
  forall command entity.
  (RunnableCommand command, EntityOf command ~ entity, Json.ToJSON (EventOf entity), Typeable command) =>
  Writer [Produced entity] () -> CommandRoot entity command
command builder = CommandRoot (Proxy @command) (Strict.execWriter builder)


produces ::
  forall payload entity.
  (EntityOf payload ~ entity, EventVariantOf (EventOf entity) payload, Typeable payload) => Writer [Produced entity] ()
produces = Strict.tell [Produced (Proxy @payload)]


data QueryPart query
  = QuerySource (ReadSource query)
  | OnlyRoutes [QueryRoute]


query ::
  forall query queryName entities.
  ( Query query,
    Typeable query,
    Schema.ToSchema query,
    Json.ToJSON query,
    Json.FromJSON query,
    queryName ~ NameOf query,
    entities ~ EntitiesOf query,
    TypeLits.KnownSymbol queryName,
    WireEntities entities query
  ) =>
  Writer [QueryPart query] () -> Writer [SlicePart ('View query)] ()
query builder = do
  let parts = Strict.execWriter builder
  let sources = [source | QuerySource source <- parts]
  let restrictions = [routes | OnlyRoutes routes <- parts]
  let published = [route | route <- defaultQueryRoutes, Prelude.all (Prelude.elem route) restrictions]
  Strict.tell [SlicePrimary (StateView (Proxy @query) sources published)]


-- | Publish only these query reads. Repeated declarations keep their intersection.
-- An empty list leaves the projection subscribed without exposing a read route.
only :: [QueryRoute] -> Writer [QueryPart query] ()
only routes = Strict.tell [OnlyRoutes routes]


readsFrom ::
  forall entity query.
  ( Entity entity,
    QueryOf entity query,
    QuerySourceMember entity query (EntitiesOf query),
    Typeable entity,
    TypeLits.KnownSymbol (NameOf entity),
    Json.FromJSON (EventOf entity)
  ) =>
  Writer [EventRef entity] () -> Writer [QueryPart query] ()
readsFrom builder = Strict.tell [QuerySource (ReadSource (Proxy @entity) (Strict.execWriter builder))]


sourceSubscription :: ReadSource query -> EventSubscription
sourceSubscription (ReadSource (_ :: Proxy entity) events) = do
  let name = TypeLits.symbolVal (Proxy @(NameOf entity)) |> Text.fromLinkedList
  EventSubscription (EntityName name) (matchesEvent @entity events)


matchesEvent :: forall entity. (Json.FromJSON (EventOf entity)) => [EventRef entity] -> Json.Value -> Bool
matchesEvent events rawEvent = case Json.decode @(EventOf entity) rawEvent of
  Err _ -> False
  Ok decoded -> Prelude.any (matchesPayload decoded) events


matchesPayload :: forall entity. EventOf entity -> EventRef entity -> Bool
matchesPayload decoded (EventRef (_ :: Proxy payload)) = case toVariant @(EventOf entity) @payload decoded of
  Just _ -> True
  Nothing -> False


class EventPart part payload where
  makeEventPart :: Proxy payload -> part


instance
  (EntityOf payload ~ entity, EventVariantOf (EventOf entity) payload, Typeable payload) =>
  EventPart (EventRef entity) payload
  where
  makeEventPart _ = EventRef (Proxy @payload)


instance
  ( EntityOf payload ~ EntityOf handler,
    HandledEvent handler ~ payload,
    EventVariantOf (EventOf (EntityOf handler)) payload,
    Typeable payload
  ) =>
  EventPart (OutboundPart handler) payload
  where
  makeEventPart _ = OutboundEvent (Proxy @payload)


-- | Name a concrete payload subscription in a query source or outbound handler.
onEvent :: forall payload part. (EventPart part payload) => Writer [part] ()
onEvent = Strict.tell [makeEventPart @part @payload Proxy]


outboundIntegration ::
  forall handler entity event.
  ( OutboundIntegration handler,
    Typeable handler,
    entity ~ EntityOf handler,
    event ~ EventOf entity,
    EventVariantOf event (HandledEvent handler),
    Json.FromJSON entity,
    Json.FromJSON event,
    TypeName.Inspectable entity,
    Default entity,
    Entity entity
  ) =>
  Writer [OutboundPart handler] () -> Writer [SlicePart ('Outbound handler)] ()
outboundIntegration builder =
  Strict.tell [SlicePrimary (OutboundTranslation (Proxy @handler) (Strict.execWriter builder))]


inboundIntegration ::
  forall handler.
  ( InboundIntegration handler,
    Types.KnownInboundTargets (InboundOutputsOf handler),
    Typeable handler,
    Typeable (InboundConfigOf handler)
  ) =>
  Writer [InboundPart handler] () -> Writer [SlicePart ('Inbound handler)] ()
inboundIntegration builder =
  Strict.tell [SlicePrimary (InboundTranslation (Proxy @handler) (Strict.execWriter builder))]


class CommandPart part command where
  makeCommandPart :: Proxy command -> CommandTarget -> part


instance CommandPart (OutboundPart handler) command where
  makeCommandPart _ target = OutboundCommand target


instance
  (InboundIntegration handler, Integration.AllowedOutput command (InboundOutputsOf handler)) =>
  CommandPart (InboundPart handler) command
  where
  makeCommandPart _ target = InboundCommand target


triggersCommand :: forall command part. (CommandPart part command) => CommandTargetFor command -> Writer [part] ()
triggersCommand (CommandTargetFor (entityProxy :: Proxy entity)) = Strict.tell [makeCommandPart @part @command (Proxy @command) (CommandTarget (Proxy @command) entityProxy)]


onTargetEntity ::
  forall entity command.
  (Command command, Entity entity, EntityOf command ~ entity, Typeable command, Typeable entity) =>
  CommandTargetFor command
onTargetEntity = CommandTargetFor (Proxy @entity)


sliceKind :: Slice -> Text
sliceKind (Slice _ primary _) = Types.primaryKind primary


sliceEventTypes :: Slice -> [Text]
sliceEventTypes (Slice _ primary _) = case primary of
  StateChange _ (CommandRoot _ produced) -> [Types.typeName payload | Produced payload <- produced]
  StateView _ sources _ -> Prelude.concat [eventNames events | ReadSource _ events <- sources]
  OutboundTranslation _ parts -> [Types.typeName payload | OutboundEvent payload <- parts]
  InboundTranslation _ _ -> []


sliceCommandTargets :: Slice -> [(Text, Text)]
sliceCommandTargets (Slice _ primary _) = case primary of
  StateChange entityProxy (CommandRoot commandProxy _) -> [(Types.typeName commandProxy, Types.typeName entityProxy)]
  StateView _ _ _ -> []
  OutboundTranslation _ parts -> [targetNames target | OutboundCommand target <- parts]
  InboundTranslation _ parts -> [targetNames target | InboundCommand target <- parts]


sliceEventSources :: Slice -> [(Text, [Text])]
sliceEventSources (Slice _ primary _) = case primary of
  StateView _ sources _ -> [(Types.typeName entityProxy, eventNames events) | ReadSource entityProxy events <- sources]
  _ -> []


eventNames :: [EventRef entity] -> [Text]
eventNames events = [Types.typeName payload | EventRef payload <- events]


targetNames :: CommandTarget -> (Text, Text)
targetNames (CommandTarget commandProxy entityProxy) = (Types.typeName commandProxy, Types.typeName entityProxy)


validateModel :: ValidatedEventModel -> Result Text ValidatedEventModel
validateModel model =
  let featuresFound = model.modelFeatures
      emptyModel = if Prelude.null featuresFound then ["eventModel requires at least one Feature"] else []
      paths =
        [ (selected.featureName, chapter.chapterName, sliceValue)
        | selected <- featuresFound,
          chapter <- selected.featureChapters,
          sliceValue <- chapter.chapterSlices
        ]
      (sliceProblems, _) = Prelude.foldl validatePath ([], []) paths
      problems = emptyModel Prelude.++ sliceProblems
  in  case problems of
        [] -> Ok model
        _ -> Err (Text.joinWith "\n" (Array.fromLinkedList problems))


validatePath ::
  ([Text], [(Reflection.SomeTypeRep, Text)]) -> (Text, Text, Slice) -> ([Text], [(Reflection.SomeTypeRep, Text)])
validatePath (problems, seen) (featureLabel, chapterLabel, selected) =
  let selectedName = sliceName selected
      path = [fmt|Feature "#{featureLabel}", Chapter "#{chapterLabel}", Slice "#{selectedName}"|]
      (found, next) = validateSlice path selected seen
  in  (problems Prelude.++ found, next)


validateSlice :: Text -> Slice -> [(Reflection.SomeTypeRep, Text)] -> ([Text], [(Reflection.SomeTypeRep, Text)])
validateSlice path (Slice _ primary _) seen = case primary of
  StateChange _ _ -> ([], seen)
  StateView _ _ _ -> ([], seen)
  InboundTranslation (_ :: Proxy handler) parts ->
    let handlerName = Types.typeName (Proxy @handler)
        expected = Types.inboundTargets (Proxy @(InboundOutputsOf handler))
        declared = [targetTypes target | InboundCommand target <- parts]
        missing =
          [ [fmt|#{path} omits inbound worker output #{commandName} -> #{entityName} of handler #{handlerName}|]
          | (commandType, entityType, commandName, entityName) <- expected,
            Prelude.notElem (commandType, entityType) declared
          ]
        repeated =
          [ [fmt|#{path} repeats inbound worker output #{commandName} -> #{entityName} of handler #{handlerName}|]
          | (commandType, entityType, commandName, entityName) <- expected,
            Prelude.length (Prelude.filter (== (commandType, entityType)) declared) > 1
          ]
    in  (missing Prelude.++ repeated, seen)
  OutboundTranslation (proxy :: Proxy handler) parts ->
    let triggerCount = countOutboundEvents parts
        triggerProblems = if triggerCount == 1 then [] else [[fmt|#{path} requires exactly one outbound onEvent; found #{triggerCount}|]]
        handlerType = Reflection.SomeTypeRep (Reflection.typeRep @handler)
        handlerName = Types.typeName proxy
        prior = [priorPath | (priorType, priorPath) <- seen, priorType == handlerType]
        reuseProblems =
          if Prelude.null prior
            then []
            else
              [ [fmt|#{path} reuses outbound handler #{handlerName}; first declared at #{Text.joinWith ", " (Array.fromLinkedList prior)}|]
              ]
    in  (triggerProblems Prelude.++ reuseProblems, (handlerType, path) : seen)


targetTypes :: CommandTarget -> (Reflection.SomeTypeRep, Reflection.SomeTypeRep)
targetTypes (CommandTarget (_ :: Proxy command) (_ :: Proxy entity)) =
  (Reflection.SomeTypeRep (Reflection.typeRep @command), Reflection.SomeTypeRep (Reflection.typeRep @entity))


countOutboundEvents :: [OutboundPart handler] -> Int
countOutboundEvents parts = case parts of
  [] -> 0
  OutboundEvent _ : rest -> 1 + countOutboundEvents rest
  OutboundCommand _ : rest -> countOutboundEvents rest


-- | Keep each case as one typed script with shared bindings.
rule :: Text -> RuleAction context () -> Writer [SlicePart context] ()
rule name script = Strict.tell [SliceRule Rule {ruleName = name, ruleScript = script}]


-- | Request a typed value. The rule runner supplies its concrete value.
requestValue :: forall value context. (Typeable value) => RuleAction context value
requestValue = RuleRequest (Proxy @value)


given :: Writer [HistoricalEvent] () -> RuleAction context ()
given builder = recordRuleParts (GivenStart : [GivenEvent value | value <- Strict.execWriter builder])


recordRuleParts :: [RulePart context] -> RuleAction context ()
recordRuleParts parts = case parts of
  [] -> RuleDone ()
  part : rest -> do
    RuleRecord part
    recordRuleParts rest


givenNothing :: RuleAction context ()
givenNothing = RuleRecord GivenNothing


class RuleInput context input where
  makeWhen :: input -> WhenValue context


instance RuleInput ('Change entity command) command where
  makeWhen value = CommandWhen value


instance
  ( Entity entity,
    Event (EventOf entity),
    EntityOf (EventOf entity) ~ entity,
    EntityOf payload ~ entity,
    EventVariantOf (EventOf entity) payload,
    StreamId.ToStreamId (EntityIdType entity),
    TypeLits.KnownSymbol (NameOf entity),
    Json.ToJSON (EventOf entity),
    QueryOf entity query,
    QuerySourceMember entity query (EntitiesOf query),
    Typeable entity,
    Typeable payload
  ) =>
  RuleInput ('View query) payload
  where
  makeWhen value = EventWhen value


when :: forall context input. (RuleInput context input) => input -> RuleAction context ()
when value = RuleRecord (WhenPart (makeWhen value))


class RuleEventPart part payload where
  makeRuleEvent :: payload -> part


instance
  ( Entity (EntityOf payload),
    Event (EventOf (EntityOf payload)),
    EntityOf (EventOf (EntityOf payload)) ~ EntityOf payload,
    EventVariantOf (EventOf (EntityOf payload)) payload,
    StreamId.ToStreamId (EntityIdType (EntityOf payload)),
    TypeLits.KnownSymbol (NameOf (EntityOf payload)),
    Json.ToJSON (EventOf (EntityOf payload)),
    Typeable (EntityOf payload),
    Typeable payload
  ) =>
  RuleEventPart HistoricalEvent payload
  where
  makeRuleEvent value = HistoricalEvent (Proxy @(EntityOf payload)) value


instance
  (mode ~ 'Types.Events, EntityOf payload ~ entity, EventVariantOf (EventOf entity) payload, Typeable payload) =>
  RuleEventPart (OutcomePart ('Change entity command) mode) payload
  where
  makeRuleEvent value = OutcomeEvent (ExpectedEvent value)


-- | Add a concrete historical fixture or expected emitted payload.
event :: forall part payload. (RuleEventPart part payload) => payload -> Writer [part] ()
event value = Strict.tell [makeRuleEvent value]


class RuleOutcome context mode where
  makeExpected :: [OutcomePart context mode] -> Result Text (ExpectedOutcome context)


instance RuleOutcome ('Change entity command) 'Types.Events where
  makeExpected parts = case parts of
    [] -> Err "event outcome requires at least one event; use acceptedWithNoEvents for zero events"
    _ -> Ok (CommandExpected (Emitted [value | OutcomeEvent value <- parts]))


instance RuleOutcome ('Change entity command) 'Types.Rejection where
  makeExpected parts = case parts of
    [OutcomeRejected reason] -> Ok (CommandExpected (RejectedReason reason))
    [OutcomeRejectedPattern patternText] -> Ok (CommandExpected (RejectedPattern patternText))
    _ -> Err "rejection outcome requires exactly one rejected assertion"


instance RuleOutcome ('Change entity command) 'Types.ZeroEvents where
  makeExpected parts = case parts of
    [OutcomeAcceptedWithoutEvents] -> Ok (CommandExpected AcceptedWithoutEvents)
    _ -> Err "zero-event outcome requires exactly one acceptedWithNoEvents assertion"


instance RuleOutcome ('View query) 'Types.ViewUpdate where
  makeExpected parts = case parts of
    [OutcomeUpdated rowId value] -> Ok (ViewExpected rowId (Update value))
    _ -> Err "view update outcome requires exactly one updatedTo assertion"


instance RuleOutcome ('View query) 'Types.ViewDelete where
  makeExpected parts = case parts of
    [OutcomeDeleted rowId] -> Ok (ViewExpected rowId Delete)
    _ -> Err "view delete outcome requires exactly one deleted assertion"


instance RuleOutcome ('View query) 'Types.ViewNoOpMode where
  makeExpected parts = case parts of
    [OutcomeNoOp rowId] -> Ok (ViewExpected rowId NoOp)
    _ -> Err "view no-op outcome requires exactly one noOp assertion"


therefore ::
  forall context mode. (RuleOutcome context mode) => Writer [OutcomePart context mode] () -> RuleAction context ()
therefore builder = case makeExpected (Strict.execWriter builder) of
  Ok expected -> RuleRecord (ThereforePart expected)
  Err problem -> RuleRecord (InvalidOutcome problem)


rejected :: Writer [OutcomePart ('Change entity command) 'Types.Rejection] ()
rejected = Strict.tell [OutcomeRejected Nothing]


rejectedWith :: Text -> Writer [OutcomePart ('Change entity command) 'Types.Rejection] ()
rejectedWith reason = Strict.tell [OutcomeRejected (Just reason)]


rejectedMatches :: Text -> Writer [OutcomePart ('Change entity command) 'Types.Rejection] ()
rejectedMatches patternText = Strict.tell [OutcomeRejectedPattern patternText]


regex :: QuasiQuoter
regex =
  QuasiQuoter
    { quoteExp = \source -> [|Text.fromLinkedList source|],
      quotePat = \_ -> Prelude.fail "regex is an expression",
      quoteType = \_ -> Prelude.fail "regex is an expression",
      quoteDec = \_ -> Prelude.fail "regex is an expression"
    }


acceptedWithNoEvents :: Writer [OutcomePart ('Change entity command) 'Types.ZeroEvents] ()
acceptedWithNoEvents = Strict.tell [OutcomeAcceptedWithoutEvents]


updatedTo :: Uuid -> query -> Writer [OutcomePart ('View query) 'Types.ViewUpdate] ()
updatedTo rowId value = Strict.tell [OutcomeUpdated rowId value]


deleted :: forall query. Uuid -> Writer [OutcomePart ('View query) 'Types.ViewDelete] ()
deleted rowId = Strict.tell [OutcomeDeleted rowId]


noOp :: forall query. Uuid -> Writer [OutcomePart ('View query) 'Types.ViewNoOpMode] ()
noOp rowId = Strict.tell [OutcomeNoOp rowId]


ruleCase :: Text -> [RulePart context] -> Result Text (RuleCase context)
ruleCase name parts = do
  let setups = [() | GivenStart <- parts] Prelude.++ [() | GivenNothing <- parts]
  let historical = [value | GivenEvent value <- parts]
  let inputs = [value | WhenPart value <- parts]
  let outcomes = [value | ThereforePart value <- parts]
  let invalid = [problem | InvalidOutcome problem <- parts]
  case invalid of
    problem : _ -> Err [fmt|Rule "#{name}", #{problem}|]
    [] -> Ok ()
  if Prelude.length setups == 1 then Ok () else Err [fmt|Rule "#{name}" requires exactly one given or givenNothing|]
  input <- case inputs of
    [value] -> Ok value
    _ -> Err [fmt|Rule "#{name}" requires exactly one when|]
  expected <- case outcomes of
    [value] -> Ok value
    _ -> Err [fmt|Rule "#{name}" requires exactly one therefore|]
  Ok RuleCase {ruleHistory = historical, ruleWhen = input, ruleExpected = expected}
