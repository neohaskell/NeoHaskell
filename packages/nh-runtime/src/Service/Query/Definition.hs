-- Select the entity list with a type application to wireEntities.
{-# LANGUAGE AllowAmbiguousTypes #-}
-- Resolve EventOf and NameOf in the recursive WireEntities instance.
{-# LANGUAGE UndecidableInstances #-}

module Service.Query.Definition (
  QueryDefinition (..),
  WiredQueryEndpoint (..),
  QueryRoute (..),
  defaultQueryRoutes,
  createDefinition,
  createDefinitionWithStore,
  EventSubscription (..),
  restrictToSources,
  restrictRegistryToSources,
  WireEntities (..),
) where

import Array qualified
import Basics
import GHC.TypeLits qualified as TypeLits
import Json qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Maybe qualified
import Record qualified
import Schema (Schema)
import Schema qualified
import Service.AccessControl qualified as AccessControl
import Service.Command.Core (Entity (..), EventOf, NameOf)
import Service.EntityFetcher.Core qualified as EntityFetcherCore
import Service.Event (Event (..))
import Service.Event.EntityName (EntityName (..))
import Service.EventStore.Core (EventStore)
import Service.EventStore.Core qualified as EventStoreCore
import Service.Query.Core (EntitiesOf, Query, QueryAction, QueryOf)
import Service.Query.Endpoint qualified as Endpoint
import Service.Query.Registry (QueryRegistry, QueryUpdater (..))
import Service.Query.Registry qualified as Registry
import Service.Query.Updater qualified as Updater
import Service.QueryObjectStore.Core (QueryObjectStore)
import Service.QueryObjectStore.InMemory qualified as InMemory
import Service.SnapshotCache.InMemory qualified as SnapshotCacheInMemory
import Service.Transport (EndpointSchema (..), QueryByIdEndpoint (..), QueryEndpointHandler)
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified
import ToText (toText)
import Uuid (Uuid)
import Prelude qualified


-- | Reads that a registered query publishes to transports.
data QueryRoute
  = Index -- ^ List visible rows.
  | Lookup -- ^ Read one visible row by its UUID.
  deriving (Eq, Show)


-- | Existing query registrations publish both reads.
defaultQueryRoutes :: [QueryRoute]
defaultQueryRoutes = [Index, Lookup]


-- | Captures how to wire a query type at runtime.
--
-- A QueryDefinition contains all the information needed to:
-- 1. Create a QueryObjectStore for the query
-- 2. Create EntityFetchers and QueryUpdaters for each contributing entity
-- 3. Register updaters in the QueryRegistry
-- 4. Create an HTTP endpoint handler
-- 5. Capture the query schema for OpenAPI generation
--
-- QueryDefinitions are created declaratively via 'createDefinition' and
-- evaluated at runtime by 'Application.runWith'.
data QueryDefinition = QueryDefinition
  { queryName :: Text,
    querySchema :: Schema,
    queryRoutes :: [QueryRoute],
    -- | Given an EventStore, creates the query infrastructure and returns:
    -- - QueryRegistry entries for this query's entities
    -- - Its collection and UUID handlers with their schemas
    wireQuery ::
      EventStore Json.Value ->
      Task Text (QueryRegistry, WiredQueryEndpoint)
  }


-- | A declarative query's collection and UUID endpoints with their schemas.
data WiredQueryEndpoint = WiredQueryEndpoint
  { wiredQueryName :: Text
  , wiredCollectionHandler :: QueryEndpointHandler
  , wiredCollectionSchema :: EndpointSchema
  , wiredQueryById :: QueryByIdEndpoint
  }


data EventSubscription = EventSubscription EntityName (Json.Value -> Bool)


-- | Keep only the entity and payload subscriptions named by a query Slice.
restrictToSources :: [EventSubscription] -> QueryDefinition -> QueryDefinition
restrictToSources subscriptions definition = do
  definition
    { wireQuery = \eventStore -> do
        (registry, endpoint) <- definition.wireQuery eventStore
        let selected = restrictRegistryToSources subscriptions registry
        Task.yield (selected, endpoint)
    }


restrictRegistryToSources :: [EventSubscription] -> QueryRegistry -> QueryRegistry
restrictRegistryToSources subscriptions registry = do
  let predicates = Prelude.foldl addSubscription Map.empty subscriptions
  Registry.registeredEntityNames registry
    |> Array.reduce (registerSelected registry predicates) Registry.empty


addSubscription ::
  Map EntityName [Json.Value -> Bool] -> EventSubscription -> Map EntityName [Json.Value -> Bool]
addSubscription predicates (EventSubscription entityName accepts) = do
  let existing = predicates |> Map.get entityName |> Maybe.withDefault []
  predicates |> Map.set entityName (accepts : existing)


registerSelected ::
  QueryRegistry -> Map EntityName [Json.Value -> Bool] -> EntityName -> QueryRegistry -> QueryRegistry
registerSelected registry predicates entityName selected = case predicates |> Map.get entityName of
  Nothing -> selected
  Just accepted -> do
    let updaters = Registry.getUpdatersForEntity entityName registry
    updaters
      |> Array.reduce (\updater current -> current |> Registry.register entityName (filterUpdater accepted updater)) selected


filterUpdater :: [Json.Value -> Bool] -> QueryUpdater -> QueryUpdater
filterUpdater accepted updater =
  updater
    { updateQuery = \rawEvent ->
        Task.when (Prelude.any (\accepts -> accepts rawEvent.event) accepted) (updater.updateQuery rawEvent)
    }


-- | Create a QueryDefinition for a query type using in-memory storage.
--
-- This automatically wires all entities listed in 'EntitiesOf query'.
-- The query name is derived from 'NameOf query' (kebab-case).
--
-- This is a convenience function that uses 'InMemory.new' as the store factory.
-- For custom storage backends, use 'createDefinitionWithStore'.
--
-- Example:
--
-- @
-- -- For a query with one entity:
-- cartSummaryDef = createDefinition \@CartSummary
--
-- -- For a query with multiple entities:
-- userOrdersDef = createDefinition \@UserOrders
-- @
createDefinition ::
  forall query queryName entities.
  ( Query query,
    Schema.ToSchema query,
    Json.ToJSON query,
    Json.FromJSON query,
    queryName ~ NameOf query,
    entities ~ EntitiesOf query,
    TypeLits.KnownSymbol queryName,
    WireEntities entities query
  ) =>
  QueryDefinition
createDefinition =
  createDefinitionWithStore @query (\_ -> InMemory.new |> Task.mapError toText)


-- | Create a QueryDefinition for a query type with a custom store factory.
--
-- This automatically wires all entities listed in 'EntitiesOf query'.
-- The query name is derived from 'NameOf query' (kebab-case).
--
-- The store factory receives the query name (@NameOf query@) and returns a Task
-- that creates a QueryObjectStore for the query type. Threading the name lets
-- shared-storage backends (PostgreSQL) key each query's rows separately (#734 /
-- ADR-0071); backends that ignore it (in-memory) simply drop the argument.
--
-- Example:
--
-- @
-- -- Using in-memory store (same as createDefinition):
-- cartSummaryDef = createDefinitionWithStore \@CartSummary (\\_ -> InMemory.new |> Task.mapError toText)
--
-- -- Using a custom store factory that keys storage by the query name:
-- cartSummaryDef = createDefinitionWithStore \@CartSummary myPostgresStoreFactory
-- @
createDefinitionWithStore ::
  forall query queryName entities.
  ( Query query,
    Schema.ToSchema query,
    Json.ToJSON query,
    Json.FromJSON query,
    queryName ~ NameOf query,
    entities ~ EntitiesOf query,
    TypeLits.KnownSymbol queryName,
    WireEntities entities query
  ) =>
  (Text -> Task Text (QueryObjectStore query)) ->
  QueryDefinition
createDefinitionWithStore storeFactory = do
  let queryNameText =
        TypeLits.symbolVal (Record.Proxy @queryName)
          |> Text.fromLinkedList

  let schema = Schema.toSchema @query

  let pageSchema =
        Schema.SObject
          [ Schema.FieldSchema "items" (Schema.SArray schema) True "",
            Schema.FieldSchema "total" Schema.SInt True "",
            Schema.FieldSchema "hasMore" Schema.SBool True "",
            Schema.FieldSchema "effectiveLimit" Schema.SInt True ""
          ]

  let endpointSchema =
        EndpointSchema
          { requestSchema = Nothing, -- Queries have no request body (GET)
            responseSchema = pageSchema,
            description = "",
            deprecated = False,
            entityName = Nothing -- Queries grouped under fixed "Queries" tag
          }

  QueryDefinition
    { queryName = queryNameText,
      querySchema = schema,
      queryRoutes = defaultQueryRoutes,
      wireQuery = \rawEventStore -> do
        -- 1. Create QueryObjectStore using the provided factory, handing it the
        --    query's own name so shared-storage backends isolate its rows (#734).
        queryStore <- storeFactory queryNameText

        -- 2. Wire all entities and collect their registries
        registry <- wireEntities @entities @query queryNameText rawEventStore queryStore

        let renderProtected jsonValue =
              rawEventStore.renderProtectedJson jsonValue
                |> Task.mapError (\_ -> AccessControl.StorageError "Protected response resolution failed")
        let endpoint userClaims maybeExpr pageRequest =
              Endpoint.createQueryEndpointWithProtection
                renderProtected
                queryStore
                userClaims
                maybeExpr
                pageRequest
        let byIdEndpoint = QueryByIdEndpoint
              { byIdHandler = Endpoint.createQueryByIdEndpointWithProtection renderProtected queryStore
              , byIdSchema = endpointSchema {responseSchema = schema}
              }
        let wiredEndpoint = WiredQueryEndpoint
              { wiredQueryName = queryNameText
              , wiredCollectionHandler = endpoint
              , wiredCollectionSchema = endpointSchema
              , wiredQueryById = byIdEndpoint
              }

        Task.yield (registry, wiredEndpoint)
    }


-- | Typeclass for wiring a list of entity types to a query.
--
-- This recurses over the type-level list 'EntitiesOf query' and for each
-- entity creates an EntityFetcher, QueryUpdater, and registry entry.
class WireEntities (entities :: [Type]) (query :: Type) where
  wireEntities ::
    Text ->
    EventStore Json.Value ->
    QueryObjectStore query ->
    Task Text QueryRegistry

  wireEntitiesWithObserver ::
    Text ->
    EventStore Json.Value ->
    QueryObjectStore query ->
    Maybe (Uuid -> QueryAction query -> Task Text Unit) ->
    Task Text QueryRegistry
  wireEntitiesWithObserver queryName rawEventStore queryStore _ =
    wireEntities @entities @query queryName rawEventStore queryStore


-- | Base case: empty entity list produces empty registry.
instance WireEntities '[] query where
  wireEntities _ _ _ = Task.yield Registry.empty
  wireEntitiesWithObserver _ _ _ _ = Task.yield Registry.empty


-- | Recursive case: wire the head entity, then combine with tail.
instance
  ( Entity entity,
    Query query,
    QueryOf entity query,
    Json.FromJSON (EventOf entity),
    Json.ToJSON (EventOf entity),
    TypeLits.KnownSymbol (NameOf entity),
    WireEntities rest query
  ) =>
  WireEntities (entity ': rest) query
  where
  wireEntities queryNameText rawEventStore queryStore =
    wireEntitiesWithObserver @(entity ': rest) @query queryNameText rawEventStore queryStore Nothing
  wireEntitiesWithObserver queryNameText rawEventStore queryStore observe = do
    -- Wire this entity
    let entityNameText =
          TypeLits.symbolVal (Record.Proxy @(NameOf entity))
            |> Text.fromLinkedList

    -- Create typed EventStore for this entity's event type
    let typedEventStore = rawEventStore |> EventStoreCore.castEventStore @(EventOf entity)

    -- Create one snapshot cache for this entity/query wiring. Replay invokes
    -- the updater once per event; retaining the reconstructed entity prevents
    -- every invocation from re-reading the complete stream history.
    snapshotCache <- SnapshotCacheInMemory.new @entity |> Task.mapError toText
    entityFetcher <-
      EntityFetcherCore.newWithCache
        typedEventStore
        snapshotCache
        (initialStateImpl @entity)
        (updateImpl @entity)
        |> Task.mapError toText

    -- Create QueryUpdater for entity -> query
    let updater = case observe of
          Nothing -> Updater.createUpdater @entity @query queryNameText entityFetcher queryStore
          Just onAction -> Updater.createUpdaterWithAction @entity @query queryNameText entityFetcher queryStore onAction

    -- Create registry entry for this entity
    let thisRegistry =
          Registry.empty
            |> Registry.register (EntityName entityNameText) updater

    -- Recursively wire remaining entities
    restRegistry <- wireEntitiesWithObserver @rest @query queryNameText rawEventStore queryStore observe

    -- Combine registries
    Task.yield (thisRegistry |> Registry.mergeInto restRegistry)
