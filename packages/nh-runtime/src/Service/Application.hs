-- Select withConfig by config type and withInboundHandler by handler type.
{-# LANGUAGE AllowAmbiguousTypes #-}

module Service.Application (
  -- * Application Type
  Application (..),
  IntegrationRegistrationEntry (..),

  -- * ServiceRunner Type
  ServiceRunner (..),

  -- * Construction
  new,

  -- * Configuration
  withConfig,
  withEventStore,
  withQueryObjectStore,
  withQuery,
  withQueryOnly,
  QueryRoute (..),
  withQuerySources,
  withQuerySourcesOnly,
  withQueryEndpoint,
  withServiceRunner,
  withService,
  withTransport,
  CapabilityBuilder,
  CapabilityTarget (..),
  defaultCapability,
  withCapability,
  capabilitySettings,
  withOutbound,
  withOutboundLifecycle,
  withInbound,
  withInboundHandler,
  registerIntegration,
  withSecretStore,
  withDispatcherConfig,
  useQueryObjectStore,

  -- * Dispatcher Config Re-exports
  Dispatcher.DispatcherConfig (..),
  Dispatcher.defaultConfig,

  -- * Inspection
  isEmpty,
  hasConfig,
  hasQueryRegistry,
  hasServiceRunners,
  serviceRunnerCount,
  hasTransports,
  transportCount,
  hasQueryEndpoints,
  queryEndpointCount,
  hasQueryDefinitions,
  queryDefinitionCount,
  hasEventStore,

  -- * Running
  run,
  runValidated,
  runWith,
  runWithAsync,
) where

import Array (Array)
import Array qualified
import AsyncTask qualified
import Auth.SecretStore (SecretStore)
import Auth.SecretStore.InMemory qualified as InMemorySecretStore
import ConcurrentMap qualified

import Basics
import Log qualified
import Environment qualified
import System.IO qualified as GhcIO
import Default (Default (..))
import GHC.TypeLits qualified as TypeLits
import Integration qualified
import Service.Integration.DispatchRegistry (DispatchRegistry)
import Service.Integration.DispatchRegistry qualified as DispatchRegistry
import Service.Integration.Selection (Selection (..))
import Service.Integration.Selection qualified as Selection
import Integration.Lifecycle qualified as Lifecycle
import Json qualified
import Map (Map)
import Map qualified
import Record qualified
import Schema qualified
import LinkedList qualified
import Maybe (Maybe (..))
import Maybe qualified
import Result (Result (..))
import Service.Command.Core (NameOf)
import Service.Entity.Core (Entity (..), EntityOf, EventOf)
import Service.EventStore (EventStore (..), EventStoreConfig (..))
import Service.Query.Core (EntitiesOf, Query)
import Service.Query.Definition (QueryDefinition (..), QueryRoute (..), WireEntities)
import Service.Query.Definition qualified as Definition
import Service.QueryObjectStore.Core (QueryObjectStoreConfig (..))
import Service.QueryObjectStore.InMemory qualified as InMemory
import Service.Query.Registry (QueryRegistry)
import Service.Query.Registry qualified as Registry
import Service.Query.Subscriber qualified as Subscriber
import Service.ServiceDefinition.Core (ServiceRunner (..), TransportValue (..))
import Service.ServiceDefinition.Core qualified as ServiceDefinitionCore
import Service.Application.Integrations qualified as Integrations
import Service.Application.Transports qualified as Transports
import Service.Integration.Dispatcher qualified as Dispatcher
import Service.OutboundIntegration.Core (OutboundIntegration (..))
import Service.InboundIntegration.Core (InboundIntegration (..))
import EventVariantOf (EventVariantOf)
import Service.Integration.Types (OutboundRunner, OutboundLifecycleRunner)
import Service.Transport (DispatchHandler, Transport (..), QueryEndpointHandler, TransportTarget (..))
import Config qualified
import Config.Global qualified as ConfigGlobal
import Data.Dynamic (Dynamic)
import Data.Dynamic qualified as Dynamic
import Data.Typeable (TypeRep, Typeable, eqT, typeRep)
import Service.Application.Capability (Capability (..), IntegrationStatus (..), LoadedConfig (..), Resources (..))
import Service.Application.Capability qualified as Capability
import Data.Type.Equality ((:~:)(..))
import OptEnvConf (HasParser)
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified
import ToText (toText)
import TypeName qualified


-- | Application combines multiple Services and Queries with shared infrastructure.
--
-- The Application type provides a builder pattern for configuring:
--
-- * EventStore configuration (how to connect to the event store)
-- * QueryDefinitions (declarative query registrations, wired at runtime)
-- * QueryRegistry (maps entity names to query updaters)
-- * ServiceRunners (functions that run services with a shared EventStore)
-- * Transports (servers that expose commands to external clients)
-- * QueryEndpoints (HTTP endpoints for serving query data)
--
-- Example usage:
--
-- @
-- app = Application.new
--   |> Application.withEventStore eventStoreConfig
--   |> Application.withTransport transport
--   |> Application.withService myCartService
--   |> Application.withQuery \@CartSummary
--
-- Application.run app
-- @
-- | A type-erased wrapper for QueryObjectStoreConfig.
--
-- This allows storing the config in Application without knowing the concrete type.
data QueryObjectStoreConfigValue = forall config. (QueryObjectStoreConfig config) => QueryObjectStoreConfigValue config


-- | A type-erased wrapper for application config.
--
-- This allows storing the config loader in Application without knowing the concrete type.
-- The config type is captured at 'withConfig' and loaded during 'run'.
data ConfigSpec = forall config. (HasParser config, Typeable config) => ConfigSpec (Task Text config)


-- | Factory for creating EventStore instances.
--
-- The factory is stored at 'withEventStore' time and evaluated during
-- 'Application.run' after config is loaded (if needed).
data EventStoreFactory where
  -- | EventStore config evaluated at build time (when config type is ())
  EvaluatedEventStore :: (EventStoreConfig c) => !c -> EventStoreFactory
  -- | EventStore config deferred to run time (requires withConfig)
  DeferredEventStore :: (Typeable cfg, EventStoreConfig c) => (cfg -> c) -> EventStoreFactory


-- | Factory for dispatcher configuration.
data DispatcherConfigFactory where
  EvaluatedDispatcherConfig :: !Dispatcher.DispatcherConfig -> DispatcherConfigFactory
  DeferredDispatcherConfig :: (Typeable cfg) => (cfg -> Dispatcher.DispatcherConfig) -> DispatcherConfigFactory


-- | Factory for secret store configuration.
data SecretStoreFactory where
  EvaluatedSecretStore :: !SecretStore -> SecretStoreFactory
  DeferredSecretStore :: (Typeable cfg) => (cfg -> SecretStore) -> SecretStoreFactory


-- | Deferred outbound lifecycle registration.
-- Stores a closure that captures the entity type at registration time,
-- since entity is a phantom type parameter of createOutboundLifecycleRunner.
data DeferredOutboundLifecycleReg where
  MkDeferredOutboundLifecycleReg ::
    forall config.
    ( Typeable config
    ) =>
    (config -> OutboundLifecycleRunner) ->
    DeferredOutboundLifecycleReg


-- | Deferred inbound integration registration.
data DeferredInboundReg where
  MkDeferredInboundReg ::
    forall config.
    ( Typeable config
    ) =>
    (config -> Integration.Inbound) ->
    DeferredInboundReg


-- | Registration entry for an ADR-0055 Integration type.
-- Stores the integration name (for hybrid-mode and ERROR logging) and a
-- function that, given the active Selection, inserts the pre-bound closure
-- into the DispatchRegistry.
data IntegrationRegistrationEntry = IntegrationRegistrationEntry
  { integrationName :: !Text
  , registerInto :: Selection -> DispatchRegistry -> DispatchRegistry
  }


data Application = Application
  { configSpec :: Maybe ConfigSpec,
    -- | EventStore factory. Resolved during Application.run after config is loaded.
    eventStoreFactory :: Maybe EventStoreFactory,
    queryObjectStoreConfig :: Maybe QueryObjectStoreConfigValue,
    queryDefinitions :: Array QueryDefinition,
    queryRegistry :: QueryRegistry,
    serviceRunners :: Array ServiceRunner,
    transports :: Map Text TransportValue,
    queryEndpoints :: Map Text QueryEndpointHandler,
    outboundRunners :: Array OutboundRunner,
    outboundLifecycleRunners :: Array OutboundLifecycleRunner,
    inboundIntegrations :: Array Integration.Inbound,
    secretStore :: Maybe SecretStore,
    capabilities :: Map TypeRep (Dynamic, Capability),
    dispatcherConfig :: Maybe Dispatcher.DispatcherConfig,
    dispatcherConfigFactory :: Maybe DispatcherConfigFactory,
    secretStoreFactory :: Maybe SecretStoreFactory,
    -- | Deferred integration registrations. Resolved during Application.run after config is loaded.
    deferredOutboundLifecycleRegs :: Array DeferredOutboundLifecycleReg,
    deferredInboundRegs :: Array DeferredInboundReg,
    -- | ADR-0055 Integration registrations. Built at startup into a DispatchRegistry.
    integrationRegistrations :: Array IntegrationRegistrationEntry

  }


-- | Create a new empty Application.
--
-- By default, queries use in-memory storage. Use 'withQueryObjectStore' to
-- configure a different storage backend.
new :: Application
new =
  Application
    { configSpec = Nothing,
      eventStoreFactory = Nothing,
      queryObjectStoreConfig = Nothing,
      queryDefinitions = Array.empty,
      queryRegistry = Registry.empty,
      serviceRunners = Array.empty,
      transports = Map.empty,
      queryEndpoints = Map.empty,
      outboundRunners = Array.empty,
      outboundLifecycleRunners = Array.empty,
      inboundIntegrations = Array.empty,
      secretStore = Nothing,
      capabilities = Map.empty,
      dispatcherConfig = Nothing,
      dispatcherConfigFactory = Nothing,
      secretStoreFactory = Nothing,
      deferredOutboundLifecycleRegs = Array.empty,
      deferredInboundRegs = Array.empty,
      integrationRegistrations = Array.empty

    }


-- | Register application config for automatic loading.
--
-- The config is loaded during 'Application.run' before any services start.
-- Config is parsed from CLI args, environment variables, and config files.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withConfig \@AppConfig
--   |> Application.withEventStore postgresConfig
--   |> Application.withService myService
--
-- main = Application.run app
-- @
--
-- Once 'run' loads the config, read it with @Config.get \@AppConfig@
-- or @Config.getSafe \@AppConfig@. For an integration that requires
-- @HasAppConfig@, bind @let ?config = Config.get \@AppConfig@ at the call site.
withConfig ::
  forall config.
  (HasParser config, Typeable config) =>
  Application ->
  Application
withConfig app =
  case app.configSpec of
    Just _ -> panic "Application.withConfig called twice. Only one config per Application is supported."
    Nothing -> app {configSpec = Just (ConfigSpec (Config.load @config))}


-- | Check if a config has been registered.
hasConfig :: Application -> Bool
hasConfig app = case app.configSpec of
  Nothing -> False
  Just _ -> True


-- | Configure the EventStore for the Application.
--
-- The EventStore factory takes a function from your config type to the
-- EventStore configuration. If you don't need app config, use @()@ as the
-- config type and ignore the parameter:
--
-- @
-- -- Static config (no app config needed):
-- app = Application.new
--   |> Application.withEventStore \@() (\\_ -> postgresConfig)
--
-- -- Config-dependent (uses app config):
-- app = Application.new
--   |> Application.withConfig \@AppConfig
--   |> Application.withEventStore (\\cfg -> makePostgresConfig cfg)
-- @
--
-- When the config type is @()@, the factory is evaluated immediately and
-- no 'withConfig' is required. Otherwise, 'withConfig' must be called first
-- and the factory is evaluated during 'Application.run'.
withEventStore ::
  forall config eventStoreConfig target.
  (Typeable config, EventStoreConfig eventStoreConfig, CapabilityTarget target) =>
  (config -> eventStoreConfig) ->
  target ->
  target
withEventStore mkConfig target = do
  let factory = case eqT @config @() of
        Just Refl -> EvaluatedEventStore (mkConfig ())
        Nothing -> DeferredEventStore mkConfig
  configureCapability (CapabilityBuilder (\app -> app {eventStoreFactory = Just factory})) target


-- | Check if an EventStore has been configured.
hasEventStore :: Application -> Bool
hasEventStore app = case app.eventStoreFactory of
  Nothing -> False
  Just _ -> True


-- | Configure the QueryObjectStore for the Application.
--
-- The QueryObjectStore is used to store query read models. If not configured,
-- queries will use in-memory storage by default.
--
-- Example:
--
-- @
-- let postgresConfig = PostgresQueryObjectStore
--       { connectionString = "..." }
--
-- app = Application.new
--   |> Application.withQueryObjectStore postgresConfig
--   |> Application.withQuery \@CartSummary
-- @
withQueryObjectStore ::
  (QueryObjectStoreConfig config, CapabilityTarget target) =>
  config ->
  target ->
  target
withQueryObjectStore config target =
  configureCapability (CapabilityBuilder (\app -> app {queryObjectStoreConfig = Just (QueryObjectStoreConfigValue config)})) target


type RegistrableQuery query queryName entities =
  ( Query query,
    Schema.ToSchema query,
    Json.ToJSON query,
    Json.FromJSON query,
    queryName ~ NameOf query,
    entities ~ EntitiesOf query,
    TypeLits.KnownSymbol queryName,
    WireEntities entities query
  )


-- | Register a query type with automatic wiring.
--
-- This is the declarative way to add queries to an Application. At runtime,
-- when 'runWith' is called, the query infrastructure is automatically created:
--
-- * QueryObjectStore for storing query instances (using the configured backend)
-- * EntityFetcher for reconstructing entity state (for each entity in EntitiesOf query)
-- * QueryUpdater for handling entity events (for each entity)
-- * The collection and UUID lookup endpoints
--
-- The query name is derived from 'NameOf query' in kebab-case.
-- All entities listed in 'EntitiesOf query' are automatically wired.
--
-- The QueryObjectStore backend is determined by 'withQueryObjectStore'. If not
-- configured, in-memory storage is used by default.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withTransport transport
--   |> Application.withService cartService
--   |> Application.withQuery \@CartSummary
-- @
withQuery ::
  forall query queryName entities.
  (RegistrableQuery query queryName entities) =>
  Application -> Application
withQuery = withQueryOnly @query Definition.defaultQueryRoutes


-- | Register a query and publish only the selected reads.
-- An empty list keeps the projection running without publishing either route.
withQueryOnly ::
  forall query queryName entities.
  (RegistrableQuery query queryName entities) =>
  [QueryRoute] -> Application -> Application
withQueryOnly routes = addQueryDefinition @query routes identity


-- | Register a query for only the entity and payload sources in its Slice.
withQuerySources ::
  forall query queryName entities.
  (RegistrableQuery query queryName entities) =>
  [Definition.EventSubscription] -> Application -> Application
withQuerySources = withQuerySourcesOnly @query Definition.defaultQueryRoutes


-- | Register the sources and published reads declared in a query Slice.
withQuerySourcesOnly ::
  forall query queryName entities.
  (RegistrableQuery query queryName entities) =>
  [QueryRoute] -> [Definition.EventSubscription] -> Application -> Application
withQuerySourcesOnly routes subscriptions =
  addQueryDefinition @query routes (Definition.restrictToSources subscriptions)


addQueryDefinition ::
  forall query queryName entities.
  (RegistrableQuery query queryName entities) =>
  [QueryRoute] -> (QueryDefinition -> QueryDefinition) -> Application -> Application
addQueryDefinition routes adjust app = do
  let storeFactory = case app.queryObjectStoreConfig of
        Just (QueryObjectStoreConfigValue config) -> createQueryObjectStore config
        Nothing -> \_ -> InMemory.new |> Task.mapError toText
  let definition = Definition.createDefinitionWithStore @query storeFactory
  app {queryDefinitions = app.queryDefinitions |> Array.push (adjust definition {queryRoutes = routes})}


-- | Check if any query definitions have been registered.
hasQueryDefinitions :: Application -> Bool
hasQueryDefinitions app = not (Array.isEmpty app.queryDefinitions)


-- | Get the number of query definitions registered.
queryDefinitionCount :: Application -> Int
queryDefinitionCount app = Array.length app.queryDefinitions


-- | Check if the Application is empty (no configurations set).
isEmpty :: Application -> Bool
isEmpty app =
  not (hasConfig app)
    && Array.isEmpty app.queryDefinitions
    && Registry.isEmpty app.queryRegistry
    && Array.isEmpty app.serviceRunners
    && Map.length app.transports == 0


-- | Check if a QueryRegistry has been configured.
hasQueryRegistry :: Application -> Bool
hasQueryRegistry app = not (Registry.isEmpty app.queryRegistry)


-- | Add a Transport to the Application.
--
-- Transports define how commands are exposed to external clients (e.g., HTTP, gRPC).
-- Multiple transports can be configured, and they will all be started when the
-- Application runs.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withTransport transport
-- @
withTransport ::
  forall transport transportName target.
  ( CapabilityTarget target,
    Transport transport,
    transportName ~ NameOf transport,
    TypeLits.KnownSymbol transportName
  ) =>
  transport ->
  target ->
  target
withTransport transport target = do
  let transportNameText =
        TypeLits.symbolVal (Record.Proxy @transportName)
          |> Text.fromLinkedList
  let register app = app {transports = app.transports |> Map.set transportNameText (TransportValue transport)}
  let registered = configureCapability (CapabilityBuilder register) target
  case transportCapability transport of
    Nothing -> registered
    Just capabilityDyn ->
      case Dynamic.fromDynamic @CapabilityBuilder capabilityDyn of
        Just builder -> configureCapability builder registered
        Nothing ->
          withCapability
            ( \(InvalidTransportCapability name) ->
                Capability
                  { validate = \_ ->
                      Task.throw [fmt|Transport #{name} provided an incompatible runtime capability hook.|]
                  , withResources = \_ _ resources run -> run resources
                  }
            )
            (\_ -> InvalidTransportCapability transportNameText)
            registered


newtype InvalidTransportCapability = InvalidTransportCapability Text


-- | A backend or transport setting that can be applied during assembly.
newtype CapabilityBuilder = CapabilityBuilder (Application -> Application)


-- | Build a capability hook that installs default settings when the capability
-- has not been configured yet, preserving any earlier settings.
defaultCapability ::
  forall settings.
  (Typeable settings) =>
  (settings -> Capability) ->
  settings ->
  CapabilityBuilder
defaultCapability make defaults =
  CapabilityBuilder (\app -> withCapability make (Maybe.withDefault defaults) app)


class CapabilityTarget target where
  configureCapability :: CapabilityBuilder -> target -> target


instance CapabilityTarget Application where
  configureCapability (CapabilityBuilder configure) app = configure app


instance TransportTarget Application where
  attachTransport transport app = withTransport transport app


-- | Store one capability and its settings under the settings' type.
withCapability ::
  forall settings target.
  (Typeable settings, CapabilityTarget target) =>
  (settings -> Capability) ->
  (Maybe settings -> settings) ->
  target ->
  target
withCapability make update target =
  configureCapability (CapabilityBuilder register) target
  where
    register app = do
      let settings = update (capabilitySettings app)
      app {capabilities = app.capabilities |> Map.set (typeRep (Record.Proxy @settings)) (Dynamic.toDyn settings, make settings)}


capabilitySettings :: forall settings. (Typeable settings) => Application -> Maybe settings
capabilitySettings app =
  case app.capabilities |> Map.get (typeRep (Record.Proxy @settings)) of
    Nothing -> Nothing
    Just (settings, _) -> Dynamic.fromDynamic settings


-- | Check if any transports have been configured.
hasTransports :: Application -> Bool
hasTransports app = Map.length app.transports > 0


-- | Get the number of transports configured.
transportCount :: Application -> Int
transportCount app = Map.length app.transports


-- | Add a query endpoint to the Application.
--
-- Query endpoints expose read models via HTTP GET /queries/{query-name}.
-- The handler is a Task that returns JSON text when called.
--
-- Example:
--
-- @
-- cartSummaryStore <- InMemory.new
-- app = Application.new
--   |> Application.withQueryEndpoint "cart-summary" (Endpoint.createQueryEndpoint cartSummaryStore)
-- @
withQueryEndpoint ::
  Text ->
  QueryEndpointHandler ->
  Application ->
  Application
withQueryEndpoint queryName handler app = do
  let updatedEndpoints = app.queryEndpoints |> Map.set queryName handler
  app {queryEndpoints = updatedEndpoints}


-- | Check if any query endpoints have been configured.
hasQueryEndpoints :: Application -> Bool
hasQueryEndpoints app = Map.length app.queryEndpoints > 0


-- | Get the number of query endpoints configured.
queryEndpointCount :: Application -> Int
queryEndpointCount app = Map.length app.queryEndpoints


-- | Add a ServiceRunner to the Application.
--
-- ServiceRunners are functions that run services with a shared EventStore.
-- Multiple runners can be added and they will all be executed when the
-- Application is run.
withServiceRunner ::
  ServiceRunner ->
  Application ->
  Application
withServiceRunner runner app =
  app {serviceRunners = app.serviceRunners |> Array.push runner}


-- | Add a Service to the Application.
--
-- This converts the Service to a ServiceRunner and adds it to the Application.
-- The Service will use the Application's shared EventStore instead of creating
-- its own.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withService myCartService
--   |> Application.withService myOrderService
-- @
withService ::
  forall cmds commandTransportNames event entity.
  ( event ~ ServiceDefinitionCore.ServiceEventType cmds,
    entity ~ ServiceDefinitionCore.ServiceEntityType cmds,
    Json.FromJSON event,
    Json.ToJSON event,
    Json.FromJSON entity,
    Json.ToJSON entity,
    TypeLits.KnownSymbol (NameOf entity)
  ) =>
  ServiceDefinitionCore.Service cmds commandTransportNames ->
  Application ->
  Application
withService service app = do
  let runner = ServiceDefinitionCore.toServiceRunner service
  app |> withServiceRunner runner


-- | Check if any ServiceRunners have been configured.
hasServiceRunners :: Application -> Bool
hasServiceRunners app = not (Array.isEmpty app.serviceRunners)


-- | Get the number of ServiceRunners configured.
serviceRunnerCount :: Application -> Int
serviceRunnerCount app = Array.length app.serviceRunners


-- | Run the application using the configured EventStore.
--
-- This is the primary way to run an Application. It:
-- 1. Creates the EventStore from the configured settings
-- 2. Wires all query definitions
-- 3. Rebuilds queries from historical events
-- 4. Starts live subscription for new events
-- 5. Runs all services
--
-- Example:
--
-- @
-- Application.new
--   |> Application.withEventStore eventStoreConfig
--   |> Application.withTransport transport
--   |> Application.withService myService
--   |> Application.withQuery \@CartSummary
--   |> Application.run
-- @
run :: Application -> Task Text Unit
run app = runValidated (Ok app)


-- | Initialize process output before reporting validation errors or acquiring resources.
runValidated :: Result Text Application -> Task Text Unit
runValidated ~validated =
   Log.withScope [("component", "Application")] do
     Task.fromIO (GhcIO.hSetBuffering GhcIO.stdout GhcIO.LineBuffering)
     Task.fromIO (GhcIO.hSetBuffering GhcIO.stderr GhcIO.LineBuffering)
     app <- case validated of
       Err problem -> Task.throw problem
       Ok value -> Task.yield value
     app.serviceRunners |> Task.forEach (ServiceDefinitionCore.validateCommandTransports app.transports)
     validateCapabilities app

     -- 1. Load .env file if present (before config loading)
     -- This allows environment variables to be set from .env files
     -- without requiring external tools like direnv.
     Environment.loadEnvFileIfPresent ".env"

     -- 2. Load config (now that .env vars are available)
     loadedConfig <- case app.configSpec of
       Nothing -> Task.yield NoApplicationConfig
       Just (ConfigSpec loadConfig) -> do
         Log.info "Loading configuration..."
           |> Task.ignoreError
         config <- loadConfig
           |> Task.mapError (\err -> [fmt|Configuration failed:\n#{err}|])
         Task.fromIO (ConfigGlobal.setGlobalConfig config)
         Log.info "Configuration loaded successfully"
           |> Task.ignoreError
         Task.yield (LoadedConfig (Dynamic.toDyn config))

     -- 2b. Parse ADR-0055 integration selection from argv and wire DispatchRegistry
     (registry, maybeIntegrationStatus) <- buildIntegrationContext app

     -- 3. Validate EventStore is configured and create it
     eventStore <- case app.eventStoreFactory of
       Nothing -> Task.throw "No EventStore configured. Use withEventStore."
       Just (EvaluatedEventStore config) -> createEventStore config
       Just (DeferredEventStore mkConfig) -> do
         case app.configSpec of
           Nothing -> Task.throw "withEventStore requires withConfig when the factory uses the config parameter. If you don't need config, use: withEventStore @() (\\_ -> yourConfig)"
           Just _ -> do
             let config = Config.get
             createEventStore (mkConfig config)

     -- 5e. Resolve DispatcherConfigFactory
     resolvedDispatcherConfig <- case app.dispatcherConfigFactory of
       Nothing -> Task.yield app.dispatcherConfig
       Just (EvaluatedDispatcherConfig config) -> Task.yield (Just config)
       Just (DeferredDispatcherConfig mkConfig) -> do
         case app.configSpec of
           Nothing -> Task.throw "withDispatcherConfig requires withConfig when the factory uses the config parameter. If you don't need config, use: withDispatcherConfig @() (\\_ -> yourConfig)"
           Just _ -> do
             let appConfig = Config.get
             let config = mkConfig appConfig
             case validateDispatcherConfig config of
               Just err -> Task.throw [fmt|Application.withDispatcherConfig: #{err}|]
               Nothing -> Task.yield (Just config)

     -- 5f. Resolve SecretStoreFactory
     resolvedSecretStore <- case app.secretStoreFactory of
       Nothing -> Task.yield app.secretStore
       Just (EvaluatedSecretStore store) -> Task.yield (Just store)
       Just (DeferredSecretStore mkStore) -> do
         case app.configSpec of
           Nothing -> Task.throw "withSecretStore requires withConfig when the factory uses the config parameter. If you don't need config, use: withSecretStore @() (\\_ -> yourStore)"
           Just _ -> do
             let appConfig = Config.get
             Task.yield (Just (mkStore appConfig))

     -- NOTE: Config.get calls in the let bindings below are safe despite being
     -- in pure context. Config.get reads from a global IORef that was initialized
     -- in step 2 (config loading). These values are only forced when runners
     -- execute, at which point the config is guaranteed to be set.

     -- 5h. Resolve deferred outbound lifecycle registrations
     let resolvedOutboundLifecycleRunners =
           app.deferredOutboundLifecycleRegs
             |> Array.reduce
               ( \reg acc -> case reg of
                   MkDeferredOutboundLifecycleReg mkRunner -> do
                     let runner = mkRunner Config.get
                     acc |> Array.push runner
               )
               app.outboundLifecycleRunners

     -- 5i. Resolve deferred inbound integration registrations
     let resolvedInboundIntegrations =
           app.deferredInboundRegs
             |> Array.reduce
               ( \reg acc -> case reg of
                   MkDeferredInboundReg mkFn -> do
                     let inboundIntegration = mkFn Config.get
                     acc |> Array.push inboundIntegration
               )
               app.inboundIntegrations
     let resolvedApp = app
           { dispatcherConfig = resolvedDispatcherConfig
           , secretStore = resolvedSecretStore
           , outboundLifecycleRunners = resolvedOutboundLifecycleRunners
           , inboundIntegrations = resolvedInboundIntegrations
           }
     runWithResolved eventStore loadedConfig maybeIntegrationStatus registry resolvedApp


validateCapabilities :: Application -> Task Text Unit
validateCapabilities app =
  app.capabilities
    |> Map.entries
    |> Task.forEach (\(_, (_, capability)) -> capability.validate app.transports)


-- | Run application with a provided EventStore.
--
-- Use this when you need to provide your own EventStore instance.
-- For most cases, prefer using 'run' with 'withEventStore'.
--
-- This function:
-- 1. Wires all query definitions (creates stores, updaters, endpoints)
-- 2. Creates a query subscriber with combined registries
-- 3. Rebuilds all queries from historical events
-- 4. Starts live subscription for new events
-- 5. Collects all command endpoints from all services
-- 6. Runs each transport once with combined endpoints
runWith :: EventStore Json.Value -> Application -> Task Text Unit
runWith eventStore app = do
  app.serviceRunners |> Task.forEach (ServiceDefinitionCore.validateCommandTransports app.transports)
  validateCapabilities app
  resolvedDispatcherConfig <- case app.dispatcherConfigFactory of
    Nothing -> Task.yield app.dispatcherConfig
    Just (EvaluatedDispatcherConfig config) -> Task.yield (Just config)
    Just (DeferredDispatcherConfig _) ->
      Task.throw "runWith does not support config-dependent DispatcherConfig. Use Application.run instead, or use: withDispatcherConfig @() (\\_ -> yourConfig)"
  resolvedSecretStore <- case app.secretStoreFactory of
    Nothing -> Task.yield app.secretStore
    Just (EvaluatedSecretStore store) -> Task.yield (Just store)
    Just (DeferredSecretStore _) ->
      Task.throw "runWith does not support config-dependent SecretStore. Use Application.run instead, or use: withSecretStore @() (\\_ -> yourStore)"
  Task.when (not (Array.isEmpty app.deferredOutboundLifecycleRegs)) do
    Task.throw "runWith does not support config-dependent outbound lifecycle integrations. Use Application.run instead, or use: withOutboundLifecycle @() (\\_ -> yourConfig)"
  Task.when (not (Array.isEmpty app.deferredInboundRegs)) do
    Task.throw "runWith does not support config-dependent inbound integrations. Use Application.run instead, or use: withInbound @() (\\_ -> yourInbound)"
  (registry, maybeIntegrationStatus) <- buildIntegrationContext app
  let resolvedApp = app
        { dispatcherConfig = resolvedDispatcherConfig
        , secretStore = resolvedSecretStore
        }
  runWithResolved eventStore RunWithProvidedStore maybeIntegrationStatus registry resolvedApp


validateQueryRoutes :: [QueryDefinition] -> Task Text Unit
validateQueryRoutes = check Map.empty
  where
    check :: Map Text [QueryRoute] -> [QueryDefinition] -> Task Text Unit
    check _ [] = pass
    check seen (definition : rest) = do
      let name = definition.queryName
      let routes = Definition.defaultQueryRoutes
            |> LinkedList.filter (\route -> LinkedList.member route definition.queryRoutes)
      case Map.get name seen of
        Just previous | previous != routes ->
          Task.throw [fmt|Conflicting published routes for query '#{name}'. Select the same routes in each registration.|]
        _ -> check (Map.set name routes seen) rest


runWithResolved ::
  EventStore Json.Value ->
  LoadedConfig ->
  Maybe IntegrationStatus ->
  DispatchRegistry ->
  Application ->
  Task Text Unit
runWithResolved eventStore loadedConfig maybeIntegrationStatus integrationRegistry app = do
  validateQueryRoutes (Array.toLinkedList app.queryDefinitions)
  -- 1. Wire all query definitions and collect registries + endpoints + schemas
  wiredQueries <-
    app.queryDefinitions
      |> Task.mapArray (\definition -> do
          (registry, endpoint) <- definition.wireQuery eventStore
          Task.yield (registry, definition.queryRoutes, endpoint))

  -- 2. Combine all registries from query definitions with the manual registry
  let combinedRegistry =
        wiredQueries
          |> Array.reduce (\(reg, _, _) acc -> mergeRegistries reg acc) app.queryRegistry

  let endpointsFor route = wiredQueries
        |> Array.takeIf (\(_, routes, _) -> LinkedList.member route routes)
        |> Array.map (\(_, _, endpoint) -> endpoint)
  let indexes = endpointsFor Index
  let combinedQueryEndpoints = indexes
        |> Array.reduce (\wired acc -> acc |> Map.set wired.wiredQueryName wired.wiredCollectionHandler) app.queryEndpoints
  let combinedQuerySchemas = indexes
        |> Array.reduce (\wired acc -> acc |> Map.set wired.wiredQueryName wired.wiredCollectionSchema) Map.empty
  let combinedQueryByIdEndpoints = endpointsFor Lookup
        |> Array.reduce (\wired acc -> acc |> Map.set wired.wiredQueryName wired.wiredQueryById) Map.empty

  -- 4. Collect command endpoints and schemas from all services, grouped by transport
  endpointsAndSchemasByTransport <-
    app.serviceRunners
      |> Task.mapArray (\runner -> runner.getEndpointsByTransport eventStore app.transports)

  -- 5. Merge all public endpoints and schemas by transport name, plus dispatch handlers
  -- Duplicate dispatch handler names are surfaced as Task errors (not panics).
  let mergeEndpointsAndSchemas (serviceEndpoints, serviceSchemas, serviceDispatch) (handlersAcc, schemasAcc, dispatchAcc) = do
        let ensureNoDuplicateCommands :: Text -> Text -> Map Text value -> Map Text value -> Result Text Unit
            ensureNoDuplicateCommands kind transportName incoming existing =
              incoming
                |> Map.entries
                |> Array.reduce
                    ( \(commandName, _value) innerResult ->
                        case innerResult of
                          Err err -> Err err
                          Ok _ ->
                            case existing |> Map.get commandName of
                              Nothing -> Ok unit
                              Just _ -> Err [fmt|Duplicate #{kind} registered for transport #{transportName} and command #{commandName}|]
                    )
                    (Ok unit)

        let mergedHandlersResult = serviceEndpoints
              |> Map.entries
              |> Array.reduce
                  ( \(transportName, cmdEndpoints) innerResult ->
                      case innerResult of
                        Err err -> Err err
                        Ok innerAcc ->
                          case innerAcc |> Map.get transportName of
                            Nothing -> Ok (innerAcc |> Map.set transportName cmdEndpoints)
                            Just existing ->
                              case ensureNoDuplicateCommands "command handler" transportName cmdEndpoints existing of
                                Err err -> Err err
                                Ok _ -> Ok (innerAcc |> Map.set transportName (Map.merge cmdEndpoints existing))
                   )
                   (Ok handlersAcc)

        let mergedSchemasResult = serviceSchemas
              |> Map.entries
              |> Array.reduce
                  ( \(transportName, cmdSchemas) innerResult ->
                      case innerResult of
                        Err err -> Err err
                        Ok innerAcc ->
                          case innerAcc |> Map.get transportName of
                            Nothing -> Ok (innerAcc |> Map.set transportName cmdSchemas)
                            Just existing ->
                              case ensureNoDuplicateCommands "command schema" transportName cmdSchemas existing of
                                Err err -> Err err
                                Ok _ -> Ok (innerAcc |> Map.set transportName (Map.merge cmdSchemas existing))
                   )
                   (Ok schemasAcc)

        case mergedHandlersResult of
          Err err -> Err err
          Ok mergedHandlers ->
            case mergedSchemasResult of
              Err err -> Err err
              Ok mergedSchemas ->
                let mergedDispatchResult = serviceDispatch
                      |> Map.entries
                      |> Array.reduce
                          ( \(commandName, handler) innerResult ->
                              case innerResult of
                                Err err -> Err err
                                Ok innerAcc ->
                                  case innerAcc |> Map.get commandName of
                                    Nothing -> Ok (innerAcc |> Map.set commandName handler)
                                    Just _ -> Err [fmt|Duplicate command handler registered for integration dispatch: #{commandName}|]
                          )
                          (Ok dispatchAcc)
                 in case mergedDispatchResult of
                      Err err -> Err err
                      Ok mergedDispatch -> Ok (mergedHandlers, mergedSchemas, mergedDispatch)

  let mergedEndpointsResult =
        endpointsAndSchemasByTransport
          |> Array.reduce
              (\serviceResult accResult ->
                case accResult of
                  Err err -> Err err
                  Ok acc -> mergeEndpointsAndSchemas serviceResult acc
              )
              (Ok (Map.empty, Map.empty, Map.empty))

  (combinedEndpointsByTransport, combinedSchemasByTransport, combinedCommandEndpoints) <-
    case mergedEndpointsResult of
      Err err -> Task.throw err
      Ok merged -> Task.yield merged

  store <- case app.secretStore of
    Just registered -> Task.yield registered
    Nothing -> InMemorySecretStore.new
  refreshLocks <- ConcurrentMap.new
  let context = Integration.ActionContext
        { Integration.secretStore = store
        , Integration.providerRegistry = Integration.fromMap Map.empty
        , Integration.refreshLocks = refreshLocks
        , Integration.fileAccess = Nothing
        , Integration.outboundDispatch = integrationRegistry
        , Integration.eraseErasableKey = Just (\target ->
            eventStore.eraseErasableKey target
              |> Task.mapError (\_ -> Integration.UnexpectedError "Erasable key operation failed"))
        }
  let dispatch payload = Dispatcher.dispatchCommandWithSource combinedCommandEndpoints Nothing payload
  let customSecretStore = case app.secretStore of
        Just _ -> True
        Nothing -> False
  let resources = Capability.emptyResources context dispatch maybeIntegrationStatus customSecretStore
  let endpointRegistry = Transports.EndpointRegistry
        { Transports.commandEndpointsByTransport = combinedEndpointsByTransport
        , Transports.commandSchemasByTransport = combinedSchemasByTransport
        , Transports.queryEndpoints = combinedQueryEndpoints
        , Transports.queryByIdEndpoints = combinedQueryByIdEndpoints
        , Transports.querySchemas = combinedQuerySchemas
        }
  let withCapabilities =
        app.capabilities
          |> Map.entries
          |> Array.reduce
              (\(_, (_, capability)) run active -> capability.withResources loadedConfig app.transports active run)
              (runServices eventStore combinedRegistry combinedCommandEndpoints endpointRegistry app)
  withCapabilities resources


runServices ::
  EventStore Json.Value ->
  QueryRegistry ->
  Map Text DispatchHandler ->
  Transports.EndpointRegistry ->
  Application ->
  Resources ->
  Task Text Unit
runServices eventStore combinedRegistry combinedCommandEndpoints endpointRegistry app resources = do
  subscriber <- Subscriber.new eventStore combinedRegistry
  Subscriber.start subscriber

  -- 13. Start integration subscriber for outbound integrations with command dispatch
  maybeDispatcher <-
    Integrations.startIntegrationSubscriber
      app.dispatcherConfig
      eventStore
      app.outboundRunners
      app.outboundLifecycleRunners
      combinedCommandEndpoints
      resources.actionContext

  -- 14. Start inbound integration workers (timers, webhooks, etc.)
  inboundWorkers <- Integrations.startInboundWorkers app.inboundIntegrations combinedCommandEndpoints

  let cleanupDispatcher = case maybeDispatcher of
        Just dispatcher -> do
          Log.debug "Shutting down outbound dispatcher..."
            |> Task.ignoreError
          Dispatcher.shutdown dispatcher
        Nothing -> pass

  result <-
    Transports.runTransports resources subscriber endpointRegistry app.transports
      |> Task.finally cleanupDispatcher
      |> Task.asResult

  -- A transportless run is the in-process test/programmatic seam: preserve its
  -- historical contract of returning after query work settles. Real services
  -- have a transport that remains running, so this branch never delays bind.
  let waitForTransportlessReplay attemptsLeft = do
        readiness <- Subscriber.readinessOf subscriber
        case readiness of
          Subscriber.Rebuilding ->
            if attemptsLeft <= (0 :: Int) then
              Log.warn "Transportless run stopped waiting after 30 seconds; query replay is still Rebuilding"
                |> Task.ignoreError
            else do
              AsyncTask.sleep 10 |> Task.ignoreError
              waitForTransportlessReplay (attemptsLeft - 1)
          _ -> Task.yield unit
  Task.when (Map.length app.transports == 0) do
    waitForTransportlessReplay 3000

  -- 17. Cancel all inbound workers on shutdown
  Log.debug "Shutting down inbound workers..."
    |> Task.ignoreError
  inboundWorkers
    |> Task.forEach \worker -> do
        AsyncTask.cancel worker
          |> Task.ignoreError
        -- Use waitCatch (not waitFor) because the worker was intentionally
        -- cancelled: waitFor re-throws AsyncCancelled into the main thread,
        -- while waitCatch returns the exception as a Result.Err value.
        awaitResult <- AsyncTask.waitCatch worker
        case awaitResult of
          Ok _ -> Task.yield unit
          Err err ->
            Log.warn [fmt|Inbound worker shutdown: #{err}|]
              |> Task.ignoreError

  -- Re-raise any transport error
  case result of
    Err err -> Task.throw err
    Ok _ -> Task.yield unit


-- | Parse the ADR-0055 @--integrations@ CLI flag and build the
-- 'DispatchRegistry' from the application's registered integrations.
--
-- Also emits the startup 'Log.critical' line when fake or hybrid mode is
-- active, and returns the 'IntegrationStatus' block that the @/health@
-- endpoint surfaces (only in fake/hybrid modes — real mode returns
-- 'Nothing', keeping the health body minimal).
--
-- Shared by 'run' and 'runWith' so both entry points wire integrations
-- identically.
buildIntegrationContext :: Application -> Task Text (DispatchRegistry, Maybe IntegrationStatus)
buildIntegrationContext app = do
  selection <- Selection.parseSelection
    |> Task.mapError (\err -> [fmt|Integration flag error: #{err}|])
  let registry =
        app.integrationRegistrations
          |> Array.reduce
              (\entry reg -> entry.registerInto selection reg)
              DispatchRegistry.empty
  let maybeStatus = case selection of
        Real -> Nothing
        Fake -> do
          let names = app.integrationRegistrations |> Array.map (\e -> e.integrationName)
          Just (IntegrationStatus { mode = "fake", fakes = names })
        Hybrid fakeNames ->
          Just (IntegrationStatus { mode = "hybrid", fakes = fakeNames })
  case selection of
    Real -> pass
    Fake -> do
      let names =
            app.integrationRegistrations
              |> Array.map (\e -> e.integrationName)
              |> Text.joinWith ", "
      Log.critical [fmt|Fake integrations active: #{names}|]
        |> Task.ignoreError
    Hybrid fakeNames -> do
      let names = fakeNames |> Text.joinWith ", "
      Log.critical [fmt|Fake integrations active: #{names}|]
        |> Task.ignoreError
  Task.yield (registry, maybeStatus)


-- | Merge two QueryRegistries by combining their updaters.
mergeRegistries :: QueryRegistry -> QueryRegistry -> QueryRegistry
mergeRegistries source target = do
  -- Get all entity names from source and merge their updaters into target
  -- This is a simplified merge - in practice we'd iterate over all entries
  -- For now, we rely on the fact that each query definition registers for different entities
  -- A proper implementation would use Registry.merge or similar
  source |> Registry.mergeInto target


-- | Run application with provided EventStore, non-blocking.
--
-- Launches the application in a background task and returns immediately.
-- Errors are logged to the console rather than silently discarded.
runWithAsync :: EventStore Json.Value -> Application -> Task Text Unit
runWithAsync eventStore app = do
  let taskWithErrorLogging :: Task Text Unit
      taskWithErrorLogging = do
        result <- runWith eventStore app |> Task.asResult
        case result of
          Err err -> Log.critical [fmt|Application failed: #{err}|]
          Ok _ -> Task.yield unit
  AsyncTask.run taskWithErrorLogging
    |> Task.mapError toText
    |> discard
  Task.yield unit


-- | Register a typed outbound integration handler.
--
-- Each handler is a type that implements OutboundIntegration (via the TH macro).
-- The handler's entity type, event type, and processing logic are all encoded
-- in the type — no function parameters needed.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withOutbound \@ReserveStockOnItemAdded
--   |> Application.withOutbound \@NotifyOwnerOnCartCreated
-- @
withOutbound ::
  forall handler entity event.
  ( OutboundIntegration handler
  , entity ~ EntityOf handler
  , event ~ EventOf entity
  , EventVariantOf event (HandledEvent handler)
  , Json.FromJSON entity
  , Json.FromJSON event
  , Json.FromJSON (EventOf entity)
  , TypeName.Inspectable entity
  , Default entity
  , Entity entity
  ) =>
  Application ->
  Application
withOutbound app = do
  let runner = Integrations.createTypedOutboundRunner @handler
  app {outboundRunners = app.outboundRunners |> Array.push runner}


-- | Register an outbound integration with lifecycle management.
--
-- Use this for integrations that need expensive resources like:
--
-- * Database connection pools
-- * Embedded interpreters (Lua, Python, etc.)
-- * gRPC channels
-- * WebSocket subscriptions
--
-- Workers are created per-entity. When a worker is idle for too long,
-- it is reaped and cleanup is called. The next event for that entity
-- will spawn a fresh worker with initialize called again.
--
-- Example:
--
-- @
-- -- Static (no config needed):
-- app = Application.new
--   |> Application.withService cartService
--   |> Application.withOutboundLifecycle \@() \@CartEntity (\_ -> postgresNotifier)
--
-- -- Config-dependent:
-- app = Application.new
--   |> Application.withConfig \@MyConfig
--   |> Application.withOutboundLifecycle \@MyConfig \@CartEntity (\cfg -> makeNotifier cfg)
-- @
withOutboundLifecycle ::
  forall config (entity :: Type) state.
  ( Typeable config
  , TypeName.Inspectable entity
  ) =>
  (config -> Lifecycle.OutboundConfig state) ->
  Application ->
  Application
withOutboundLifecycle mkConfig app = do
  case eqT @config @() of
    Just Refl -> do
      let lifecycleConfig = mkConfig ()
      let (runners, lifecycleRunners, inbounds) =
            Integrations.withOutboundLifecycle @entity
              lifecycleConfig
              (app.outboundRunners, app.outboundLifecycleRunners, app.inboundIntegrations)
      app
        { outboundRunners = runners
        , outboundLifecycleRunners = lifecycleRunners
        , inboundIntegrations = inbounds
        }
    Nothing -> do
      let mkRunner cfg = Integrations.createOutboundLifecycleRunner @entity (mkConfig cfg)
      let reg = MkDeferredOutboundLifecycleReg @config mkRunner
      app {deferredOutboundLifecycleRegs = app.deferredOutboundLifecycleRegs |> Array.push reg}


-- | Register an inbound integration worker.
--
-- Inbound integrations listen to external sources (timers, webhooks, message queues)
-- and translate external events into domain commands.
--
-- When the Application runs, each inbound worker is started in its own background task.
-- Workers emit commands that are dispatched to the appropriate service handlers.
--
-- Example:
--
-- @
-- -- Static (no config needed):
-- app = Application.new
--   |> Application.withService cartService
--   |> Application.withInbound \@() (\_ -> periodicCartCreator)
--
-- -- Config-dependent:
-- app = Application.new
--   |> Application.withConfig \@MyConfig
--   |> Application.withInbound (\cfg -> makeInbound cfg)
-- @
withInbound ::
  forall config.
  ( Typeable config
  ) =>
  (config -> Integration.Inbound) ->
  Application ->
  Application
withInbound mkInbound app = do
  case eqT @config @() of
    Just Refl -> do
      let inboundIntegration = mkInbound ()
      let (runners, lifecycleRunners, inbounds) =
            Integrations.withInbound
              inboundIntegration
              (app.outboundRunners, app.outboundLifecycleRunners, app.inboundIntegrations)
      app
        { outboundRunners = runners
        , outboundLifecycleRunners = lifecycleRunners
        , inboundIntegrations = inbounds
        }
    Nothing -> do
      let reg = MkDeferredInboundReg @config mkInbound
      app {deferredInboundRegs = app.deferredInboundRegs |> Array.push reg}


-- | Register a typed inbound handler through the existing config and worker lifecycle.
withInboundHandler ::
  forall handler.
  (InboundIntegration handler, Typeable (InboundConfigOf handler)) =>
  Application ->
  Application
withInboundHandler app =
  app
    |> withInbound @(InboundConfigOf handler)
      (\config -> workerImplFor @handler config |> Integration.asInbound)


-- | Append an integration registration in application declaration order.
registerIntegration :: (CapabilityTarget target) => IntegrationRegistrationEntry -> target -> target
registerIntegration entry target = do
  let register app = app {integrationRegistrations = app.integrationRegistrations |> Array.push entry}
  configureCapability (CapabilityBuilder register) target


-- | Validate dispatcher configuration fields are positive.
-- Returns 'Just errorMessage' if validation fails, 'Nothing' if valid.
validateDispatcherConfig :: Dispatcher.DispatcherConfig -> Maybe Text
validateDispatcherConfig config = do
  if config.workerChannelCapacity <= 0
    then Just "workerChannelCapacity must be positive"
    else if config.channelWriteTimeoutMs <= 0
      then Just "channelWriteTimeoutMs must be positive"
      else if config.idleTimeoutMs <= 0
        then Just "idleTimeoutMs must be positive"
        else if config.reaperIntervalMs <= 0
          then Just "reaperIntervalMs must be positive"
          else case config.eventProcessingTimeoutMs of
            Just ms -> if ms <= 0
              then Just "eventProcessingTimeoutMs must be positive when set"
              else Nothing
            Nothing -> Nothing


-- | Configure the integration dispatcher.
--
-- The dispatcher routes events to per-entity workers for outbound integrations.
-- By default, 'Dispatcher.defaultConfig' is used which sets a 30-second
-- event processing timeout.
--
-- Use this to customize timeouts, channel capacity, and worker lifecycle
-- for your application's needs.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withDispatcherConfig
--        Dispatcher.defaultConfig { eventProcessingTimeoutMs = Just 120000 }
--   |> Application.withService myService
-- @
withDispatcherConfig ::
  forall config.
  (Typeable config) =>
  (config -> Dispatcher.DispatcherConfig) ->
  Application ->
  Application
withDispatcherConfig mkConfig app = do
  let factory = case eqT @config @() of
        Just Refl -> do
          let config = mkConfig ()
          case validateDispatcherConfig config of
            Just err -> panic [fmt|Application.withDispatcherConfig: #{err}|]
            Nothing -> EvaluatedDispatcherConfig config
        Nothing -> DeferredDispatcherConfig mkConfig
  app {dispatcherConfigFactory = Just factory}


-- | Configure a custom SecretStore for token storage.
--
-- By default, OAuth2 uses an in-memory SecretStore which is suitable for
-- development. For production, provide a persistent implementation
-- (e.g., Vault, AWS Secrets Manager, encrypted database).
--
-- @
-- -- Development (default - in-memory):
-- app = Application.new
--   |> Web.withOAuth2StateKey "OAUTH2_STATE_KEY"
--   |> Web.withOAuth2Provider \@() (\\_ -> ouraConfig)
--
-- -- Production (custom implementation):
-- vaultStore <- MyVault.newSecretStore vaultConfig
-- app = Application.new
--   |> Application.withSecretStore vaultStore
--   |> Web.withOAuth2StateKey "OAUTH2_STATE_KEY"
--   |> Web.withOAuth2Provider \@() (\\_ -> ouraConfig)
-- @
withSecretStore ::
  forall config.
  (Typeable config) =>
  (config -> SecretStore) ->
  Application ->
  Application
withSecretStore mkStore app = do
  let factory = case eqT @config @() of
        Just Refl -> EvaluatedSecretStore (mkStore ())
        Nothing -> DeferredSecretStore mkStore
  app {secretStoreFactory = Just factory}


-- | Wire a persistent query object store backend into the application.
--
-- Equivalent to 'withQueryObjectStore'; provided for discoverability in the
-- builder chain alongside 'withQuery' and 'withService'.
--
-- Example:
--
-- @
-- app = Application.new
--   |> Application.withEventStore postgresEventStoreConfig
--   |> Application.useQueryObjectStore (PostgresQueryObjectStoreConfig { ... })
--   |> Application.withQuery \@UserOrders
--   |> Application.run
-- @
useQueryObjectStore ::
  forall config.
  (QueryObjectStoreConfig config) =>
  config ->
  Application ->
  Application
useQueryObjectStore config app =
  app {queryObjectStoreConfig = Just (QueryObjectStoreConfigValue config)}
