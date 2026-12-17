{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Configure HTTP transport, binding, health checks and authentication for
-- a 'Application.Application'. Register a server with 'withWebTransport' and
-- apply the optional settings before or after registration.
module Service.Transport.Web.Application (
  WebSettings (..),
  OAuth2Setup (..),
  ApiInfo (..),
  defaultApiInfo,
  settings,
  withWebTransport,
  withTransport,
  withHost,
  withPort,
  withPortFromConfig,
  withApiInfo,
  withCors,
  withHealthCheck,
  withoutHealthCheck,
  useReadinessEndpoint,
  withAuth,
  withAuthOverrides,
  hasAuth,
  withOAuth2Provider,
  withOAuth2StateKey,
) where

import Array (Array)
import Array qualified
import Auth.Config (AuthOverrides)
import Auth.Config qualified
import Auth.Discovery qualified as Discovery
import Auth.Jwks qualified as Jwks
import Auth.OAuth2.Client qualified as OAuth2Client
import Auth.OAuth2.Provider (OAuth2ProviderConfig (..), ValidatedOAuth2ProviderConfig (..))
import Auth.OAuth2.RateLimiter qualified as RateLimiter
import Auth.OAuth2.Routes qualified as OAuth2Routes
import Auth.OAuth2.StateToken qualified as StateToken
import Auth.OAuth2.TransactionStore.InMemory qualified as InMemoryTransactionStore
import Auth.OAuth2.Types (OAuth2Error (..), Provider (..))
import Basics
import Data.Dynamic qualified as Dynamic
import Data.Typeable (Typeable)
import Environment qualified
import Integration qualified
import Json qualified
import LinkedList (LinkedList)
import Log qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Maybe qualified
import Result (Result (..))
import Service.AccessControl qualified as AccessControl
import Service.Application (Application, CapabilityTarget)
import Service.Application qualified as Application
import Service.Application.Capability (Capability (..), ConfigValue, LoadedConfig (..), Resources (..), TransportRunner)
import Service.Application.Capability qualified as Capability
import Service.Application.Transports (guardQueryByIdEndpoint, guardQueryEndpoint)
import Service.Application.Types (ApiInfo (..), defaultApiInfo)
import Service.EventModel qualified as EventModel
import Service.FileUpload.Core (InternalFileUploadConfig (..))
import Service.FileUpload.Web (FileUploadSetup (..))
import Service.FileUpload.Web qualified as FileUpload
import Service.Query.Subscriber qualified as Subscriber
import Service.Transport (Endpoints (..), QueryByIdEndpoint (..), Transport (..))
import Service.Transport.Web (WebTransport (..))
import Service.Transport.Web qualified as Web
import Service.Transport.Web.Readiness (ReadinessConfig (..))
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified
import ToText (toText)


data OAuth2Setup = OAuth2Setup
  { hmacKeyEnvVar :: Text
  , providers :: Array (ConfigValue OAuth2ProviderConfig)
  }


data ConfiguredPort = forall config. (Typeable config) => ConfiguredPort (config -> Int)


data WebSettings = WebSettings
  { registeredTransport :: Maybe WebTransport
  , bindHost :: Maybe Text
  , bindPort :: Maybe Int
  , portFromConfig :: Maybe ConfiguredPort
  , metadata :: Maybe (ConfigValue ApiInfo)
  , cors :: Maybe (ConfigValue Web.CorsConfig)
  , health :: Maybe (ConfigValue Web.HealthCheckConfig)
  , readiness :: Maybe ReadinessConfig
  , auth :: Maybe (ConfigValue Text, AuthOverrides)
  , oauth2Setup :: Maybe OAuth2Setup
  }


defaultReadiness :: ReadinessConfig
defaultReadiness = ReadinessConfig {readinessPath = "ready", includeQueryStatus = True}


settings :: Application -> WebSettings
settings app =
  Application.capabilitySettings app |> Maybe.withDefault defaultSettings


defaultSettings :: WebSettings
defaultSettings = WebSettings
    { registeredTransport = Nothing
    , bindHost = Nothing
    , bindPort = Nothing
    , portFromConfig = Nothing
    , metadata = Nothing
    , cors = Nothing
    , health = Just (Capability.configValue (\() -> normalizeHealthPath "health"))
    , readiness = Just defaultReadiness
    , auth = Nothing
    , oauth2Setup = Nothing
    }


configure :: (CapabilityTarget target) => (WebSettings -> WebSettings) -> target -> target
configure update app =
  Application.withCapability webCapability (\existing -> update (Maybe.withDefault defaultSettings existing)) app


-- | Register the server and its Web settings in an Event Model.
withTransport :: WebTransport -> EventModel.EventModelAction
withTransport transport = EventModel.withCapabilities (withWebTransport transport)


-- | Register the HTTP server and apply Application's Web-specific settings.
withWebTransport :: (CapabilityTarget target) => WebTransport -> target -> target
withWebTransport transport app =
  app
    |> Application.withTransport transport
    |> configure (\current -> current {registeredTransport = Just transport})


-- | Override the server's own host after validating the interface syntax.
withHost :: (CapabilityTarget target) => Text -> target -> target
withHost host app =
  configure (\current -> current {bindHost = Just host}) app


-- | Override the server's own port with a value between 1 and 65535.
withPort :: (CapabilityTarget target) => Int -> target -> target
withPort port app =
  configure (\current -> current {bindPort = Just port, portFromConfig = Nothing}) app


withPortFromConfig :: (Typeable config, CapabilityTarget target) => (config -> Int) -> target -> target
withPortFromConfig select app =
  configure (\current -> current {bindPort = Nothing, portFromConfig = Just (ConfiguredPort select)}) app


withApiInfo :: (Typeable config, CapabilityTarget target) => (config -> ApiInfo) -> target -> target
withApiInfo select app =
  configure (\current -> current {metadata = Just (Capability.configValue select)}) app


withCors :: (Typeable config, CapabilityTarget target) => (config -> Web.CorsConfig) -> target -> target
withCors select app =
  configure (\current -> current {cors = Just (Capability.configValue select)}) app


normalizeHealthPath :: Text -> Web.HealthCheckConfig
normalizeHealthPath path =
  Web.HealthCheckConfig {Web.healthPath = if Text.isEmpty path then "health" else path}


withHealthCheck :: (Typeable config, CapabilityTarget target) => (config -> Text) -> target -> target
withHealthCheck select app =
  configure (\current -> current {health = Just (Capability.configValue (\config -> normalizeHealthPath (select config)))}) app


withoutHealthCheck :: (CapabilityTarget target) => target -> target
withoutHealthCheck app =
  configure (\current -> current {health = Nothing}) app


useReadinessEndpoint :: (CapabilityTarget target) => target -> target
useReadinessEndpoint app =
  configure (\current -> current {readiness = Just defaultReadiness}) app


withAuth :: (Typeable config, CapabilityTarget target) => (config -> Text) -> target -> target
withAuth serverUrl app =
  withAuthOverrides serverUrl Auth.Config.defaultOverrides app


withAuthOverrides :: (Typeable config, CapabilityTarget target) => (config -> Text) -> AuthOverrides -> target -> target
withAuthOverrides serverUrl overrides app =
  configure (\current -> current {auth = Just (Capability.configValue serverUrl, overrides)}) app


hasAuth :: Application -> Bool
hasAuth app = (settings app).auth |> Maybe.map (always True) |> Maybe.withDefault False


withOAuth2StateKey :: (CapabilityTarget target) => Text -> target -> target
withOAuth2StateKey envVarName app =
  configure (\current -> do
    let providers = case current.oauth2Setup of
          Just existing -> existing.providers
          Nothing -> Array.empty
    current {oauth2Setup = Just OAuth2Setup {hmacKeyEnvVar = envVarName, providers}}) app


withOAuth2Provider :: (Typeable config, CapabilityTarget target) => (config -> OAuth2ProviderConfig) -> target -> target
withOAuth2Provider select app =
  configure (\current ->
    case current.oauth2Setup of
      Nothing -> panic "withOAuth2Provider requires withOAuth2StateKey to be called first"
      Just oauth -> current {oauth2Setup = Just oauth {providers = oauth.providers |> Array.push (Capability.configValue select)}}) app


webCapability :: WebSettings -> Capability
webCapability web = Capability
  { validate = validateStaticBindings web
  , withResources = withWebResources web
  }


validateStaticBindings :: WebSettings -> Task Text Unit
validateStaticBindings web =
  Task.when (web.registeredTransport |> Maybe.map (always True) |> Maybe.withDefault False) do
    rejectInvalid "Application.withHost" (web.bindHost |> Maybe.andThen Web.validateBindHost)
    rejectInvalid "Application.withPort" (web.bindPort |> Maybe.andThen Web.validateBindPort)


rejectInvalid :: Text -> Maybe Text -> Task Text Unit
rejectInvalid setting possibleReason =
  case possibleReason of
    Just reason -> Task.throw [fmt|#{setting}: #{reason}|]
    Nothing -> pass


resolvePort :: WebSettings -> LoadedConfig -> Task Text (Maybe Int)
resolvePort web loaded =
  case web.portFromConfig of
    Nothing -> Task.yield web.bindPort
    Just (ConfiguredPort select) -> case loaded of
      NoApplicationConfig -> Task.throw "withPortFromConfig requires withConfig"
      RunWithProvidedStore -> Task.throw "runWith cannot load a config-dependent port. Use Application.run or withPort."
      LoadedConfig dynamic -> case Dynamic.fromDynamic dynamic of
        Nothing -> Task.throw "withPortFromConfig expects the type registered with withConfig"
        Just config -> do
          let port = select config
          rejectInvalid "withPortFromConfig" (Web.validateBindPort port)
          Task.yield (Just port)


resolveOptional :: Text -> Text -> LoadedConfig -> Maybe (ConfigValue value) -> Task Text (Maybe value)
resolveOptional builder label loaded optional =
  case optional of
    Nothing -> Task.yield Nothing
    Just value -> Capability.resolveConfig builder label loaded value |> Task.map Just


withWebResources :: WebSettings -> LoadedConfig -> Resources -> (Resources -> Task Text Unit) -> Task Text Unit
withWebResources web loaded resources run = do
  port <- resolvePort web loaded
  cors <- resolveOptional "withCors" "CORS" loaded web.cors
  apiInfo <- resolveOptional "withApiInfo" "ApiInfo" loaded web.metadata
  health <- resolveOptional "withHealthCheck" "HealthCheck" loaded web.health
  auth <- case web.auth of
    Nothing -> Task.yield Nothing
    Just (factory, overrides) -> do
      url <- Capability.resolveConfig "withAuth" "Auth" loaded factory
      Task.yield (Just (url, overrides))
  (oauth, context) <- initializeOAuth2 web.oauth2Setup loaded auth resources
  withJwtAuth auth \authEnabled -> do
    let active = resources {actionContext = context}
    case web.registeredTransport of
      Nothing -> run active
      Just server -> do
        let configured = server
              { authEnabled
              , oauth2Config = oauth
              , apiInfo
              , corsConfig = cors
              , healthCheck = health
              , readinessConfig = web.readiness
              , integrationStatus = resources.integrationStatus
              }
              |> Web.applyBindOverrides web.bindHost port
        let runners = active.transportRunners |> Map.set "WebTransport" (runWebTransport configured)
        run active {transportRunners = runners}


withJwtAuth :: Maybe (Text, AuthOverrides) -> (Maybe Web.AuthEnabled -> Task Text Unit) -> Task Text Unit
withJwtAuth configured run =
  case configured of
    Nothing -> run Nothing
    Just (serverUrl, overrides) -> do
      Log.debug [fmt|Discovering auth config from #{serverUrl}...|]
        |> Task.ignoreError
      authConfig <- Discovery.discoverConfig serverUrl overrides
        |> Task.mapError (\err -> [fmt|Auth discovery failed: #{toText err}|])
      Task.withCancellationDeferred \restore -> do
        manager <- Jwks.startManager authConfig
        let cleanup = Jwks.stopManager manager |> Task.ignoreError
        restore (run (Just (Web.AuthEnabled manager authConfig))) |> Task.finally cleanup


initializeOAuth2 ::
  Maybe OAuth2Setup ->
  LoadedConfig ->
  Maybe (Text, AuthOverrides) ->
  Resources ->
  Task Text (Maybe Web.OAuth2Config, Integration.ActionContext)
initializeOAuth2 configured loaded auth resources =
  case configured of
    Nothing -> Task.yield (Nothing, resources.actionContext)
    Just oauth -> do
      resolvedProviders <- oauth.providers
        |> Task.mapArray (Capability.resolveConfig "withOAuth2Provider" "OAuth2 providers" loaded)
      case auth of
        Nothing -> Task.throw "OAuth2 requires authentication to be enabled. Call withAuth before configuring OAuth2 providers."
        Just _ -> pass
      hmacKey <- loadHmacKeyFromEnv oauth.hmacKeyEnvVar
      Task.when (not resources.customSecretStore) do
        Log.warn "OAuth2 is using in-memory SecretStore. This is NOT suitable for production. Configure a persistent SecretStore for production use."
          |> Task.ignoreError
      transactionStore <- InMemoryTransactionStore.new
      connectRateLimiter <- RateLimiter.new RateLimiter.defaultConnectConfig
      callbackRateLimiter <- RateLimiter.new RateLimiter.defaultCallbackConfig
      providerMap <- buildProviderMap resolvedProviders
      let context = resources.actionContext
      let routes = OAuth2Routes.createRoutes OAuth2Routes.OAuth2RouteDeps
            { hmacKey
            , transactionStore
            , secretStore = context.secretStore
            , providers = providerMap
            , connectRateLimiter
            , callbackRateLimiter
            }
      let dispatchAction actionJson =
            case Json.decodeText actionJson of
              Err err -> Task.throw [fmt|Failed to decode OAuth2 action JSON: #{err}|]
              Ok payload -> resources.dispatchCommand payload
      let config = Web.OAuth2Config {Web.routes = routes, Web.dispatchAction = dispatchAction}
      Task.yield (Just config, context {Integration.providerRegistry = Integration.fromMap providerMap})


runWebTransport :: WebTransport -> TransportRunner
runWebTransport transport resources subscriber endpoints = do
  let queryReadiness queryName = Subscriber.readinessOfQuery subscriber queryName
        |> Task.mapError (\_ -> AccessControl.StorageError "Query readiness unavailable")
  let guardedQueries =
        endpoints.queryEndpoints
          |> Map.entries
          |> Array.map (\(name, handler) -> (name, guardQueryEndpoint (queryReadiness name) handler))
          |> Map.fromArray
  let guardedById =
        endpoints.queryByIdEndpoints
          |> Map.entries
          |> Array.map (\(name, endpoint) ->
              (name, endpoint {byIdHandler = guardQueryByIdEndpoint (queryReadiness name) endpoint.byIdHandler}))
          |> Map.fromArray
  let ready = transport {readinessProbe = Just (Subscriber.readinessOf subscriber)}
  let configured = case Capability.getResource resources of
        Nothing -> ready
        Just (setup :: FileUploadSetup) ->
          ready
            { fileUploadEnabled = Just Web.FileUploadEnabled
                { Web.fileUploadRoutes = FileUpload.createRoutes setup
                , Web.maxRequestBodyBytes = setup.config.maxFileSizeBytes
                }
            , maxBodySize = max ready.maxBodySize (fromIntegral setup.config.maxFileSizeBytes)
            }
  rejectInvalid "Application.withHost" (Web.validateBindHost configured.host)
  rejectInvalid "Application.withPort" (Web.validateBindPort configured.port)
  let bound = Endpoints
        { transport = configured
        , commandEndpoints = endpoints.commandEndpoints
        , queryEndpoints = guardedQueries
        , queryByIdEndpoints = guardedById
        , commandSchemas = endpoints.commandSchemas
        , querySchemas = endpoints.querySchemas
        }
  runTransport configured (assembleTransport bound)


-- | Load HMAC key from environment variable.
--
-- This is called at runtime when the application starts.
loadHmacKeyFromEnv :: Text -> Task Text StateToken.HmacKey
loadHmacKeyFromEnv envVarName = do
  keyText <- Environment.getVariable envVarName
    |> Task.mapError (\_ -> [fmt|Environment variable #{envVarName} not found. OAuth2 requires a 32+ byte HMAC secret.|])
  case StateToken.mkHmacKey keyText of
    Err err -> Task.throw [fmt|Invalid HMAC key in #{envVarName}: #{err}|]
    Ok key -> Task.yield key


-- | Build provider map from array, validating endpoints and failing on duplicates.
--
-- SECURITY: Each provider's endpoints are validated once at startup for:
-- * HTTPS requirement (tokens contain secrets)
-- * No private/loopback IPs (SSRF protection)
-- * DNS resolution check (rebinding attack prevention)
--
-- This validation is done ONCE here, not on every token request (performance at scale).
--
-- If validation fails, the application startup fails with a detailed error message
-- indicating which provider failed and why.
buildProviderMap :: Array OAuth2ProviderConfig -> Task Text (Map Text ValidatedOAuth2ProviderConfig)
buildProviderMap configs = do
  let go ::
        Map Text ValidatedOAuth2ProviderConfig ->
        LinkedList OAuth2ProviderConfig ->
        Task Text (Map Text ValidatedOAuth2ProviderConfig)
      go acc remaining =
        case remaining of
          [] -> Task.yield acc
          (cfg : rest) -> do
            let providerName = cfg.provider.name
            case Map.get providerName acc of
              Just _ -> Task.throw [fmt|Duplicate OAuth2 provider configuration: '#{providerName}' is registered multiple times. Each provider name must be unique.|]
              Nothing -> do
                -- Log validation attempt for debugging
                Log.debug [fmt|Validating provider '#{providerName}' endpoints...|]
                  |> Task.ignoreError
                -- Validate provider endpoints (HTTPS, SSRF protection, DNS check)
                validationResult <- OAuth2Client.validateProvider cfg.provider |> Task.asResult
                case validationResult of
                  Err oauthError -> do
                    -- Log detailed error before failing
                    let errorDetail = formatOAuth2ValidationError providerName cfg.provider oauthError
                    Log.critical [fmt|#{errorDetail}|]
                      |> Task.ignoreError
                    Task.throw errorDetail
                  Ok validatedProvider -> do
                    Log.debug [fmt|Provider '#{providerName}' validated successfully|]
                      |> Task.ignoreError
                    let validatedConfig =
                          ValidatedOAuth2ProviderConfig
                            { provider = cfg.provider
                            , validatedProvider = validatedProvider
                            , clientId = cfg.clientId
                            , clientSecret = cfg.clientSecret
                            , redirectUri = cfg.redirectUri
                            , scopes = cfg.scopes
                            , onSuccess = cfg.onSuccess
                            , onFailure = cfg.onFailure
                            , onDisconnect = cfg.onDisconnect
                            , successRedirectUrl = cfg.successRedirectUrl
                            , failureRedirectUrl = cfg.failureRedirectUrl
                            }
                    go (acc |> Map.set providerName validatedConfig) rest
  go Map.empty (configs |> Array.toLinkedList)


-- | Format OAuth2 validation error with helpful debugging information.
formatOAuth2ValidationError :: Text -> Provider -> OAuth2Error -> Text
formatOAuth2ValidationError providerName provider oauthError = do
  let authorizeUrl = provider.authorizeEndpoint
  let tokenUrl = provider.tokenEndpoint
  case oauthError of
    EndpointValidationFailed errMsg ->
      [fmt|Provider '#{providerName}' endpoint validation failed: #{errMsg}. Check that authorize endpoint (#{authorizeUrl}) and token endpoint (#{tokenUrl}) use HTTPS and resolve to public IPs.|]
    NetworkError errMsg ->
      [fmt|Provider '#{providerName}' network error during validation: #{errMsg}. Check network connectivity and DNS resolution.|]
    InvalidGrant errMsg ->
      [fmt|Provider '#{providerName}' unexpected InvalidGrant during validation: #{errMsg}|]
    InvalidClient errMsg ->
      [fmt|Provider '#{providerName}' unexpected InvalidClient during validation: #{errMsg}|]
    ScopeDenied errMsg ->
      [fmt|Provider '#{providerName}' unexpected ScopeDenied during validation: #{errMsg}|]
    TokenRequestFailed errMsg ->
      [fmt|Provider '#{providerName}' unexpected TokenRequestFailed during validation: #{errMsg}|]
    MalformedResponse errMsg ->
      [fmt|Provider '#{providerName}' unexpected MalformedResponse during validation: #{errMsg}|]
    InvalidState errMsg ->
      [fmt|Provider '#{providerName}' unexpected InvalidState during validation: #{errMsg}|]
    InvalidPkceVerifier errMsg ->
      [fmt|Provider '#{providerName}' unexpected InvalidPkceVerifier during validation: #{errMsg}|]
    InvalidRedirectUri errMsg ->
      [fmt|Provider '#{providerName}' unexpected InvalidRedirectUri during validation: #{errMsg}|]
