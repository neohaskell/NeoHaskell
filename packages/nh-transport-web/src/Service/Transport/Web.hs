module Service.Transport.Web (
  WebTransport (..),
  TrustedProxyAddress,
  trustedProxyAddressFromText,
  AuthEnabled (..),
  OAuth2Config (..),
  FileUploadEnabled (..),
  CorsConfig (..),
  HealthCheckConfig (..),
  IntegrationStatus (..),
  server,
  hostPreference,
  warpSettings,
  applyBindOverrides,
  validateBindHost,
  validateBindPort,
  isHealthCheckPath,
  buildHealthResponse,
  isReadinessPath,
  respondReadiness,
  renderReadiness,
  unauthorizedResponse,
  unauthorizedResponseBody,
  OAuth2Setup (..),
  ConfiguredPort (..),
  WebSettings (..),
  defaultReadiness,
  defaultSettings,
  normalizeHealthPath,
  webCapability,
) where

import Auth.Claims (UserClaims)
import Auth.Config (AuthOverrides)
import Auth.Config qualified
import Auth.Discovery qualified as Discovery
import Auth.Error (AuthError (..))
import Auth.Jwks (JwksManager)
import Auth.Jwks qualified as Jwks
import Auth.Middleware qualified as Middleware
import Auth.OAuth2.Client qualified as OAuth2Client
import Auth.OAuth2.Provider (OAuth2Action (..), OAuth2ProviderConfig (..), ValidatedOAuth2ProviderConfig (..))
import Auth.OAuth2.RateLimiter qualified as RateLimiter
import Auth.OAuth2.Routes (OAuth2Routes (..), OAuth2RouteError (..))
import Auth.OAuth2.Routes qualified as OAuth2Routes
import Auth.OAuth2.StateToken qualified as StateToken
import Auth.OAuth2.TransactionStore.InMemory qualified as InMemoryTransactionStore
import Auth.OAuth2.Types (OAuth2Error (..), Provider (..))
import Auth.Options (AuthOptions (Authenticated))
import Array (Array)
import Array qualified
import Basics
import Bytes (Bytes)
import Bytes qualified
import ConcurrentVar qualified
import Environment qualified
import Integration qualified
import Log qualified
import System.IO.Error (IOError)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as GhcByteString
import Data.ByteString.Lazy qualified as GhcByteStringLazy
import Data.Dynamic qualified as Dynamic
import Data.IP qualified as IP
import Data.List qualified as GhcList
import Data.Typeable (Typeable)
import Data.Typeable qualified as Typeable
import Data.Word qualified as GhcWord
import Data.Yaml qualified as Yaml
import GHC.TypeLits qualified as TypeLits
import Json qualified
import LinkedList (LinkedList)
import LinkedList qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Maybe qualified
import Network.HTTP.Types.Header qualified as HttpHeader
import Network.HTTP.Types.Method qualified as GhcMethod
import Network.HTTP.Types.Status (Status)
import Network.HTTP.Types.Status qualified as HttpStatus
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Socket qualified as Socket
import Record (KnownHash (..))
import Record qualified
import Result (Result (..))
import Schema.OpenApi qualified as OpenApi
import Service.Application qualified as Application
import Service.Application.Capability (Capability (..), ConfigValue, IntegrationStatus (..), LoadedConfig (..), Resources (..), TransportRunner)
import Service.Application.Capability qualified as Capability
import Service.Application.Transports (guardQueryByIdEndpoint, guardQueryEndpoint)
import Service.Application.Types (ApiInfo (..))
import Service.Application.Types qualified
import Service.Auth (RequestContext (..))
import Service.Auth qualified as Auth
import Service.Command.Core (Command, NameOf)
import Service.FileUpload.Core (FileRef (..), InternalFileUploadConfig (..))
import Service.FileUpload.Core qualified as FileUploadCore
import Service.FileUpload.Web (FileUploadRoutes (..), FileUploadSetup (..))
import Service.FileUpload.Web qualified as FileUploadWeb
import Service.ServiceDefinition.Core (TransportValue (..))
import Service.CommandExecutor.TH (deriveKnownHash)
import Service.CommandResultReceipt.Internal qualified as CommandResultReceiptInternal
import Service.AccessControl (AccessError (..), QueryEndpointError (..))
import Service.AccessControl qualified as AccessControl
import Service.Query.Pagination qualified as Pagination
import Service.Response (CommandResponse)
import Service.Response qualified as Response
import Service.Transport (EndpointHandler, Endpoints (..), QueryByIdEndpoint (..), Transport (..))
import Service.Transport.Web.BuiltinSchemas qualified as BuiltinSchemas
import Service.Transport.Web.Readiness (ReadinessConfig (..))
import Service.Transport.Web.SwaggerUI qualified as SwaggerUI
import Set (Set)
import Set qualified
import Service.Query.Subscriber (Readiness)
import Service.Query.Subscriber qualified as Subscriber
import Task (Task)
import Task qualified
import Var qualified
import Text (Text)
import Text qualified
import Text.Read qualified as GhcRead
import ToText (toText)
import NeoQL qualified
import Uuid (Uuid)
import Uuid qualified


-- | Auth configuration for WebTransport endpoints.
-- When enabled, all endpoints require a valid JWT.
-- Permission checks should be done in the command's decide method.
data AuthEnabled = AuthEnabled
  { jwksManager :: JwksManager,
    authConfig :: Auth.Config.AuthConfig
  }


-- | OAuth2 provider configuration for WebTransport.
-- When set, enables /connect/{provider}, /callback/{provider}, /disconnect/{provider} routes.
data OAuth2Config = OAuth2Config
  { -- | OAuth2 route handlers
    routes :: OAuth2Routes
  , -- | Action dispatcher for OAuth2 callbacks.
    -- Called with the JSON-encoded action from onSuccess/onFailure/onDisconnect.
    -- The application layer provides this to dispatch actions to command handlers.
    dispatchAction :: Text -> Task Text Unit
  }


-- | File upload configuration for WebTransport.
-- When set, enables POST /files/upload and GET /files/:fileRef routes.
data FileUploadEnabled = FileUploadEnabled
  { -- | File upload route handlers from Service.FileUpload.Web
    fileUploadRoutes :: FileUploadRoutes
  , -- | Maximum request body size for file uploads.
    -- This is used to coordinate WebTransport.maxBodySize with FileUploadConfig.maxFileSizeBytes.
    -- See ADR-0019 for details.
    maxRequestBodyBytes :: Int64
  }


-- | CORS configuration for WebTransport.
-- When set, CORS headers are added to all responses and OPTIONS preflight
-- requests are handled automatically.
data CorsConfig = CorsConfig
  { allowedOrigins :: Array Text
  -- ^ Allowed origins. Use ["*"] for any origin, or specific origins.
  , allowedMethods :: Array Text
  -- ^ Allowed HTTP methods (e.g., ["GET", "POST", "OPTIONS"]).
  , allowedHeaders :: Array Text
  -- ^ Allowed request headers (e.g., ["Content-Type", "Authorization"]).
  , maxAge :: Maybe Int
  -- ^ Preflight cache duration in seconds. Nothing means no max-age header.
  }


-- | Health check configuration for WebTransport.
-- When enabled, GET requests to the health path return 200 OK with a JSON body.
-- Enabled by default with path "health". Can be disabled or customized.
data HealthCheckConfig = HealthCheckConfig
  { healthPath :: Text
  -- ^ URL path segment for the health endpoint (default: "health").
  -- The endpoint will be available at /{healthPath}.
  }


-- | An exact IPv4 or IPv6 address trusted to forward request metadata.
data TrustedProxyAddress
  = TrustedProxyIPv4 IP.IPv4
  | TrustedProxyIPv6 IP.IPv6
  deriving (Eq, Ord)


-- | Parse an exact IPv4 or IPv6 literal for the Web transport's trusted proxy set.
-- The parser rejects hostnames, CIDR ranges, brackets, and whitespace.
-- Returns 'Result.Err' for any value other than a bare IP literal.
trustedProxyAddressFromText :: Text -> Result Text TrustedProxyAddress
trustedProxyAddressFromText addressText =
  if Text.words addressText != Array.wrap addressText
    then Result.Err "trusted proxy address must be an exact IPv4 or IPv6 literal"
    else
      case GhcRead.readMaybe @IP.IPv4 (Text.toLinkedList addressText) of
        Maybe.Just ipv4 -> Result.Ok (TrustedProxyIPv4 ipv4)
        Maybe.Nothing ->
          case GhcRead.readMaybe @IP.IPv6 (Text.toLinkedList addressText) of
            Maybe.Just ipv6 -> Result.Ok (TrustedProxyIPv6 ipv6)
            Maybe.Nothing -> Result.Err "trusted proxy address must be an exact IPv4 or IPv6 literal"


-- | HTTP/JSON transport using WAI/Warp.
data WebTransport = WebTransport
  { port :: Int,
    -- | Interface to bind. Set via Web.withHost.
    --
    -- * @"127.0.0.1"@ (or any literal address such as @"::1"@): that address only.
    --   Loopback-only suits a reverse proxy that runs in the same network
    --   namespace (same host, same container, or a shared pod network); a proxy
    --   in a separate namespace cannot reach this listener through its own loopback.
    -- * @"*4"@: any interface, IPv4 preferred with IPv6 fallback (Warp's default).
    -- * @"*6"@: any interface, IPv6 preferred with IPv4 fallback.
    -- * @"*"@: either family, selected by the platform.
    -- * @"!4"@ / @"!6"@: IPv4 / IPv6 only.
    --
    -- Checked by 'validateBindHost' before the server starts.
    host :: Text,
    maxBodySize :: Int,
    -- | Optional JWT authentication. Set via Web.withAuth.
    authEnabled :: Maybe AuthEnabled,
    -- | Optional OAuth2 provider routes. Set via Web.withOAuth2Provider.
    oauth2Config :: Maybe OAuth2Config,
    -- | Optional file upload routes. Set via FileUploadCore.attach.
    fileUploadEnabled :: Maybe FileUploadEnabled,
    -- | Optional API metadata for OpenAPI spec generation. Set via Web.withApiInfo.
    apiInfo :: Maybe ApiInfo,
    -- | Optional CORS configuration. Set via Web.withCors.
    corsConfig :: Maybe CorsConfig,
    -- | Optional health check endpoint. Enabled by default at /health.
    -- Set via Web.withHealthCheck or disabled via Web.withoutHealthCheck.
    healthCheck :: Maybe HealthCheckConfig,
    -- | Integration selection status for /health reporting. Set via Application.run.
    integrationStatus :: Maybe IntegrationStatus,
    -- | Readiness endpoint configuration. Set via Application.withReadinessProbe.
    -- When Nothing, GET /ready returns 404.
    readinessConfig :: Maybe ReadinessConfig,
    -- | Readiness probe closure. Built from the live Subscriber in Application.run.
    -- When Nothing, GET /ready returns 404.
    readinessProbe :: Maybe (Task Text Readiness),
    -- | Exact proxy IP addresses trusted as an immediate peer for X-Forwarded-For.
    -- Empty by default. Parse entries with 'trustedProxyAddressFromText'.
    trustedProxyAddresses :: Set TrustedProxyAddress
  }


type instance NameOf WebTransport = "WebTransport"


deriveKnownHash "WebTransport"


-- | Default WebTransport configuration.
-- Port defaults to 8080.
-- Host defaults to "*4" (IPv4 preferred, IPv6 fallback, unchanged from Warp.run).
-- X-Forwarded-For cannot override the socket peer unless a trusted proxy is configured.
-- Use Web.withHost "127.0.0.1" to bind IPv4 loopback only.
-- Max body size defaults to 1MB (1048576 bytes) to prevent DoS attacks.
-- Auth is disabled by default - use Web.withAuth to enable.
-- OAuth2 is disabled by default - use Web.withOAuth2Provider to enable.
-- File uploads are disabled by default - use FileUploadCore.attach to enable.
-- Health check is enabled by default at /health - use Web.withoutHealthCheck to disable.
server :: WebTransport
server =
  WebTransport
    { port = 8080,
      host = "*4",
      maxBodySize = 1048576,
      authEnabled = Nothing,
      oauth2Config = Nothing,
      fileUploadEnabled = Nothing,
      apiInfo = Nothing,
      corsConfig = Nothing,
      healthCheck = Just HealthCheckConfig {healthPath = "health"},
      integrationStatus = Nothing,
      readinessConfig = Nothing,
      readinessProbe = Nothing,
      trustedProxyAddresses = Set.empty
    }


requestOrigin :: Set TrustedProxyAddress -> Wai.Request -> Auth.RequestOrigin
requestOrigin trustedProxyAddresses request = do
  let clientAddress = requestClientAddress trustedProxyAddresses request
  let userAgent = requestUserAgent request
  Auth.RequestOrigin
    { Auth.clientAddress = clientAddress
    , Auth.userAgent = userAgent
    }


requestClientAddress :: Set TrustedProxyAddress -> Wai.Request -> Maybe Text
requestClientAddress trustedProxyAddresses request =
  case socketPeerAddress request of
    Maybe.Nothing -> Maybe.Nothing
    Maybe.Just peerAddress -> do
      let forwardedAddress =
            if Set.contains peerAddress trustedProxyAddresses
              then requestForwardedAddress trustedProxyAddresses request
              else Maybe.Nothing
      let clientAddress = Maybe.withDefault peerAddress forwardedAddress
      Maybe.Just (trustedProxyAddressText clientAddress)


requestUserAgent :: Wai.Request -> Maybe Text
requestUserAgent request =
  case uniqueHeaderValue HttpHeader.hUserAgent request of
    Maybe.Nothing -> Maybe.Nothing
    Maybe.Just headerValue -> decodeHeaderText headerValue


requestForwardedAddress :: Set TrustedProxyAddress -> Wai.Request -> Maybe TrustedProxyAddress
requestForwardedAddress trustedProxyAddresses request =
  case uniqueHeaderValue "X-Forwarded-For" request of
    Maybe.Nothing -> Maybe.Nothing
    Maybe.Just headerValue ->
      case parseForwardedAddresses headerValue of
        Maybe.Nothing -> Maybe.Nothing
        Maybe.Just addresses -> nearestUntrustedAddress trustedProxyAddresses addresses


uniqueHeaderValue :: HttpHeader.HeaderName -> Wai.Request -> Maybe ByteString
uniqueHeaderValue headerName request =
  case
    request.requestHeaders
      |> GhcList.filter (\(name, _) -> name == headerName)
      |> GhcList.map (\(_, value) -> value)
  of
    [] -> Maybe.Nothing
    [headerValue] -> Maybe.Just headerValue
    _ -> Maybe.Nothing


parseForwardedAddresses :: ByteString -> Maybe [TrustedProxyAddress]
parseForwardedAddresses headerValue =
  if GhcByteString.length headerValue > maxForwardedHeaderBytes
    then Maybe.Nothing
    else do
      let addressValues = GhcByteString.split 44 headerValue
      if GhcList.length addressValues > maxForwardedHops
        then Maybe.Nothing
        else parseForwardedAddressValues addressValues


parseForwardedAddressValues :: [ByteString] -> Maybe [TrustedProxyAddress]
parseForwardedAddressValues addressValues =
  case addressValues of
    [] -> Maybe.Just []
    addressValue : remainingValues -> do
      address <- parseForwardedAddress addressValue
      remainingAddresses <- parseForwardedAddressValues remainingValues
      Maybe.Just (address : remainingAddresses)


parseForwardedAddress :: ByteString -> Maybe TrustedProxyAddress
parseForwardedAddress rawAddress = do
  let addressValue = rawAddress |> GhcByteString.dropWhile isHeaderWhitespace |> GhcByteString.dropWhileEnd isHeaderWhitespace
  addressText <- decodeHeaderText addressValue
  case trustedProxyAddressFromText addressText of
    Result.Ok address -> Maybe.Just address
    Result.Err _ -> Maybe.Nothing


decodeHeaderText :: ByteString -> Maybe Text
decodeHeaderText headerValue =
  headerValue
    |> Bytes.fromLegacy
    |> Text.fromBytesIfValid


isHeaderWhitespace :: GhcWord.Word8 -> Bool
isHeaderWhitespace byte = byte == 32 || byte == 9


nearestUntrustedAddress :: Set TrustedProxyAddress -> [TrustedProxyAddress] -> Maybe TrustedProxyAddress
nearestUntrustedAddress trustedProxyAddresses addresses =
  findNearestUntrusted trustedProxyAddresses (GhcList.reverse addresses)


findNearestUntrusted :: Set TrustedProxyAddress -> [TrustedProxyAddress] -> Maybe TrustedProxyAddress
findNearestUntrusted trustedProxyAddresses addresses =
  case addresses of
    [] -> Maybe.Nothing
    address : remainingAddresses ->
      if Set.contains address trustedProxyAddresses
        then findNearestUntrusted trustedProxyAddresses remainingAddresses
        else Maybe.Just address


socketPeerAddress :: Wai.Request -> Maybe TrustedProxyAddress
socketPeerAddress request =
  case Wai.remoteHost request of
    Socket.SockAddrInet _ hostAddress ->
      Maybe.Just (TrustedProxyIPv4 (IP.fromHostAddress hostAddress))
    Socket.SockAddrInet6 _ _ hostAddress _ ->
      Maybe.Just (TrustedProxyIPv6 (IP.fromHostAddress6 hostAddress))
    _ -> Maybe.Nothing


trustedProxyAddressText :: TrustedProxyAddress -> Text
trustedProxyAddressText proxyAddress =
  case proxyAddress of
    TrustedProxyIPv4 ipv4 -> show ipv4 |> Text.fromLinkedList
    TrustedProxyIPv6 ipv6 -> show ipv6 |> Text.fromLinkedList


maxForwardedHeaderBytes :: Int
maxForwardedHeaderBytes = 4096


maxForwardedHops :: Int
maxForwardedHops = 32


-- | Convert a 'WebTransport' host setting into a Warp 'Warp.HostPreference'.
--
-- @"*"@ selects either family; @"*4"@ and @"*6"@ prefer IPv4 / IPv6 with fallback.
-- @"!4"@ and @"!6"@ select only that family. IPv6 brackets are removed for
-- Warp's address resolver. Other text remains a literal address or hostname.
hostPreference :: Text -> Warp.HostPreference
hostPreference hostText = do
  let bindHost =
        if Text.startsWith "[" hostText && Text.endsWith "]" hostText && Text.contains ":" hostText
          then hostText |> Text.dropLeft 1 |> Text.dropRight 1
          else hostText
  bindHost
    |> Text.toLinkedList
    |> fromString


-- | Warp settings that bind the transport's configured host and port.
warpSettings :: WebTransport -> Warp.Settings
warpSettings transport =
  Warp.defaultSettings
    |> Warp.setPort transport.port
    |> Warp.setHost (hostPreference transport.host)


-- | Apply the application-level bind overrides (@Web.withHost@ /
-- @Web.withPort@) to a registered transport. An absent override keeps
-- the transport's own setting, so a custom @server { port = ... }@ survives
-- when only the host is overridden (and the other way round). Pure, so the
-- composition rule is testable without starting a server.
applyBindOverrides :: Maybe Text -> Maybe Int -> WebTransport -> WebTransport
applyBindOverrides maybeHost maybePort transport =
  transport
    { host = maybeHost |> Maybe.withDefault transport.host
    , port = maybePort |> Maybe.withDefault transport.port
    }


-- | Check a bind host before the server starts. Accepted forms are the Warp
-- wildcards (@"*"@, @"*4"@, @"*6"@, @"!4"@, @"!6"@), a bare literal address or
-- hostname such as @"127.0.0.1"@, @"::1"@ or @"localhost"@, and a bracketed
-- IPv6 literal such as @"[::1]"@ (unwrapped by 'hostPreference').
--
-- The checks target the mistakes a hand-written or LLM-written config makes:
-- an empty or blank host, whitespace anywhere (including a leading or
-- trailing space, tab or newline), a URL (@"http://127.0.0.1"@), a path,
-- malformed or non-IPv6 brackets (@"[]"@, @"[localhost]"@, @"[::1"@), or a
-- @host:port@ pair pasted into the host field. A single colon can only be a
-- port suffix because a literal IPv6 address always contains at least two.
-- Anything that passes is handed to Warp as a 'Warp.HostPreference'; an
-- address this machine does not own still fails at bind time with the
-- @could not bind@ error from 'runTransport'.
--
-- Returns the reason the host is rejected, or 'Nothing' when these checks pass.
validateBindHost :: Text -> Maybe Text
validateBindHost hostText
  | Text.isEmpty (Text.trim hostText) =
      Just "bind host must not be empty; use \"*4\" for all IPv4 interfaces or \"127.0.0.1\" for loopback only"
  | Text.words hostText != Array.wrap hostText =
      Just [fmt|bind host "#{hostText}" must not contain whitespace|]
  | Text.contains "/" hostText =
      Just [fmt|bind host "#{hostText}" looks like a URL or path; use a bare address such as "127.0.0.1", not "http://127.0.0.1"|]
  | Text.contains "]:" hostText || (hostText |> Text.indexes ":" |> Array.length) == 1 =
      Just [fmt|bind host "#{hostText}" carries a port; set the port with Web.withPort instead|]
  | hasMalformedBindBrackets hostText =
      Just [fmt|bind host "#{hostText}" has malformed brackets; brackets may only wrap an IPv6 literal such as "[::1]", and ports belong in Web.withPort|]
  | otherwise = Nothing


-- | Allow brackets only when a single outer pair wraps an IPv6 literal.
hasMalformedBindBrackets :: Text -> Bool
hasMalformedBindBrackets hostText = do
  let opening = hostText |> Text.indexes "[" |> Array.length
  let closing = hostText |> Text.indexes "]" |> Array.length
  let hasBrackets = opening > 0 || closing > 0
  let validBracketedIpv6 =
        opening == 1
          && closing == 1
          && Text.startsWith "[" hostText
          && Text.endsWith "]" hostText
          && Text.contains ":" hostText
  hasBrackets && not validBracketedIpv6


-- | Check a bind port before the server starts. Only 1..65535 is accepted.
-- Port 0 is rejected on purpose: the OS would pick a free port, but nothing in
-- the application reports which one, so the server would be unreachable by
-- design. Returns the reason the port is rejected, or 'Nothing' when usable.
validateBindPort :: Int -> Maybe Text
validateBindPort portNumber =
  if portNumber == 0
    then Just "bind port 0 asks the OS for a random port that nothing reports back; choose a fixed port between 1 and 65535"
    else
      if portNumber < 0 || portNumber > 65535
        then Just [fmt|bind port #{portNumber} is outside 1..65535|]
        else Nothing


data CommandRequestBodyState
  = CommandRequestBodyInProgress
  | CommandRequestBodySucceeded
  | CommandRequestBodyTooLarge
  | CommandRequestBodyFailed


data CommandRequestBodyResult
  = CommandRequestBodyBytes Bytes
  | CommandRequestBodyRejected Text
  | CommandRequestBodyReadFailed


data CommandRouteResultState
  = CommandRouteAuthenticationPending
  | CommandRouteRequestContextPending
  | CommandRouteAuthenticationRejected AuthError
  | CommandRouteAuthenticationFailed
  | CommandRouteRequestContextFailed
  | CommandRouteBodyRequest RequestContext CommandRequestBodyState
  | CommandRouteHandlerOwnsResult RequestContext


-- | Read request body with a size limit to prevent DoS attacks.
-- Returns Err if the body exceeds the limit, Ok with the body bytes otherwise.
readBodyWithLimit :: Int -> Wai.Request -> Task Text (Result Text Bytes)
readBodyWithLimit maxSize request = Task.fromIO do
  let readChunks currentSize chunks = do
        chunk <- Wai.getRequestBodyChunk request
        if GhcByteString.null chunk
          then do
            let reversedChunks = GhcList.reverse chunks
            let concatenated = GhcByteString.concat reversedChunks
            let body = Bytes.fromLegacy concatenated
            pure (Result.Ok body)
          else do
            let chunkSize = GhcByteString.length chunk
            let newSize = currentSize + chunkSize
            if newSize > maxSize
              then do
                -- Drain remaining body to avoid connection issues
                drainBody
                pure (Result.Err [fmt|Request body exceeds maximum size of #{maxSize} bytes|])
              else readChunks newSize (chunk : chunks)

      drainBody = do
        chunk <- Wai.getRequestBodyChunk request
        if GhcByteString.null chunk
          then pure ()
          else drainBody

  readChunks 0 []


reportCommandRequestBodyState :: Text -> RequestContext -> CommandRequestBodyState -> Task Text Unit
reportCommandRequestBodyState commandName requestContext bodyState = do
  let emitResult :: Log.Level -> Text -> Text -> Text -> Text -> Task Text Unit
      emitResult level result failureStage errorClass message = do
        let requestIdText = Uuid.toText requestContext.requestId
        let actorFields = case requestContext.user of
              Maybe.Just claims -> ["relatedUserSub" Json..= claims.sub]
              Maybe.Nothing -> []
        Log.recordIsolated level
          ( [ "component" Json..= ("WebTransport" :: Text)
            , "commandName" Json..= commandName
            , "requestId" Json..= requestIdText
            , "correlationId" Json..= requestIdText
            , "kind" Json..= ("command_result" :: Text)
            , "result" Json..= (result :: Text)
            , "failureStage" Json..= failureStage
            , "errorClass" Json..= (errorClass :: Text)
            , "eventsAppended" Json..= (0 :: Int)
            ]
              |> Array.append actorFields
          )
          message
          |> Task.ignoreError

  let reportResultOnce level result failureStage errorClass message = do
        let report = emitResult level result failureStage errorClass message
        maybeReported <- CommandResultReceiptInternal.reportIfRegistered requestContext.requestId report
        case maybeReported of
          Maybe.Nothing -> report
          Maybe.Just _ -> Task.yield ()

  case bodyState of
    CommandRequestBodyInProgress ->
      reportResultOnce Log.Error "execution_failed" "request_body" "ExecutionInterrupted" "Command request body read interrupted"
    CommandRequestBodySucceeded ->
      reportResultOnce Log.Error "execution_failed" "dispatch" "ExecutionInterrupted" "Command handoff was interrupted"
    CommandRequestBodyTooLarge ->
      reportResultOnce Log.Warn "rejected" "request_body" "PayloadTooLarge" "Command request body rejected"
    CommandRequestBodyFailed ->
      reportResultOnce Log.Error "execution_failed" "request_body" "SynchronousException" "Command request body read failed"


reportUnclaimedCommandResult :: Text -> Uuid -> Maybe Text -> CommandResultReceiptInternal.ReceiptExit -> Task Text Unit
reportUnclaimedCommandResult commandName requestId maybeActor exit = do
  let (errorClass, message) = case exit of
        CommandResultReceiptInternal.HandlerFailed -> ("SynchronousException" :: Text, "Command handler failed before reporting a result")
        CommandResultReceiptInternal.HandlerInterrupted -> ("ExecutionInterrupted", "Command handler was interrupted before reporting a result")
        CommandResultReceiptInternal.HandlerReturnedWithoutResult -> ("MissingCommandResult", "Command handler returned without reporting a result")
      requestIdText = Uuid.toText requestId
      actorFields = case maybeActor of
        Maybe.Nothing -> Array.empty
        Maybe.Just actor -> ["relatedUserSub" Json..= actor]
  Log.recordIsolated Log.Error
    ( [ "component" Json..= ("WebTransport" :: Text)
      , "commandName" Json..= commandName
      , "requestId" Json..= requestIdText
      , "correlationId" Json..= requestIdText
      , "kind" Json..= ("command_result" :: Text)
      , "result" Json..= ("execution_failed" :: Text)
      , "failureStage" Json..= ("execution" :: Text)
      , "errorClass" Json..= errorClass
      , "eventsAppended" Json..= (0 :: Int)
      ]
        |> Array.append actorFields
    )
    message
    |> Task.ignoreError


-- | Parse multipart form data to extract file upload.
-- Returns (filename, contentType, content) on success.
-- This is a simplified parser for the common case of a single file upload.
--
-- IMPORTANT: This parser operates on raw Bytes to correctly handle binary files.
-- Binary files (PNG, JPEG, PDF, etc.) contain arbitrary byte sequences including CRLF.
-- Converting to Text would corrupt the data.
parseMultipartUpload :: Text -> Bytes -> Task Text (Result Text (Text, Text, Bytes))
parseMultipartUpload contentTypeHeader bodyBytes = Task.fromIO do
  -- Extract boundary from Content-Type header
  let boundaryResult = extractBoundary contentTypeHeader
  case boundaryResult of
    Result.Err err -> pure (Result.Err err)
    Result.Ok boundary -> do
      -- Parse the multipart body using byte-level operations
      pure (parseMultipartBodyBytes boundary bodyBytes)


-- | Extract boundary string from Content-Type header
-- Format: multipart/form-data; boundary=----WebKitFormBoundary...
extractBoundary :: Text -> Result Text Bytes
extractBoundary contentType = do
  let parts = contentType |> Text.split ";"
  let partsWithBoundary = parts |> Array.takeIf (\p -> Text.contains "boundary=" (Text.trim p))
  case Array.first partsWithBoundary of
    Maybe.Nothing -> Result.Err "Missing boundary in Content-Type"
    Maybe.Just p -> do
      let trimmed = Text.trim p
      let eqParts = Text.split "=" trimmed
      case Array.get 1 eqParts of
        Maybe.Nothing -> Result.Err "Invalid boundary format"
        Maybe.Just boundaryValue -> do
          let cleaned = boundaryValue 
                |> Text.filter (\c -> c != '"')
                |> Text.trim
          -- SECURITY: Reject empty boundaries to prevent DoS via infinite splitOn
          -- Also enforce RFC 2046 boundary length limit (1-70 characters)
          if Text.isEmpty cleaned
            then Result.Err "Boundary cannot be empty"
            else if Text.length cleaned > 70
              then Result.Err "Boundary exceeds maximum length"
              else do
                let boundaryWithPrefix = "--" |> Text.append cleaned
                Result.Ok (boundaryWithPrefix |> Text.toBytes)


-- | Parse multipart body operating entirely on Bytes to preserve binary content.
parseMultipartBodyBytes :: Bytes -> Bytes -> Result Text (Text, Text, Bytes)
parseMultipartBodyBytes boundary bodyBytes = do
  -- Split by boundary (as bytes)
  let sections = Bytes.splitOn boundary bodyBytes |> Array.fromLinkedList
  -- Skip first empty section and find one with "filename=" in its headers
  let sectionsAfterFirst = sections |> Array.drop 1
  -- For each section, check if the header part contains "filename="
  -- Headers are ASCII, so we can safely decode just the header portion
  let hasFilename section = 
        case Bytes.splitOnce crlfCrlf section of
          Maybe.Nothing -> False
          Maybe.Just (headerBytes, _) -> do
            let headerText = headerBytes |> Text.fromBytes
            Text.contains "filename=" headerText
  let fileSections = sectionsAfterFirst |> Array.takeIf hasFilename
  case Array.first fileSections of
    Maybe.Nothing -> Result.Err "No file found in upload"
    Maybe.Just section -> parseFileSectionBytes section


-- | CRLF CRLF byte sequence (separates headers from content)
crlfCrlf :: Bytes
crlfCrlf = Bytes.pack [0x0D, 0x0A, 0x0D, 0x0A]  -- "\r\n\r\n"


-- | CRLF byte sequence
crlf :: Bytes
crlf = Bytes.pack [0x0D, 0x0A]  -- "\r\n"


-- | Double dash byte sequence (end of multipart marker)
doubleDash :: Bytes
doubleDash = Bytes.pack [0x2D, 0x2D]  -- "--"


-- | Parse a single file section from multipart data.
-- Headers are decoded as text (they're ASCII), content stays as raw bytes.
parseFileSectionBytes :: Bytes -> Result Text (Text, Text, Bytes)
parseFileSectionBytes section = do
  -- Split into headers and content (separated by CRLF CRLF)
  case Bytes.splitOnce crlfCrlf section of
    Maybe.Nothing -> Result.Err "Invalid multipart section: no header/content separator"
    Maybe.Just (headerBytes, contentBytes) -> do
      -- Headers are ASCII, safe to decode as text
      let headerText = headerBytes |> Text.fromBytes
      let headers = headerText |> Text.split "\r\n"
      let filename = extractFilenameFromHeaders headers
      let contentType = extractContentTypeFromHeaders headers
      
      -- Clean up trailing boundary markers from content (as bytes)
      let cleanedContent = cleanTrailingBoundaryBytes contentBytes
      
      case filename of
        Result.Err e -> Result.Err e
        Result.Ok fname -> 
          Result.Ok (fname, contentType, cleanedContent)


-- | Clean trailing boundary markers from content (operates on bytes)
cleanTrailingBoundaryBytes :: Bytes -> Bytes
cleanTrailingBoundaryBytes content = do
  -- Remove trailing "--" if present
  let c1 = if Bytes.isSuffixOf doubleDash content 
           then Bytes.dropEnd 2 content 
           else content
  -- Remove trailing CRLF (separator before boundary) if present
  let c2 = if Bytes.isSuffixOf crlf c1 
           then Bytes.dropEnd 2 c1 
           else c1
  c2


-- | Extract filename from Content-Disposition header
extractFilenameFromHeaders :: Array Text -> Result Text Text
extractFilenameFromHeaders headers = do
  let dispositionHeaders = headers |> Array.takeIf (\h -> Text.contains "Content-Disposition" h)
  case Array.first dispositionHeaders of
    Maybe.Nothing -> Result.Err "Missing Content-Disposition header"
    Maybe.Just h -> extractFilenameFromDisposition h


-- | Extract filename from a Content-Disposition header line
extractFilenameFromDisposition :: Text -> Result Text Text
extractFilenameFromDisposition header = do
  let parts = header |> Text.split ";"
  let filenameParts = parts |> Array.takeIf (\p -> Text.contains "filename=" (Text.trim p))
  case Array.first filenameParts of
    Maybe.Nothing -> Result.Ok ""  -- Empty filename is allowed
    Maybe.Just p -> do
      let trimmed = Text.trim p
      let eqParts = Text.split "=" trimmed
      case Array.get 1 eqParts of
        Maybe.Nothing -> Result.Ok ""
        Maybe.Just value -> Result.Ok (value |> Text.filter (\c -> c != '"') |> Text.trim)


-- | Extract content type from Content-Type header
extractContentTypeFromHeaders :: Array Text -> Text
extractContentTypeFromHeaders headers = do
  let ctHeaders = headers 
        |> Array.takeIf (\h -> Text.contains "Content-Type" h && not (Text.contains "Content-Disposition" h))
  case Array.first ctHeaders of
    Maybe.Nothing -> "application/octet-stream"  -- Default
    Maybe.Just h -> do
      let colonParts = Text.split ":" h
      case Array.get 1 colonParts of
        Maybe.Nothing -> "application/octet-stream"
        Maybe.Just value -> value |> Text.trim


-- | Map a CommandResponse to its corresponding HTTP status code.
-- This avoids needing to decode the response bytes to determine the status.
-- Note: Failed returns 400 (Bad Request) because it typically indicates
-- client errors like parse failures or invalid input, not server errors.
commandResponseToHttpStatus :: CommandResponse -> Status
commandResponseToHttpStatus response = case response of
  Response.Accepted {} -> HttpStatus.status200
  Response.Rejected {} -> HttpStatus.status400
  Response.Failed {} -> HttpStatus.status400
  Response.Unauthorized {authError} ->
    case authError of
      Unauthenticated           -> HttpStatus.status401
      Forbidden                 -> HttpStatus.status403
      InsufficientPermissions _ -> HttpStatus.status403


instance Transport WebTransport where
  type Request WebTransport = Wai.Request
  type Response WebTransport = Wai.Response
  type
    RunnableTransport WebTransport =
      Wai.Request ->
      (Wai.Response -> Task Text Wai.ResponseReceived) ->
      Task Text Wai.ResponseReceived


  assembleTransport ::
    Endpoints WebTransport ->
    Wai.Request ->
    (Wai.Response -> Task Text Wai.ResponseReceived) ->
    Task Text Wai.ResponseReceived
  assembleTransport endpoints request respond = do
    let webTransport = endpoints.transport
    let maxBodySize = webTransport.maxBodySize

    -- Helper function for 404 responses
    let notFound message = do
          let response404 =
                message
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status404 [(HttpHeader.hContentType, "application/json")]
          respond response404

    -- Helper function for 413 Payload Too Large responses
    let payloadTooLarge message = do
          let response413 =
                message
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status413 [(HttpHeader.hContentType, "application/json")]
          respond response413

    -- Helper function for 200 OK JSON responses
    let okJson responseText = do
          let response200 =
                responseText
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status200 [(HttpHeader.hContentType, "application/json")]
          respond response200

    -- Helper function for 401 Unauthorized responses
    let unauthorized message = do
          let response401 =
                message
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status401 [(HttpHeader.hContentType, "application/json")]
          respond response401

    -- Helper function for 403 Forbidden responses
    let forbidden message = do
          let response403 =
                message
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status403 [(HttpHeader.hContentType, "application/json")]
          respond response403

    -- Helper function for 500 Internal Server Error responses
    let internalError message = do
          let response500 =
                message
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status500 [(HttpHeader.hContentType, "application/json")]
          respond response500

    -- Helper function for 400 Bad Request responses
    let badRequest message respondFn = do
          let response400 =
                message
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status400 [(HttpHeader.hContentType, "application/json")]
          respondFn response400

    let queryUnavailable queryStatus readiness = do
          let (status, body) = renderReadiness readiness
          let headers = [(HttpHeader.hContentType, "application/json"), ("X-Query-Status", queryStatus)]
          respond (Wai.responseLBS status headers body)

    let respondToQueryResult result =
          case result of
            Result.Ok responseText -> okJson responseText
            Result.Err endpointError ->
              case endpointError of
                AuthorizationError authErr ->
                  case authErr of
                    Unauthenticated -> unauthorized "Authentication required"
                    Forbidden -> forbidden "Access denied"
                    InsufficientPermissions _ -> forbidden "Insufficient permissions"
                QueryNotFound -> notFound "{\"error\":\"Query object not found\"}"
                QueryRebuilding -> queryUnavailable "rebuilding" Subscriber.Rebuilding
                QueryFailed reason -> queryUnavailable "failed" (Subscriber.Failed reason)
                StorageError _ -> internalError "Internal server error"

    -- Helper function for 302 redirect with configurable extra headers.
    -- SECURITY: Sanitize URL to prevent header injection (CRLF attacks)
    let redirectWithHeaders extraHeaders url respondFn = do
          -- Remove any CR/LF characters that could allow header injection
          let sanitizedUrl = url |> Text.filter (\c -> c != '\r' && c != '\n')
          let locationHeader = (HttpHeader.hLocation, sanitizedUrl |> Text.toBytes |> Bytes.unwrap)
          let response302 = Wai.responseLBS HttpStatus.status302 (locationHeader : extraHeaders) ""
          respondFn response302

    -- Standard 302 redirect (no extra headers)
    let redirect302 = redirectWithHeaders []

    -- 302 redirect with Referrer-Policy: no-referrer + cache prevention.
    -- SECURITY: Prevents token leakage via Referer header for OAuth2 connect flow (ADR-0031).
    -- Cache-Control: no-store prevents CDN/proxy caching of token-bearing URLs.
    let redirect302WithNoReferrer = do
          let securityHeaders =
                [ ("Referrer-Policy", "no-referrer")
                , (HttpHeader.hCacheControl, "no-store, no-cache")
                , ("Pragma", "no-cache")
                ]
          redirectWithHeaders securityHeaders

    -- Helper function for 429 Too Many Requests responses
    let tooManyRequests retryAfter respondFn = do
          let retryHeader = ("Retry-After", retryAfter |> toText |> Text.toBytes |> Bytes.unwrap)
          let response429 =
                "{\"error\":\"Too many requests\"}"
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
                  |> Wai.responseLBS HttpStatus.status429 [(HttpHeader.hContentType, "application/json"), retryHeader]
          respondFn response429

    -- Helper function for OAuth2 route errors
    -- SECURITY: Error messages are generic to avoid information leakage
    let handleOAuth2Error err respondFn = do
          case err of
            -- Generic "not found" for all provider-related errors (prevents enumeration)
            ProviderNotFound _ -> notFound "OAuth2 route not available"
            StateValidationFailed _ -> unauthorized "Invalid or expired state token"
            StateNotFound -> unauthorized "State token not found or already used"
            TokenExchangeFailed _ -> internalError "Token exchange failed"
            -- Generic mismatch error (doesn't reveal expected/actual)
            ProviderMismatch _ _ -> badRequest "Invalid request" respondFn
            MissingParameter _ -> badRequest "Invalid request" respondFn
            RateLimited retryAfter -> tooManyRequests retryAfter respondFn

    -- Log request entry
    let method = request |> Wai.requestMethod |> Bytes.fromLegacy |> Text.fromBytes
    let path = request |> Wai.rawPathInfo |> Bytes.fromLegacy |> Text.fromBytes
    Log.withScope [("component", "WebTransport")] do
      Log.debug [fmt|#{method} #{path}|]
        |> Task.ignoreError

    -- Parse the request path to check if it matches /commands/<name> or /queries/<name>
    case Wai.pathInfo request of
      ["commands", commandNameKebab] -> do
        let commandName = commandNameKebab
        case Map.get commandName endpoints.commandEndpoints of
          Maybe.Just handler -> do
            CommandResultReceiptInternal.withFreshReceipt
              (reportUnclaimedCommandResult commandName)
              (\requestId -> do
                Log.withScope [("component", "WebTransport"), ("command", commandName)] do
                  Log.debug "Command received"
                    |> Task.ignoreError
                routeResultState <- Var.new CommandRouteAuthenticationPending
                let processCommandWithContext :: RequestContext -> Task Text Wai.ResponseReceived
                    processCommandWithContext requestContext = do
                      let requestContextWithOrigin =
                            requestContext
                              { Auth.origin = Just (requestOrigin webTransport.trustedProxyAddresses request)
                              }
                      Var.set (CommandRouteBodyRequest requestContextWithOrigin CommandRequestBodyInProgress) routeResultState
                      CommandResultReceiptInternal.setRelatedUserSub
                        requestId
                        (requestContextWithOrigin.user |> Maybe.map (\claims -> claims.sub))
                      safeBodyResult <- readBodyWithLimit maxBodySize request |> Task.asResultSafe @Text
                      bodyResult <- case safeBodyResult of
                        Result.Err _ -> do
                          Var.set (CommandRouteBodyRequest requestContextWithOrigin CommandRequestBodyFailed) routeResultState
                          Task.yield CommandRequestBodyReadFailed
                        Result.Ok (Result.Err errorMessage) -> do
                          Var.set (CommandRouteBodyRequest requestContextWithOrigin CommandRequestBodyTooLarge) routeResultState
                          Task.yield (CommandRequestBodyRejected errorMessage)
                        Result.Ok (Result.Ok bodyBytes) -> do
                          Var.set (CommandRouteBodyRequest requestContextWithOrigin CommandRequestBodySucceeded) routeResultState
                          Task.yield (CommandRequestBodyBytes bodyBytes)
                      case bodyResult of
                        CommandRequestBodyRejected errorMessage -> do
                          payloadTooLarge errorMessage
                        CommandRequestBodyReadFailed ->
                          internalError "Internal server error"
                        CommandRequestBodyBytes bodyBytes -> do
                          respondVar <- ConcurrentVar.new
                          Var.set (CommandRouteHandlerOwnsResult requestContextWithOrigin) routeResultState
                          handler
                            requestContextWithOrigin
                            bodyBytes
                            ( \(commandResponse, responseBytes) -> do
                                let httpStatus = commandResponseToHttpStatus commandResponse
                                let (statusOverride, bodyOverride :: Maybe Text) = case commandResponse of
                                      Response.Unauthorized {authError} ->
                                        case unauthorizedResponse authError of
                                          (statusCode, message) -> (statusCode, Just message)
                                      _ -> (httpStatus, Nothing)
                                let finalBodyBytes = case bodyOverride of
                                      Maybe.Just msg ->
                                        unauthorizedResponseBody msg
                                          |> Text.toBytes
                                          |> Bytes.toLazyLegacy
                                      Maybe.Nothing ->
                                        responseBytes
                                          |> Bytes.toLazyLegacy
                                let responseBody =
                                      finalBodyBytes
                                        |> Wai.responseLBS statusOverride [(HttpHeader.hContentType, "application/json")]
                                respondValue <- respond responseBody
                                respondVar |> ConcurrentVar.set respondValue
                                Task.yield ()
                            )
                            |> Task.andThen
                              ( \_ -> do
                                  ConcurrentVar.get respondVar
                              )

                let requestIdText = Uuid.toText requestId
                let setRouteResultState state =
                      Var.set state routeResultState
                let reportRouteResult :: Log.Level -> Text -> Text -> Text -> Text -> Task Text Unit
                    reportRouteResult level result failureStage errorClass message = do
                      let report =
                            Log.recordIsolated level
                              [ "component" Json..= ("WebTransport" :: Text)
                              , "commandName" Json..= commandName
                              , "requestId" Json..= requestIdText
                              , "correlationId" Json..= requestIdText
                              , "kind" Json..= ("command_result" :: Text)
                              , "result" Json..= (result :: Text)
                              , "failureStage" Json..= failureStage
                              , "errorClass" Json..= errorClass
                              , "eventsAppended" Json..= (0 :: Int)
                              ]
                              message
                              |> Task.ignoreError
                      maybeReported <- CommandResultReceiptInternal.reportIfRegistered requestId report
                      case maybeReported of
                        Maybe.Nothing -> report
                        Maybe.Just _ -> Task.yield ()
                let processWithClaims :: Maybe UserClaims -> Task Text Wai.ResponseReceived
                    processWithClaims claims = do
                      safeContext <-
                        (case claims of
                          Maybe.Just userClaims -> Auth.authenticatedContext userClaims
                          Maybe.Nothing -> Auth.anonymousContext
                        )
                          |> Task.asResultSafe @Text
                      case safeContext of
                        Result.Err _ -> do
                          setRouteResultState CommandRouteRequestContextFailed
                          internalError "Internal server error"
                        Result.Ok requestContext ->
                          processCommandWithContext requestContext {Auth.requestId = requestId}
                let finalizeCommandResult = do
                      state <- Var.get routeResultState
                      case state of
                        CommandRouteAuthenticationPending ->
                          reportRouteResult Log.Error "execution_failed" "authentication" "ExecutionInterrupted" "Command authentication was interrupted"
                        CommandRouteRequestContextPending ->
                          reportRouteResult Log.Error "execution_failed" "request_context" "ExecutionInterrupted" "Command request context was interrupted"
                        CommandRouteAuthenticationRejected authError -> do
                          let errorClass = case authError of
                                AuthInfraUnavailable _ -> "AuthenticationUnavailable"
                                _ -> "InvalidToken"
                          reportRouteResult Log.Warn "unauthorized" "authentication" errorClass "Command authentication failed"
                        CommandRouteAuthenticationFailed ->
                          reportRouteResult Log.Error "execution_failed" "authentication" "SynchronousException" "Command authentication failed"
                        CommandRouteRequestContextFailed ->
                          reportRouteResult Log.Error "execution_failed" "request_context" "SynchronousException" "Command request context failed"
                        CommandRouteBodyRequest requestContext bodyState ->
                          reportCommandRequestBodyState commandName requestContext bodyState
                        CommandRouteHandlerOwnsResult requestContext ->
                          CommandResultReceiptInternal.setRelatedUserSub
                            requestId
                            (requestContext.user |> Maybe.map (\claims -> claims.sub))

                Task.finally finalizeCommandResult do
                  Log.withScope [("component", "WebTransport"), ("commandName", commandName), ("requestId", requestIdText)] do
                    case webTransport.authEnabled of
                      Maybe.Nothing -> do
                        setRouteResultState CommandRouteRequestContextPending
                        safeContext <- Auth.trustedContext |> Task.asResultSafe @Text
                        case safeContext of
                          Result.Err _ -> do
                            setRouteResultState CommandRouteRequestContextFailed
                            internalError "Internal server error"
                          Result.Ok requestContext ->
                            processCommandWithContext requestContext {Auth.requestId = requestId}
                      Maybe.Just auth -> do
                        safeAuthResult <-
                          Middleware.checkAuth (Maybe.Just auth.jwksManager) auth.authConfig Authenticated request
                            |> Task.asResultSafe @Text
                        case safeAuthResult of
                          Result.Err _ -> do
                            setRouteResultState CommandRouteAuthenticationFailed
                            internalError "Internal server error"
                          Result.Ok authResult -> do
                            setRouteResultState CommandRouteRequestContextPending
                            case authResult of
                              Result.Err TokenMissing -> processWithClaims Maybe.Nothing
                              Result.Err authError -> do
                                setRouteResultState (CommandRouteAuthenticationRejected authError)
                                Middleware.respondWithAuthError authError respond
                              Result.Ok authContext -> processWithClaims authContext.claims
              )
          Maybe.Nothing ->
            notFound [fmt|Command not found: #{commandName}|]
      ["queries", queryNameKebab] -> do
        -- Convert kebab-case URL path to PascalCase for lookup
        -- URL: /queries/stock-level -> lookup key: "StockLevel"
        let queryName = queryNameKebab |> Text.toPascalCase
        -- Look up the query handler in the endpoints map
        case Map.get queryName endpoints.queryEndpoints of
          Maybe.Just handler -> do
            Log.withScope [("component", "WebTransport"), ("query", queryName)] do
              Log.debug "Executing query"
                |> Task.ignoreError
            -- Extract and parse optional ?q= NeoQL filter
            let queryParams = Wai.queryString request
            let getQueryParam name = do
                  let matches = queryParams |> LinkedList.filter (\(k, _) -> k == name)
                  case matches of
                    [] -> Maybe.Nothing
                    ((_, v) : _) -> v |> fmap (\bs -> Bytes.fromLegacy bs |> Text.fromBytes)
            let maybeQParam = getQueryParam "q"
            -- Parse NeoQL expression (if present)
            neoqlResult <- case maybeQParam of
              Maybe.Nothing ->
                Task.yield (Result.Ok Maybe.Nothing)
              Maybe.Just qText ->
                if Text.length qText > 500
                  then Task.yield (Result.Err "NeoQL query too long (max 500 chars)")
                  else case NeoQL.parse qText of
                    Result.Err parseErr ->
                      Task.yield (Result.Err parseErr)
                    Result.Ok expr ->
                      Task.yield (Result.Ok (Maybe.Just expr))
            case neoqlResult of
              Result.Err parseErr -> do
                let safeMsg = Json.encodeText parseErr
                let errBody = [fmt|{"error":"parse_error","message":#{safeMsg}}|]
                badRequest errBody respond
              Result.Ok maybeExpr -> do
                -- Parse pagination parameters
                let pageRequest = Pagination.parsePageRequest
                      (getQueryParam "limit")
                      (getQueryParam "offset")
                -- Helper to process query with given user claims
                let processQueryWithClaims userClaims = do
                      -- Execute the query handler with error recovery
                      -- Handler performs internal canAccess/canView checks
                      result <- handler userClaims maybeExpr pageRequest |> Task.asResult
                      respondToQueryResult result

                -- The query's canAccessImpl decides if authentication is
                -- required; we only need to hand it the resolved claims.
                -- 'authEnabled = Nothing' deployments hand the query
                -- 'Nothing' claims (existing behaviour pre-PR).
                case webTransport.authEnabled of
                  Maybe.Nothing -> processQueryWithClaims Maybe.Nothing
                  Maybe.Just auth -> withResolvedClaims auth request respond (\_ -> Task.yield ()) processQueryWithClaims
          Maybe.Nothing ->
            notFound [fmt|Query not found: #{queryName}|]
      ["queries", queryNameKebab, queryIdText] -> do
        if Wai.requestMethod request != "GET"
          then notFound "Not found"
          else do
            let queryName = queryNameKebab |> Text.toPascalCase
            case Map.get queryName endpoints.queryByIdEndpoints of
              Maybe.Nothing -> notFound [fmt|Query not found: #{queryName}|]
              Maybe.Just endpoint ->
                case Uuid.fromText queryIdText of
                  Maybe.Nothing -> badRequest "{\"error\":\"Invalid query ID\"}" respond
                  Maybe.Just queryId -> do
                    let processQueryByIdWithClaims userClaims = do
                          result <- endpoint.byIdHandler userClaims queryId |> Task.asResult
                          respondToQueryResult result
                    case webTransport.authEnabled of
                      Maybe.Nothing -> processQueryByIdWithClaims Maybe.Nothing
                      Maybe.Just auth ->
                        withResolvedClaims auth request respond (\_ -> Task.yield ()) processQueryByIdWithClaims
      -- OAuth2 routes: /connect/{provider}, /callback/{provider}, /disconnect/{provider}
      ["connect", providerName] -> do
        case webTransport.oauth2Config of
          Maybe.Nothing -> notFound "OAuth2 not configured"
          Maybe.Just oauth2 -> do
            -- Connect requires authentication (need userId)
            case webTransport.authEnabled of
              Maybe.Nothing -> unauthorized "Authentication required for OAuth2 connect"
              Maybe.Just auth -> do
                -- Try Authorization header first, fall back to ?token= query param.
                -- Query param fallback is needed for browser redirects (SPAs can't send headers).
                -- Empty tokens from either source are treated as absent.
                -- See ADR-0031.
                let headerToken = Middleware.extractToken request
                let queryToken = Middleware.extractTokenFromQuery request
                let nonEmpty maybeVal =
                      case maybeVal of
                        Maybe.Just val ->
                          if Text.isEmpty val
                            then Maybe.Nothing
                            else Maybe.Just val
                        Maybe.Nothing -> Maybe.Nothing
                let maybeToken = case nonEmpty headerToken of
                      Maybe.Just token -> Maybe.Just token
                      Maybe.Nothing -> nonEmpty queryToken
                case maybeToken of
                  Maybe.Nothing -> Middleware.respondWithAuthError TokenMissing respond
                  Maybe.Just token -> do
                    authResult <- Middleware.checkAuthWithToken (Maybe.Just auth.jwksManager) auth.authConfig token
                    case authResult of
                      Result.Err authErr -> Middleware.respondWithAuthError authErr respond
                      Result.Ok authContext -> do
                        case authContext.claims of
                          Maybe.Nothing -> unauthorized "Authentication required"
                          Maybe.Just claims -> do
                            -- Extract userId from claims (sub field)
                            let userId = claims.sub
                            result <- oauth2.routes.handleConnect providerName userId |> Task.asResult
                            case result of
                              Result.Err routeErr -> handleOAuth2Error routeErr respond
                              -- SECURITY: Referrer-Policy prevents JWT leaking to OAuth2 provider
                              -- via Referer header when token was passed as query parameter.
                              -- See ADR-0031.
                              Result.Ok authUrl -> redirect302WithNoReferrer authUrl respond
      ["callback", providerName] -> do
        case webTransport.oauth2Config of
          Maybe.Nothing -> notFound "OAuth2 not configured"
          Maybe.Just oauth2 -> do
            -- Callback does NOT require auth - userId is retrieved from server-side TransactionStore
            -- Extract code and state from query params
            let queryParams = Wai.queryString request
            let getParam name = do
                  let matches = queryParams |> LinkedList.filter (\(k, _) -> k == name)
                  case matches of
                    [] -> Maybe.Nothing
                    ((_, v) : _) -> v |> fmap (\bs -> Bytes.fromLegacy bs |> Text.fromBytes)
            case (getParam "code", getParam "state") of
              (Maybe.Just code, Maybe.Just state) -> do
                result <- oauth2.routes.handleCallback providerName code state |> Task.asResult
                case result of
                  Result.Err routeErr -> handleOAuth2Error routeErr respond
                  Result.Ok (redirectUrl, maybeAction) -> do
                    -- Dispatch action to command handler if present
                    case maybeAction of
                      Maybe.Nothing -> redirect302 redirectUrl respond
                      Maybe.Just action -> do
                        case action of
                          SuccessAction actionJson -> do
                            -- Success actions MUST succeed - failing means tokens are lost
                            dispatchResult <- oauth2.dispatchAction actionJson |> Task.asResult
                            case dispatchResult of
                              Result.Err dispatchErr -> do
                                -- Log for ops (sanitized - no user data in message)
                                Log.withScope [("component", "OAuth2")] do
                                  Log.warn [fmt|Success action dispatch failed: #{dispatchErr}|]
                                    |> Task.ignoreError
                                -- Return 500 - DO NOT redirect to success URL
                                internalError "Connection failed. Please try again."
                              Result.Ok _ -> redirect302 redirectUrl respond
                          FailureAction actionJson -> do
                            -- Failure actions can fail silently - user already knows flow failed
                            dispatchResult <- oauth2.dispatchAction actionJson |> Task.asResult
                            case dispatchResult of
                              Result.Err err -> 
                                Log.withScope [("component", "OAuth2")] do
                                  Log.warn [fmt|Failure action dispatch failed: #{err}|]
                                    |> Task.ignoreError
                              Result.Ok _ -> pass
                            redirect302 redirectUrl respond
                          DisconnectAction _ -> do
                            -- DisconnectAction shouldn't appear in callback - defensive redirect
                            redirect302 redirectUrl respond
              _ -> badRequest "Missing code or state parameter" respond
      ["disconnect", providerName] -> do
        case webTransport.oauth2Config of
          Maybe.Nothing -> notFound "OAuth2 not configured"
          Maybe.Just oauth2 -> do
            -- Disconnect requires authentication (need userId)
            case webTransport.authEnabled of
              Maybe.Nothing -> unauthorized "Authentication required for OAuth2 disconnect"
              Maybe.Just auth -> do
                authResult <- Middleware.checkAuth (Maybe.Just auth.jwksManager) auth.authConfig Authenticated request
                case authResult of
                  Result.Err authErr -> Middleware.respondWithAuthError authErr respond
                  Result.Ok authContext -> do
                    case authContext.claims of
                      Maybe.Nothing -> unauthorized "Authentication required"
                      Maybe.Just claims -> do
                        let userId = claims.sub
                        result <- oauth2.routes.handleDisconnect providerName userId |> Task.asResult
                        case result of
                          Result.Err routeErr -> handleOAuth2Error routeErr respond
                          Result.Ok action -> do
                            -- Dispatch disconnect action to command handler
                            let actionJson = case action of
                                  SuccessAction json -> json
                                  FailureAction json -> json
                                  DisconnectAction json -> json
                            dispatchResult <- oauth2.dispatchAction actionJson |> Task.asResult
                            case dispatchResult of
                              Result.Err err -> do
                                Log.withScope [("component", "OAuth2")] do
                                  Log.warn [fmt|Disconnect action dispatch failed: #{err}|]
                                    |> Task.ignoreError
                                internalError "Disconnect failed"
                              Result.Ok _ -> okJson [fmt|{"status":"disconnected","provider":"#{providerName}"}|]
      -- File upload routes: POST /files/upload, GET /files/:fileRef
      ["files", "upload"] -> do
        case webTransport.fileUploadEnabled of
          Maybe.Nothing -> notFound "File uploads not configured"
          Maybe.Just fileUpload -> do
            -- Extract owner identity from auth context
            -- When auth is enabled, require valid JWT for file uploads (security)
            -- When auth is disabled (dev mode), use shared anonymous identity
            ownerHashResult <- case webTransport.authEnabled of
              Maybe.Nothing -> do
                -- No auth configured (dev mode) - use shared anonymous identity
                -- WARNING: All anonymous uploads are accessible by anyone in this mode
                Task.yield (Result.Ok "anonymous")
              Maybe.Just auth -> do
                -- Auth enabled - require valid JWT for uploads
                authResult <- Middleware.checkAuth (Maybe.Just auth.jwksManager) auth.authConfig Authenticated request
                case authResult of
                  Result.Err authErr -> Task.yield (Result.Err authErr)
                  Result.Ok authContext -> case authContext.claims of
                    Maybe.Nothing -> Task.yield (Result.Err (Auth.Error.TokenMalformed "No claims in token"))
                    Maybe.Just claims -> Task.yield (Result.Ok claims.sub)
            
            case ownerHashResult of
              Result.Err authErr -> Middleware.respondWithAuthError authErr respond
              Result.Ok ownerHash -> do
                -- Read request body (multipart form data)
                bodyResult <- readBodyWithLimit maxBodySize request
                case bodyResult of
                  Result.Err errorMessage -> payloadTooLarge errorMessage
                  Result.Ok bodyBytes -> do
                    -- Parse multipart form data
                    let contentTypeHeader = request 
                          |> Wai.requestHeaders 
                          |> LinkedList.filter (\(name, _) -> name == HttpHeader.hContentType)
                          |> LinkedList.head
                    case contentTypeHeader of
                      Maybe.Nothing -> badRequest "{\"error\":\"Missing Content-Type header\"}" respond
                      Maybe.Just (_, ctValue) -> do
                        let contentType = ctValue |> Bytes.fromLegacy |> Text.fromBytes
                        if not (Text.contains "multipart/form-data" contentType)
                          then badRequest "{\"error\":\"Expected multipart/form-data\"}" respond
                          else do
                            -- Parse multipart - extract file from form data
                            parseResult <- parseMultipartUpload contentType bodyBytes
                            case parseResult of
                              Result.Err errMsg -> badRequest [fmt|{"error":"#{errMsg}"}|] respond
                              Result.Ok (filename, fileContentType, fileContent) -> do
                                -- Call upload handler with parsed metadata
                                uploadResult <- fileUpload.fileUploadRoutes.handleUpload ownerHash filename fileContentType fileContent
                                  |> Task.mapError (\err -> [fmt|{"error":"#{err}"}|])
                                  |> Task.asResult
                                case uploadResult of
                                  Result.Err errJson -> internalError errJson
                                  Result.Ok response -> do
                                    -- Return success response
                                    let responseJson = Json.encodeText response
                                    okJson responseJson
      ["files", fileRefText] -> do
        case webTransport.fileUploadEnabled of
          Maybe.Nothing -> notFound "File uploads not configured"
          Maybe.Just fileUpload -> do
            let fileRef = FileRef fileRefText
            -- Extract owner identity from auth context
            ownerHashResult <- case webTransport.authEnabled of
              Maybe.Nothing -> Task.yield "anonymous"
              Maybe.Just auth -> do
                authResult <- Middleware.checkAuth (Maybe.Just auth.jwksManager) auth.authConfig Authenticated request
                case authResult of
                  Result.Err _ -> Task.yield "anonymous"  -- No valid token, treat as anonymous
                  Result.Ok authContext -> case authContext.claims of
                    Maybe.Nothing -> Task.yield "anonymous"
                    Maybe.Just claims -> Task.yield claims.sub  -- Use JWT subject as owner
            
            let ownerHash = ownerHashResult
            
            downloadResult <- fileUpload.fileUploadRoutes.handleDownload ownerHash fileRef
              |> Task.asResult
            case downloadResult of
              Result.Err fileErr -> do
                case fileErr of
                  FileUploadCore.FileNotFound _ -> notFound "{\"error\":\"File not found\"}"
                  FileUploadCore.NotOwner _ -> forbidden "{\"error\":\"Access denied\"}"
                  FileUploadCore.FileExpired _ -> notFound "{\"error\":\"File expired\"}"
                  FileUploadCore.FileIsDeleted _ -> notFound "{\"error\":\"File not found\"}"
                  FileUploadCore.BlobMissing _ -> internalError "{\"error\":\"File content missing\"}"
                  -- Don't leak internal error details to clients
                  FileUploadCore.StorageError _ -> internalError "{\"error\":\"Internal server error\"}"
                  FileUploadCore.StateLookupFailed _ _ -> internalError "{\"error\":\"Internal server error\"}"
              Result.Ok (content, contentType, filename) -> do
                -- Return file content with appropriate headers
                -- Sanitize filename to prevent CRLF injection in Content-Disposition header
                let sanitizedFilename = filename 
                      |> Text.filter (\c -> c != '\r' && c != '\n' && c != '"' && c != '\\')
                      |> Text.replace ";" "_"
                let contentDispositionText = [fmt|attachment; filename="#{sanitizedFilename}"|]
                let contentDisposition = contentDispositionText |> Text.toBytes |> Bytes.unwrap
                let ctBytes = contentType |> Text.toBytes |> Bytes.unwrap
                let headers = 
                      [ (HttpHeader.hContentType, ctBytes)
                      , ("Content-Disposition", contentDisposition)
                      ]
                let responseBody = content |> Bytes.toLazyLegacy
                let response200 = Wai.responseLBS HttpStatus.status200 headers responseBody
                respond response200
      -- OpenAPI routes: /openapi.json, /openapi.yaml, /docs
      ["openapi.json"] -> do
        -- Extract API info (use default if not configured)
        let apiInfo = case webTransport.apiInfo of
              Maybe.Nothing -> Service.Application.Types.defaultApiInfo
              Maybe.Just info -> info
        -- Check which builtin features are enabled
        let isOAuth2Enabled = case webTransport.oauth2Config of
              Maybe.Just _ -> True
              Maybe.Nothing -> False
        let isFileUploadEnabled = case webTransport.fileUploadEnabled of
              Maybe.Just _ -> True
              Maybe.Nothing -> False
        -- Generate builtin endpoint schemas
        let oauth2Schemas = BuiltinSchemas.oauth2EndpointSchemas isOAuth2Enabled
        let fileSchemas = BuiltinSchemas.fileUploadEndpointSchemas isFileUploadEnabled
        let queryByIdSchemas =
              endpoints.queryByIdEndpoints
                |> Map.entries
                |> Array.map (\(name, endpoint) -> (name, endpoint.byIdSchema))
                |> Map.fromArray
        let endpointSchemas = OpenApi.EndpointSchemas
              { OpenApi.commandSchemas = endpoints.commandSchemas
              , OpenApi.querySchemas = endpoints.querySchemas
              , OpenApi.queryByIdSchemas = queryByIdSchemas
              , OpenApi.oauth2Schemas = oauth2Schemas
              , OpenApi.fileSchemas = fileSchemas
              }
        -- Generate OpenAPI spec from endpoint schemas
        let spec = OpenApi.toOpenApiSpecWithQueryById apiInfo endpointSchemas
        -- Encode to JSON and return with cache headers
        let jsonText = Json.encodeText spec
        let jsonBytes = jsonText |> Text.toBytes |> Bytes.toLazyLegacy
        -- Cache headers - spec changes only on deployment
        let cacheHeaders =
              [ (HttpHeader.hContentType, "application/json")
              , ("Cache-Control", "public, max-age=3600")
              , ("X-Content-Type-Options", "nosniff")
              ]
        let response200 = Wai.responseLBS HttpStatus.status200 cacheHeaders jsonBytes
        respond response200
      ["openapi.yaml"] -> do
        -- Extract API info (use default if not configured)
        let apiInfo = case webTransport.apiInfo of
              Maybe.Nothing -> Service.Application.Types.defaultApiInfo
              Maybe.Just info -> info
        -- Check which builtin features are enabled
        let isOAuth2Enabled = case webTransport.oauth2Config of
              Maybe.Just _ -> True
              Maybe.Nothing -> False
        let isFileUploadEnabled = case webTransport.fileUploadEnabled of
              Maybe.Just _ -> True
              Maybe.Nothing -> False
        -- Generate builtin endpoint schemas
        let oauth2Schemas = BuiltinSchemas.oauth2EndpointSchemas isOAuth2Enabled
        let fileSchemas = BuiltinSchemas.fileUploadEndpointSchemas isFileUploadEnabled
        let queryByIdSchemas =
              endpoints.queryByIdEndpoints
                |> Map.entries
                |> Array.map (\(name, endpoint) -> (name, endpoint.byIdSchema))
                |> Map.fromArray
        let endpointSchemas = OpenApi.EndpointSchemas
              { OpenApi.commandSchemas = endpoints.commandSchemas
              , OpenApi.querySchemas = endpoints.querySchemas
              , OpenApi.queryByIdSchemas = queryByIdSchemas
              , OpenApi.oauth2Schemas = oauth2Schemas
              , OpenApi.fileSchemas = fileSchemas
              }
        -- Generate OpenAPI spec from endpoint schemas
        let spec = OpenApi.toOpenApiSpecWithQueryById apiInfo endpointSchemas
        -- Encode to YAML with cache headers
        let yamlBytes = Yaml.encode spec
        -- Cache headers - spec changes only on deployment
        let cacheHeaders =
              [ (HttpHeader.hContentType, "application/yaml")
              , ("Cache-Control", "public, max-age=3600")
              , ("X-Content-Type-Options", "nosniff")
              ]
        let responseBody = yamlBytes |> Bytes.fromLegacy |> Bytes.toLazyLegacy
        let response200 = Wai.responseLBS HttpStatus.status200 cacheHeaders responseBody
        respond response200
      ["docs"] -> do
        -- Extract API title for documentation page
        let apiTitle = case webTransport.apiInfo of
              Maybe.Nothing -> Service.Application.Types.defaultApiInfo.apiTitle
              Maybe.Just info -> info.apiTitle
        -- Generate Scalar HTML documentation
        let htmlText = SwaggerUI.scalarHtml apiTitle
        let htmlBytes = htmlText |> Text.toBytes |> Bytes.toLazyLegacy
        -- Security headers for HTML content
        let securityHeaders =
              [ (HttpHeader.hContentType, "text/html; charset=utf-8")
              , ("Content-Security-Policy", "default-src 'self'; script-src 'self' https://cdn.jsdelivr.net; style-src 'self' 'unsafe-inline'; img-src 'self' data: https:; font-src 'self' https://fonts.gstatic.com")
              , ("X-Frame-Options", "DENY")
              , ("X-Content-Type-Options", "nosniff")
              , ("Referrer-Policy", "strict-origin-when-cross-origin")
              ]
        let response200 = Wai.responseLBS HttpStatus.status200 securityHeaders htmlBytes
        respond response200
      [pathSegment]
        | Wai.requestMethod request == "GET"
        , isHealthCheckPath pathSegment endpoints.transport ->
            do
              let headers =
                    [ (HttpHeader.hContentType, "application/json")
                    , ("X-Content-Type-Options", "nosniff")
                    ]
              respond (Wai.responseLBS HttpStatus.status200 headers (buildHealthResponse endpoints.transport))
      [pathSegment]
        | Wai.requestMethod request == "GET"
        , isReadinessPath pathSegment endpoints.transport ->
            respondReadiness endpoints.transport respond
      _ ->
        notFound "Not found"


  runTransport :: WebTransport -> RunnableTransport WebTransport -> Task Text Unit
  runTransport transport runnableTransport = do
    -- RunnableTransport WebTransport is: Wai.Request -> (Wai.Response -> Task Text ResponseReceived) -> Task Text ResponseReceived
    -- We need to convert this to a WAI Application: Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
    let baseApp :: Wai.Application
        baseApp request respond = do
          -- Create a Task-based response handler that wraps the IO respond function
          let taskRespond response = Task.fromIO (respond response)

          -- Run the Task-based application and return the ResponseReceived
          runnableTransport request taskRespond
            |> Task.runOrPanic

    -- Apply CORS middleware if configured
    let waiApp = case transport.corsConfig of
          Maybe.Nothing -> baseApp
          Maybe.Just cors -> corsMiddleware cors baseApp

    -- Start the Warp server on the configured host and port. A bind that the
    -- OS refuses (port in use, address not owned by this machine) surfaces as
    -- a Task error naming the host and port instead of an uncaught IOException.
    let host = transport.host
    let port = transport.port
    Log.withScope [("component", "WebTransport")] do
      Log.info [fmt|Starting WebTransport server on #{host}:#{port}|]
        |> Task.ignoreError
    Warp.runSettings (warpSettings transport) waiApp
      |> Task.fromFailableIO @IOError
      |> Task.mapError (\ioError -> [fmt|WebTransport could not bind #{host}:#{port}: #{show ioError}|])


  buildHandler ::
    forall command name.
    ( Command command,
      Json.FromJSON command,
      name ~ NameOf command,
      Record.KnownSymbol name
    ) =>
    WebTransport ->
    Record.Proxy command ->
    (RequestContext -> command -> Task Text CommandResponse) ->
    EndpointHandler
  buildHandler transport _ handler requestContext body respond = do
    let port = transport.port
    let n =
          TypeLits.symbolVal (Record.Proxy @name)
            |> Text.fromLinkedList

    -- Parse the command bytes using Aeson FromJSON
    let commandValue = body |> Json.decodeBytes @command

    case commandValue of
      Result.Ok cmd -> do
        -- Log that we're executing the command
        Log.withScope [("component", "WebTransport"), ("command", n), ("port", port |> toText)] do
          Log.debug [fmt|Executing #{n}|]
            |> Task.ignoreError

        -- Execute the command with RequestContext
        response <- handler requestContext cmd
        let responseJson = Json.encodeText response |> Text.toBytes
        respond (response, responseJson)
      Result.Err _err -> do
        let requestIdText = Uuid.toText requestContext.requestId
        let actorFields = case requestContext.user of
              Maybe.Just claims -> ["relatedUserSub" Json..= claims.sub]
              Maybe.Nothing -> []
        let report =
              Log.recordIsolated Log.Warn
                ( [ "component" Json..= ("WebTransport" :: Text)
                  , "commandName" Json..= n
                  , "requestId" Json..= requestIdText
                  , "correlationId" Json..= requestIdText
                  , "kind" Json..= ("command_result" :: Text)
                  , "result" Json..= ("rejected" :: Text)
                  , "failureStage" Json..= ("decoding" :: Text)
                  , "errorClass" Json..= ("InvalidCommand" :: Text)
                  , "eventsAppended" Json..= (0 :: Int)
                  ]
                  |> Array.append actorFields
                )
                "Command payload could not be decoded"
                |> Task.ignoreError
        maybeReported <- CommandResultReceiptInternal.reportIfRegistered requestContext.requestId report
        case maybeReported of
          Maybe.Nothing -> report
          Maybe.Just _ -> Task.yield ()
        let errorResponse =
              Response.Failed
                { error = [fmt|Invalid JSON format for command #{n}|]
                }
        let responseJson = Json.encodeText errorResponse |> Text.toBytes
        respond (errorResponse, responseJson)

  transportCapability _ =
    Just (Dynamic.toDyn (Application.defaultCapability webCapability defaultSettings))


-- | CORS middleware that wraps a WAI Application.
-- Adds CORS headers to all responses and handles OPTIONS preflight requests.
corsMiddleware :: CorsConfig -> Wai.Application -> Wai.Application
corsMiddleware cors innerApp request respond = do
  -- Extract the Origin header from the request
  let maybeOrigin = request
        |> Wai.requestHeaders
        |> LinkedList.filter (\(name, _) -> name == "Origin")
        |> LinkedList.head
  case maybeOrigin of
    Maybe.Nothing ->
      -- No Origin header: not a CORS request, pass through
      innerApp request respond
    Maybe.Just (_, originBytes) -> do
      let origin = originBytes |> Bytes.fromLegacy |> Text.fromBytes
      -- Check if the origin is allowed
      if isOriginAllowed cors origin
        then do
          let corsHeaders = buildCorsHeaders cors origin
          -- Handle OPTIONS preflight
          if Wai.requestMethod request == GhcMethod.methodOptions
            then do
              -- Respond with 204 No Content and CORS headers
              let preflightResponse = Wai.responseLBS HttpStatus.status204 corsHeaders ""
              respond preflightResponse
            else do
              -- For normal requests, add CORS headers to the response
              innerApp request (\response -> do
                let existingHeaders = Wai.responseHeaders response
                let allHeaders = (GhcList.++) existingHeaders corsHeaders
                let modifiedResponse = Wai.mapResponseHeaders (\_ -> allHeaders) response
                respond modifiedResponse
                )
        else do
          -- Origin not allowed: pass through without CORS headers
          innerApp request respond


-- | Sanitize a header value by removing CR and LF characters.
-- SECURITY: Prevents CRLF header injection from user-configured values.
{-# INLINE sanitizeHeaderValue #-}
sanitizeHeaderValue :: Text -> Text
sanitizeHeaderValue value =
  value |> Text.filter (\c -> c != '\r' && c != '\n')


-- | Check if a request origin is allowed by the CORS configuration.
-- Uses case-insensitive comparison for origin matching.
{-# INLINE isOriginAllowed #-}
isOriginAllowed :: CorsConfig -> Text -> Bool
isOriginAllowed cors origin = do
  let origins = cors.allowedOrigins
  let lowerOrigin = origin |> Text.toLower
  -- Check for wildcard
  if Array.contains "*" origins
    then True
    else origins |> Array.any (\o -> Text.toLower o == lowerOrigin)


-- | Build CORS response headers for an allowed origin.
{-# INLINE buildCorsHeaders #-}
buildCorsHeaders :: CorsConfig -> Text -> [(HttpHeader.HeaderName, ByteString)]
buildCorsHeaders cors origin = do
  let isWildcard = Array.contains "*" cors.allowedOrigins
  -- Determine the Access-Control-Allow-Origin value
  -- If wildcard is configured, use "*"; otherwise reflect the specific origin
  -- SECURITY: Sanitize origin to prevent CRLF injection
  let allowOriginValue = if isWildcard
        then "*"
        else origin |> sanitizeHeaderValue |> Text.toBytes |> Bytes.unwrap
  -- SECURITY: Sanitize user-configured method and header values
  let methods = cors.allowedMethods
        |> Array.map sanitizeHeaderValue
        |> Text.joinWith ", "
        |> Text.toBytes |> Bytes.unwrap
  let headers = cors.allowedHeaders
        |> Array.map sanitizeHeaderValue
        |> Text.joinWith ", "
        |> Text.toBytes |> Bytes.unwrap
  let baseHeaders :: [(HttpHeader.HeaderName, ByteString)]
      baseHeaders =
        [ ("Access-Control-Allow-Origin", allowOriginValue)
        , ("Access-Control-Allow-Methods", methods)
        , ("Access-Control-Allow-Headers", headers)
        ]
  -- When reflecting a specific origin (not wildcard), add Vary: Origin
  -- to prevent caches from serving a response with one origin to another
  let varyHeaders :: [(HttpHeader.HeaderName, ByteString)]
      varyHeaders = if isWildcard
        then []
        else [("Vary", "Origin")]
  let maxAgeHeaders :: [(HttpHeader.HeaderName, ByteString)]
      maxAgeHeaders = case cors.maxAge of
        Maybe.Nothing -> []
        Maybe.Just age ->
          if age > 0
            then do
              let ageText = age |> toText |> Text.toBytes |> Bytes.unwrap
              [("Access-Control-Max-Age", ageText)]
            else []
  (GhcList.++) baseHeaders ((GhcList.++) varyHeaders maxAgeHeaders)


-- | Check if a path segment matches the configured health check path.
-- Returns False if health check is disabled (healthCheck = Nothing).
isHealthCheckPath :: Text -> WebTransport -> Bool
isHealthCheckPath pathSegment transport =
  case transport.healthCheck of
    Nothing -> False
    Just config -> pathSegment == config.healthPath


-- | Build the JSON response body for the health endpoint.
-- When integration status is present it is included in the response.
buildHealthResponse :: WebTransport -> GhcByteStringLazy.ByteString
buildHealthResponse transport =
  case transport.integrationStatus of
    Nothing -> "{\"status\":\"ok\"}"
    Just (IntegrationStatus {mode = intMode, fakes = intFakes}) ->
      Aeson.encode
        ( Json.object
            [ "status" Json..= ("ok" :: Text)
            , "integrations" Json..=
                Json.object
                  [ "mode" Json..= intMode
                  , "fakes" Json..= intFakes
                  ]
            ]
        )


-- | Check if a path segment matches the configured readiness path.
-- Returns False if readiness config is absent (readinessConfig = Nothing).
isReadinessPath :: Text -> WebTransport -> Bool
isReadinessPath pathSegment transport =
  case transport.readinessConfig of
    Nothing -> False
    Just cfg -> pathSegment == cfg.readinessPath


-- | Respond to a GET /ready request using the transport's readiness probe.
-- Returns 404 when no probe is configured, 200 when Ready, 503 otherwise.
respondReadiness
  :: WebTransport
  -> (Wai.Response -> Task Text Wai.ResponseReceived)
  -> Task Text Wai.ResponseReceived
respondReadiness transport respond =
  case transport.readinessProbe of
    Nothing ->
      respond (Wai.responseLBS HttpStatus.status404 [] "")
    Just probe -> do
      readiness <- probe |> Task.recover (\err -> Task.yield (Subscriber.Failed err))
      let (status, body) = renderReadiness readiness
      let headers =
            [ (HttpHeader.hContentType, "application/json")
            , ("X-Content-Type-Options", "nosniff")
            ]
      respond (Wai.responseLBS status headers body)


-- | Map a Readiness value to an HTTP status and JSON body.
-- Body shapes per ADR-0059's "Readiness endpoint contract":
--   Ready          → 200 {"status":"ready"}
--   Rebuilding     → 503 {"status":"rebuilding"}
--   Failed reason  → 503 {"status":"failed","reason":"..."}
renderReadiness :: Readiness -> (Status, GhcByteStringLazy.ByteString)
renderReadiness readiness =
  case readiness of
    Subscriber.Ready ->
      (HttpStatus.status200, "{\"status\":\"ready\"}")
    Subscriber.Rebuilding ->
      (HttpStatus.status503, "{\"status\":\"rebuilding\"}")
    Subscriber.Failed reason ->
      ( HttpStatus.status503
      , Aeson.encode
          ( Json.object
              [ "status" Json..= ("failed" :: Text)
              , "reason" Json..= reason
              ]
          )
      )


-- | Resolve the request's auth state into a 'Maybe UserClaims' and hand it
-- to the continuation. Shared between the command and query dispatch
-- paths when JWT auth IS configured. The three-way rule:
--
--   * TokenMissing        → 'Maybe.Nothing' (anonymous fallthrough; the
--                            command's 'canExecuteImpl' or the query's
--                            'canAccessImpl' decides whether that's OK).
--   * Any other AuthError → reject via 'respondWithAuthError'; the
--                            continuation is never called.
--   * Token valid         → pass 'authContext.claims' to the
--                            continuation.
--
-- An invalid token is never silently accepted: only 'TokenMissing'
-- reaches the caller as 'Maybe.Nothing'.
--
-- The "no auth configured" branch is handled at the call site (via
-- 'Auth.trustedContext' for commands, or 'Maybe.Nothing' claims for
-- queries) because the two paths diverge there.
withResolvedClaims ::
  AuthEnabled ->
  Wai.Request ->
  (Wai.Response -> Task Text Wai.ResponseReceived) ->
  (AuthError -> Task Text Unit) ->
  (Maybe UserClaims -> Task Text Wai.ResponseReceived) ->
  Task Text Wai.ResponseReceived
withResolvedClaims auth request respond onFailure k = do
  authResult <-
    Middleware.checkAuth (Maybe.Just auth.jwksManager) auth.authConfig Authenticated request
  case authResult of
    Result.Err authErr -> case authErr of
      TokenMissing -> k Maybe.Nothing
      _            -> do
        onFailure authErr
        Middleware.respondWithAuthError authErr respond
    Result.Ok authContext -> k authContext.claims


-- | Map a per-command auth error to its HTTP status and user-facing message.
-- The message intentionally carries no information about the caller's
-- claims or the permission name — that data stays on the server side and
-- is only visible in the audit log.
unauthorizedResponse :: AccessError -> (Status, Text)
unauthorizedResponse authError =
  case authError of
    Unauthenticated -> (HttpStatus.status401, "Authentication required")
    Forbidden -> (HttpStatus.status403, "Access denied")
    InsufficientPermissions _ -> (HttpStatus.status403, "Insufficient permissions")


-- | Wrap an auth error message in the {"error": ...} JSON envelope so the
-- response body matches the application/json content-type.
unauthorizedResponseBody :: Text -> Text
unauthorizedResponseBody msg =
  Json.object ["error" Json..= msg] |> Json.encodeText


data OAuth2Setup = OAuth2Setup
  { hmacKeyEnvVar :: Text
  , providers :: Array (ConfigValue OAuth2ProviderConfig)
  }


data ConfiguredPort = forall config. (Typeable config) => ConfiguredPort (config -> Int)


data WebSettings = WebSettings
  { bindHost :: Maybe Text
  , bindPort :: Maybe Int
  , portFromConfig :: Maybe ConfiguredPort
  , metadata :: Maybe (ConfigValue ApiInfo)
  , cors :: Maybe (ConfigValue CorsConfig)
  , health :: Maybe (ConfigValue HealthCheckConfig)
  , readiness :: Maybe ReadinessConfig
  , auth :: Maybe (ConfigValue Text, AuthOverrides)
  , oauth2Setup :: Maybe OAuth2Setup
  }


defaultReadiness :: ReadinessConfig
defaultReadiness = ReadinessConfig {readinessPath = "ready", includeQueryStatus = True}


normalizeHealthPath :: Text -> HealthCheckConfig
normalizeHealthPath path =
  HealthCheckConfig {healthPath = if Text.isEmpty path then "health" else path}


defaultSettings :: WebSettings
defaultSettings =
  WebSettings
    { bindHost = Nothing
    , bindPort = Nothing
    , portFromConfig = Nothing
    , metadata = Nothing
    , cors = Nothing
    , health = Just (Capability.configValue (\() -> normalizeHealthPath "health"))
    , readiness = Just defaultReadiness
    , auth = Nothing
    , oauth2Setup = Nothing
    }


webCapability :: WebSettings -> Capability
webCapability web =
  Capability
    { validate = validateStaticBindings web
    , withResources = withWebResources web
    }


registeredWebTransport :: Map Text TransportValue -> Result Text (Maybe WebTransport)
registeredWebTransport transports =
  case transports |> Map.get "WebTransport" of
    Nothing -> Ok Nothing
    Just (TransportValue rawTransport) ->
      case (Typeable.cast rawTransport :: Maybe WebTransport) of
        Just webTransport -> Ok (Just webTransport)
        Nothing -> Err "Transport \"WebTransport\" is not a WebTransport, so Web configuration cannot be applied."


validateStaticBindings :: WebSettings -> Map Text TransportValue -> Task Text Unit
validateStaticBindings web transports =
  case registeredWebTransport transports of
    Err err -> Task.throw err
    Ok Nothing -> pass
    Ok (Just _) -> do
      rejectInvalid "Web.withHost" (web.bindHost |> Maybe.andThen validateBindHost)
      rejectInvalid "Web.withPort" (web.bindPort |> Maybe.andThen validateBindPort)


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
          rejectInvalid "withPortFromConfig" (validateBindPort port)
          Task.yield (Just port)


resolveOptional :: Text -> Text -> LoadedConfig -> Maybe (ConfigValue value) -> Task Text (Maybe value)
resolveOptional builder label loaded optional =
  case optional of
    Nothing -> Task.yield Nothing
    Just value -> Capability.resolveConfig builder label loaded value |> Task.map Just


withWebResources ::
  WebSettings ->
  LoadedConfig ->
  Map Text TransportValue ->
  Resources ->
  (Resources -> Task Text Unit) ->
  Task Text Unit
withWebResources web loaded transports resources run = do
  port <- resolvePort web loaded
  cors <- resolveOptional "withCors" "CORS" loaded web.cors
  apiInfo <- resolveOptional "withApiInfo" "ApiInfo" loaded web.metadata
  health <- resolveOptional "withHealthCheck" "HealthCheck" loaded web.health
  auth <- case web.auth of
    Nothing -> Task.yield Nothing
    Just (factory, overrides) -> do
      url <- Capability.resolveConfig "withAuth" "Auth" loaded factory
      Task.yield (Just (url, overrides))
  maybeServer <- case registeredWebTransport transports of
    Err err -> Task.throw err
    Ok value -> Task.yield value
  case maybeServer of
    Nothing -> do
      case auth of
        Just _ ->
          Task.throw "Web.withAuth requires a registered WebTransport. Register one with Web.attach Web.server or Application.withTransport Web.server."
        Nothing -> pass
      (_, context) <- initializeOAuth2 web.oauth2Setup loaded auth resources
      run resources {actionContext = context}
    Just webServer -> do
      (oauth, context) <- initializeOAuth2 web.oauth2Setup loaded auth resources
      withJwtAuth auth \authEnabled -> do
        let active = resources {actionContext = context}
        let configured =
              webServer
                { authEnabled = case authEnabled of
                    Just resolvedAuth -> Just resolvedAuth
                    Nothing -> webServer.authEnabled
                , oauth2Config = case oauth of
                    Just resolvedOAuth -> Just resolvedOAuth
                    Nothing -> webServer.oauth2Config
                , apiInfo = case apiInfo of
                    Just resolvedApiInfo -> Just resolvedApiInfo
                    Nothing -> webServer.apiInfo
                , corsConfig = case cors of
                    Just resolvedCors -> Just resolvedCors
                    Nothing -> webServer.corsConfig
                , healthCheck = health
                , readinessConfig = case web.readiness of
                    Just resolvedReadiness -> Just resolvedReadiness
                    Nothing -> webServer.readinessConfig
                , integrationStatus = case active.integrationStatus of
                    Just resolvedStatus -> Just resolvedStatus
                    Nothing -> webServer.integrationStatus
                }
                |> applyBindOverrides web.bindHost port
        let runners = active.transportRunners |> Map.set "WebTransport" (runWebTransport configured)
        run active {transportRunners = runners}


withJwtAuth :: Maybe (Text, AuthOverrides) -> (Maybe AuthEnabled -> Task Text Unit) -> Task Text Unit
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
        restore (run (Just (AuthEnabled manager authConfig))) |> Task.finally cleanup


initializeOAuth2 ::
  Maybe OAuth2Setup ->
  LoadedConfig ->
  Maybe (Text, AuthOverrides) ->
  Resources ->
  Task Text (Maybe OAuth2Config, Integration.ActionContext)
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
      let config = OAuth2Config {routes = routes, dispatchAction = dispatchAction}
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
            { fileUploadEnabled = Just FileUploadEnabled
                { fileUploadRoutes = FileUploadWeb.createRoutes setup
                , maxRequestBodyBytes = setup.config.maxFileSizeBytes
                }
            , maxBodySize = max ready.maxBodySize (fromIntegral setup.config.maxFileSizeBytes)
            }
  rejectInvalid "Web.withHost" (validateBindHost configured.host)
  rejectInvalid "Web.withPort" (validateBindPort configured.port)
  let bound = Endpoints
        { transport = configured
        , commandEndpoints = endpoints.commandEndpoints
        , queryEndpoints = guardedQueries
        , queryByIdEndpoints = guardedById
        , commandSchemas = endpoints.commandSchemas
        , querySchemas = endpoints.querySchemas
        }
  runTransport configured (assembleTransport bound)


loadHmacKeyFromEnv :: Text -> Task Text StateToken.HmacKey
loadHmacKeyFromEnv envVarName = do
  keyText <- Environment.getVariable envVarName
    |> Task.mapError (\_ -> [fmt|Environment variable #{envVarName} not found. OAuth2 requires a 32+ byte HMAC secret.|])
  case StateToken.mkHmacKey keyText of
    Err err -> Task.throw [fmt|Invalid HMAC key in #{envVarName}: #{err}|]
    Ok key -> Task.yield key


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
                Log.debug [fmt|Validating provider '#{providerName}' endpoints...|]
                  |> Task.ignoreError
                validationResult <- OAuth2Client.validateProvider cfg.provider |> Task.asResult
                case validationResult of
                  Err oauthError -> do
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
