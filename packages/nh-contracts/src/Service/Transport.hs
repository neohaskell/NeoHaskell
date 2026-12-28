module Service.Transport (
  Transport (..),
  TransportTarget (..),
  EndpointHandler,
  DispatchHandler,
  QueryEndpointHandler,
  QueryByIdEndpointHandler,
  QueryByIdEndpoint (..),
  Endpoints (..),
  EndpointSchema (..),
) where

import Basics
import Bytes (Bytes)
import Data.Dynamic (Dynamic)
import Data.Typeable (Typeable)
import Json qualified
import Map (Map)
import Maybe (Maybe (..))
import Record qualified
import Schema (Schema)
import Service.Auth (RequestContext, UserClaims)
import Service.Command.Core (Command, NameOf)
import Service.Event.EventMetadata (EventMetadata)
import Service.AccessControl (QueryEndpointError)
import Service.Query.Pagination (QueryPageRequest)
import Service.Response (CommandResponse)
import Task (Task)
import Text (Text)
import NeoQL (Expr)
import Uuid (Uuid)


-- | Handler for a single command endpoint.
--
-- Takes RequestContext, request bytes, and a callback to send the response.
-- The RequestContext provides authentication context for authorization decisions.
type EndpointHandler = RequestContext -> Bytes -> ((CommandResponse, Bytes) -> Task Text Unit) -> Task Text Unit


type DispatchHandler = Maybe EventMetadata -> EndpointHandler


-- | Handler for a single query endpoint.
--
-- Takes Maybe UserClaims for authorization, Maybe NeoQL.Expr for optional filtering,
-- and returns query data as JSON Text.
-- 1. Calling canAccessImpl (pre-fetch auth check)
-- 2. Fetching the data
-- 3. Calling canViewImpl on each result (post-fetch auth filter)
--
-- Returns typed QueryEndpointError for proper HTTP status mapping:
-- - AuthorizationError Unauthenticated -> 401
-- - AuthorizationError Forbidden -> 403
-- - AuthorizationError InsufficientPermissions -> 403
-- - QueryRebuilding or QueryFailed -> 503
-- - StorageError -> 500
--
-- Used for GET /queries/{query-name} endpoints.
type QueryEndpointHandler = Maybe UserClaims -> Maybe Expr -> QueryPageRequest -> Task QueryEndpointError Text


-- | Handler for fetching one query object by its storage UUID.
--
-- The HTTP transport parses the path segment into 'Uuid' before calling this
-- handler. Authorization and storage access remain inside the endpoint.
type QueryByIdEndpointHandler = Maybe UserClaims -> Uuid -> Task QueryEndpointError Text


-- | A keyed query handler paired with the schema of its single-object response.
data QueryByIdEndpoint = QueryByIdEndpoint
  { byIdHandler :: QueryByIdEndpointHandler
  , byIdSchema :: EndpointSchema
  }


-- | Schema information for an endpoint (command or query).
--
-- Used for OpenAPI spec generation. Captured at registration time
-- before type erasure.
data EndpointSchema = EndpointSchema
  { requestSchema :: Maybe Schema
    -- ^ Request body schema. Commands have request bodies, queries don't.
  , responseSchema :: Schema
    -- ^ Response schema. All endpoints return responses.
  , description :: Text
    -- ^ Human-readable description from Documented instance or empty.
  , deprecated :: Bool
    -- ^ Whether this endpoint is deprecated.
  , entityName :: Maybe Text
    -- ^ Entity name for OpenAPI tag grouping. Commands use NameOf entity,
    -- queries use Nothing (grouped under fixed "Queries" tag).
  }
  deriving (Show, Eq)


-- | Collection of command and query endpoints for a transport.
-- Groups command handlers and query handlers that share the same transport configuration.
data Endpoints transport = Endpoints
  { transport :: transport,
    commandEndpoints :: Map Text EndpointHandler,
    queryEndpoints :: Map Text QueryEndpointHandler,
    queryByIdEndpoints :: Map Text QueryByIdEndpoint,
    commandSchemas :: Map Text EndpointSchema,
    querySchemas :: Map Text EndpointSchema
  }


-- | Transport abstraction for different API protocols.
--
-- A Transport defines how to:
-- * Build command handlers that parse requests and serialize responses
-- * Assemble handlers into a runnable server
-- * Run the assembled server
class (Typeable transport) => Transport transport where
  -- | The request type for this transport.
  type Request transport

  -- | The response type for this transport.
  type Response transport

  -- | The assembled, runnable representation of this transport.
  type RunnableTransport transport

  -- | Assemble endpoint handlers into a runnable transport.
  assembleTransport ::
    Endpoints transport ->
    RunnableTransport transport

  -- | Run the assembled transport.
  runTransport :: transport -> RunnableTransport transport -> Task Text Unit

  -- | Build an endpoint handler for a specific command type.
  --
  -- This handles:
  -- * Deserializing the request into the command type
  -- * Passing RequestContext to the domain handler
  -- * Calling the domain handler
  -- * Serializing the response
  buildHandler ::
    forall command name.
    ( Command command,
      Json.FromJSON command,
      name ~ NameOf command,
      Record.KnownSymbol name
    ) =>
    transport ->
    Record.Proxy command ->
    (RequestContext -> command -> Task Text CommandResponse) ->
    EndpointHandler

  -- | Optional runtime setup hook installed when this transport is registered
  -- via 'Service.Application.withTransport'. Transports with runtime-owned
  -- capabilities supply their capability builder here so generic registration
  -- and transport-specific attach helpers run the same initialization path.
  transportCapability :: transport -> Maybe Dynamic
  transportCapability _ = Nothing


-- | A configuration builder that can register a named transport.
class TransportTarget target where
  attachTransport ::
    ( Transport transport,
      transportName ~ NameOf transport,
      Record.KnownSymbol transportName
    ) =>
    transport ->
    target ->
    target
