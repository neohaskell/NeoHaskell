-- | # Service.Application.Transports
--
-- Transport runtime for the Application.
--
-- This module handles running transports with their combined endpoints.
module Service.Application.Transports (
  -- * Runtime
  EndpointRegistry (..),
  runTransports,
  guardQueryEndpoint,
  guardQueryByIdEndpoint,
) where

import Basics
import Log qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))

import Maybe qualified
import Result (Result (..))
import Service.AccessControl qualified as AccessControl
import Service.ServiceDefinition.Core (TransportValue (..))
import Service.Transport (Transport (..), QueryEndpointHandler, QueryByIdEndpointHandler, QueryByIdEndpoint, EndpointHandler, Endpoints (..), EndpointSchema (..))
import Service.Application.Capability (Resources (..))
import Service.Query.Subscriber (QuerySubscriber)
import Service.Query.Subscriber qualified as Subscriber
import Task (Task)
import Task qualified
import Text (Text)


-- | Endpoint handlers and schemas collected for transport startup.
--
-- Command entries are grouped by transport name. Query entries are shared
-- across transports, while query-by-ID entries are used only by WebTransport.
data EndpointRegistry = EndpointRegistry
  { commandEndpointsByTransport :: Map Text (Map Text EndpointHandler)
  , commandSchemasByTransport :: Map Text (Map Text EndpointSchema)
  , queryEndpoints :: Map Text QueryEndpointHandler
  , queryByIdEndpoints :: Map Text QueryByIdEndpoint
  , querySchemas :: Map Text EndpointSchema
  }


-- | Run each transport once with its command endpoints and shared query endpoints.
--
-- A capability can supply its own runner for a registered transport.
-- The default runner omits query-by-ID endpoints.
runTransports ::
  Resources ->
  QuerySubscriber ->
  EndpointRegistry ->
  Map Text TransportValue ->
  Task Text Unit
runTransports resources subscriber endpointRegistry transportsMap = do
  transportsMap
    |> Map.entries
    |> Task.forEach \(transportName, transportVal) -> do
        let commandEndpointsForTransport =
              endpointRegistry.commandEndpointsByTransport
                |> Map.get transportName
                |> Maybe.withDefault Map.empty

        let commandSchemasForTransport =
              endpointRegistry.commandSchemasByTransport
                |> Map.get transportName
                |> Maybe.withDefault Map.empty

        let endpoints =
              Endpoints
                { transport = transportVal
                , commandEndpoints = commandEndpointsForTransport
                , queryEndpoints = endpointRegistry.queryEndpoints
                , queryByIdEndpoints = endpointRegistry.queryByIdEndpoints
                , commandSchemas = commandSchemasForTransport
                , querySchemas = endpointRegistry.querySchemas
                }

        let commandCount = Map.length commandEndpointsForTransport
        let sharedQueryCount = Map.length endpointRegistry.queryEndpoints
        let transportQueryCount = sharedQueryCount
        Log.withScope [("component", "Transport"), ("transportName", transportName)] do
          Log.info [fmt|Starting transport: #{transportName} with #{commandCount} commands and #{transportQueryCount} queries (shared query endpoints: #{sharedQueryCount} total)|]
            |> Task.ignoreError

        case resources.transportRunners |> Map.get transportName of
          Just start -> start resources subscriber endpoints
          Nothing -> runGenericTransport endpoints


guardQueryEndpoint ::
  Task AccessControl.QueryEndpointError (Maybe Subscriber.Readiness) ->
  QueryEndpointHandler ->
  QueryEndpointHandler
guardQueryEndpoint queryReadiness handler userClaims maybeExpr pageRequest = do
  before <- queryReadiness |> Task.asResult
  response <- handler userClaims maybeExpr pageRequest
  after <- queryReadiness |> Task.asResult
  case (before, after) of
    (Ok Nothing, Ok Nothing) -> Task.yield response
    (Ok (Just Subscriber.Ready), Ok (Just Subscriber.Ready)) -> Task.yield response
    _ -> Task.throw (AccessControl.StorageError "Query projection unavailable")


guardQueryByIdEndpoint ::
  Task AccessControl.QueryEndpointError (Maybe Subscriber.Readiness) ->
  QueryByIdEndpointHandler ->
  QueryByIdEndpointHandler
guardQueryByIdEndpoint queryReadiness handler userClaims queryId = do
  before <- queryReadiness |> Task.asResult
  response <- handler userClaims queryId
  after <- queryReadiness |> Task.asResult
  case (before, after) of
    (Ok Nothing, Ok Nothing) -> Task.yield response
    (Ok (Just Subscriber.Ready), Ok (Just Subscriber.Ready)) -> Task.yield response
    _ -> Task.throw (AccessControl.StorageError "Query projection unavailable")


-- | Run a generic transport without auth.
runGenericTransport ::
  Endpoints TransportValue ->
  Task Text Unit
runGenericTransport endpoints = do
  case endpoints.transport of
    TransportValue transport -> do
      let typedEndpoints =
            Endpoints
              { transport = transport,
                commandEndpoints = endpoints.commandEndpoints,
                queryEndpoints = endpoints.queryEndpoints,
                queryByIdEndpoints = Map.empty,
                commandSchemas = endpoints.commandSchemas,
                querySchemas = endpoints.querySchemas
              }
      let runnableTransport = assembleTransport typedEndpoints
      runTransport transport runnableTransport
