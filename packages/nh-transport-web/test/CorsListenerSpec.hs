-- | Exercise CORS through the HTTP listener started by the Web transport.
module CorsListenerSpec (spec) where

import Array qualified
import AsyncTask qualified
import Foundation.Prelude
import Http.Client (Response (..))
import Http.Client qualified as Client
import Http.Client.Internal qualified as ClientInternal
import Map qualified
import Network.Socket qualified as Socket
import Service.Transport (Endpoints (..))
import Service.Transport qualified as Transport
import Service.Transport.Web (HealthCheckConfig (..))
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified
import Transport.Web (CorsConfig (..), WebTransport (..))
import Transport.Web qualified as Web
import Uuid qualified


spec :: Hspec.Spec
spec = do
  Hspec.it "only sends CORS permission to the configured browser origin" do
    (permitted, blocked) <- Task.runOrPanic do
      port <- freeLoopbackPort
      requestId <- Uuid.generate
      let path = [fmt|cors-test-#{toText requestId}|]
      let transport = Web.server
            { host = "127.0.0.1"
            , port = port
            , healthCheck = Just HealthCheckConfig {healthPath = path}
            , corsConfig = Just CorsConfig
                { allowedOrigins = ["https://app.example"]
                , allowedMethods = ["GET"]
                , allowedHeaders = ["Content-Type"]
                , maxAge = Nothing
                }
            }
      let url = [fmt|http://127.0.0.1:#{port}/#{path}|]
      let serve = Transport.runTransport transport (Transport.assembleTransport (endpoints transport))
      let probe = do
            permitted <- waitForResponse url 10 9
            blocked <- requestFrom url "https://other.example" |> Task.mapError (\problem -> toText (show problem))
            Task.yield (permitted, blocked)
      result <- AsyncTask.race serve probe
      case result of
        AsyncTask.LeftWon _ -> Task.throw "Web listener stopped before the CORS requests completed"
        AsyncTask.RightWon responses -> Task.yield responses

    permitted.statusCode `Hspec.shouldBe` 200
    blocked.statusCode `Hspec.shouldBe` 200
    Text.fromBytes permitted.body `Hspec.shouldBe` "{\"status\":\"ok\"}"
    Text.fromBytes blocked.body `Hspec.shouldBe` "{\"status\":\"ok\"}"
    originHeader permitted `Hspec.shouldBe` Just "https://app.example"
    originHeader blocked `Hspec.shouldBe` Nothing


originHeader :: Response Bytes -> Maybe Text
originHeader response =
  case response.headers |> Array.find (\(name, _) -> Text.toLower name == "access-control-allow-origin") of
    Just (_, value) -> Just value
    Nothing -> Nothing


requestFrom :: Text -> Text -> Task Client.Error (Response Bytes)
requestFrom url origin =
  Client.request
    |> Client.withUrl url
    |> Client.addHeader "Origin" origin
    |> Client.withTimeout 1
    |> ClientInternal.getRaw


waitForResponse :: Text -> Int -> Int -> Task Text (Response Bytes)
waitForResponse url delay attempts = do
  result <- requestFrom url "https://app.example" |> Task.asResult
  case result of
    Ok response -> Task.yield response
    Err problem ->
      if attempts <= 0
        then Task.throw [fmt|Web listener did not answer the CORS request: #{toText (show problem)}|]
        else do
          AsyncTask.sleep delay
          waitForResponse url (delay * 2) (attempts - 1)


freeLoopbackPort :: Task Text Int
freeLoopbackPort =
  Task.withCancellationDeferred \restore -> do
    let address = Socket.tupleToHostAddress (127, 0, 0, 1)
    socket <- Task.fromIO (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
    let reserve = do
          Task.fromIO (Socket.bind socket (Socket.SockAddrInet 0 address))
          port <- Task.fromIO (Socket.socketPort socket)
          Task.yield (fromIntegral port)
    restore reserve |> Task.finally (Task.fromIO (Socket.close socket))


endpoints :: WebTransport -> Endpoints WebTransport
endpoints transport = Endpoints
  { transport = transport
  , commandEndpoints = Map.empty
  , queryEndpoints = Map.empty
  , queryByIdEndpoints = Map.empty
  , commandSchemas = Map.empty
  , querySchemas = Map.empty
  }
