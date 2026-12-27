{-| Verify that 'Service.Application.withTransport' and 'Transport.Web.attach'
run the same HTTP initialization, bind overrides, readiness wiring, and startup
auth failure checks inside @nh-transport-web@.
-}
module RegistrationSpec (spec) where

import AsyncTask qualified
import Foundation.Prelude
import Http.Client (Response (..))
import Http.Client qualified as Client
import Http.Client.Internal qualified as ClientInternal
import Network.Socket qualified as Socket
import Service.Application qualified as Application
import Service.EventStore.Core (EventStore (..))
import Service.EventStore.InMemory qualified as InMemory
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified
import Transport.Web qualified as Web


spec :: Hspec.Spec
spec = do
  Hspec.describe "HTTP transport registration parity" do
    Hspec.it "applies host, port, and readiness through Application.withTransport identically to Web.attach" do
      (attachHealth, attachReady) <- Task.runOrPanic do
        port <- freeLoopbackPort
        let app =
              Application.new
                |> Web.attach Web.server
                |> Web.withHost "127.0.0.1"
                |> Web.withPort port
        probeHealthAndReady port app

      (withTransportHealth, withTransportReady) <- Task.runOrPanic do
        port <- freeLoopbackPort
        let app =
              Application.new
                |> Application.withTransport Web.server
                |> Web.withHost "127.0.0.1"
                |> Web.withPort port
        probeHealthAndReady port app

      attachHealth.statusCode `Hspec.shouldBe` 200
      attachReady.statusCode `Hspec.shouldBe` 200
      withTransportHealth.statusCode `Hspec.shouldBe` 200
      withTransportReady.statusCode `Hspec.shouldBe` 200

    Hspec.it "fails at startup when Web.withAuth has no registered WebTransport" do
      outcome <- Task.runOrPanic do
        eventStore <- InMemory.new |> Task.mapError toText
        let app =
              Application.new
                |> Web.withAuth @() (\_ -> "https://auth.example.test")
        Application.runWith eventStore app
          |> Task.asResult
          |> Task.finally eventStore.close

      case outcome of
        Ok _ -> Hspec.expectationFailure "Expected startup failure when Web.withAuth has no WebTransport"
        Err err -> Text.contains "WebTransport" err `Hspec.shouldBe` True


probeHealthAndReady :: Int -> Application.Application -> Task Text (Response Bytes, Response Bytes)
probeHealthAndReady port app = do
  eventStore <- InMemory.new |> Task.mapError toText
  let run = AsyncTask.process (Application.runWith eventStore app) \running -> do
        let probe = do
              health <- waitForStatus [fmt|http://127.0.0.1:#{port}/health|] 20 50
              ready <- getRaw [fmt|http://127.0.0.1:#{port}/ready|]
              Task.yield (health, ready)
        outcome <- AsyncTask.race (AsyncTask.waitCatch running) probe
        case outcome of
          AsyncTask.LeftWon result -> Task.throw [fmt|Application stopped early: #{show result}|]
          AsyncTask.RightWon responses -> Task.yield responses
  run |> Task.finally eventStore.close


getRaw :: Text -> Task Text (Response Bytes)
getRaw url =
  Client.request
    |> Client.withUrl url
    |> Client.withTimeout 2
    |> ClientInternal.getRaw
    |> Task.mapError (\problem -> toText (show problem))


waitForStatus :: Text -> Int -> Int -> Task Text (Response Bytes)
waitForStatus url delay attempts = do
  result <- getRaw url |> Task.asResult
  case result of
    Ok response -> Task.yield response
    Err problem ->
      if attempts <= 0
        then Task.throw [fmt|Web listener did not answer #{url}: #{problem}|]
        else do
          AsyncTask.sleep delay
          waitForStatus url delay (attempts - 1)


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
