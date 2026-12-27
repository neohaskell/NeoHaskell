{-| Contract tests for HTTP transport registration and authentication wiring.
Exercises both 'Service.Application.withTransport' and 'Transport.Web.attach'
against a local OIDC discovery and JWKS server to verify identical auth
enforcement, policy decisions, explicit no-auth operation, and startup failure
when required authentication cannot be applied.
-}
module Service.Transport.Web.AuthRegistrationSpec (spec) where

import Application qualified as ModelApplication
import AsyncTask qualified
import AtomicVar qualified
import Basics
import Bytes (Bytes)
import Bytes qualified
import Control.Lens qualified as Lens
import Crypto.JOSE qualified as JOSE
import Decider qualified
import Http.Client qualified as Client
import Http.Client.Internal qualified as HttpInternal
import Json qualified
import Maybe (Maybe (..))
import Network.HTTP.Types.Header qualified as HttpHeader
import Network.HTTP.Types.Status qualified as HttpStatus
import Network.Socket qualified as GhcSocket
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Prelude qualified
import Result (Result (..))
import Core (ToSchema)
import Service qualified
import Service.AccessControl (AccessError (..), QueryEndpointError (..))
import Service.AccessControl qualified as AccessControl
import Service.Application (Application)
import Service.Application qualified as Application
import Service.Command.Core (Command (..), NameOf, TransportsOf)
import Service.Entity.Core (Entity (..), EntityOf, Event (..), EventOf)
import Service.EventModel qualified as EventModel
import Service.EventStore.Core (EventStore (..))
import Service.EventStore.InMemory qualified as InMemory
import Service.MockTransport qualified as MockTransport
import Service.Transport (Transport (..))
import Service.Transport.Web (WebTransport (..))
import Task (Task)
import Task qualified
import Test
import Test.Auth.Jwt.Core (TestKeys)
import Test.Auth.Jwt.Core qualified as JwtCore
import Text (Text)
import Text qualified
import ToText (toText)
import Transport.Web qualified as Web
import Uuid (Uuid)
import Uuid qualified


data AuthContractEntity = AuthContractEntity
  { entityId :: Uuid
  }
  deriving (Eq, Show, Generic)


instance Json.ToJSON AuthContractEntity
instance Json.FromJSON AuthContractEntity


data AuthContractEvent = AuthContractRecorded Uuid
  deriving (Eq, Show, Generic)


instance Json.ToJSON AuthContractEvent
instance Json.FromJSON AuthContractEvent


instance Event AuthContractEvent where
  getEventEntityIdImpl event = case event of
    AuthContractRecorded uid -> uid


type instance EventOf AuthContractEntity = AuthContractEvent
type instance EntityOf AuthContractEvent = AuthContractEntity
type instance NameOf AuthContractEntity = "AuthContractEntity"


instance Entity AuthContractEntity where
  type EntityIdType AuthContractEntity = Uuid
  initialStateImpl = AuthContractEntity {entityId = Uuid.nil}
  updateImpl event entity = case event of
    AuthContractRecorded uid -> entity {entityId = uid}


data AuthProtectedCmd = AuthProtectedCmd
  { targetId :: Uuid
  }
  deriving (Generic)


instance Json.FromJSON AuthProtectedCmd
instance ToSchema AuthProtectedCmd
type instance EntityOf AuthProtectedCmd = AuthContractEntity
type instance NameOf AuthProtectedCmd = "AuthProtectedCmd"
type instance TransportsOf AuthProtectedCmd = '[WebTransport]


instance Command AuthProtectedCmd where
  type IsMultiTenant AuthProtectedCmd = False
  getEntityIdImpl _ = Nothing
  decideImpl cmd _ _ = Decider.acceptNew [AuthContractRecorded cmd.targetId]
  canExecuteImpl claims = AccessControl.authenticatedAccess claims


data AdminDeleteCmd = AdminDeleteCmd
  { targetId :: Uuid
  }
  deriving (Generic)


instance Json.FromJSON AdminDeleteCmd
instance ToSchema AdminDeleteCmd
type instance EntityOf AdminDeleteCmd = AuthContractEntity
type instance NameOf AdminDeleteCmd = "AdminDeleteCmd"
type instance TransportsOf AdminDeleteCmd = '[WebTransport]


instance Command AdminDeleteCmd where
  type IsMultiTenant AdminDeleteCmd = False
  getEntityIdImpl _ = Nothing
  decideImpl cmd _ _ = Decider.acceptNew [AuthContractRecorded cmd.targetId]
  canExecuteImpl claims = AccessControl.requirePermission "admin:delete" claims


data PublicAccessCmd = PublicAccessCmd
  { targetId :: Uuid
  }
  deriving (Generic)


instance Json.FromJSON PublicAccessCmd
instance ToSchema PublicAccessCmd
type instance EntityOf PublicAccessCmd = AuthContractEntity
type instance NameOf PublicAccessCmd = "PublicAccessCmd"
type instance TransportsOf PublicAccessCmd = '[WebTransport]


instance Command PublicAccessCmd where
  type IsMultiTenant PublicAccessCmd = False
  getEntityIdImpl _ = Nothing
  decideImpl cmd _ _ = Decider.acceptNew [AuthContractRecorded cmd.targetId]
  canExecuteImpl claims = AccessControl.publicAccess claims


data NonWebNamedTransport = NonWebNamedTransport


type instance NameOf NonWebNamedTransport = "WebTransport"


instance Transport NonWebNamedTransport where
  type Request NonWebNamedTransport = Unit
  type Response NonWebNamedTransport = Unit
  type RunnableTransport NonWebNamedTransport = Task Text Unit
  assembleTransport _ = pass
  runTransport _ runnable = runnable
  buildHandler _ _ _ = \_ _ _ -> pass


data OidcFixture = OidcFixture
  { issuerUrl :: Text
  , keys :: TestKeys
  }


spec :: Spec Unit
spec = do
  describe "Web transport registration and authentication contract" do
    describe "Transport.Web.attach with Web.withAuth" do
      it "enforces authentication and command/query policies when configured after attach" \_ -> do
        withOidcFixture \fixture -> do
          freePort <- getFreeLoopbackPort
          let app =
                policyApplication
                  |> Web.attach Web.server
                  |> Web.withHost "127.0.0.1"
                  |> Web.withPort freePort
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
          assertAuthenticatedPolicyContract fixture freePort app

      it "enforces authentication when Web.withAuth is configured before attach" \_ -> do
        withOidcFixture \fixture -> do
          freePort <- getFreeLoopbackPort
          let app =
                policyApplication
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
                  |> Web.withHost "127.0.0.1"
                  |> Web.withPort freePort
                  |> Web.attach Web.server
          assertAuthenticatedPolicyContract fixture freePort app

    describe "Service.Application.withTransport with Web.withAuth" do
      it "enforces authentication when host and port are set on Web.server directly" \_ -> do
        withOidcFixture \fixture -> do
          freePort <- getFreeLoopbackPort
          let app =
                policyApplication
                  |> Application.withTransport (Web.server {host = "127.0.0.1", port = freePort})
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
          assertAuthenticatedPolicyContract fixture freePort app

      it "enforces authentication and command/query policies when configured after withTransport" \_ -> do
        withOidcFixture \fixture -> do
          freePort <- getFreeLoopbackPort
          let app =
                policyApplication
                  |> Application.withTransport Web.server
                  |> Web.withHost "127.0.0.1"
                  |> Web.withPort freePort
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
          assertAuthenticatedPolicyContract fixture freePort app

      it "enforces authentication when Web.withAuth is configured before withTransport" \_ -> do
        withOidcFixture \fixture -> do
          freePort <- getFreeLoopbackPort
          let app =
                policyApplication
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
                  |> Web.withHost "127.0.0.1"
                  |> Web.withPort freePort
                  |> Application.withTransport Web.server
          assertAuthenticatedPolicyContract fixture freePort app

      it "enforces authentication when assembled from an EventModel with Application.withTransport" \_ -> do
        withOidcFixture \fixture -> do
          freePort <- getFreeLoopbackPort
          let model = EventModel.eventModel do
                EventModel.appName "AuthContractModel"
                EventModel.features do
                  EventModel.feature "AuthContract" do
                    EventModel.chapter "Policies" do
                      EventModel.slice "Protected" do
                        EventModel.entity (EventModel.command @AuthProtectedCmd pass)
                      EventModel.slice "Admin" do
                        EventModel.entity (EventModel.command @AdminDeleteCmd pass)
                      EventModel.slice "Public" do
                        EventModel.entity (EventModel.command @PublicAccessCmd pass)
          let assembled =
                ModelApplication.fromEventModel model
                  |> ModelApplication.withTransport Web.server
                  |> Web.withHost "127.0.0.1"
                  |> Web.withPort freePort
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
                  |> ModelApplication.assemble
          case assembled of
            Err problem -> fail [fmt|unexpected EventModel error: #{problem}|]
            Ok runtimeApp -> do
              let appWithQuery = runtimeApp |> Application.withQueryEndpoint "ProtectedProbe" protectedQueryHandler
              assertAuthenticatedPolicyContract fixture freePort appWithQuery

    describe "explicitly unauthenticated mode (no Web.withAuth)" do
      it "serves commands without tokens when registered with Web.attach" \_ -> do
        freePort <- getFreeLoopbackPort
        let app =
              policyApplication
                |> Web.attach Web.server
                |> Web.withHost "127.0.0.1"
                |> Web.withPort freePort
        assertUnauthenticatedContract freePort app

      it "serves commands without tokens when registered with Application.withTransport" \_ -> do
        freePort <- getFreeLoopbackPort
        let app =
              policyApplication
                |> Application.withTransport (Web.server {host = "127.0.0.1", port = freePort})
        assertUnauthenticatedContract freePort app

    describe "startup fails when required authentication cannot be applied" do
      it "fails at startup when Web.withAuth is configured without any WebTransport" \_ -> do
        withOidcFixture \fixture -> do
          eventStore <- InMemory.new |> Task.mapError toText
          let app =
                Application.new
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
          result <- Application.runWith eventStore app |> Task.asResult |> Task.finally eventStore.close
          case result of
            Ok _ -> fail "Expected startup failure when Web.withAuth has no WebTransport"
            Err err -> err |> shouldSatisfy (Text.contains "WebTransport")

      it "fails at startup when Web.withAuth is configured with only a non-Web transport" \_ -> do
        withOidcFixture \fixture -> do
          eventStore <- InMemory.new |> Task.mapError toText
          let app =
                Application.new
                  |> Application.withTransport MockTransport.server
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
          result <- Application.runWith eventStore app |> Task.asResult |> Task.finally eventStore.close
          case result of
            Ok _ -> fail "Expected startup failure when Web.withAuth has only MockTransport"
            Err err -> err |> shouldSatisfy (Text.contains "WebTransport")

      it "fails at startup when another transport claims the WebTransport name" \_ -> do
        withOidcFixture \fixture -> do
          eventStore <- InMemory.new |> Task.mapError toText
          let app =
                Application.new
                  |> Application.withTransport NonWebNamedTransport
                  |> Web.withAuth @() (\_ -> fixture.issuerUrl)
          result <- Application.runWith eventStore app |> Task.asResult |> Task.finally eventStore.close
          case result of
            Ok _ -> fail "Expected startup failure when non-WebTransport claims WebTransport name"
            Err err -> err |> shouldSatisfy (Text.contains "WebTransport")

      it "fails at startup when OIDC discovery fails with Application.withTransport" \_ -> do
        unreachablePort <- getFreeLoopbackPort
        eventStore <- InMemory.new |> Task.mapError toText
        let app =
              policyApplication
                |> Application.withTransport Web.server
                |> Web.withHost "127.0.0.1"
                |> Web.withAuth @() (\_ -> [fmt|http://127.0.0.1:#{unreachablePort}|])
        result <- Application.runWith eventStore app |> Task.asResult |> Task.finally eventStore.close
        case result of
          Ok _ -> fail "Expected startup failure when OIDC discovery cannot succeed"
          Err err -> err |> shouldSatisfy (Text.contains "Auth discovery failed")


policyApplication :: Application
policyApplication = do
  let authService =
        Service.new
          |> Service.command @AuthProtectedCmd
          |> Service.command @AdminDeleteCmd
          |> Service.command @PublicAccessCmd
  Application.new
    |> Application.withService authService
    |> Application.withQueryEndpoint "ProtectedProbe" protectedQueryHandler


protectedQueryHandler :: Maybe claims -> Maybe expr -> page -> Task QueryEndpointError Text
protectedQueryHandler maybeClaims _ _ =
  case maybeClaims of
    Nothing -> Task.throw (AuthorizationError Unauthenticated)
    Just _ -> Task.yield "{\"ok\":true}"


assertAuthenticatedPolicyContract :: OidcFixture -> Int -> Application -> Task Text Unit
assertAuthenticatedPolicyContract fixture port app = do
  userToken <- JwtCore.signTokenWithClaims fixture.keys "user-1" fixture.issuerUrl Nothing [] Nothing
  adminToken <- JwtCore.signTokenWithClaims fixture.keys "admin-1" fixture.issuerUrl Nothing ["admin:delete"] Nothing
  let invalidToken = JwtCore.makeMalformedToken
  withRunningApplication app port do
    noTokenProtected <- postFreshCommand port "auth-protected-cmd" Nothing
    noTokenProtected.statusCode |> shouldBe 401

    badTokenProtected <- postFreshCommand port "auth-protected-cmd" (Just invalidToken)
    badTokenProtected.statusCode |> shouldBe 401

    userProtected <- postFreshCommand port "auth-protected-cmd" (Just userToken)
    userProtected.statusCode |> shouldBe 200

    noTokenAdmin <- postFreshCommand port "admin-delete-cmd" Nothing
    noTokenAdmin.statusCode |> shouldBe 401

    userAdmin <- postFreshCommand port "admin-delete-cmd" (Just userToken)
    userAdmin.statusCode |> shouldBe 403

    adminAllowed <- postFreshCommand port "admin-delete-cmd" (Just adminToken)
    adminAllowed.statusCode |> shouldBe 200

    noTokenPublic <- postFreshCommand port "public-access-cmd" Nothing
    noTokenPublic.statusCode |> shouldBe 200

    noTokenQuery <- getEndpoint port "/queries/protected-probe" Nothing
    noTokenQuery.statusCode |> shouldBe 401

    authedQuery <- getEndpoint port "/queries/protected-probe" (Just userToken)
    authedQuery.statusCode |> shouldBe 200


assertUnauthenticatedContract :: Int -> Application -> Task Text Unit
assertUnauthenticatedContract port app =
  withRunningApplication app port do
    defaultCmd <- postFreshCommand port "auth-protected-cmd" Nothing
    defaultCmd.statusCode |> shouldBe 200

    adminCmd <- postFreshCommand port "admin-delete-cmd" Nothing
    adminCmd.statusCode |> shouldBe 200

    publicCmd <- postFreshCommand port "public-access-cmd" Nothing
    publicCmd.statusCode |> shouldBe 200

    readyResponse <- getEndpoint port "/ready" Nothing
    readyResponse.statusCode |> shouldBe 200


postFreshCommand :: Int -> Text -> Maybe Text -> Task Text (Client.Response Bytes)
postFreshCommand port commandName maybeToken = do
  targetId <- Uuid.generate
  let idText = Uuid.toText targetId
  postCommand port commandName maybeToken [fmt|{"targetId":"#{idText}"}|]


withRunningApplication :: Application -> Int -> Task Text Unit -> Task Text Unit
withRunningApplication app port probe = do
  eventStore <- InMemory.new |> Task.mapError toText
  let run = AsyncTask.process (Application.runWith eventStore app) \running -> do
        let execute = do
              waitForHealth port 50
              probe
        outcome <- AsyncTask.race (AsyncTask.waitCatch running) execute
        case outcome of
          AsyncTask.LeftWon result -> Task.throw [fmt|Application exited before probe finished: #{show result}|]
          AsyncTask.RightWon _ -> pass
  run |> Task.finally eventStore.close


withOidcFixture :: (OidcFixture -> Task Text value) -> Task Text value
withOidcFixture action = do
  keys <- JwtCore.testKeys
  let publicKey = case Lens.view JOSE.asPublicKey keys.es256Key of
        Just key -> key
        Nothing -> keys.es256Key
  let jwksBytes = Json.encodeText (JOSE.JWKSet [publicKey]) |> Text.toBytes |> Bytes.toLazyLegacy
  portVar <- AtomicVar.containing (0 :: Int)
  Task.fromIOResult do
    let oidcApp request respond = do
          oidcPort <- Task.runNoErrors (AtomicVar.peek portVar)
          let issuer = [fmt|http://127.0.0.1:#{oidcPort}|] :: Text
          let discoveryBytes =
                Json.object
                  [ "issuer" Json..= issuer
                  , "jwks_uri" Json..= ([fmt|#{issuer}/.well-known/jwks.json|] :: Text)
                  ]
                  |> Json.encodeText
                  |> Text.toBytes
                  |> Bytes.toLazyLegacy
          case Wai.pathInfo request of
            [".well-known", "openid-configuration"] ->
              respond (Wai.responseLBS HttpStatus.status200 [(HttpHeader.hContentType, "application/json")] discoveryBytes)
            [".well-known", "jwks.json"] ->
              respond (Wai.responseLBS HttpStatus.status200 [(HttpHeader.hContentType, "application/json")] jwksBytes)
            _ ->
              respond (Wai.responseLBS HttpStatus.status404 [] "")
    Warp.testWithApplication (Prelude.pure oidcApp) \oidcPort -> do
      Task.runNoErrors (AtomicVar.set oidcPort portVar)
      let issuerUrl = [fmt|http://127.0.0.1:#{oidcPort}|]
      Task.runResult (action OidcFixture {issuerUrl, keys})


postCommand :: Int -> Text -> Maybe Text -> Text -> Task Text (Client.Response Bytes)
postCommand port commandName maybeToken bodyText = do
  let baseRequest =
        Client.request
          |> Client.withUrl [fmt|http://127.0.0.1:#{port}/commands/#{commandName}|]
          |> Client.addHeader "Content-Type" "application/json"
          |> Client.withTimeout 5
  let request = case maybeToken of
        Nothing -> baseRequest
        Just token -> baseRequest |> Client.addHeader "Authorization" [fmt|Bearer #{token}|]
  HttpInternal.sendRaw Client.Post request (Text.toBytes bodyText)
    |> Task.mapError (\err -> [fmt|POST /commands/#{commandName} failed: #{show err}|])


getEndpoint :: Int -> Text -> Maybe Text -> Task Text (Client.Response Bytes)
getEndpoint port path maybeToken = do
  let baseRequest =
        Client.request
          |> Client.withUrl [fmt|http://127.0.0.1:#{port}#{path}|]
          |> Client.withTimeout 5
  let request = case maybeToken of
        Nothing -> baseRequest
        Just token -> baseRequest |> Client.addHeader "Authorization" [fmt|Bearer #{token}|]
  HttpInternal.getRaw request
    |> Task.mapError (\err -> [fmt|GET #{path} failed: #{show err}|])


waitForHealth :: Int -> Int -> Task Text Unit
waitForHealth port attemptsLeft = do
  result <- getEndpoint port "/health" Nothing |> Task.asResult
  case result of
    Ok response ->
      Task.unless (response.statusCode == 200) do
        let code = response.statusCode
        retryHealth port attemptsLeft [fmt|unexpected status #{code}|]
    Err err -> retryHealth port attemptsLeft err


retryHealth :: Int -> Int -> Text -> Task Text Unit
retryHealth port attemptsLeft reason =
  if attemptsLeft <= 0
    then Task.throw [fmt|Web server on port #{port} did not become healthy: #{reason}|]
    else do
      AsyncTask.sleep 20 |> Task.ignoreError
      waitForHealth port (attemptsLeft - 1)


getFreeLoopbackPort :: Task Text Int
getFreeLoopbackPort =
  Task.withCancellationDeferred \restore -> do
    let address = GhcSocket.tupleToHostAddress (127, 0, 0, 1)
    socket <- Task.fromIO (GhcSocket.socket GhcSocket.AF_INET GhcSocket.Stream GhcSocket.defaultProtocol)
    let reserve = do
          Task.fromIO (GhcSocket.bind socket (GhcSocket.SockAddrInet 0 address))
          port <- Task.fromIO (GhcSocket.socketPort socket)
          Task.yield (fromIntegral port)
    restore reserve |> Task.finally (Task.fromIO (GhcSocket.close socket))
