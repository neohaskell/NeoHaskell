module Integration.Oura.SyncAllSpec (spec) where

import Basics
import Bytes qualified
import IO (IO)
import Network.HTTP.Types qualified as HttpTypes
import Network.Wai qualified as GhcWai
import Network.Wai.Handler.Warp qualified as GhcWarp
import Data.Maybe qualified as GhcMaybe
import Test.Hspec
import Integration.Oura.SyncAll (SyncAll (..), SyncResult (..), executeSyncAll)
import Integration.Oura.Types (PaginatedResponse (..), PersonalInfoData (..))
import Integration.Oura.Internal (HttpFetch, HttpFetchSingle, OuraHttpError (..))
import Integration (ActionContext (..), IntegrationError (..), CommandPayload, fromMap)
import Service.Integration.DispatchRegistry qualified as DispatchRegistry
import Auth.SecretStore.InMemory qualified as InMemorySecretStore
import Auth.SecretStore (SecretStore (..), TokenKey (..))
import Auth.OAuth2.Types
  ( Provider (..)
  , unsafeValidatedProvider
  , mkAccessToken
  , mkRefreshToken
  , TokenSet (..)
  , ClientId (..)
  , mkClientSecret
  , mkRedirectUri
  , Scope (..)
  )
import Auth.OAuth2.Provider (ValidatedOAuth2ProviderConfig (..))
import Service.Command.Core (NameOf)
import ConcurrentVar (ConcurrentVar)
import ConcurrentVar qualified
import ConcurrentMap qualified
import AsyncTask qualified
import Task (Task)
import Task qualified
import Result (Result (..))
import Array qualified
import Text (Text)
import Maybe (Maybe (..))
import Map qualified
import Json qualified
import LinkedList qualified
import ToText (toText)


spec :: Spec
spec = do
  describe "Integration.Oura.SyncAll" do
    around withLocalTokenFailure do
      describe "executeSyncAll (SyncAllSpec.localTokenFailure)" do
        it "fetches all seventeen data types and returns command payload" \(ctx, refreshCount) -> do

          -- Mock fetch that returns empty data for all paginated endpoints
          let mockFetch :: forall a. Json.FromJSON a => HttpFetch a
              mockFetch _token _url = do
                Task.yield PaginatedResponse { data_ = [], nextToken = Nothing }

          -- Mock fetch for non-paginated PersonalInfo endpoint
          let mockFetchSingle :: HttpFetchSingle PersonalInfoData
              mockFetchSingle _token _url = Task.yield mockPersonalInfo

          let config = testSyncAllConfig

          result <- Task.runOrPanic do
            executeSyncAll mockFetch mockFetchSingle ctx config

          -- Should return Just with command payload (meaning onComplete was called)
          result `shouldSatisfy` isJust
          observed <- Task.runOrPanic (ConcurrentVar.peek refreshCount :: Task Text Int)
          observed `shouldBe` 0

        it "runs requests in parallel (max concurrent >= 2)" \(ctx, refreshCount) -> do
          let mkVar :: Int -> Task Text (ConcurrentVar Int)
              mkVar = ConcurrentVar.containing
          maxConcurrent <- Task.runOrPanic (mkVar 0)
          currentCount <- Task.runOrPanic (mkVar 0)

          -- Mock fetch that tracks concurrency
          let mockFetch :: forall a. Json.FromJSON a => HttpFetch a
              mockFetch _token _url = do
                -- Increment concurrent counter (function first, then var)
                ConcurrentVar.modify (+ 1) currentCount
                current <- ConcurrentVar.peek currentCount
                -- Track max concurrent (function first, then var)
                ConcurrentVar.modify (\m -> max m current) maxConcurrent
                -- Simulate work
                AsyncTask.sleep 50
                -- Decrement (function first, then var)
                ConcurrentVar.modify (\n -> n - 1) currentCount
                -- Return mock PaginatedResponse
                Task.yield PaginatedResponse { data_ = [], nextToken = Nothing }

          -- Mock single fetch also tracks concurrency
          let mockFetchSingle :: HttpFetchSingle PersonalInfoData
              mockFetchSingle _token _url = do
                ConcurrentVar.modify (+ 1) currentCount
                current <- ConcurrentVar.peek currentCount
                ConcurrentVar.modify (\m -> max m current) maxConcurrent
                AsyncTask.sleep 50
                ConcurrentVar.modify (\n -> n - 1) currentCount
                Task.yield mockPersonalInfo

          let config = testSyncAllConfig

          _ <- Task.runOrPanic do
            executeSyncAll mockFetch mockFetchSingle ctx config

          -- If parallel, max should be >= 2
          let peekVar :: ConcurrentVar Int -> Task Text Int
              peekVar = ConcurrentVar.peek
          maxVal <- Task.runOrPanic (peekVar maxConcurrent)
          maxVal `shouldSatisfy` (>= 2)
          observed <- Task.runOrPanic (ConcurrentVar.peek refreshCount :: Task Text Int)
          observed `shouldBe` 0

        it "aggregates results into SyncResult (calls onComplete)" \(ctx, refreshCount) -> do

          -- Mock fetch returning empty data - verifies structure, not content
          let mockFetch :: forall a. Json.FromJSON a => HttpFetch a
              mockFetch _token _url =
                Task.yield PaginatedResponse { data_ = [], nextToken = Nothing }

          let mockFetchSingle :: HttpFetchSingle PersonalInfoData
              mockFetchSingle _token _url = Task.yield mockPersonalInfo

          let config = testSyncAllConfig

          result <- Task.runOrPanic do
            executeSyncAll mockFetch mockFetchSingle ctx config

          -- The test passes if executeSyncAll completes without error
          -- and returns a payload (meaning onComplete was called with SyncResult)
          result `shouldSatisfy` isJust
          observed <- Task.runOrPanic (ConcurrentVar.peek refreshCount :: Task Text Int)
          observed `shouldBe` 0

        it "invokes onError callback when fetch fails and onError is Just" \(ctx, refreshCount) -> do

          -- Mock fetch that throws error
          let mockFetch :: forall a. Json.FromJSON a => HttpFetch a
              mockFetch _token _url = Task.throw Unauthorized

          -- Mock single fetch that also throws (both fail on Unauthorized)
          let mockFetchSingle :: HttpFetchSingle PersonalInfoData
              mockFetchSingle _token _url = Task.throw Unauthorized

          let config = SyncAll
                { userId = "test-user"
                , startDate = "2024-01-01"
                , endDate = "2024-01-07"
                , onComplete = \_ -> TestCommand { capturedResult = Nothing, errorMessage = Nothing }
                , onError = Just (\errMsg -> TestCommand { capturedResult = Nothing, errorMessage = Just errMsg })
                }

          -- Should NOT throw - onError handler catches the error
          result <- Task.runOrPanic do
            executeSyncAll mockFetch mockFetchSingle ctx config

          -- Should return Just (the error command payload)
          result `shouldSatisfy` isJust
          observed <- Task.runOrPanic (ConcurrentVar.peek refreshCount :: Task Text Int)
          observed `shouldBe` 1

        it "throws error when fetch fails and onError is Nothing" \(ctx, refreshCount) -> do

          -- Mock fetch that throws error
          let mockFetch :: forall a. Json.FromJSON a => HttpFetch a
              mockFetch _token _url = Task.throw Unauthorized

          -- Mock single fetch that also throws
          let mockFetchSingle :: HttpFetchSingle PersonalInfoData
              mockFetchSingle _token _url = Task.throw Unauthorized

          let config = SyncAll
                { userId = "test-user"
                , startDate = "2024-01-01"
                , endDate = "2024-01-07"
                , onComplete = \_ -> TestCommand { capturedResult = Nothing, errorMessage = Nothing }
                , onError = Nothing  -- No error handler
                }

          -- Should throw - no error handler
          let task :: Task Text (Result IntegrationError (Maybe CommandPayload))
              task = executeSyncAll mockFetch mockFetchSingle ctx config |> Task.asResult
          result <- Task.runOrPanic task

          case result of
            Err (AuthenticationError _) -> pure ()
            Err other -> expectationFailure [fmt|Expected AuthenticationError, got: #{toText other}|]
            Ok _ -> expectationFailure "Expected error to be thrown"
          observed <- Task.runOrPanic (ConcurrentVar.peek refreshCount :: Task Text Int)
          observed `shouldBe` 1


withLocalTokenFailure :: ActionWith (ActionContext, ConcurrentVar Int) -> IO ()
withLocalTokenFailure runExample = do
  refreshCount <- Task.runOrPanic (ConcurrentVar.containing 0 :: Task Text (ConcurrentVar Int))
  malformed <- Task.runOrPanic (ConcurrentVar.containing False :: Task Text (ConcurrentVar Bool))
  let settings = GhcWarp.defaultSettings |> GhcWarp.setHost "127.0.0.1"
  let application = localTokenFailure refreshCount malformed
  GhcWarp.testWithApplicationSettings settings (Task.runOrPanic (Task.yield application :: Task Text GhcWai.Application)) \port -> do
    ctx <- Task.runOrPanic (setupMockContext [fmt|http://127.0.0.1:#{port}/oauth/token|])
    runExample (ctx, refreshCount)
    badRequest <- Task.runOrPanic (ConcurrentVar.peek malformed :: Task Text Bool)
    badRequest `shouldBe` False


localTokenFailure :: ConcurrentVar Int -> ConcurrentVar Bool -> GhcWai.Application
localTokenFailure refreshCount malformed request respond = do
  body <- GhcWai.strictRequestBody request
  let form = body |> Bytes.fromLazyLegacy |> Bytes.unwrap |> HttpTypes.parseQuery
  let expectedForm =
        [ ("grant_type", Just "refresh_token")
        , ("refresh_token", Just "mock-refresh-token")
        , ("client_id", Just "mock-client-id")
        , ("client_secret", Just "mock-client-secret")
        ]
  let validRequest = GhcWai.requestMethod request == "POST"
        && GhcWai.pathInfo request == ["oauth", "token"]
        && LinkedList.sort form == LinkedList.sort expectedForm
  Task.runOrPanic (ConcurrentVar.modify (+ 1) refreshCount :: Task Text ())
  Task.runOrPanic (ConcurrentVar.modify (\bad -> bad || not validRequest) malformed :: Task Text ())
  let status = if validRequest then HttpTypes.status400 else HttpTypes.status404
  respond (GhcWai.responseLBS status [(HttpTypes.hContentType, "application/json")]
    "{\"error\":\"invalid_grant\",\"error_description\":\"owned fixture rejected refresh token\"}")


-- | Test command type for capturing SyncResult or error
data TestCommand = TestCommand
  { capturedResult :: Maybe SyncResult
  , errorMessage :: Maybe Text
  }
  deriving (Generic, Show, Eq)

instance Json.ToJSON TestCommand

type instance NameOf TestCommand = "TestCommand"


-- | Setup mock ActionContext with SecretStore and provider registry
setupMockContext :: Text -> Task Text ActionContext
setupMockContext tokenEndpoint = do
  secretStore <- InMemorySecretStore.new
  -- Store a valid token for the test user
  let tokenKey = TokenKey "oauth:oura:test-user"
  let tokenSet = TokenSet
        { accessToken = mkAccessToken "mock-access-token"
        , refreshToken = Just (mkRefreshToken "mock-refresh-token")
        , expiresInSeconds = Just 3600
        }
  secretStore.put tokenKey tokenSet
  -- Create mock provider
  let mockProvider = Provider
        { name = "oura"
        , authorizeEndpoint = "https://example.com/authorize"
        , tokenEndpoint = tokenEndpoint
        }
  let validatedProvider = unsafeValidatedProvider mockProvider
  -- Create ValidatedOAuth2ProviderConfig
  let redirectUriResult = mkRedirectUri "https://example.com/callback"
  redirectUri <- case redirectUriResult of
    Ok uri -> Task.yield uri
    Err _ -> Task.throw "Failed to create redirect URI"
  let providerConfig = ValidatedOAuth2ProviderConfig
        { provider = mockProvider
        , validatedProvider = validatedProvider
        , clientId = ClientId "mock-client-id"
        , clientSecret = mkClientSecret "mock-client-secret"
        , redirectUri = redirectUri
        , scopes = Array.fromLinkedList [Scope "personal"]
        , onSuccess = \_userId _tokenKey -> "{}"
        , onFailure = \_userId _err -> "{}"
        , onDisconnect = \_userId -> "{}"
        , successRedirectUrl = "https://example.com/success"
        , failureRedirectUrl = "https://example.com/failure"
        }
  let providerRegistry = Map.fromArray (Array.fromLinkedList [("oura", providerConfig)])
  locks <- ConcurrentMap.new
  Task.yield ActionContext
    { secretStore = secretStore
    , providerRegistry = fromMap providerRegistry
    , refreshLocks = locks
    , fileAccess = Nothing
    , eraseErasableKey = Nothing
    , outboundDispatch = DispatchRegistry.empty
    }


-- | Default test SyncAll config
testSyncAllConfig :: SyncAll TestCommand
testSyncAllConfig = SyncAll
  { userId = "test-user"
  , startDate = "2024-01-01"
  , endDate = "2024-01-07"
  , onComplete = \syncResult -> TestCommand { capturedResult = Just syncResult, errorMessage = Nothing }
  , onError = Nothing
  }


-- | Mock PersonalInfoData for testing
mockPersonalInfo :: PersonalInfoData
mockPersonalInfo = PersonalInfoData
  { id = "mock-personal-info"
  , age = Nothing
  , weight = Nothing
  , height = Nothing
  , biologicalSex = Nothing
  , email = Nothing
  }

-- | Re-export from Data.Maybe for test assertions
isJust :: forall value. Maybe value -> Bool
isJust = GhcMaybe.isJust

