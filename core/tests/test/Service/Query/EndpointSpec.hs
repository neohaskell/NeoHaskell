module Service.Query.EndpointSpec where

import Array qualified
import Auth.Claims (UserClaims (..))
import ConcurrentVar qualified
import Core
import Json qualified
import Map qualified
import Service.AccessControl (AccessError (..), QueryEndpointError)
import Service.AccessControl qualified as AccessControl
import Service.Query.Core qualified
import Service.Query.Endpoint qualified as Endpoint
import Service.Query.Pagination (QueryPageRequest (..), QueryPageResponse (..), absoluteMaxLimit)
import Service.QueryObjectStore.Core (Error (..), QueryObjectStore (..))
import Service.QueryObjectStore.InMemory qualified as InMemoryStore
import Task qualified
import Test
import ToText qualified
import Uuid qualified


-- | Test query type - public access
data TestQuery = TestQuery
  { id :: Uuid,
    name :: Text,
    value :: Int
  }
  deriving (Eq, Show, Generic)


instance Json.ToJSON TestQuery


instance Json.FromJSON TestQuery


-- | Query instance for testing - public access
instance Service.Query.Core.Query TestQuery where
  canAccessImpl _ = Nothing
  canViewImpl _ _ = Nothing


-- | Test query type - requires authentication
data AuthenticatedQuery = AuthenticatedQuery
  { authQueryId :: Uuid,
    authQueryOwnerId :: Text,
    authQueryData :: Text
  }
  deriving (Eq, Show, Generic)


instance Json.ToJSON AuthenticatedQuery


instance Json.FromJSON AuthenticatedQuery


-- | Query instance - requires user to be logged in
instance Service.Query.Core.Query AuthenticatedQuery where
  canAccessImpl user = case user of
    Nothing -> Just Unauthenticated
    Just _ -> Nothing
  canViewImpl _ _ = Nothing


-- | Test query type - owner-only access
data OwnerOnlyQuery = OwnerOnlyQuery
  { ownerQueryId :: Uuid,
    ownerId :: Text,
    ownerQueryData :: Text
  }
  deriving (Eq, Show, Generic)


instance Json.ToJSON OwnerOnlyQuery


instance Json.FromJSON OwnerOnlyQuery


-- | Query instance - filters results to owner only
instance Service.Query.Core.Query OwnerOnlyQuery where
  canAccessImpl user = case user of
    Nothing -> Just Unauthenticated
    Just _ -> Nothing
  canViewImpl user query = case user of
    Nothing -> Just Unauthenticated
    Just claims ->
      if claims.sub == query.ownerId
        then Nothing
        else Just Forbidden


-- | Test query type - requires specific permission
data PermissionQuery = PermissionQuery
  { permQueryId :: Uuid,
    permQueryData :: Text
  }
  deriving (Eq, Show, Generic)


instance Json.ToJSON PermissionQuery


instance Json.FromJSON PermissionQuery


-- | Query instance - requires "admin:read" permission
instance Service.Query.Core.Query PermissionQuery where
  canAccessImpl user = case user of
    Nothing -> Just Unauthenticated
    Just claims ->
      if claims.permissions |> Array.contains "admin:read"
        then Nothing
        else Just (InsufficientPermissions ["admin:read"])
  canViewImpl _ _ = Nothing


-- | Helper to create test user claims
testUser :: Text -> Array Text -> UserClaims
testUser userId permissions =
  UserClaims
    { sub = userId,
      email = Nothing,
      name = Nothing,
      permissions = permissions,
      tenantId = Nothing,
      rawClaims = Map.empty
    }


-- | Default page request for tests (large enough to not affect existing tests)
defaultPageRequest :: QueryPageRequest
defaultPageRequest = QueryPageRequest { limit = absoluteMaxLimit, offset = 0 }


spec :: Spec Unit
spec = do
  describe "Service.Query.Endpoint" do
    describe "createQueryEndpoint" do
      it "returns empty response when no queries exist" \_ -> do
        store <- InMemoryStore.new |> Task.mapError toText

        result <- Endpoint.createQueryEndpoint @TestQuery store Nothing Nothing defaultPageRequest |> Task.mapError endpointErrorToText

        let decoded = Json.decodeText @(QueryPageResponse TestQuery) result
        case decoded of
          Ok response -> do
            Array.length response.items |> shouldBe 0
            response.total |> shouldBe 0
            response.hasMore |> shouldBe False
          Err _err -> fail "Failed to decode result"

      it "returns JSON array with single query" \_ -> do
        store <- InMemoryStore.new |> Task.mapError toText
        queryId <- Uuid.generate

        let query = TestQuery {id = queryId, name = "test", value = 42}
        store.atomicUpdate queryId (\_ -> Just query)
          |> Task.mapError errorToText

        result <- Endpoint.createQueryEndpoint @TestQuery store Nothing Nothing defaultPageRequest |> Task.mapError endpointErrorToText

        -- Result should be a paginated response containing the query
        let decoded = Json.decodeText @(QueryPageResponse TestQuery) result
        case decoded of
          Ok response -> do
            Array.length response.items |> shouldBe 1
            let firstQuery = response.items |> Array.get 0
            case firstQuery of
              Just q -> q.name |> shouldBe "test"
              Nothing -> fail "Expected query not found"
          Err _err -> fail "Failed to decode result"

      it "returns response with multiple queries" \_ -> do
        store <- InMemoryStore.new |> Task.mapError toText
        id1 <- Uuid.generate
        id2 <- Uuid.generate
        id3 <- Uuid.generate

        let query1 = TestQuery {id = id1, name = "first", value = 1}
        let query2 = TestQuery {id = id2, name = "second", value = 2}
        let query3 = TestQuery {id = id3, name = "third", value = 3}

        store.atomicUpdate id1 (\_ -> Just query1) |> Task.mapError errorToText
        store.atomicUpdate id2 (\_ -> Just query2) |> Task.mapError errorToText
        store.atomicUpdate id3 (\_ -> Just query3) |> Task.mapError errorToText

        result <- Endpoint.createQueryEndpoint @TestQuery store Nothing Nothing defaultPageRequest |> Task.mapError endpointErrorToText

        let decoded = Json.decodeText @(QueryPageResponse TestQuery) result
        case decoded of
          Ok response -> Array.length response.items |> shouldBe 3
          Err _err -> fail "Failed to decode result"

      it "returns valid JSON that can be parsed" \_ -> do
        store <- InMemoryStore.new |> Task.mapError toText
        queryId <- Uuid.generate

        let query = TestQuery {id = queryId, name = "parsable", value = 100}
        store.atomicUpdate queryId (\_ -> Just query)
          |> Task.mapError errorToText

        result <- Endpoint.createQueryEndpoint @TestQuery store Nothing Nothing defaultPageRequest |> Task.mapError endpointErrorToText

        -- Verify the result is valid JSON by parsing it
        let parsed = Json.decodeText @Json.Value result
        case parsed of
          Ok _ -> pass
          Err _err -> fail "Result is not valid JSON"

    describe "createQueryByIdEndpoint" do
      it "loads the requested UUID and returns the row as a root object" \_ -> do
        store <- InMemoryStore.new @TestQuery |> Task.mapError toText
        requestedId <- Uuid.generate
        otherId <- Uuid.generate
        let requestedQuery = TestQuery {id = requestedId, name = "requested", value = 42}
        let otherQuery = TestQuery {id = otherId, name = "other", value = 17}
        store.atomicUpdate requestedId (\_ -> Just requestedQuery) |> Task.mapError errorToText
        store.atomicUpdate otherId (\_ -> Just otherQuery) |> Task.mapError errorToText
        lookupIds <- ConcurrentVar.containing (Array.empty :: Array Uuid)
        let keyedStore = store
              { get = \queryId -> do
                  lookupIds |> ConcurrentVar.modify (Array.push queryId)
                  store.get queryId
              , getAll = Task.throw (Service.QueryObjectStore.Core.StorageError "collection scan must not run")
              }
        responseText <-
          Endpoint.createQueryByIdEndpoint @TestQuery keyedStore Nothing requestedId
            |> Task.mapError endpointErrorToText
        observedIds <- lookupIds |> ConcurrentVar.peek
        observedIds |> shouldBe (Array.fromLinkedList [requestedId])
        case Json.decodeText @TestQuery responseText of
          Ok response -> do
            response.id |> shouldBe requestedId
            response.name |> shouldBe "requested"
            response.value |> shouldBe 42
          Err _ -> fail "Expected the keyed response to decode as one query object"

      it "checks query access before looking up a UUID" \_ -> do
        store <- InMemoryStore.new @AuthenticatedQuery |> Task.mapError toText
        requestedId <- Uuid.generate
        lookupIds <- ConcurrentVar.containing (Array.empty :: Array Uuid)
        let guardedStore = store
              { get = \queryId -> do
                  lookupIds |> ConcurrentVar.modify (Array.push queryId)
                  Task.throw (Service.QueryObjectStore.Core.StorageError "lookup must not run")
              }
        result <- Endpoint.createQueryByIdEndpoint @AuthenticatedQuery guardedStore Nothing requestedId |> Task.asResult
        observedIds <- lookupIds |> ConcurrentVar.peek
        observedIds |> shouldBe Array.empty
        result |> shouldBe (Err (AccessControl.AuthorizationError Unauthenticated))

      it "uses the same not-found outcome for missing and row-denied objects" \_ -> do
        store <- InMemoryStore.new @OwnerOnlyQuery |> Task.mapError toText
        storedId <- Uuid.generate
        missingId <- Uuid.generate
        let query = OwnerOnlyQuery {ownerQueryId = storedId, ownerId = "user-1", ownerQueryData = "private"}
        store.atomicUpdate storedId (\_ -> Just query) |> Task.mapError errorToText
        renderCalls <- ConcurrentVar.containing (0 :: Int)
        let renderProtected value = do
              renderCalls |> ConcurrentVar.modify (\count -> count + 1)
              Task.yield value
        let handler userClaims queryId = Endpoint.createQueryByIdEndpointWithProtection renderProtected store userClaims queryId
        let user = testUser "user-2" []
        deniedResult <- handler (Just user) storedId |> Task.asResult
        missingResult <- handler (Just user) missingId |> Task.asResult
        deniedResult |> shouldBe (Err AccessControl.QueryNotFound)
        missingResult |> shouldBe (Err AccessControl.QueryNotFound)
        observedRenderCalls <- renderCalls |> ConcurrentVar.peek
        observedRenderCalls |> shouldBe 0


    describe "authorization" do
      describe "Unauthenticated error (401)" do
        it "returns Unauthenticated when query requires auth and no user provided" \_ -> do
          store <- InMemoryStore.new @AuthenticatedQuery |> Task.mapError toText
          queryId <- Uuid.generate

          let query = AuthenticatedQuery {authQueryId = queryId, authQueryOwnerId = "user-1", authQueryData = "test"}
          store.atomicUpdate queryId (\_ -> Just query) |> Task.mapError errorToText

          result <- Endpoint.createQueryEndpoint @AuthenticatedQuery store Nothing Nothing defaultPageRequest |> Task.asResult

          case result of
            Err (AccessControl.AuthorizationError Unauthenticated) -> pass
            Err other -> fail [fmt|Expected Unauthenticated, got: #{ToText.toText other}|]
            Ok _ -> fail "Expected Unauthenticated error, but query succeeded"

      describe "Forbidden error (403)" do
        it "filters out queries user doesn't own" \_ -> do
          store <- InMemoryStore.new @OwnerOnlyQuery |> Task.mapError toText
          id1 <- Uuid.generate
          id2 <- Uuid.generate

          -- Create two queries with different owners
          let query1 = OwnerOnlyQuery {ownerQueryId = id1, ownerId = "user-1", ownerQueryData = "owned"}
          let query2 = OwnerOnlyQuery {ownerQueryId = id2, ownerId = "user-2", ownerQueryData = "not-owned"}
          store.atomicUpdate id1 (\_ -> Just query1) |> Task.mapError errorToText
          store.atomicUpdate id2 (\_ -> Just query2) |> Task.mapError errorToText

          -- User-1 should only see their own query
          let user1 = testUser "user-1" []
          result <- Endpoint.createQueryEndpoint @OwnerOnlyQuery store (Just user1) Nothing defaultPageRequest |> Task.mapError endpointErrorToText

          let decoded = Json.decodeText @(QueryPageResponse OwnerOnlyQuery) result
          case decoded of
            Ok response -> do
              Array.length response.items |> shouldBe 1
              case response.items |> Array.get 0 of
                Just q -> q.ownerId |> shouldBe "user-1"
                Nothing -> fail "Expected query not found"
            Err _err -> fail "Failed to decode result"

        it "returns empty items when user owns nothing" \_ -> do
          store <- InMemoryStore.new @OwnerOnlyQuery |> Task.mapError toText
          queryId <- Uuid.generate

          let query = OwnerOnlyQuery {ownerQueryId = queryId, ownerId = "user-1", ownerQueryData = "test"}
          store.atomicUpdate queryId (\_ -> Just query) |> Task.mapError errorToText

          -- User-2 owns nothing, should see empty array
          let user2 = testUser "user-2" []
          result <- Endpoint.createQueryEndpoint @OwnerOnlyQuery store (Just user2) Nothing defaultPageRequest |> Task.mapError endpointErrorToText

          let decoded = Json.decodeText @(QueryPageResponse OwnerOnlyQuery) result
          case decoded of
            Ok response -> Array.length response.items |> shouldBe 0
            Err _err -> fail "Failed to decode result"

      describe "InsufficientPermissions error (403)" do
        it "returns InsufficientPermissions when user lacks required permission" \_ -> do
          store <- InMemoryStore.new @PermissionQuery |> Task.mapError toText
          queryId <- Uuid.generate

          let query = PermissionQuery {permQueryId = queryId, permQueryData = "test"}
          store.atomicUpdate queryId (\_ -> Just query) |> Task.mapError errorToText

          -- User without admin:read permission
          let userWithoutPerm = testUser "user-1" ["other:permission"]
          result <- Endpoint.createQueryEndpoint @PermissionQuery store (Just userWithoutPerm) Nothing defaultPageRequest |> Task.asResult

          case result of
            Err (AccessControl.AuthorizationError (InsufficientPermissions perms)) -> do
              perms |> shouldBe ["admin:read"]
            Err other -> fail [fmt|Expected InsufficientPermissions, got: #{ToText.toText other}|]
            Ok _ -> fail "Expected InsufficientPermissions error, but query succeeded"

        it "succeeds when user has required permission" \_ -> do
          store <- InMemoryStore.new @PermissionQuery |> Task.mapError toText
          queryId <- Uuid.generate

          let query = PermissionQuery {permQueryId = queryId, permQueryData = "test"}
          store.atomicUpdate queryId (\_ -> Just query) |> Task.mapError errorToText

          -- User with admin:read permission
          let adminUser = testUser "admin-1" ["admin:read"]
          result <- Endpoint.createQueryEndpoint @PermissionQuery store (Just adminUser) Nothing defaultPageRequest |> Task.mapError endpointErrorToText

          let decoded = Json.decodeText @(QueryPageResponse PermissionQuery) result
          case decoded of
            Ok response -> Array.length response.items |> shouldBe 1
            Err _err -> fail "Failed to decode result"

      describe "two-phase authorization" do
        it "canAccess runs before data fetch, canView filters after" \_ -> do
          store <- InMemoryStore.new @OwnerOnlyQuery |> Task.mapError toText
          id1 <- Uuid.generate
          id2 <- Uuid.generate
          id3 <- Uuid.generate

          -- Create multiple queries with different owners
          let query1 = OwnerOnlyQuery {ownerQueryId = id1, ownerId = "user-1", ownerQueryData = "data1"}
          let query2 = OwnerOnlyQuery {ownerQueryId = id2, ownerId = "user-1", ownerQueryData = "data2"}
          let query3 = OwnerOnlyQuery {ownerQueryId = id3, ownerId = "user-2", ownerQueryData = "data3"}
          store.atomicUpdate id1 (\_ -> Just query1) |> Task.mapError errorToText
          store.atomicUpdate id2 (\_ -> Just query2) |> Task.mapError errorToText
          store.atomicUpdate id3 (\_ -> Just query3) |> Task.mapError errorToText

          -- User-1 passes canAccess (authenticated), canView filters to their data
          let user1 = testUser "user-1" []
          result <- Endpoint.createQueryEndpoint @OwnerOnlyQuery store (Just user1) Nothing defaultPageRequest |> Task.mapError endpointErrorToText

          let decoded = Json.decodeText @(QueryPageResponse OwnerOnlyQuery) result
          case decoded of
            Ok response -> do
              -- User-1 should see their 2 queries, not user-2's
              Array.length response.items |> shouldBe 2
              response.total |> shouldBe 2
              -- Check no queries belong to other users (using any with negation)
              let hasOtherOwner = response.items |> Array.any (\q -> q.ownerId != "user-1")
              hasOtherOwner |> shouldBe False
            Err _err -> fail "Failed to decode result"
          page <- Endpoint.createQueryEndpoint @OwnerOnlyQuery store (Just user1) Nothing (QueryPageRequest {limit = 1, offset = 0}) |> Task.mapError endpointErrorToText
          nextPage <- Endpoint.createQueryEndpoint @OwnerOnlyQuery store (Just user1) Nothing (QueryPageRequest {limit = 1, offset = 1}) |> Task.mapError endpointErrorToText
          case (Json.decodeText @(QueryPageResponse OwnerOnlyQuery) page, Json.decodeText @(QueryPageResponse OwnerOnlyQuery) nextPage) of
            (Ok firstPage, Ok secondPage) -> do
              Array.length firstPage.items |> shouldBe 1
              firstPage.items |> Array.any (\item -> item.ownerId != "user-1") |> shouldBe False
              firstPage.total |> shouldBe 2
              firstPage.hasMore |> shouldBe True
              firstPage.effectiveLimit |> shouldBe 1
              Array.length secondPage.items |> shouldBe 1
              secondPage.items |> shouldNotBe firstPage.items
              secondPage.items |> Array.any (\item -> item.ownerId != "user-1") |> shouldBe False
              secondPage.total |> shouldBe 2
              secondPage.hasMore |> shouldBe False
              secondPage.effectiveLimit |> shouldBe 1
            _ -> fail "Failed to decode owner pages"


-- | Convert QueryObjectStore Error to Text.
errorToText :: Service.QueryObjectStore.Core.Error -> Text
errorToText err = case err of
  Service.QueryObjectStore.Core.StorageError msg -> msg
  SerializationError msg -> msg


-- | Convert QueryEndpointError to Text for tests.
endpointErrorToText :: QueryEndpointError -> Text
endpointErrorToText err = case err of
  AccessControl.AuthorizationError authErr -> ToText.toText authErr
  AccessControl.QueryNotFound -> "Query object not found"
  AccessControl.QueryRebuilding -> "Query rebuilding"
  AccessControl.QueryFailed reason -> reason
  AccessControl.StorageError msg -> msg
