module Http.ClientSpec where

import Core
import Http.Client (Error (..), secureTlsSupportedVersions)
import Http.Client qualified as Client
import Network.TLS qualified as TLS
import Task qualified
import Test
import Text qualified
import Http.Client.Internal qualified as HttpInternal
import Data.ByteString.Char8 qualified as Char8

-- WAI/Warp for mock server
import qualified Control.Concurrent as GhcConcurrent
import qualified Data.ByteString.Lazy as ByteStringLazy
import qualified Network.HTTP.Types as HttpTypes
import qualified Network.Socket as GhcSocket
import qualified Network.Wai as GhcWai
import qualified Network.Wai.Handler.Warp as GhcWarp
import qualified Network.TLS as GhcTLS
import qualified Data.List as GhcList


spec :: Spec Unit
spec = do
  describe "Http.Client" do
    describe "Error Handling (security/reliability)" do
      -- CRITICAL: HTTP operations must never crash the process.
      -- Network failures, invalid URLs, and server errors should
      -- return typed errors, not throw exceptions.

      describe "get" do
        it "returns Error for invalid URL (does not crash)" \_ -> do
          let req = Client.request |> Client.withUrl "not-a-valid-url"
          result <- Client.get @() req |> Task.asResult
          case result of
            Err (Error _msg) -> Task.yield () -- Expected: typed error
            Err (InvalidUrl _) -> fail "Unexpected InvalidUrl from Http.get"
            Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.get"
            Ok _ -> fail "Expected error for invalid URL"

        it "returns Error for unreachable host (does not crash)" \_ -> do
          -- Use a definitely-unreachable address
          let req =
                Client.request
                  |> Client.withUrl "http://localhost:59999/nonexistent"
                  |> Client.withTimeout 1
          result <- Client.get @() req |> Task.asResult
          case result of
            Err (Error _msg) -> Task.yield () -- Expected: typed error
            Err (InvalidUrl _) -> fail "Unexpected InvalidUrl from Http.get"
            Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.get"
            Ok _ -> fail "Expected error for unreachable host"

      describe "post" do
        it "returns Error for invalid URL (does not crash)" \_ -> do
          let req = Client.request |> Client.withUrl "invalid://url"
          result <- Client.post @() req () |> Task.asResult
          case result of
            Err (Error _msg) -> Task.yield ()
            Err (InvalidUrl _) -> fail "Unexpected InvalidUrl from Http.post"
            Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.post"
            Ok _ -> fail "Expected error for invalid URL"

      describe "postForm" do
        it "returns Error for invalid URL (does not crash)" \_ -> do
          let req = Client.request |> Client.withUrl "://missing-scheme"
          result <- Client.postForm @() req [] |> Task.asResult
          case result of
            Err (Error _msg) -> Task.yield ()
            Err (InvalidUrl _) -> fail "Unexpected InvalidUrl from Http.postForm"
            Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.postForm"
            Ok _ -> fail "Expected error for invalid URL"

        it "returns Error for connection refused (does not crash)" \_ -> do
          let req =
                Client.request
                  |> Client.withUrl "http://127.0.0.1:59998/oauth/token"
                  |> Client.withTimeout 1
          result <- Client.postForm @() req [("grant_type", "test")] |> Task.asResult
          case result of
            Err (Error _msg) -> Task.yield ()
            Err (InvalidUrl _) -> fail "Unexpected InvalidUrl from Http.postForm"
            Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.postForm"
            Ok _ -> fail "Expected error for connection refused"

    describe "Default Timeout (reliability)" do
      -- Production safety: HTTP requests should have a default timeout
      -- to prevent indefinite hangs under load

      it "request has default timeout (not infinite)" \_ -> do
        -- The default request should have a reasonable timeout set
        -- This is verified by checking the timeout field
        let req = Client.request
        -- Default timeout should be set (10 seconds)
        req.timeoutSeconds |> shouldBe (Just 10)

    -- NOTE: Performance requirement - no Console.log in hot path
    -- At 50k req/s, logging every request is a throughput killer.
    -- This is verified by code review, not runtime test.
    -- The Http.Client module should have NO Console.log calls.

    describe "Error Sanitization (security)" do
      -- CRITICAL: Error messages must not leak sensitive data
      -- HTTP exceptions can include request body (which may contain secrets)

      it "error messages do not contain request details" \_ -> do
        -- When a request fails, the error message should be sanitized
        -- to prevent leaking sensitive request body/headers
        let req =
              Client.request
                |> Client.withUrl "http://localhost:59997/test"
                |> Client.withTimeout 1
        result <- Client.postForm @() req [("client_secret", "super-secret-value")] |> Task.asResult
        case result of
          Err (Error msg) -> do
            -- The error message should NOT contain the secret
            msg |> shouldSatisfy (\t -> not (Text.contains "super-secret-value" t))
            -- Should contain useful info (host/category)
            msg |> shouldSatisfy (\t -> Text.contains "localhost" t)
          Err (InvalidUrl _) -> fail "Unexpected InvalidUrl from Http.postForm"
          Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.postForm"
          Ok _ -> fail "Expected error"

    -- NOTE: getRaw is NOT exported from Http.Client (compile-time guarantee).
    -- Callers must use Http.Client.Internal to access getRaw for trusted/localhost callers.

    describe "getSecure" do
      it "secure TLS manager allows TLS 1.3 and TLS 1.2 only" \_ -> do
        Client.secureTlsSupportedVersions |> shouldBe [TLS.TLS13, TLS.TLS12]

      it "pre-check rejects oversized Content-Length before body read" \_ -> do
        let headers = [(HttpTypes.hContentLength, Char8.pack "1024")]
        Client.checkContentLengthHeaderLimit (Just 128) headers |> shouldBe (Just 128)

      it "pre-check skips when Content-Length header is missing" \_ -> do
        let headers = [(HttpTypes.hContentType, Char8.pack "application/json")]
        Client.checkContentLengthHeaderLimit (Just 128) headers |> shouldBe Nothing

      it "pre-check skips when Content-Length header is invalid" \_ -> do
        let headers = [(HttpTypes.hContentLength, Char8.pack "not-a-number")]
        Client.checkContentLengthHeaderLimit (Just 128) headers |> shouldBe Nothing

      it "pre-check skips when Content-Length header is negative" \_ -> do
        let headers = [(HttpTypes.hContentLength, Char8.pack "-5")]
        Client.checkContentLengthHeaderLimit (Just 128) headers |> shouldBe Nothing

      it "pre-check skips when maxResponseBytes is Nothing" \_ -> do
        let headers = [(HttpTypes.hContentLength, Char8.pack "999999")]
        Client.checkContentLengthHeaderLimit Nothing headers |> shouldBe Nothing

      it "rejects http:// URL with InvalidUrl error" \_ -> do
        let req = Client.request |> Client.withUrl "http://example.com"
        result <- Client.getSecure req |> Task.asResult
        case result of
          Err (InvalidUrl _sanitized) -> Task.yield ()
          Err (Error _) -> fail "Expected InvalidUrl error, not generic Error"
          Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.getSecure"
          Ok _ -> fail "Expected error for http:// URL"

      it "rejects HTTP:// URL (uppercase not recognized as https://)" \_ -> do
        -- Text.startsWith is case-sensitive; 'HTTP://' does not start with 'https://'
        let req = Client.request |> Client.withUrl "HTTP://example.com"
        result <- Client.getSecure req |> Task.asResult
        case result of
          Err (InvalidUrl _) -> Task.yield ()
          Err (Error _) -> fail "Expected InvalidUrl error, not generic Error"
          Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.getSecure"
          Ok _ -> fail "Expected error for uppercase HTTP:// URL"

      it "error message strips query parameters (sanitizeUrlText applied)" \_ -> do
        let req = Client.request |> Client.withUrl "http://example.com/path?secret=super-secret-token&other=value"
        result <- Client.getSecure req |> Task.asResult
        case result of
          Err (InvalidUrl sanitized) ->
            -- SECURITY: Query params must be stripped to prevent secret leakage in logs
            sanitized |> shouldSatisfy (\u -> not (Text.contains "super-secret-token" u))
          Err (Error _) -> fail "Expected InvalidUrl error, not generic Error"
          Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.getSecure"
          Ok _ -> fail "Expected error for http:// URL"

      it "https:// URL passes scheme check (does not return InvalidUrl)" \_ -> do
        -- https:// passes the scheme guard; connection failure expected but NOT InvalidUrl
        let req =
              Client.request
                |> Client.withUrl "https://localhost:59996/neohaskell-test-nonexistent"
                |> Client.withTimeout 1
        result <- Client.getSecure req |> Task.asResult
        case result of
          Err (InvalidUrl _) -> fail "https:// URLs must NOT be rejected with InvalidUrl"
          Err (Error _) -> Task.yield () -- Connection error expected
          Err (ResponseTooLarge _) -> fail "Unexpected ResponseTooLarge from Http.getSecure"
          Ok _ -> Task.yield () -- OK if something is running on port 59996

    describe "TLS Enforcement (security)" do
      -- CRITICAL: getSecure must enforce TLS 1.2+ to prevent protocol downgrade attacks.
      -- The secureTlsSupportedVersions list defines the allowed TLS versions.
      -- tls >= 2.0 removed TLS 1.0/1.1 from the library, but we enforce explicitly
      -- for defense-in-depth and to document the security intent.

      it "secureTlsSupportedVersions allows only TLS 1.3 and TLS 1.2" \_ -> do
        secureTlsSupportedVersions |> shouldBe [GhcTLS.TLS13, GhcTLS.TLS12]

      it "secureTlsSupportedVersions has exactly 2 entries (no accidental additions)" \_ -> do
        let count = GhcList.length secureTlsSupportedVersions
        count |> shouldBe 2

      it "secureTlsSupportedVersions prefers TLS 1.3 (listed first)" \_ -> do
        -- TLS 1.3 should be preferred over 1.2 (order matters for negotiation)
        case secureTlsSupportedVersions of
          (first : _) -> first |> shouldBe GhcTLS.TLS13
          [] -> fail "secureTlsSupportedVersions must not be empty"

    describe "Response Size Limits (security)" do
      -- CRITICAL: Unbounded response sizes enable OOM attacks.
      -- Malicious servers can send arbitrary data to exhaust memory.
      -- Enforce limits before processing.

      it "default request has 10MB size limit" \_ -> do
        let req = Client.request
        req.maxResponseBytes |> shouldBe (Just (10 * 1024 * 1024))

      it "withMaxResponseSize sets maxResponseBytes field" \_ -> do
        let req = Client.request |> Client.withMaxResponseSize 512
        req.maxResponseBytes |> shouldBe (Just 512)

      it "withMaxResponseSize 1 causes ResponseTooLarge for any real response" \_ -> do
        testPort <- getFreePort
        serverThread <- GhcConcurrent.forkIO (GhcWarp.run testPort mockSmallResponseApp) |> Task.fromIO
        GhcConcurrent.threadDelay 50000 |> Task.fromIO
        let runTest = do
              result <-
                Client.request
                  |> Client.withUrl [fmt|http://localhost:#{testPort}/test|]
                  |> Client.withMaxResponseSize 1
                  |> HttpInternal.getRaw
                  |> Task.asResult
              case result of
                Err (ResponseTooLarge limit) -> limit |> shouldBe 1
                Err _ -> fail "Expected ResponseTooLarge error"
                Ok _ -> fail "Expected ResponseTooLarge error but got Ok"
        let cleanup = GhcConcurrent.killThread serverThread |> Task.fromIO
        runTest |> Task.finally cleanup

      it "ResponseTooLarge error contains the configured limit" \_ -> do
        testPort <- getFreePort
        serverThread <- GhcConcurrent.forkIO (GhcWarp.run testPort mockSmallResponseApp) |> Task.fromIO
        GhcConcurrent.threadDelay 50000 |> Task.fromIO
        let runTest = do
              result <-
                Client.request
                  |> Client.withUrl [fmt|http://localhost:#{testPort}/test|]
                  |> Client.withMaxResponseSize 5
                  |> HttpInternal.getRaw
                  |> Task.asResult
              case result of
                Err (ResponseTooLarge limit) -> limit |> shouldBe 5
                Err _ -> fail "Expected ResponseTooLarge, got different error"
                Ok _ -> fail "Expected ResponseTooLarge error but got Ok"
        let cleanup = GhcConcurrent.killThread serverThread |> Task.fromIO
        runTest |> Task.finally cleanup

      it "default 10MB limit allows normal responses through" \_ -> do
        testPort <- getFreePort
        serverThread <- GhcConcurrent.forkIO (GhcWarp.run testPort mockSmallResponseApp) |> Task.fromIO
        GhcConcurrent.threadDelay 50000 |> Task.fromIO
        let runTest = do
              result <-
                Client.request
                  |> Client.withUrl [fmt|http://localhost:#{testPort}/test|]
                  |> HttpInternal.getRaw
                  |> Task.asResult
              case result of
                Ok _ -> Task.yield ()
                Err _ -> fail "Expected Ok response under 10MB limit"
        let cleanup = GhcConcurrent.killThread serverThread |> Task.fromIO
        runTest |> Task.finally cleanup


-- ============================================================================
-- Test Helpers
-- ============================================================================

getFreePort :: Task _ Int
getFreePort = do
  Task.fromIO do
    let hints = GhcSocket.defaultHints { GhcSocket.addrSocketType = GhcSocket.Stream }
    addrInfos <- GhcSocket.getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
    case addrInfos of
      [] -> pure 19901
      (addr : _) -> do
        sock <- GhcSocket.openSocket addr
        GhcSocket.bind sock (GhcSocket.addrAddress addr)
        port <- GhcSocket.socketPort sock
        GhcSocket.close sock
        pure (fromIntegral port)


-- ============================================================================
-- Mock Applications
-- ============================================================================

-- | Mock app that returns a small JSON response (used for size limit tests)
mockSmallResponseApp :: GhcWai.Application
mockSmallResponseApp _request respond = do
  let responseBody = ByteStringLazy.fromStrict "{\"status\":\"ok\"}"
  respond
    ( GhcWai.responseLBS
        HttpTypes.status200
        [(HttpTypes.hContentType, "application/json")]
        responseBody
    )
