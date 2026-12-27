-- | OpenID Connect Discovery and JWKS fetching.
-- This module handles fetching configuration from OAuth providers.
--
-- SECURITY: All URLs are validated to require HTTPS and block SSRF vectors.
-- Optional domain allowlist restricts IdPs to specific trusted domains.
module Auth.Discovery (
  -- * Discovery
  discoverConfig,
  fetchJwks,
  -- * Types
  DiscoveryDocument (..),
) where

import Array (Array)
import Array qualified
import Auth.Config (AuthConfig (..), AuthOverrides (..), defaultAllowedAlgorithms, mkAuthConfig)
import Auth.Error (DiscoveryError (..))
import Auth.UrlValidation (ValidationError (..))
import Auth.UrlValidation qualified as UrlValidation
import Basics
import Crypto.JOSE qualified as JOSE
import Log qualified
import Http.Client qualified as HttpClient
import Json qualified
import Maybe (Maybe (..))
import Maybe qualified
import Network.URI qualified as URI
import Result (Result (..))
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified


-- | OpenID Connect Discovery document structure.
-- We only parse the fields we need.
data DiscoveryDocument = DiscoveryDocument
  { issuer :: Text,
    jwks_uri :: Text
  }
  deriving (Generic, Show)


instance Json.FromJSON DiscoveryDocument


instance Json.ToJSON DiscoveryDocument


-- | Discover auth configuration from an OAuth provider's base URL.
-- Fetches the OpenID Connect discovery document and JWKS keys.
--
-- SECURITY: Validates that authServerUrl uses HTTPS and is not a private IP.
--
-- Example:
-- @
-- config <- discoverConfig "https://auth.example.com" defaultOverrides
-- @
discoverConfig ::
  Text ->
  AuthOverrides ->
  Task DiscoveryError AuthConfig
discoverConfig authServerUrl overrides = do
  Log.debug [fmt|Discovering auth config|]
    |> Task.ignoreError
  -- SECURITY: Validate the auth server URL
  let discoveryUrl = [fmt|#{authServerUrl}/.well-known/openid-configuration|]
  validatedDiscoveryUrl <- validateUrlOrThrow discoveryUrl
  validateAllowlistOrThrow validatedDiscoveryUrl overrides.allowedIdpDomains

  -- Fetch discovery document
  discovery <- fetchDiscoveryDocumentOrThrow validatedDiscoveryUrl

  -- SECURITY: Validate the JWKS URI from discovery document
  validatedJwksUri <- validateUrlOrThrow discovery.jwks_uri
  validateAllowlistOrThrow validatedJwksUri overrides.allowedIdpDomains

  -- Build config with discovered values + overrides
  Log.info "Auth config discovered successfully"
    |> Task.ignoreError
  Task.yield (buildAuthConfig discovery validatedJwksUri overrides)


-- | Validate URL or throw a DiscoveryError.
-- SECURITY: Uses DNS resolution to check that hostnames don't resolve to private IPs.
-- This prevents SSRF attacks via DNS rebinding where attacker's domain points to internal IPs.
validateUrlOrThrow :: Text -> Task DiscoveryError Text
validateUrlOrThrow url = do
  result <- UrlValidation.validateSecureUrlWithDns url
  case result of
    Err validationErr -> Task.throw (mapValidationError validationErr)
    Ok validated -> Task.yield validated


-- | Validate against domain allowlist or throw a DiscoveryError.
validateAllowlistOrThrow :: Text -> Maybe (Array Text) -> Task DiscoveryError Unit
validateAllowlistOrThrow url allowlist =
  case validateDomainAllowlist url allowlist of
    Err err -> Task.throw err
    Ok () -> Task.yield ()


-- | Fetch discovery document or throw a DiscoveryError.
fetchDiscoveryDocumentOrThrow :: Text -> Task DiscoveryError DiscoveryDocument
fetchDiscoveryDocumentOrThrow url = do
  result <- fetchDiscoveryDocument url
  case result of
    Err err -> Task.throw err
    Ok doc -> Task.yield doc


-- | Build AuthConfig from discovery document and overrides.
-- Uses mkAuthConfig to precompute allowedAlgorithmsSet for O(1) lookups.
buildAuthConfig :: DiscoveryDocument -> Text -> AuthOverrides -> AuthConfig
buildAuthConfig discovery validatedJwksUri overrides = do
  let algs = overrides.allowedAlgorithms |> Maybe.withDefault defaultAllowedAlgorithms
  mkAuthConfig
    discovery.issuer
    validatedJwksUri
    overrides.audience
    (overrides.permissionsClaim |> Maybe.withDefault "permissions")
    overrides.tenantIdClaim
    (overrides.clockSkewSeconds |> Maybe.withDefault 60)
    900
    60
    86400
    algs
    Array.empty


-- | Map URL validation errors to discovery errors.
mapValidationError :: ValidationError -> DiscoveryError
mapValidationError err =
  case err of
    NotHttps url -> UrlValidationFailed [fmt|URL must use HTTPS: #{url}|]
    PrivateIpBlocked url -> UrlValidationFailed [fmt|URL points to private/loopback IP (SSRF blocked): #{url}|]
    MalformedUrl url -> UrlValidationFailed [fmt|Malformed URL: #{url}|]
    MissingHostname url -> UrlValidationFailed [fmt|URL missing hostname: #{url}|]
    DnsResolutionBlocked url privateIp -> UrlValidationFailed [fmt|DNS resolution blocked - #{url} resolves to private IP: #{privateIp}|]
    DnsResolutionFailed url errMsg -> UrlValidationFailed [fmt|DNS resolution failed for #{url}: #{errMsg}|]
    DnsResolutionTimeout url -> UrlValidationFailed [fmt|DNS resolution timed out for #{url}|]
    SingleLabelHostname url -> UrlValidationFailed [fmt|Single-label hostname not allowed (FQDN required): #{url}|]


-- | Fetch the OpenID Connect discovery document
-- SECURITY: 30 second timeout to prevent indefinite hangs
fetchDiscoveryDocument ::
  Text ->
  Task err (Result DiscoveryError DiscoveryDocument)
fetchDiscoveryDocument url = do
  result <-
    HttpClient.request
      |> HttpClient.withUrl url
      |> HttpClient.withTimeout 30 -- 30 second timeout
      |> HttpClient.get @DiscoveryDocument
      |> Task.map (\response -> Ok response.body)
      |> Task.recover (\httpErr -> do
        let msg = case httpErr of
                    HttpClient.Error m -> m
                    HttpClient.InvalidUrl _u -> "Invalid URL"
                    HttpClient.ResponseTooLarge limitBytes -> [fmt|Response exceeded size limit of #{limitBytes} bytes|]
        Log.warn [fmt|Discovery document fetch failed: #{msg}|]
          |> Task.ignoreError
        Task.yield (Err (DiscoveryFetchFailed msg)))

  Task.yield result


-- | Fetch JWKS from the given URI and extract keys.
-- Returns an array of JWKs that can be used for token validation.
--
-- SECURITY: Validates that jwksUri uses HTTPS and is not a private IP.
-- Uses DNS resolution to prevent SSRF via DNS rebinding attacks.
-- SECURITY: 30 second timeout to prevent indefinite hangs
fetchJwks ::
  Text ->
  Task err (Result DiscoveryError (Array JOSE.JWK))
fetchJwks jwksUri = do
  Log.debug "Fetching JWKS"
    |> Task.ignoreError
  -- SECURITY: Defense-in-depth validation with DNS resolution
  -- Re-validates on every fetch to prevent DNS rebinding TOCTOU attacks
  validationResult <- UrlValidation.validateSecureUrlWithDns jwksUri
  case validationResult of
    Err validationErr -> Task.yield (Err (mapValidationError validationErr))
    Ok validatedUri -> do
      result <-
        HttpClient.request
          |> HttpClient.withUrl validatedUri
          |> HttpClient.withTimeout 30 -- 30 second timeout
          |> HttpClient.get @JOSE.JWKSet
          |> Task.map (\response -> extractJwkSetKeys response.body |> Array.fromLinkedList |> Ok)
          |> Task.recover (\httpErr -> do
              let msg = case httpErr of
                            HttpClient.Error m -> m
                            HttpClient.InvalidUrl _u -> "Invalid URL"
                            HttpClient.ResponseTooLarge limitBytes -> [fmt|Response exceeded size limit of #{limitBytes} bytes|]
              Task.yield (Err (JwksFetchFailed msg)))

      case result of
        Ok _ -> Log.debug "JWKS fetched successfully" |> Task.ignoreError
        Err (JwksFetchFailed msg) -> Log.warn [fmt|JWKS fetch failed: #{msg}|] |> Task.ignoreError
        Err _ -> Log.warn "JWKS fetch failed" |> Task.ignoreError
      Task.yield result


-- | Extract keys from JWKSet.
-- JWKSet is a newtype, we need to pattern match to get the list.
extractJwkSetKeys :: JOSE.JWKSet -> [JOSE.JWK]
extractJwkSetKeys (JOSE.JWKSet keys) = keys


-- | Validate URL against domain allowlist.
-- If allowlist is Nothing, all domains are allowed (default behavior).
-- If allowlist is Just [], no domains are allowed (fail-closed).
-- Otherwise, the URL's domain must match one of the allowlisted domains.
-- Comparison is case-insensitive (domains are normalized to lowercase).
validateDomainAllowlist :: Text -> Maybe (Array Text) -> Result DiscoveryError ()
validateDomainAllowlist url maybeAllowlist =
  case maybeAllowlist of
    Nothing -> Ok () -- No allowlist = all domains allowed
    Just allowlist ->
      case extractDomain url of
        Nothing -> Err (UrlValidationFailed [fmt|Cannot extract domain from URL: #{url}|])
        Just domain -> do
          let domainLower = Text.toLower domain
          let isAllowed = Array.any (\allowed -> Text.toLower allowed == domainLower) allowlist
          if isAllowed
            then Ok ()
            else Err (UrlValidationFailed [fmt|Domain not in allowlist: #{domain}|])


-- | Extract domain (hostname) from URL.
-- Returns the hostname normalized to lowercase for consistent comparison.
extractDomain :: Text -> Maybe Text
extractDomain url = do
  let urlString = Text.toLinkedList url
  case URI.parseURI urlString of
    Nothing -> Nothing
    Just uri ->
      case URI.uriAuthority uri of
        Nothing -> Nothing
        Just auth -> Just (URI.uriRegName auth |> Text.fromLinkedList |> Text.toLower)
