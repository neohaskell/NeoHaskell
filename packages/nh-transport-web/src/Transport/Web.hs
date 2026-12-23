-- | Register an HTTP server with 'attach' or 'Service.Application.withTransport'.
-- Configure its address, health checks and authentication before or after registration.
module Transport.Web (
  WebTransport (..),
  server,
  CorsConfig (..),
  TrustedProxyAddress,
  trustedProxyAddressFromText,
  WebSettings (..),
  OAuth2Setup (..),
  ApiInfo (..),
  defaultApiInfo,
  settings,
  attach,
  withHost,
  withPort,
  withPortFromConfig,
  withApiInfo,
  withCors,
  withHealthCheck,
  withoutHealthCheck,
  useReadinessEndpoint,
  withAuth,
  withAuthOverrides,
  hasAuth,
  withOAuth2Provider,
  withOAuth2StateKey,
) where

import Array qualified
import Auth.Config (AuthOverrides)
import Auth.Config qualified
import Auth.OAuth2.Provider (OAuth2ProviderConfig)
import Basics
import Data.Typeable (Typeable)
import Maybe (Maybe (..))
import Maybe qualified
import Service.Application (Application, CapabilityTarget)
import Service.Application qualified as Application
import Service.Application.Capability qualified as Capability
import Service.Application.Types (ApiInfo (..), defaultApiInfo)
import Service.Transport.Web (
  ConfiguredPort (..),
  CorsConfig (..),
  OAuth2Setup (..),
  TrustedProxyAddress,
  WebSettings (..),
  WebTransport (..),
  defaultReadiness,
  defaultSettings,
  normalizeHealthPath,
  server,
  trustedProxyAddressFromText,
  webCapability,
 )
import Text (Text)


settings :: Application -> WebSettings
settings app =
  Application.capabilitySettings app |> Maybe.withDefault defaultSettings


configure :: (CapabilityTarget target) => (WebSettings -> WebSettings) -> target -> target
configure update app =
  Application.withCapability webCapability (\existing -> update (Maybe.withDefault defaultSettings existing)) app


-- | Register the HTTP server through the shared transport registration path.
attach :: (CapabilityTarget target) => WebTransport -> target -> target
attach transport app =
  Application.withTransport transport app


-- | Override the server's own host after validating the interface syntax.
withHost :: (CapabilityTarget target) => Text -> target -> target
withHost host app =
  configure (\current -> current {bindHost = Just host}) app


-- | Override the server's own port with a value between 1 and 65535.
withPort :: (CapabilityTarget target) => Int -> target -> target
withPort port app =
  configure (\current -> current {bindPort = Just port, portFromConfig = Nothing}) app


withPortFromConfig :: (Typeable config, CapabilityTarget target) => (config -> Int) -> target -> target
withPortFromConfig select app =
  configure (\current -> current {bindPort = Nothing, portFromConfig = Just (ConfiguredPort select)}) app


withApiInfo :: (Typeable config, CapabilityTarget target) => (config -> ApiInfo) -> target -> target
withApiInfo select app =
  configure (\current -> current {metadata = Just (Capability.configValue select)}) app


withCors :: (Typeable config, CapabilityTarget target) => (config -> CorsConfig) -> target -> target
withCors select app =
  configure (\current -> current {cors = Just (Capability.configValue select)}) app


withHealthCheck :: (Typeable config, CapabilityTarget target) => (config -> Text) -> target -> target
withHealthCheck select app =
  configure (\current -> current {health = Just (Capability.configValue (\config -> normalizeHealthPath (select config)))}) app


withoutHealthCheck :: (CapabilityTarget target) => target -> target
withoutHealthCheck app =
  configure (\current -> current {health = Nothing}) app


useReadinessEndpoint :: (CapabilityTarget target) => target -> target
useReadinessEndpoint app =
  configure (\current -> current {readiness = Just defaultReadiness}) app


withAuth :: (Typeable config, CapabilityTarget target) => (config -> Text) -> target -> target
withAuth serverUrl app =
  withAuthOverrides serverUrl Auth.Config.defaultOverrides app


withAuthOverrides :: (Typeable config, CapabilityTarget target) => (config -> Text) -> AuthOverrides -> target -> target
withAuthOverrides serverUrl overrides app =
  configure (\current -> current {auth = Just (Capability.configValue serverUrl, overrides)}) app


hasAuth :: Application -> Bool
hasAuth app = (settings app).auth |> Maybe.map (always True) |> Maybe.withDefault False


withOAuth2StateKey :: (CapabilityTarget target) => Text -> target -> target
withOAuth2StateKey envVarName app =
  configure (\current -> do
    let providers = case current.oauth2Setup of
          Just existing -> existing.providers
          Nothing -> Array.empty
    current {oauth2Setup = Just OAuth2Setup {hmacKeyEnvVar = envVarName, providers}}) app


withOAuth2Provider :: (Typeable config, CapabilityTarget target) => (config -> OAuth2ProviderConfig) -> target -> target
withOAuth2Provider select app =
  configure (\current ->
    case current.oauth2Setup of
      Nothing -> panic "withOAuth2Provider requires withOAuth2StateKey to be called first"
      Just oauth -> current {oauth2Setup = Just oauth {providers = oauth.providers |> Array.push (Capability.configValue select)}}) app
