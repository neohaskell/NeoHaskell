-- | Assemble the OAuth2 testbed with its local identity fixture and stores.
module Testbed.OAuth2.Application (oauthApplication) where

import Application (Application)
import Application qualified
import FileUpload qualified
import Service.Application qualified as RuntimeApplication
import Service.EventStore.Postgres qualified as Postgres
import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
import Testbed.Config (TestbedConfig)
import Testbed.Erasable.Owned.ReplayGateStore (ReplayGateStoreConfig (..))
import Testbed.Infrastructure (makeFileUploadConfig)
import Testbed.OAuth2.Configuration (makeOAuthPostgresConfig, oauthApiInfo, providerConfig)
import Testbed.OAuth2.EventModel (oauthEventModel)
import Transport.Web qualified as Web


oauthApplication :: Int -> Int -> Bool -> Application
oauthApplication oauthPort fixturePort queueTimeoutMode =
  Application.fromEventModel oauthEventModel
    |> Application.withConfig @TestbedConfig
    |> Postgres.attach makeOAuthPostgresConfig
    |> Web.attach Web.server
    |> Web.withHost "127.0.0.1"
    |> Web.withPort oauthPort
    |> Web.withApiInfo @() (\_ -> oauthApiInfo)
    |> Application.withQueryObjectStore ReplayGateStoreConfig
    |> FileUpload.attachUsing PostgresFileStore.openStateStore makeFileUploadConfig
    |> Web.withAuth @() (\_ -> [fmt|http://127.0.0.1:#{fixturePort}/oidc|])
    |> Web.withOAuth2StateKey "OAUTH2_TESTBED_STATE_KEY"
    |> Web.withOAuth2Provider @() (\_ -> providerConfig oauthPort fixturePort)
    |> configureDispatcher queueTimeoutMode


configureDispatcher :: Bool -> Application -> Application
configureDispatcher queueTimeoutMode app =
  if queueTimeoutMode
    then app
      |> Application.withDispatcherConfig @()
        (\_ -> RuntimeApplication.defaultConfig {RuntimeApplication.workerChannelCapacity = 1, RuntimeApplication.channelWriteTimeoutMs = 250})
    else app
