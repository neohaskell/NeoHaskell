-- | Compose OAuth testbed Features and configure its shared runtime.
-- Run 'oauthEventModel' through 'Service.EventModel.Launcher.run'.
module Testbed.OAuth2.EventModel (oauthEventModel) where

import Service.EventStore.Postgres qualified as Postgres
import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
import FileUpload qualified
import Service.Application qualified as Application
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Testbed.AccountConnection.Feature (accountConnectionFlow)
import Testbed.Config (TestbedConfig)
import Testbed.Erasable.Owned.Feature (ownedErasureFlow)
import Testbed.Erasable.Owned.ReplayGateStore (ReplayGateStoreConfig (..))
import Testbed.GeneratedPdf.Feature (generatedPdfFlow)
import Testbed.Infrastructure (makeFileUploadConfig)
import Testbed.OAuth2.Configuration (makeOAuthPostgresConfig, oauthApiInfo, providerConfig)
import Transport.Web qualified as Web


oauthEventModel :: Int -> Int -> Bool -> EventModel
oauthEventModel oauthPort fixturePort queueTimeoutMode = EventModel.eventModel do
  EventModel.appName "OAuth2 testbed"
  EventModel.withConfig @TestbedConfig
  EventModel.withCapabilities (Postgres.attach makeOAuthPostgresConfig)
  EventModel.withCapabilities (Web.attach Web.server)
  EventModel.withCapabilities (Web.withHost "127.0.0.1")
  EventModel.withCapabilities (Web.withPort oauthPort)
  EventModel.withCapabilities (Web.withApiInfo @() (\_ -> oauthApiInfo))
  EventModel.withQueryObjectStore ReplayGateStoreConfig
  EventModel.withCapabilities (FileUpload.attachUsing PostgresFileStore.openStateStore makeFileUploadConfig)
  EventModel.withCapabilities (Web.withAuth @() (\_ -> [fmt|http://127.0.0.1:#{fixturePort}/oidc|]))
  EventModel.withCapabilities (Web.withOAuth2StateKey "OAUTH2_TESTBED_STATE_KEY")
  EventModel.withCapabilities (Web.withOAuth2Provider @() (\_ -> providerConfig oauthPort fixturePort))
  configureDispatcher queueTimeoutMode
  EventModel.features do
    accountConnectionFlow
    ownedErasureFlow
    generatedPdfFlow


configureDispatcher :: Bool -> EventModel.EventModelAction
configureDispatcher True =
  EventModel.withDispatcherConfig @()
    (\_ -> Application.defaultConfig {Application.workerChannelCapacity = 1, Application.channelWriteTimeoutMs = 250})
configureDispatcher False = pass
