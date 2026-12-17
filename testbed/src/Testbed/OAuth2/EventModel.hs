-- | Compose OAuth testbed Features and configure its shared runtime.
-- Run 'oauthEventModel' through 'Service.EventModel.Launcher.run'.
module Testbed.OAuth2.EventModel (oauthEventModel) where

import Service.EventStore.Postgres.Application qualified as PostgresApp
import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
import Service.FileUpload.Application qualified as FileUploadApp
import Service.Transport.Web.Application qualified as WebApp
import Service.Application qualified as Application
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Service.Transport.Web qualified as WebTransport
import Testbed.AccountConnection.Feature (accountConnectionFlow)
import Testbed.Config (TestbedConfig)
import Testbed.Erasable.Owned.Feature (ownedErasureFlow)
import Testbed.Erasable.Owned.ReplayGateStore (ReplayGateStoreConfig (..))
import Testbed.GeneratedPdf.Feature (generatedPdfFlow)
import Testbed.Infrastructure (makeFileUploadConfig)
import Testbed.OAuth2.Configuration (makeOAuthPostgresConfig, oauthApiInfo, providerConfig)


oauthEventModel :: Int -> Int -> Bool -> EventModel
oauthEventModel oauthPort fixturePort queueTimeoutMode = EventModel.eventModel do
  EventModel.appName "OAuth2 testbed"
  EventModel.withConfig @TestbedConfig
  EventModel.withCapabilities (PostgresApp.withPostgresEventStore makeOAuthPostgresConfig)
  EventModel.withCapabilities (WebApp.withWebTransport WebTransport.server)
  EventModel.withCapabilities (WebApp.withHost "127.0.0.1")
  EventModel.withCapabilities (WebApp.withPort oauthPort)
  EventModel.withCapabilities (WebApp.withApiInfo @() (\_ -> oauthApiInfo))
  EventModel.withQueryObjectStore ReplayGateStoreConfig
  EventModel.withCapabilities (FileUploadApp.withFileUploadUsing PostgresFileStore.openStateStore makeFileUploadConfig)
  EventModel.withCapabilities (WebApp.withAuth @() (\_ -> [fmt|http://127.0.0.1:#{fixturePort}/oidc|]))
  EventModel.withCapabilities (WebApp.withOAuth2StateKey "OAUTH2_TESTBED_STATE_KEY")
  EventModel.withCapabilities (WebApp.withOAuth2Provider @() (\_ -> providerConfig oauthPort fixturePort))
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
