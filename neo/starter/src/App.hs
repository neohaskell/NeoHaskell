module App (appEventModel) where

import Service.Transport.Web.Application qualified as WebApp
import Service.EventModel.Authoring
import Service.Transport.Web qualified as WebTransport
import Starter.Config (StarterConfig (..))
import Starter.Counter.Feature (counterFlow)


appEventModel :: EventModel
appEventModel = eventModel do
  appName "Counter"
  withConfig @StarterConfig
  withCapabilities (WebApp.withPortFromConfig @StarterConfig (.httpPort))
  withEventStore inMemory
  WebApp.withTransport WebTransport.server
  features do
    counterFlow
