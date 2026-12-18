module App (appEventModel) where

import Service.EventModel.Authoring
import Starter.Config (StarterConfig (..))
import Starter.Counter.Feature (counterFlow)
import Transport.Web qualified as Web


appEventModel :: EventModel
appEventModel = eventModel do
  appName "Counter"
  withConfig @StarterConfig
  withCapabilities (Web.withPortFromConfig @StarterConfig (.httpPort))
  withEventStore inMemory
  withCapabilities (Web.attach Web.server)
  features do
    counterFlow
