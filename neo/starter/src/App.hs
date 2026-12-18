module App (appEventModel, application) where

import Application (Application)
import Application qualified
import Service.EventModel.Authoring
import Starter.Config (StarterConfig (..))
import Starter.Counter.Feature (counterFlow)
import Transport.Web qualified as Web


appEventModel :: EventModel
appEventModel = eventModel do
  appName "Counter"
  features do
    counterFlow


application :: Application
application =
  Application.fromEventModel appEventModel
    |> Application.withConfig @StarterConfig
    |> Web.withPortFromConfig @StarterConfig (.httpPort)
    |> Application.withEventStore Application.inMemory
    |> Web.attach Web.server
