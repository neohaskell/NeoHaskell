-- | Assemble the neoctl HTTP service and its placeholder query.
module App (application) where

import Application (Application)
import Application qualified
import Maybe qualified
import Neoctl.Feature qualified as Feature
import Path qualified
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Service.EventStore.Simple (SimpleEventStore (..))
import Transport.Web qualified as Web


appEventModel :: EventModel
appEventModel = EventModel.eventModel do
  EventModel.appName "neoctl"
  EventModel.features Feature.flow


application :: Application
application =
  Application.fromEventModel appEventModel
    |> Application.withEventStore (SimpleEventStore {basePath = Path.fromText ".neo/events" |> Maybe.getOrDie, persistent = False})
    |> Web.attach Web.server
    |> Web.withHost "127.0.0.1"
