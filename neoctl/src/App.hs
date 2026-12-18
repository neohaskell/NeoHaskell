{-| Assemble the neoctl HTTP service and its placeholder query.
The launcher builds the model from 'appSettings'.
-}
module App (appSettings) where

import Maybe qualified
import Neoctl.Feature qualified as Feature
import Path qualified
import Service.EventModel qualified as EventModel
import Service.EventStore.Simple (SimpleEventStore (..))
import Transport.Web qualified as Web


appSettings :: EventModel.EventModelAction
appSettings = do
  EventModel.appName "neoctl"
  EventModel.withEventStore @() (\_ -> SimpleEventStore {basePath = Path.fromText ".neo/events" |> Maybe.getOrDie, persistent = False})
  EventModel.withCapabilities (Web.attach Web.server)
  EventModel.withCapabilities (Web.withHost "127.0.0.1")
  EventModel.features Feature.flow
