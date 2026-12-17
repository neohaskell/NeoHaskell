{-| Assemble the neoctl HTTP service and its placeholder query.
The launcher builds the model from 'appSettings'.
-}
module App (appSettings) where

import Maybe qualified
import Neoctl.Feature qualified as Feature
import Path qualified
import Service.EventModel qualified as EventModel
import Service.Transport.Web qualified as WebTransport
import Service.Transport.Web.Application qualified as WebApp
import Service.EventStore.Simple (SimpleEventStore (..))


appSettings :: EventModel.EventModelAction
appSettings = do
  EventModel.appName "neoctl"
  EventModel.withEventStore @() (\_ -> SimpleEventStore {basePath = Path.fromText ".neo/events" |> Maybe.getOrDie, persistent = False})
  WebApp.withTransport WebTransport.server
  EventModel.withCapabilities (WebApp.withHost "127.0.0.1")
  EventModel.features Feature.flow
