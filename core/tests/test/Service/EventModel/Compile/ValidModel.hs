-- | Compile the public source-local Feature composition contract.
-- The fixture references the testbed Feature actions without registering runtime workers.
module Service.EventModel.Compile.ValidModel where

import Application qualified
import Core
import Service.Application (Application)
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Testbed.Cart.Feature (cartFlow)
import Testbed.Application qualified as TestbedApplication
import Testbed.Stock.Feature (stockFlow)


valid :: EventModel
valid = EventModel.eventModel do
  EventModel.appName "Compiler fixture"
  EventModel.features do
    cartFlow
    stockFlow


existingApplication :: Text -> Int -> Application
existingApplication host port = case TestbedApplication.application host port |> Application.assemble of
  Err problem -> panic problem
  Ok app -> app
