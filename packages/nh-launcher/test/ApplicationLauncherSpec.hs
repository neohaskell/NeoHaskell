-- | Verify that the application launcher reports an invalid model before opening resources.
module ApplicationLauncherSpec (spec) where

import Application qualified
import Application.Launcher qualified as Launcher
import ConcurrentVar qualified
import Foundation.Prelude
import Service.EventModel qualified as EventModel
import Service.EventStore (EventStoreConfig (..))
import Task qualified
import Test.Hspec qualified as Hspec


newtype ObservedStore = ObservedStore (ConcurrentVar Bool)


instance EventStoreConfig ObservedStore where
  createEventStore config =
    case config of
      ObservedStore opened -> do
        _ <- ConcurrentVar.swap True opened
        Task.throw "The invalid application opened its event store"


spec :: Hspec.Spec
spec = do
  Hspec.it "reports a missing model name before opening the event store" do
    (result, opened) <- Task.runNoErrors do
      storeOpened <- ConcurrentVar.containing False
      let model = EventModel.eventModel pass
      result <- Application.fromEventModel model
        |> Application.withEventStore ((\_ -> ObservedStore storeOpened) :: () -> ObservedStore)
        |> Launcher.run
        |> Task.asResult
      opened <- ConcurrentVar.peek storeOpened
      Task.yield (result, opened)
    result `Hspec.shouldBe` Err "eventModel requires exactly one appName"
    opened `Hspec.shouldBe` False
