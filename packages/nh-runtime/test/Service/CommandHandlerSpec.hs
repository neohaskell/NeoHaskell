module Service.CommandHandlerSpec where

import Core
import Service.EventStore.Core qualified as EventStoreCore
import Service.EventStore.InMemory qualified as InMemory
import Task qualified
import Test
import Test.Service.EventStore.Core (CartEvent)
import Test.Service.CommandHandler qualified as CommandHandler


spec :: Spec Unit
spec = do
  describe "CommandHandler with InMemory EventStore" do
    let newStore = InMemory.new |> Task.map (EventStoreCore.castEventStore @CartEvent) |> Task.mapError toText
    CommandHandler.spec "in-memory" newStore
