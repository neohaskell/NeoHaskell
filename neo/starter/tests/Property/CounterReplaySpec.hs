module Property.CounterReplaySpec (spec) where

import LinkedList qualified
import Starter.Counter.Entity (CounterEntity (..), initialState, update)
import Starter.Counter.Events.CounterCreated (CounterCreated (..))
import Starter.Counter.Events.CounterIncremented (CounterIncremented (..))
import Test.Hspec qualified as Hspec
import Test.Hspec.QuickCheck qualified as HspecQuickCheck
import Test.QuickCheck qualified as QuickCheck
import Uuid qualified


spec :: Hspec.Spec
spec = Hspec.describe "CounterEntity replay" do
  HspecQuickCheck.prop "value equals the total of the replayed increments" \(amounts :: [QuickCheck.Positive Int]) -> do
    let counterId = Uuid.nil
    let created = event CounterCreated {entityId = counterId, label = "downloads"}
    let increments =
          amounts
            |> LinkedList.map \(QuickCheck.Positive a) ->
              event CounterIncremented {entityId = counterId, amount = a}
    let events = created : increments
    let finalState = LinkedList.foldl update initialState events
    let expected = LinkedList.sum (LinkedList.map (\(QuickCheck.Positive a) -> a) amounts)
    finalState.value QuickCheck.=== expected
