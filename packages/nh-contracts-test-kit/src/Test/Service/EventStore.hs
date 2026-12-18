module Test.Service.EventStore where

import Core
import Service.EventStore.Core (EventStore)
import Test
import Test.Service.EventStore.BatchValidation.Spec qualified as BatchValidationSpec
import Test.Service.EventStore.Core (CartEvent)
import Test.Service.EventStore.GlobalStreamOrdering.Spec qualified as GlobalStreamOrderingSpec
import Test.Service.EventStore.IndividualStreamOrdering.Spec qualified as IndividualStreamOrderingSpec
import Test.Service.EventStore.LocalPositionStamping.Spec qualified as LocalPositionStampingSpec
import Test.Service.EventStore.OptimisticConcurrency.Spec qualified as OptimisticConcurrencySpec
import Test.Service.EventStore.ReadAllBackwardsFromEnd.Spec qualified as ReadAllBackwardsFromEndSpec
import Test.Service.EventStore.ReadAllForwardsFromStart.Spec qualified as ReadAllForwardsFromStartSpec
import Test.Service.EventStore.StreamTruncation.Spec qualified as StreamTruncationSpec
import Test.Service.EventStore.Subscriptions.SimpleSpec qualified as SubscriptionSimpleSpec
import Test.Service.EventStore.Subscriptions.Spec qualified as SubscriptionsSpec


spec :: Text -> Task Text (EventStore CartEvent) -> Spec Unit
spec backend newStore = do
  describe "Event Store Specification Tests" do
    ReadAllForwardsFromStartSpec.spec newStore
    ReadAllBackwardsFromEndSpec.spec newStore
    IndividualStreamOrderingSpec.spec newStore
    GlobalStreamOrderingSpec.spec newStore
    OptimisticConcurrencySpec.spec backend newStore
    StreamTruncationSpec.spec newStore
    SubscriptionSimpleSpec.spec newStore
    SubscriptionsSpec.spec newStore
    BatchValidationSpec.spec newStore
    LocalPositionStampingSpec.spec newStore
