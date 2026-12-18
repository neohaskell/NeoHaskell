module Service.Entity.THSpec where

import Core
import Data.Proxy qualified as Proxy -- HOOK-ALLOW: compiler type-level reflection probe; no Core proxy wrapper.
import GHC.TypeLits qualified as TypeLits -- HOOK-ALLOW: inspect generated type-level names in this compiler-boundary test.
import Json qualified
import Service.Entity.Core qualified as EntityCore
import Service.Entity.TH.ConflictingFamiliesFixture qualified as ConflictingFamiliesFixture
import Service.Entity.TH.FreshFixture qualified as FreshFixture
import Service.Entity.TH.MissingInitialStateFixture qualified as MissingInitialStateFixture
import Service.Entity.TH.MissingRoutingFixture qualified as MissingRoutingFixture
import Service.Entity.TH.MissingUpdateFixture qualified as MissingUpdateFixture
import Service.Entity.TH.NoShowFixture qualified as NoShowFixture
import Service.Entity.TH.PreservedFixture qualified as PreservedFixture
import Test
import Text qualified
import Uuid qualified

spec :: Spec Unit
spec = do
  describe "Core derivation helpers" do
    it "derives an event while retaining Core.event injection" \_ -> do
      FreshFixture.injectedEvent.delta |> shouldBe 3
      Json.encode FreshFixture.injectedEvent
        |> shouldBe (Json.encode (FreshFixture.Changed {eventId = Uuid.nil, delta = 3}))

    it "uses the entity type name by default" \_ -> do
      TypeLits.symbolVal (Proxy.Proxy @(NameOf FreshFixture.Counter))
        |> Text.fromLinkedList
        |> shouldBe "Counter"

  describe "derived entity behavior" do
    it "uses the supplied initial state for both Entity and Default" \_ -> do
      (initialStateImpl @FreshFixture.Counter).count |> shouldBe 10
      (def @FreshFixture.Counter).count |> shouldBe 10
      (def @FreshFixture.Counter).entityId |> shouldBe Uuid.nil

    it "delegates updates and routes the event despite a local Event type" \_ -> do
      let routedId = Uuid.generateV5 Uuid.nil "entity-derivation-test"
      let change = FreshFixture.Changed {eventId = routedId, delta = 4}
      let initial = FreshFixture.Counter {entityId = Uuid.nil, count = 5}
      let updated = updateImpl change initial
      updated.count |> shouldBe 9
      updated.entityId |> shouldBe routedId
      EntityCore.getEventEntityIdImpl change |> shouldBe routedId

    it "roundtrips generated entity JSON without requiring entity Show" \_ -> do
      let original = FreshFixture.Counter {entityId = Uuid.generateV5 Uuid.nil "entity-json-test", count = 12}
      case Json.decode @FreshFixture.Counter (Json.encode original) of
        Err reason -> Test.fail reason
        Ok decoded -> do
          decoded.entityId |> shouldBe original.entityId
          decoded.count |> shouldBe original.count

    it "supports serializable fields that have no Show instance" \_ -> do
      NoShowFixture.hasEntityShow |> shouldBe False
      let original = updateImpl (NoShowFixture.QuietChanged {amount = 8}) (def @NoShowFixture.QuietEntity)
      case Json.decode @NoShowFixture.QuietEntity (Json.encode original) of
        Err reason -> Test.fail reason
        Ok decoded -> decoded.secret.amount |> shouldBe 8

  describe "entity derivation boundaries" do
    it "preserves custom JSON, name, default, entity behavior and identifier type" \_ -> do
      TypeLits.symbolVal (Proxy.Proxy @(NameOf PreservedFixture.CustomEntity))
        |> Text.fromLinkedList
        |> shouldBe "custom-counter"
      (def @PreservedFixture.CustomEntity).count |> shouldBe 77
      (initialStateImpl @PreservedFixture.CustomEntity).count |> shouldBe 11
      let change = PreservedFixture.CustomChanged {customId = "customer-17", delta = 2}
      let initial = PreservedFixture.CustomEntity {count = 3}
      (updateImpl change initial).count |> shouldBe 105
      EntityCore.getEventEntityIdImpl change |> shouldBe "customer-17"
      Json.encode initial |> shouldBe (Json.encode (3 :: Int))
      case Json.decode @PreservedFixture.CustomEntity (Json.encode (6 :: Int)) of
        Err reason -> Test.fail reason
        Ok decoded -> decoded.count |> shouldBe 6

    it "derives Default from an existing Entity with alias mappings and no companions" \_ -> do
      (def @PreservedFixture.ExistingEntity).count |> shouldBe 33
      let original = PreservedFixture.ExistingEntity {count = 14}
      case Json.decode @PreservedFixture.ExistingEntity (Json.encode original) of
        Err reason -> Test.fail reason
        Ok decoded -> decoded.count |> shouldBe 14

    it "requires initialState when deriving a missing Entity instance" \_ -> do
      MissingInitialStateFixture.rejectedMissingCompanion |> shouldBe True

    it "requires update when deriving a missing Entity instance" \_ -> do
      MissingUpdateFixture.rejectedMissingCompanion |> shouldBe True

    it "requires getEventEntityId when deriving missing event routing" \_ -> do
      MissingRoutingFixture.rejectedMissingCompanion |> shouldBe True

    it "rejects an EventOf equation that names another event type" \_ -> do
      ConflictingFamiliesFixture.rejectedEventOfConflict |> shouldBe True

    it "rejects an EntityOf equation that names another entity" \_ -> do
      ConflictingFamiliesFixture.rejectedEntityOfConflict |> shouldBe True
