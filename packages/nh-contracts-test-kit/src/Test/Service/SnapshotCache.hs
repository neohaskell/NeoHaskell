module Test.Service.SnapshotCache where

import Core
import Service.SnapshotCache.Core (SnapshotCache)
import Test
import Test.Service.EntityFetcher.Core (CartState)
import Test.Service.SnapshotCache.InMemory.Spec qualified as InMemorySpec


spec :: Task Text (SnapshotCache CartState) -> Spec Unit
spec newCache = do
  describe "Snapshot Cache Specification Tests" do
    InMemorySpec.spec newCache
