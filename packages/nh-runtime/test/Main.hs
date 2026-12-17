-- | Exercise the runtime implementation against its shared conformance tests.
module Main (main) where

import Core
import Test.Hspec qualified as Hspec
import Service.EventStore.InMemorySpec qualified
import Service.QueryObjectStore.InMemorySpec qualified
import Service.SnapshotCache.InMemorySpec qualified
import Service.CommandHandlerSpec qualified


main :: IO ()
main = Hspec.hspec do
  Service.EventStore.InMemorySpec.spec
  Service.QueryObjectStore.InMemorySpec.spec
  Service.SnapshotCache.InMemorySpec.spec
  Service.CommandHandlerSpec.spec
