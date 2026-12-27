-- | Demonstrate that the blob store conformance test detects faulty backends.
module BlobStoreConformanceSpec (spec) where

import Basics
import Bytes (Bytes)
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Prelude (IO)
import Prelude qualified
import Service.FileUpload.BlobStore (BlobKey, BlobStore (..), BlobStoreError (..))
import Task (Task)
import Task qualified
import Test.Hspec qualified as Hspec
import Test.Hspec.Runner (Summary (..))
import Test.Hspec.Runner qualified as Runner
import Test.Service.FileUpload.BlobStore qualified as BlobStoreSpec
import Text (Text)
import Var qualified


data StoreBehavior = Conforming | IgnoreOverwrite | IgnoreDeletion
  deriving (Eq)


spec :: Hspec.Spec
spec = do
  Hspec.describe "Blob store conformance" do
    Hspec.it "accepts a store that overwrites and deletes" do
      summary <- checkBehavior Conforming
      Hspec.shouldBe summary (Summary 1 0)

    Hspec.it "detects a store that reports success without overwriting" do
      summary <- checkBehavior IgnoreOverwrite
      Hspec.shouldBe summary (Summary 1 1)

    Hspec.it "detects a store that reports success without deleting" do
      summary <- checkBehavior IgnoreDeletion
      Hspec.shouldBe summary (Summary 1 1)


checkBehavior :: StoreBehavior -> IO Summary
checkBehavior behavior = do
  let config = Runner.defaultConfig
        { Runner.configFormat =
            Prelude.lookup "silent" (Runner.configAvailableFormatters Runner.defaultConfig)
        }
  (effectiveConfig, scenarios) <- Runner.evalSpec config (BlobStoreSpec.spec (withFixture behavior))
  result <- Runner.runSpecForest scenarios effectiveConfig
  Prelude.pure (Runner.toSummary result)


withFixture :: StoreBehavior -> (BlobStore -> Task Text Unit) -> Task Text Unit
withFixture behavior check = do
  entries <- Var.new (Map.empty :: Map BlobKey Bytes)
  let store key bytes = do
        current <- Var.get entries
        Task.unless (behavior == IgnoreOverwrite && Map.contains key current) do
          Var.set (Map.set key bytes current) entries
  let retrieve key = do
        current <- Var.get entries
        case Map.get key current of
          Nothing -> Task.throw (NotFound key)
          Just bytes -> Task.yield bytes
  let delete key = do
        current <- Var.get entries
        Task.unless (behavior == IgnoreDeletion) do
          Var.set (Map.remove key current) entries
  let exists key = do
        current <- Var.get entries
        Task.yield (Map.contains key current)
  check BlobStore {store, retrieve, delete, exists}
