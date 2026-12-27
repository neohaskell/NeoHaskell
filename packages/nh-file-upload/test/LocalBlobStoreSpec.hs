-- | Verify persistence and deletion through the public local blob store.
module LocalBlobStoreSpec (spec) where

import Bytes qualified
import Directory qualified
import Foundation.Prelude
import Service.FileUpload.BlobStore (BlobKey (..), BlobStore (..), BlobStoreError (NotFound))
import Service.FileUpload.BlobStore.Local (LocalBlobStoreConfig (..))
import Service.FileUpload.BlobStore.Local qualified as Local
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified


spec :: Hspec.Spec
spec = do
  Hspec.describe "Local blob store" do
    Hspec.it "preserves binary data across reopen and makes deletion visible to both handles" do
      let key = BlobKey "document"
      let contents = Bytes.pack [0, 0x7f, 0xff]
      result <- Task.runResult (Directory.withTemporaryFolder toText \rootDir -> do
        let config = LocalBlobStoreConfig {rootDir}
        original <- Local.createBlobStore config
        original.store key contents |> Task.mapError toText
        reopened <- Local.createBlobStore config
        persisted <- reopened.retrieve key |> Task.mapError toText
        reopened.delete key |> Task.mapError toText
        originalLookup <- original.retrieve key |> Task.asResult
        Task.yield (persisted, originalLookup))
      case result of
        Err problem -> Hspec.expectationFailure (Text.toLinkedList problem)
        Ok (persisted, originalLookup) -> do
          persisted `Hspec.shouldBe` contents
          originalLookup `Hspec.shouldBe` (Err (NotFound key))
