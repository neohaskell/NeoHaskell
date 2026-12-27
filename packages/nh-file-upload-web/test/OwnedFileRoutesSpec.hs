-- | Exercise upload and download through the file routes with a private local blob store.
module OwnedFileRoutesSpec (spec) where

import Directory qualified
import Foundation.Prelude
import Service.FileUpload.BlobStore.Local (LocalBlobStoreConfig (..))
import Service.FileUpload.BlobStore.Local qualified as Local
import Service.FileUpload.Core (FileAccessError (..))
import Service.FileUpload.Routes (UploadResponse (..))
import Service.FileUpload.Web (FileUploadRoutes (..))
import Service.FileUpload.Web qualified as Web
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified


spec :: Hspec.Spec
spec = do
  Hspec.it "serves the uploaded bytes to the owner and denies another owner" do
    let content = Text.toBytes "private report"
    (owner, stranger, fileRef) <-
      Directory.withTemporaryFolder toText (\root -> do
        blobStore <- Local.createBlobStore LocalBlobStoreConfig {rootDir = root}
        fileState <- Web.newInMemoryFileStateStore
        let routes = Web.createRoutes (Web.defaultFileUploadSetup blobStore (Web.inMemoryFileStateStore fileState))
        uploaded <- routes.handleUpload "owner-hash" "report.txt" "text/plain" content
        owner <- routes.handleDownload "owner-hash" uploaded.fileRef |> Task.asResult
        stranger <- routes.handleDownload "different-hash" uploaded.fileRef |> Task.asResult
        Task.yield (owner, stranger, uploaded.fileRef))
      |> Task.runOrPanic
    owner `Hspec.shouldBe` Ok (content, "text/plain", "report.txt")
    stranger `Hspec.shouldBe` Err (NotOwner fileRef)
