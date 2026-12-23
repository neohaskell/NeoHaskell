-- | Check object writes, replacement and idempotent deletion on a fresh backend.
module Test.Service.FileUpload.BlobStore (spec) where

import Core
import Service.FileUpload.BlobStore (BlobKey (..), BlobStore (..))
import Task qualified
import Test
import Text qualified


spec :: ((BlobStore -> Task Text Unit) -> Task Text Unit) -> Spec Unit
spec withStore = describe "BlobStore" do
  it "reads the last write and permits repeated deletion" \_ ->
    withStore \store -> do
      let key = BlobKey "conformance"
      store.store key (Text.toBytes "first") |> Task.mapError toText
      store.store key (Text.toBytes "second") |> Task.mapError toText
      bytes <- store.retrieve key |> Task.mapError toText
      bytes |> shouldBe (Text.toBytes "second")
      store.delete key |> Task.mapError toText
      store.delete key |> Task.mapError toText
      present <- store.exists key |> Task.mapError toText
      present |> shouldBe False
