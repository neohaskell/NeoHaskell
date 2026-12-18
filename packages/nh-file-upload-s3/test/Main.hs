-- | Exercise the file-upload-s3 implementation against its shared conformance tests.
module Main (main) where

import Core
import Service.FileUpload.BlobStore.S3Spec qualified as S3Spec
import Test.Hspec qualified as Hspec


main :: IO ()
main = Hspec.hspec S3Spec.spec
