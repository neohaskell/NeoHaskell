-- | Verify the generated configuration JSON preserves field names and secret redaction.
module Parity.ConfigSpec (spec) where

import Config.Builder qualified as ConfigBuilder
import Config.TH (defineConfig)
import GHC.Generics (Generic)
import Json qualified
import Prelude
import Result (Result (..))
import Test.Hspec
import Text (Text)
import Text qualified


data LegacyConfig = LegacyConfig {workerCount :: Int, apiKey :: Text}
  deriving stock (Generic)


defineConfig
  "WorkerConfig"
  [ ConfigBuilder.defaultsTo (3 :: Int) (ConfigBuilder.doc "Parallel workers" (ConfigBuilder.field @Int "workerCount"))
  , ConfigBuilder.secret (ConfigBuilder.required (ConfigBuilder.doc "Worker API key" (ConfigBuilder.field @Text "apiKey")))
  ]


spec :: Spec
spec = describe "defineConfig" do
  it "encodes the legacy field names and redacts the secret byte-for-byte" do
    let legacyValue = Json.genericToJSON Json.defaultOptions (LegacyConfig 7 "<REDACTED>")
    Json.encodeBytes (WorkerConfig 7 "real key") `shouldBe` Json.encodeBytes legacyValue

  it "decodes original config JSON and retains secret values for the application" do
    let legacyValue = Json.genericToJSON Json.defaultOptions (LegacyConfig 7 "real key")
    case Json.decodeBytes (Json.encodeBytes legacyValue) of
      Err err -> expectationFailure (Text.toLinkedList err)
      Ok config -> do
        let ?config = config
        workerValues `shouldBe` (7, "real key")


workerValues :: HasWorkerConfig => (Int, Text)
workerValues = case ?config of
  WorkerConfig workers key -> (workers, key)
