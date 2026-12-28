-- | Check that generated configuration parsers preserve secrets and hide them in output.
module Parity.RedactedConfigSpec (spec) where

import Basics
import Config.Builder qualified as Config
import Config.TH (defineConfig)
import Json qualified
import Maybe (Maybe (..))
import OptEnvConf qualified
import OptEnvConf.Args qualified as Args
import OptEnvConf.EnvMap qualified as EnvMap
import Redacted (Redacted)
import Redacted qualified
import Result (Result (..))
import Result qualified
import Task qualified
import Test
import Text (Text)
import Text qualified


defineConfig
  "SecretConfig"
  [ Config.field @(Redacted Text) "apiKey"
      |> Config.doc "Example API key"
      |> Config.required
      |> Config.envVar "NH_TEST_API_KEY"
      |> Config.secret
  ]


spec :: Spec Unit
spec = describe "defineConfig" do
  it "reads unquoted Redacted Text and hides the key in output" \_ -> do
    let key = "test key+/=="
    let env = EnvMap.parse [("NH_TEST_API_KEY", Text.toLinkedList key)]
    let parser = OptEnvConf.settingsParser @SecretConfig
    parsed <- OptEnvConf.runParserOn Nothing parser (Args.parseArgs []) env Nothing |> Task.fromIO
    case Result.fromEither parsed of
      Err _ -> fail "The generated parser rejected the API key"
      Ok config -> do
        let ?config = config
        matchesKey key |> shouldBe True
        (show config.apiKey == "<redacted>") |> shouldBe True
        (show config == "SecretConfig {apiKey = \"<REDACTED>\"}") |> shouldBe True
        (Json.encodeText config == "{\"apiKey\":\"<REDACTED>\"}") |> shouldBe True


matchesKey :: HasSecretConfig => Text -> Bool
matchesKey expected = Redacted.unwrap ?config.apiKey == expected
