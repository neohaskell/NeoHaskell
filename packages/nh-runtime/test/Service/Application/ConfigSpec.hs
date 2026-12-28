-- | Exercise both public config readers across startup in the runtime test process.
module Service.Application.ConfigSpec (spec) where

import Basics
import Config qualified
import Config.Global qualified as Global
import Result (Result (..))
import Task (Task)
import Task qualified
import Test
import Text (Text)
import Text qualified


spec :: Spec Unit
spec = describe "Config.getSafe" do
  it "reads at task execution and distinguishes missing and mismatched config" \_ -> do
    let readConfig = Config.getSafe @Int |> Task.asResult
    before <- readConfig
    before |> shouldBe (Err Config.NotInitialized)

    missing <- (Task.evaluate (Config.get @Text) :: Task Text Text) |> Task.asResultSafe
    case missing of
      Err message -> message |> Text.contains "Config not initialized" |> shouldBe True
      Ok _ -> fail "Config.get succeeded before startup"

    Task.fromIO (Global.setGlobalConfig (8080 :: Int))
    after <- readConfig
    after |> shouldBe (Ok 8080)
    Config.get @Int |> shouldBe 8080

    mismatch <- Config.getSafe @Text |> Task.asResult
    mismatch |> shouldBe (Err (Config.TypeMismatch "Text" "Int"))
