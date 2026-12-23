-- | Verify which scenarios the conformance runner executes and when it stops.
module ApplicationScenarioVerificationSpec (spec) where

import Array (Array)
import Array qualified
import Basics
import Result (Result (..))
import Task (Task)
import Task qualified
import Test.AppSpec qualified as AppSpec
import Test.AppSpec.Scenario (Scenario (..))
import Test.AppSpec.Verify qualified as Verify
import Test.Hspec qualified as Hspec
import Text (Text)
import Var qualified


spec :: Hspec.Spec
spec = do
  Hspec.describe "Application scenario verification" do
    Hspec.it "checks scenarios in declaration order and preserves the first failure" do
      (outcome, attempted) <- Task.runNoErrors do
        seen <- Var.new (Array.empty :: Array Text)
        let spec = AppSpec.specificationFor unit do
              AppSpec.scenario "prepare" AppSpec.emptyScenario
              AppSpec.scenario "reserve" AppSpec.emptyScenario
              AppSpec.scenario "ship" AppSpec.emptyScenario
        let verifyScenario :: Scenario Unit -> Task Text Unit
            verifyScenario scenario = do
              previous <- Var.get seen
              Var.set (previous |> Array.push scenario.name) seen
              Task.when (scenario.name == "reserve") do
                Task.throw "reservation rejected"
        result <- Verify.run Verify.Ops {verifyScenario} spec |> Task.asResult
        names <- Var.get seen
        Task.yield (result, names)
      Hspec.shouldBe attempted ["prepare", "reserve"]
      Hspec.shouldBe outcome (Err "reservation rejected")
