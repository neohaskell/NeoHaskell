{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

-- | Verify that OpenRouter tool arguments cannot be exposed through Show.
module Integration.OpenRouter.CompileSpec (spec) where

import Basics
import Integration.OpenRouter.Response (ToolCallFunction (..))
import Redacted qualified
import Task qualified
import Test.CompileTime (NFData (..))
import Test.CompileTime qualified as CompileTime
import Test.Hspec
import Text (Text)


-- | Stub NFData instance required by shouldNotTypecheck.
-- ToolCallFunction intentionally omits NFData to avoid deriving constraints.
-- Orphan instance: acceptable in test-only module.
instance NFData ToolCallFunction where
  rnf _ = ()


spec :: Spec
spec = do
  describe "Integration.OpenRouter.Response - ToolCallFunction no-Show contract" do
    it "show is rejected at compile-time for ToolCallFunction" do
      let tcf = ToolCallFunction
            { name = "AddItem"
            , arguments = Redacted.wrap ("{" :: Text)
            }
      CompileTime.shouldNotTypecheck (show tcf)
        |> Task.runOrPanic
