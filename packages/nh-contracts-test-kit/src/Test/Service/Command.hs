module Test.Service.Command where

import Core
import Test
import Test.Service.Command.Decide.Spec qualified as DecideSpec


spec :: Spec Unit
spec = do
  describe "Command Specification Tests" do
    DecideSpec.spec
