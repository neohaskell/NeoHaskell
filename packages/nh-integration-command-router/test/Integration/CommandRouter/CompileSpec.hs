{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

module Integration.CommandRouter.CompileSpec (spec) where

import Basics
import Integration.CommandRouter.Types (Config, defaultConfig)
import Task qualified
import Test.CompileTime (NFData (..))
import Test.CompileTime qualified as CompileTime
import Test.Hspec


-- | Stub NFData instance required by shouldNotTypecheck.
-- The actual Config type intentionally omits NFData; this exists only for testing.
-- Orphan instance: acceptable in test-only module.
instance NFData Config where
  rnf _ = ()

spec :: Spec
spec = do
  describe "Integration.CommandRouter.Types - Config no-Show contract" do
    it "show is rejected at compile-time for Config" do
      CompileTime.shouldNotTypecheck (show (defaultConfig :: Config))
        |> Task.runOrPanic


    it "Eq still works for Config" do
      (defaultConfig == defaultConfig) `shouldBe` True
