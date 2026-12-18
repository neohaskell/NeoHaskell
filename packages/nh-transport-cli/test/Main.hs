-- | These tests re-execute the suite to control the transport's real
-- argument vector and process exit status. Dispatch before Hspec reads arguments.
module Main (main) where

import CliDispatchSpec qualified
import Foundation.Prelude
import System.Environment qualified as Environment
import Test.Hspec qualified as Hspec


main :: IO ()
main = do
  arguments <- Environment.getArgs
  case arguments of
    "--dispatch" : rest -> Environment.withArgs rest CliDispatchSpec.runFixture
    _ -> Hspec.hspec (Hspec.beforeAll Environment.getExecutablePath CliDispatchSpec.spec)
