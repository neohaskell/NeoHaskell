-- | These tests re-execute the suite to control the transport's real
-- stdin, stdout and exit status. Dispatch before Hspec reads arguments.
module Main (main) where

import McpSessionSpec qualified
import Foundation.Prelude
import System.Environment qualified as Environment
import Test.Hspec qualified as Hspec


main :: IO ()
main = do
  arguments <- Environment.getArgs
  case arguments of
    ["--stdio"] -> McpSessionSpec.runFixture
    _ -> Hspec.hspec (Hspec.beforeAll Environment.getExecutablePath McpSessionSpec.spec)
