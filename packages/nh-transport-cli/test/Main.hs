-- | These tests re-execute the suite to control the transport's real
-- argument vector and process exit status. Dispatch before Hspec reads arguments.
module Main (main) where

import CliDispatchSpec qualified
import Foundation.Prelude
import System.Environment qualified as Environment
import System.IO qualified as GhcIO
import Task qualified
import Test.Hspec qualified as Hspec


main :: IO ()
main = do
  arguments <- Environment.getArgs
  let recordDispatch = Task.fromIO (GhcIO.hPutStrLn GhcIO.stderr "handler called")
  let run fixture rest = Environment.withArgs rest (CliDispatchSpec.runFixture fixture recordDispatch)
  case arguments of
    "--dispatch" : rest -> run CliDispatchSpec.WithCommands rest
    "--empty" : rest -> run CliDispatchSpec.NoCommands rest
    "--unversioned" : rest -> run CliDispatchSpec.NoVersion rest
    _ -> Hspec.hspec (Hspec.beforeAll Environment.getExecutablePath CliDispatchSpec.spec)
