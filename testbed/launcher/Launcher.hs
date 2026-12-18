module Main where

import Application.Launcher qualified as Launcher
import Environment qualified
import Task qualified
import Testbed.Config (readHost, readPort)
import Testbed.Application qualified as TestbedApplication
import Text qualified


main :: IO ()
main = run |> Task.runOrPanic


run :: Task Text Unit
run = do
  Environment.loadEnvFileIfPresent ".env" |> Task.ignoreError
  httpHost <- readHost "TESTBED_HTTP_HOST" "127.0.0.1"
  httpPort <- readPort "TESTBED_HTTP_PORT" 8080
  s3Endpoint <- Environment.getVariable "S3_ENDPOINT" |> Task.asResult
  let application = case s3Endpoint of
        Ok endpoint ->
          if Text.isEmpty endpoint
            then TestbedApplication.application httpHost httpPort
            else TestbedApplication.s3Application httpHost httpPort
        Err _ -> TestbedApplication.application httpHost httpPort
  Launcher.run application
