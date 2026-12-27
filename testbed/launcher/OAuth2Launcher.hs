module Main where

import Application.Launcher qualified as Launcher
import Environment qualified
import Task qualified
import Testbed.Config (readPort)
import Testbed.OAuth2.Application (oauthApplication)


main :: IO ()
main = run |> Task.runOrPanic


run :: Task Text Unit
run = do
  oauthPort <- readPort "TESTBED_OAUTH_PORT" 8081
  fixturePort <- readPort "TESTBED_FIXTURE_PORT" 8181
  timeoutMode <- Environment.getVariable "TESTBED_ERASURE_QUEUE_TIMEOUT" |> Task.asResult
  let queueTimeoutMode = case timeoutMode of
        Ok "1" -> True
        _ -> False
  oauthApplication oauthPort fixturePort queueTimeoutMode |> Launcher.run
