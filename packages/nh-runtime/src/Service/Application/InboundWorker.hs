-- | Run one inbound integration and retry typed failures with a bounded delay.
-- The application supplies the delay and command dispatch operations.
module Service.Application.InboundWorker (run) where

import Basics
import Integration qualified
import Log qualified
import Result (Result (..))
import Task (Task)
import Task qualified
import Text (Text)
import ToText (toText)


run ::
  (Int -> Task Text Unit) ->
  (Integration.CommandPayload -> Task Integration.IntegrationError Unit) ->
  Integration.Inbound ->
  Task Text Unit
run sleep emitCommand inboundIntegration = do
  let runAttempt :: Int -> Task Text Unit
      runAttempt backoffMs = do
        result <- Integration.runInbound inboundIntegration emitCommand
          |> Task.mapError toText
          |> Task.asResult
        case result of
          Err err -> do
            Log.withScope [("component", "Integration")] do
              Log.warn [fmt|Inbound worker error: #{err}. Restarting in #{backoffMs}ms...|]
                |> Task.ignoreError
            sleep backoffMs
            let nextBackoff = min (backoffMs * 2) 60000
            runAttempt nextBackoff
          Ok _ -> Task.yield unit
  runAttempt 1000
