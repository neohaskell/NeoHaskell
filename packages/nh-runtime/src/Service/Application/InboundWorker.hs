-- | Run one inbound integration and retry typed failures with a bounded delay.
-- The application supplies the delay and command dispatch operations.
module Service.Application.InboundWorker (run) where

import AtomicVar qualified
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
  let initialBackoffMs = 1000
  let runAttempt :: Int -> Task Text Unit
      runAttempt backoffMs = do
        emittedSuccessfully <- AtomicVar.containing False
        let emitAndRecordSuccess payload = do
              emitCommand payload
              AtomicVar.set True emittedSuccessfully
        result <- Integration.runInbound inboundIntegration emitAndRecordSuccess
          |> Task.mapError toText
          |> Task.asResult
        case result of
          Err err -> do
            hasEmitted <- AtomicVar.peek emittedSuccessfully
            let retryDelayMs = if hasEmitted then initialBackoffMs else backoffMs
            Log.withScope [("component", "Integration")] do
              Log.warn [fmt|Inbound worker error: #{err}. Restarting in #{retryDelayMs}ms...|]
                |> Task.ignoreError
            sleep retryDelayMs
            let nextBackoff = min (retryDelayMs * 2) 60000
            runAttempt nextBackoff
          Ok _ -> Task.yield unit
  runAttempt initialBackoffMs
