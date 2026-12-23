-- | Run one scoped erasure action for each application request event.
-- The action returns a result command; the request stays pending until that command commits.
module Testbed.Erasable.Owned.Outbound (
  OwnedErasureOutbound (..),
  handleEvent,
) where

import AsyncTask qualified
import Environment qualified
import Erasable (Erasable)
import File qualified
import Integration qualified
import Integration.Erasable qualified as Erasable
import Path qualified
import Service.Event.EntityName (EntityName (..))
import Service.OutboundIntegration.TH (outboundIntegration)
import Task qualified
import Testbed.Erasable.Core (SecretPayload)
import Testbed.Erasable.Owned.Commands.Record (RecordErasureResult (..))
import Testbed.Erasable.Owned.Core
import Uuid qualified


data OwnedErasureOutbound = OwnedErasureOutbound
  deriving (Generic)


type instance EntityOf OwnedErasureOutbound = OwnedProtectedEntity


handleEvent :: OwnedProtectedEntity -> ErasureRequestedPayload -> Integration.Outbound
handleEvent _ payload =
  Integration.batch
    [ requestAction
        payload.requestedEntityId
        payload.requestedReference
        payload.requestedRejectResult
        payload.requestedSimulateUnknownReference
        payload.requestedStaleFirst
    ]


requestAction :: Uuid -> Text -> Bool -> Bool -> Erasable SecretPayload -> Integration.Action
requestAction entityId reference rejectResult simulateUnknownReference staleFirst =
  Integration.action \context -> do
    pause <- shouldPause "CRYPTOERASURE_PAUSE_SELECTOR" entityId
    pauseBeforeAction <- shouldPause "CRYPTOERASURE_PRE_ACTION_SELECTOR" entityId
    throwResult <- shouldPause "CRYPTOERASURE_CALLBACK_EXCEPTION_SELECTOR" entityId
    omitResult <- shouldPause "CRYPTOERASURE_MISSING_CALLBACK_SELECTOR" entityId
    failAction <- shouldPause "CRYPTOERASURE_ACTION_FAILURE_SELECTOR" entityId
    let target = erasureTarget entityId reference simulateUnknownReference
    let onResult = resultCommand entityId reference rejectResult throwResult staleFirst
    let onFailure = failureCommand entityId reference
    if failAction
      then Task.throw (Integration.UnexpectedError "Testbed erasure action failure")
      else
        if omitResult
          then Integration.runAction context (omitResultCallback target)
          else
            if pauseBeforeAction
              then Integration.runAction context (pauseBeforeErase reference)
              else
                if pause
                  then Integration.runAction context (pauseAfterCommittedErase target reference onResult onFailure)
                  else Integration.runAction context (Integration.outbound Erasable.Erase {target, onResult, onFailure})


shouldPause :: Text -> Uuid -> Task Integration.IntegrationError Bool
shouldPause selectorVariable entityId = do
  selector <- Environment.getVariable selectorVariable |> Task.asResult
  case selector of
    Err _ -> Task.yield False
    Ok selectorText -> case Path.fromText selectorText of
      Nothing -> Task.yield False
      Just selectorPath -> do
        selected <- File.readText selectorPath |> Task.asResult
        case selected of
          Err _ -> Task.yield False
          Ok selectedId -> Task.yield (selectedId == Uuid.toText entityId)


erasureTarget :: Uuid -> Text -> Bool -> Erasable.ErasureTarget
erasureTarget entityId reference simulateUnknownReference =
  Erasable.ErasureTarget
    { Erasable.reference = if simulateUnknownReference then [fmt|unknown-#{reference}|] else reference,
      Erasable.entityName = EntityName "OwnedProtectedEntity",
      Erasable.streamId = toStreamId entityId
    }


resultCommand :: Uuid -> Text -> Bool -> Bool -> Erasable SecretPayload -> Erasable.ErasureResult -> RecordErasureResult
resultCommand entityId reference rejectResult throwResult staleFirst result = case result of
  Erasable.ErasedNow -> RecordErasureSuccess {caseId = entityId, reference, wasAlreadyErased = False, rejectResult, throwResult, staleFirst}
  Erasable.AlreadyErased -> RecordErasureSuccess {caseId = entityId, reference, wasAlreadyErased = True, rejectResult, throwResult, staleFirst}
  Erasable.UnknownReference -> RecordErasureFailure {caseId = entityId, reference, reason = "unknown reference"}


failureCommand :: Uuid -> Text -> Integration.IntegrationError -> RecordErasureResult
failureCommand entityId reference _ =
  RecordErasureFailure {caseId = entityId, reference, reason = "operation failed"}


omitResultCallback :: Erasable.ErasureTarget -> Integration.Action
omitResultCallback target =
  Integration.action \context -> case context.eraseErasableKey of
    Nothing -> Task.throw (Integration.UnexpectedError "Erasable key store unavailable")
    Just erase -> erase target |> Task.map (\_ -> Nothing)


pauseBeforeErase :: Text -> Integration.Action
pauseBeforeErase reference =
  Integration.action \_ -> do
    marker <- Environment.getVariable "CRYPTOERASURE_PRE_ACTION_MARKER" |> Task.mapError Integration.UnexpectedError
    path <- case Path.fromText marker of
      Nothing -> Task.throw (Integration.UnexpectedError "Invalid pre-action marker path")
      Just value -> Task.yield value
    File.writeText path reference
      |> Task.mapError (\_ -> Integration.UnexpectedError "Pre-action marker could not be written")
    AsyncTask.sleep 60000
    Task.throw (Integration.UnexpectedError "Expected testbed process to stop before key action")


pauseAfterCommittedErase ::
  Erasable.ErasureTarget ->
  Text ->
  (Erasable.ErasureResult -> RecordErasureResult) ->
  (Integration.IntegrationError -> RecordErasureResult) ->
  Integration.Action
pauseAfterCommittedErase target reference onResult onFailure =
  Integration.action \context -> case context.eraseErasableKey of
    Nothing -> Integration.emitCommand (onFailure (Integration.UnexpectedError "Erasable key store unavailable"))
    Just erase -> do
      outcome <- erase target |> Task.asResult
      case outcome of
        Err failure -> Integration.emitCommand (onFailure failure)
        Ok Erasable.ErasedNow -> do
          marker <- Environment.getVariable "CRYPTOERASURE_COMMIT_MARKER" |> Task.mapError Integration.UnexpectedError
          path <- case Path.fromText marker of
            Nothing -> Task.throw (Integration.UnexpectedError "Invalid erasure marker path")
            Just value -> Task.yield value
          File.writeText path reference |> Task.mapError (\_ -> Integration.UnexpectedError "Erasure marker could not be written")
          AsyncTask.sleep 60000
          Task.throw (Integration.UnexpectedError "Expected testbed process to stop before result callback")
        Ok result -> Integration.emitCommand (onResult result)


outboundIntegration ''OwnedErasureOutbound
