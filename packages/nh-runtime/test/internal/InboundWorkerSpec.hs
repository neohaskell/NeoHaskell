-- | Exercise inbound retries with controlled dispatch and delay operations.
module InboundWorkerSpec (spec) where

import Array (Array)
import Array qualified
import AsyncTask qualified
import AtomicVar qualified
import Basics
import Channel qualified
import ConcurrentVar qualified
import Integration qualified
import Json qualified
import Maybe (Maybe (..))
import Result (Result (..))
import Service.Application.InboundWorker qualified as InboundWorker
import Service.Command.Core (NameOf)
import Task (Task)
import Task qualified
import Test.Hspec qualified as Hspec
import Text (Text)


newtype Probe = Probe Int
  deriving newtype (Json.ToJSON)


type instance NameOf Probe = "Probe"


data Attempt
  = Fail
  | EmitThenFail (Array Int)
  | Finish


spec :: Hspec.Spec
spec = do
  Hspec.describe "Inbound worker retries" do
    Hspec.it "resets the next delay after successful emissions in the same attempt" do
      (delays, emitted) <- Task.runOrPanic do
        runScript [Fail, EmitThenFail [0, 99], EmitThenFail [1, 2], Fail, Finish]
      Hspec.shouldBe (Array.toLinkedList delays) [1000, 2000, 1000, 2000]
      Hspec.shouldBe (Array.toLinkedList emitted) [0, 1, 2]

    Hspec.it "doubles consecutive failure delays and keeps the 60000ms cap" do
      (delays, _) <- Task.runOrPanic do
        runScript (Array.repeat 8 Fail |> Array.push Finish)
      Hspec.shouldBe (Array.toLinkedList delays) [1000, 2000, 4000, 8000, 16000, 32000, 60000, 60000]

    Hspec.it "keeps retry delay independent across workers and cancels during a retry" do
      (otherDelays, workerDelays) <- Task.runOrPanic do
        outcome <- AsyncTask.race observeIndependentWorkers (AsyncTask.sleep 5000)
        case outcome of
          AsyncTask.LeftWon delays -> Task.yield delays
          AsyncTask.RightWon _ -> Task.throw "workers did not reach their retry checkpoints"
      Hspec.shouldBe (Array.toLinkedList otherDelays) [1000, 1000]
      Hspec.shouldBe workerDelays (1000, 2000, 4000)


runScript :: Array Attempt -> Task Text (Array Int, Array Int)
runScript script = do
  remaining <- AtomicVar.containing script
  delays <- AtomicVar.containing Array.empty
  emitted <- AtomicVar.containing Array.empty
  let worker = Integration.inbound Integration.InboundConfig
        { Integration.run = \emit -> do
            next <- AtomicVar.modifyWithResult remaining (\pending -> (Array.drop 1 pending, Array.first pending))
            case next of
              Just Fail -> failAttempt
              Just (EmitThenFail commands) -> do
                commands |> Task.forEach (\command -> emit (Probe command))
                failAttempt
              Just Finish -> Task.yield unit
              Nothing -> Task.throw (Integration.UnexpectedError "worker exceeded the attempt script")
        }
  let dispatch payload = do
        command <- case Json.decode @Int payload.commandData of
          Ok value -> Task.yield value
          Err err -> Task.throw (Integration.UnexpectedError err)
        emitted |> AtomicVar.modify (Array.push command)
        Task.when (command == 0) (Task.throw (Integration.PermanentFailure "dispatch rejected the command"))
  let recordDelay delay = do
        retryCount <- AtomicVar.modifyWithResult delays (\observed -> (Array.push delay observed, Array.length observed + 1))
        Task.when (retryCount >= Array.length script) (Task.throw "worker exceeded the retry script")
  InboundWorker.run recordDelay dispatch worker
  observedDelays <- AtomicVar.peek delays
  observedCommands <- AtomicVar.peek emitted
  Task.yield (observedDelays, observedCommands)


observeIndependentWorkers :: Task Text (Array Int, (Int, Int, Int))
observeIndependentWorkers = do
  delays <- Channel.newBounded 1
  retry <- ConcurrentVar.new
  let delayUntilReleased delay = do
        Channel.write delay delays
        ConcurrentVar.get retry
  let failingWorker = Integration.inbound @Probe Integration.InboundConfig {Integration.run = \_ -> failAttempt}
  let runWorker = InboundWorker.run delayUntilReleased (\_ -> Task.yield unit) failingWorker
  AsyncTask.process runWorker \worker -> do
    first <- Channel.read delays
    ConcurrentVar.set unit retry
    second <- Channel.read delays
    (otherDelays, _) <- runScript [Fail, EmitThenFail [1], Finish]
    ConcurrentVar.set unit retry
    third <- Channel.read delays
    AsyncTask.cancel worker
    outcome <- AsyncTask.waitOutcome worker
    case outcome of
      AsyncTask.Interrupted -> Task.yield (otherDelays, (first, second, third))
      _ -> Task.throw "worker did not stop via cancellation during its retry"


failAttempt :: Task Integration.IntegrationError Unit
failAttempt = Task.throw (Integration.PermanentFailure "inbound attempt failed")
