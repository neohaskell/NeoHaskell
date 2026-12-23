-- | Run the embedded Counter model with a Web or CLI application.
-- Use the verification script to select a runtime and supply its settings.
module Main (main) where

import App (appEventModel)
import Application qualified
import Application.Launcher qualified as Launcher
import Console qualified
import Default qualified
import Environment qualified
import LinkedList qualified
import Service.EventModel (Chapter)
import Service.EventModel qualified as EventModel
import Service.EventStore.Postgres (PostgresEventStore)
import Service.EventStore.Postgres qualified as Postgres
import Task qualified
import Text qualified
import Transport.Cli qualified as Cli
import Transport.Web qualified as Web


main :: IO ()
main = Task.runOrPanic do
  runtime <- Environment.getVariable "NEO_COUNTER_RUNTIME"
  case runtime of
    "model" -> inspectModel
    "web" -> runWeb
    "cli" -> runCli
    _ -> Task.throw "Expected model, web, or cli for NEO_COUNTER_RUNTIME"


inspectModel :: Task Text Unit
inspectModel =
  case EventModel.validate appEventModel of
    Err problem -> Task.throw problem
    Ok model -> do
      let features =
            model
              |> EventModel.modelFeatures
              |> LinkedList.map (\feature -> (EventModel.featureName feature, EventModel.featureChapters feature |> LinkedList.map chapterShape))
      let expected =
            [("Counter flow", [("Manage counters",
              [ ("Create a counter", "state-change")
              , ("Increment a counter", "state-change")
              , ("Decrement a counter", "state-change")
              , ("Show counter values", "state-view")
              ])])]
      Task.unless (EventModel.modelName model == "Counter" && features == expected) do
        Task.throw "Expected one Counter feature with three command slices and one view slice"
      Console.print "Counter model has three command slices and one view slice"


chapterShape :: Chapter -> (Text, [(Text, Text)])
chapterShape chapter =
  ( EventModel.chapterName chapter
  , EventModel.chapterSlices chapter |> LinkedList.map (\slice -> (EventModel.sliceName slice, EventModel.sliceKind slice))
  )


runWeb :: Task Text Unit
runWeb = do
  databaseName <- Environment.getVariable "NEO_COUNTER_DATABASE"
  portText <- Environment.getVariable "NEO_COUNTER_WEB_PORT"
  port <- case Text.toInt portText of
    Just value -> Task.yield value
    Nothing -> Task.throw "NEO_COUNTER_WEB_PORT must be an integer"
  let defaults = Default.defaultValue @PostgresEventStore
  let database = defaults
        { Postgres.host = "127.0.0.1"
        , Postgres.databaseName = databaseName
        , Postgres.user = "neohaskell"
        , Postgres.password = "neohaskell"
        , Postgres.erasableApplicationScope = "counter-runtime-acceptance"
        }
  Application.fromEventModel appEventModel
    |> Postgres.attach @() (\_ -> database)
    |> Web.attach Web.server
    |> Web.withHost "127.0.0.1"
    |> Web.withPort port
    |> Launcher.run


runCli :: Task Text Unit
runCli =
  Application.fromEventModel appEventModel
    |> Application.withEventStore Application.inMemory
    |> Cli.attach Cli.cli
    |> Launcher.run
