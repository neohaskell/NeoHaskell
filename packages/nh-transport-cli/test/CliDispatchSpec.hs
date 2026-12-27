-- | Exercise argument parsing and JSON output through the CLI transport.
module CliDispatchSpec (spec, Fixture (..), runFixture) where

import Bytes qualified
import Foundation.Prelude
import Json qualified
import Map qualified
import Prelude (FilePath, String)
import Schema (FieldSchema (..), Schema (..))
import Service.Response (CommandResponse (..))
import Service.Transport (EndpointHandler, EndpointSchema (..), Endpoints (..))
import Service.Transport qualified as Transport
import System.Exit (ExitCode (..))
import System.Process qualified as Process
import System.Timeout qualified as Timeout
import Task qualified
import Test
import Text qualified
import Transport.Cli (CliTransport (..))
import Transport.Cli qualified as Cli


data RenameWidget = RenameWidget {label :: Text}
  deriving (Generic)


instance Json.FromJSON RenameWidget


data Fixture = WithCommands | NoCommands | NoVersion


spec :: Spec FilePath
spec = do
  rootExamples "--dispatch" "with commands"
  rootExamples "--empty" "without commands"

  it "lists the available command groups in root help" \executable -> do
    output <- metadata executable ["--dispatch", "--help"]
    output |> shouldSatisfy (Text.contains "widget")

  it "omits and rejects --version when the version cannot be parsed" \executable -> do
    output <- metadata executable ["--unversioned", "-h"]
    output |> shouldSatisfy (\help -> not (Text.contains "--version" help))
    rejects executable ["--unversioned", "--version"]

  it "rejects extra arguments after a root flag" \executable -> do
    rejects executable ["--dispatch", "--help", "unknown"]
    rejects executable ["--empty", "--version", "unknown"]

  it "decodes a command flag and prints the handler's JSON result" \executable -> do
    checkRename executable "cerulean"

  it "treats a help flag in a command value as data" \executable -> do
    checkRename executable "--help"

  it "fails when a required flag is absent before executing the handler" \executable -> do
    rejects executable ["--dispatch", "widget", "rename-widget"]


checkRename :: FilePath -> Text -> Task Text Unit
checkRename executable label = do
  (code, output, errors) <- runCli executable ["--dispatch", "widget", "rename-widget", "--label", Text.toLinkedList label]
  code |> shouldBe ExitSuccess
  errors |> shouldBe "handler called\n"
  let expected = Json.object ["tag" Json..= ("Accepted" :: Text), "entityId" Json..= label]
  (output |> Text.fromLinkedList |> Json.decodeText) |> shouldBe (Ok expected)


rootExamples :: String -> Text -> Spec FilePath
rootExamples fixture context = do
  it [fmt|shows root help #{context}|] \executable -> do
    help <- metadata executable [fixture, "--help"]
    help |> shouldSatisfy (Text.contains "Usage: tools")
    help |> shouldSatisfy (Text.contains "Manage inventory")
    help |> shouldSatisfy (Text.contains "--version")
    shortHelp <- metadata executable [fixture, "-h"]
    shortHelp |> shouldBe help

  it [fmt|prints the configured version #{context}|] \executable -> do
    output <- metadata executable [fixture, "--version"]
    output |> shouldBe "tools 2.3.1-beta\n"

  it [fmt|rejects an empty invocation #{context}|] \executable -> do
    rejects executable [fixture]

  it [fmt|rejects an unknown argument #{context}|] \executable -> do
    rejects executable [fixture, "--unknown"]


metadata :: FilePath -> [String] -> Task Text Text
metadata executable arguments = do
  (code, output, errors) <- runCli executable arguments
  code |> shouldBe ExitSuccess
  errors |> shouldBe ""
  Task.yield (Text.fromLinkedList output)


rejects :: FilePath -> [String] -> Task Text Unit
rejects executable arguments = do
  (code, output, errors) <- runCli executable arguments
  code |> shouldNotBe ExitSuccess
  output |> shouldBe ""
  errors |> Text.fromLinkedList |> shouldSatisfy (\message -> not (Text.contains "handler called" message))


runFixture :: Fixture -> Task Text Unit -> IO ()
runFixture fixture recordDispatch = do
  let config = Cli.cli {programName = "tools", description = "Manage inventory", version = "2.3.1-beta"}
  let registered = endpoints config recordDispatch
  let selected = case fixture of
        WithCommands -> registered
        NoCommands -> registered {commandEndpoints = Map.empty, commandSchemas = Map.empty}
        NoVersion -> registered {transport = config {version = "invalid"}}
  Transport.assembleTransport selected
    |> Transport.runTransport selected.transport
    |> Task.runOrPanic


runCli :: FilePath -> [String] -> Task Text (ExitCode, String, String)
runCli executable arguments = do
  result <- Task.fromIO (Timeout.timeout 5000000 (Process.readProcessWithExitCode executable arguments ""))
  case result of
    Just completed -> Task.yield completed
    Nothing -> Task.throw "CLI fixture timed out"


endpoints :: CliTransport -> Task Text Unit -> Endpoints CliTransport
endpoints config recordDispatch = Endpoints
  { transport = config
  , commandEndpoints = Map.empty |> Map.set "RenameWidget" (renameWidget recordDispatch)
  , queryEndpoints = Map.empty
  , queryByIdEndpoints = Map.empty
  , commandSchemas = Map.empty |> Map.set "RenameWidget" schema
  , querySchemas = Map.empty
  }


schema :: EndpointSchema
schema = EndpointSchema
  { requestSchema = Just (SObject [FieldSchema {fieldName = "label", fieldSchema = SText, fieldRequired = True, fieldDescription = ""}])
  , responseSchema = SObject [FieldSchema {fieldName = "entityId", fieldSchema = SText, fieldRequired = True, fieldDescription = ""}]
  , description = ""
  , deprecated = False
  , entityName = Just "WidgetEntity"
  }


renameWidget :: Task Text Unit -> EndpointHandler
renameWidget recordDispatch _ payload respond = do
  recordDispatch
  case Json.decodeBytes @RenameWidget payload of
    Ok command -> respond (Accepted {entityId = command.label}, Bytes.empty)
    Err problem -> Task.throw problem
