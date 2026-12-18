-- | Exercise argument parsing and JSON output through the CLI transport.
module Main (main) where

import Bytes qualified
import Foundation.Prelude
import Json qualified
import Map qualified
import Prelude (String)
import Schema (FieldSchema (..), Schema (..))
import Service.Response (CommandResponse (..))
import Service.Transport (EndpointHandler, EndpointSchema (..), Endpoints (..))
import Service.Transport qualified as Transport
import System.Environment qualified as Environment
import System.Exit (ExitCode (..))
import System.Process qualified as Process
import System.Timeout qualified as Timeout
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified
import Transport.Cli (CliTransport)
import Transport.Cli qualified as Cli


data RenameWidget = RenameWidget {label :: Text}
  deriving (Generic)


instance Json.FromJSON RenameWidget


main :: IO ()
main = do
  arguments <- Environment.getArgs
  case arguments of
    "--dispatch" : rest ->
      Environment.withArgs rest do
        Transport.assembleTransport endpoints
          |> Transport.runTransport Cli.cli
          |> Task.runOrPanic
    _ -> Hspec.hspec do
      Hspec.it "decodes a command flag and prints the handler's JSON result" do
        (code, output, _) <- runCli ["widget", "rename-widget", "--label", "cerulean"] |> Task.runOrPanic
        code `Hspec.shouldBe` ExitSuccess
        let expected = Json.object ["tag" Json..= ("Accepted" :: Text), "entityId" Json..= ("cerulean" :: Text)]
        (output |> Text.fromLinkedList |> Json.decodeText) `Hspec.shouldBe` Ok expected

      Hspec.it "fails when a required flag is absent before executing the handler" do
        (code, output, _) <- runCli ["widget", "rename-widget"] |> Task.runOrPanic
        code `Hspec.shouldSatisfy` (\status -> status != ExitSuccess)
        output `Hspec.shouldBe` ""


runCli :: [String] -> Task Text (ExitCode, String, String)
runCli arguments = do
  executable <- Task.fromIO Environment.getExecutablePath
  result <- Task.fromIO (Timeout.timeout 5000000 (Process.readProcessWithExitCode executable ("--dispatch" : arguments) ""))
  case result of
    Just completed -> Task.yield completed
    Nothing -> Task.throw "CLI fixture timed out"


endpoints :: Endpoints CliTransport
endpoints = Endpoints
  { transport = Cli.cli
  , commandEndpoints = Map.empty |> Map.set "RenameWidget" renameWidget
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


renameWidget :: EndpointHandler
renameWidget _ payload respond =
  case Json.decodeBytes @RenameWidget payload of
    Ok command -> respond (Accepted {entityId = command.label}, Bytes.empty)
    Err problem -> Task.throw problem
