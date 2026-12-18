-- | Exercise the MCP transport's request and response stream over standard I/O.
module Main (main) where

import Array qualified
import Foundation.Prelude
import Json qualified
import LinkedList qualified
import Map qualified
import Maybe qualified
import Prelude (String)
import Result qualified
import Service.Transport (Endpoints (..))
import Service.Transport qualified as Transport
import System.Environment qualified as Environment
import System.Exit (ExitCode (..))
import System.Process qualified as Process
import System.Timeout qualified as Timeout
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified
import Transport.Mcp (McpTransport (..))
import Transport.Mcp qualified as Mcp


main :: IO ()
main = do
  arguments <- Environment.getArgs
  case arguments of
    ["--stdio"] ->
      Transport.assembleTransport endpoints
        |> Transport.runTransport endpoints.transport
        |> Task.runOrPanic
    _ -> Hspec.hspec do
      Hspec.it "rejects a ping before the handshake and replies after initialization" do
        (code, output, stderr) <- runMcp |> Task.runOrPanic
        code `Hspec.shouldBe` ExitSuccess
        stderr `Hspec.shouldBe` ""
        let frames = output |> Text.fromLinkedList |> Text.lines |> Array.toLinkedList |> mapFrames
        case frames of
          [Ok denied, Ok initialized, Ok ready] -> do
            jsonField "id" denied `Hspec.shouldBe` Just (Json.toJSON (1 :: Int))
            (jsonField "error" denied |> Maybe.andThen (jsonField "code")) `Hspec.shouldBe` Just (Json.toJSON (-32600 :: Int))
            jsonField "id" initialized `Hspec.shouldBe` Just (Json.toJSON (2 :: Int))
            (jsonField "result" initialized |> Maybe.andThen (jsonField "serverInfo") |> Maybe.andThen (jsonField "name"))
              `Hspec.shouldBe` Just (Json.toJSON ("fixture-mcp" :: Text))
            ready `Hspec.shouldBe` Json.object ["jsonrpc" Json..= ("2.0" :: Text), "id" Json..= (3 :: Int), "result" Json..= Json.object []]
          _ -> Hspec.expectationFailure (Text.toLinkedList [fmt|Expected three JSON-RPC responses, got #{Text.fromLinkedList output}|])


mapFrames :: [Text] -> [Result Text Json.Value]
mapFrames rows = rows |> LinkedList.map (\row -> Json.decodeText row)


jsonField :: Text -> Json.Value -> Maybe Json.Value
jsonField key value =
  Json.decodeWith (Json.withObject "JSON-RPC response" (\fields -> fields Json..: key)) value
    |> Result.toMaybe


runMcp :: Task Text (ExitCode, String, String)
runMcp = do
  executable <- Task.fromIO Environment.getExecutablePath
  let input = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}\n\
              \{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"initialize\"}\n\
              \{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}\n\
              \{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ping\"}\n"
  result <- Task.fromIO (Timeout.timeout 5000000 (Process.readProcessWithExitCode executable ["--stdio"] input))
  case result of
    Just completed -> Task.yield completed
    Nothing -> Task.throw "MCP fixture timed out"


endpoints :: Endpoints McpTransport
endpoints = Endpoints
  { transport = Mcp.McpTransport {serverName = "fixture-mcp", serverVersion = "1"}
  , commandEndpoints = Map.empty
  , queryEndpoints = Map.empty
  , queryByIdEndpoints = Map.empty
  , commandSchemas = Map.empty
  , querySchemas = Map.empty
  }
