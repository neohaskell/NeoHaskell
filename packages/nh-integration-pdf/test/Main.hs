-- | Run the PDF extraction suite or its subprocess fixture.
module Main (main) where

import Array qualified
import Auth.SecretStore.InMemory qualified as InMemorySecretStore
import Basics
import Bytes (Bytes)
import ConcurrentMap qualified
import Integration (ActionContext (..), FileAccessContext (..))
import Integration qualified
import Integration.Pdf.ExtractText (Config (..), ExtractionResult (..), Request (..))
import Integration.Pdf.ExtractText qualified as PdfExtractText
import Integration.Pdf.ExtractText.Internal ()
import IO (IO)
import Json qualified
import Map qualified
import Maybe (Maybe (..))
import Result (Result (..))
import Service.Command.Core (NameOf)
import Service.FileUpload.Core (FileAccessError (..), FileCreationError (..), FileRef (..))
import Service.Integration.DispatchRegistry qualified as DispatchRegistry
import System.Environment qualified as GhcEnvironment
import Prelude qualified as GhcPrelude
import Task qualified
import Test.Hspec
import Text (Text)
import Text qualified


main :: IO ()
main = do
  arguments <- GhcEnvironment.getArgs
  case arguments of
    ["-layout", "-enc", "UTF-8", _, "-"] ->
      GhcPrelude.putStrLn "Text from configured pdftotext"
    [input] | Text.endsWith ".pdf" (Text.fromLinkedList input) ->
      GhcPrelude.putStrLn "Pages: 7\nTitle: Title from configured pdfinfo"
    _ -> hspec spec


spec :: Spec
spec = describe "Integration.Pdf.ExtractText" do
  it "decodes existing config JSON using defaults for absent executable paths" do
    let existing = "{\"layout\":\"PreserveLayout\",\"pageRange\":null,\"encoding\":\"UTF8\",\"timeoutSeconds\":30}"
    Json.decodeText existing `shouldBe` Ok PdfExtractText.defaultConfig

  it "extracts text and metadata using the build defaults" do
    result <- extract PdfExtractText.defaultConfig
    case result of
      Extracted extraction -> do
        Text.trim extraction.text `shouldBe` "Capability extraction"
        extraction.pageCount `shouldBe` 1
        fmap (\metadata -> metadata.title) extraction.metadata `shouldBe` Just (Just "Capability fixture")
      ExtractionFailed message -> expectationFailure (Text.toLinkedList message)

  it "uses explicit pdftotext and pdfinfo executables before the defaults" do
    executable <- fmap Text.fromLinkedList GhcEnvironment.getExecutablePath
    result <- extract PdfExtractText.defaultConfig
      { pdftotextPath = Just executable
      , pdfinfoPath = Just executable
      }
    case result of
      Extracted extraction -> do
        Text.trim extraction.text `shouldBe` "Text from configured pdftotext"
        extraction.pageCount `shouldBe` 7
        fmap (\metadata -> metadata.title) extraction.metadata `shouldBe` Just (Just "Title from configured pdfinfo")
      ExtractionFailed message -> expectationFailure (Text.toLinkedList message)


extract :: Config -> IO TestCommand
extract config = do
  outcome <- Task.runOrPanic do
    secretStore <- InMemorySecretStore.new
    refreshLocks <- ConcurrentMap.new
    let context = ActionContext
          { secretStore
          , providerRegistry = Integration.fromMap Map.empty
          , refreshLocks
          , fileAccess = Just access
          , eraseErasableKey = Nothing
          , outboundDispatch = DispatchRegistry.empty
          }
    let request = Request
          { fileRef = FileRef "00000000-0000-0000-0000-000000000001"
          , config
          , onSuccess = Extracted
          , onError = ExtractionFailed
          }
    Integration.runAction context (Integration.toAction request)
      |> Task.mapError (\err -> [fmt|#{err}|])
  case outcome of
    Just payload -> case Json.decode payload.commandData of
      Ok command -> pure command
      Err message -> GhcPrelude.fail (Text.toLinkedList message)
    Nothing -> GhcPrelude.fail "Expected PDF extraction to emit a command"


access :: FileAccessContext
access = FileAccessContext
  { retrieveFile = \_ -> Task.yield pdfFixture
  , getFileMetadata = \_ -> Task.throw (StorageError "metadata not available")
  , createFile = \_ -> Task.throw InvalidFileMetadata
  }


data TestCommand
  = Extracted ExtractionResult
  | ExtractionFailed Text
  deriving (Generic)


instance Json.ToJSON TestCommand


instance Json.FromJSON TestCommand


type instance NameOf TestCommand = "TestCommand"


pdfFixture :: Bytes
pdfFixture = Text.toBytes (Text.concat [body, table, trailer])
  where
    objects :: [Text]
    objects =
      [ "<< /Type /Catalog /Pages 2 0 R >>"
      , "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"
      , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F1 4 0 R >> >> /Contents 5 0 R >>"
      , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
      , [fmt|<< /Length #{Text.length stream} >>\nstream\n#{stream}endstream|]
      , "<< /Title (Capability fixture) >>"
      ]
    stream :: Text
    stream = "BT /F1 12 Tf 72 720 Td (Capability extraction) Tj ET\n"
    sections :: [Text]
    sections = GhcPrelude.zipWith (\number object -> [fmt|#{number} 0 obj\n#{object}\nendobj\n|]) [1 :: Int ..] objects
    header = "%PDF-1.4\n"
    body = Text.concat (Array.fromLinkedList (header : sections))
    offsets = GhcPrelude.scanl (+) (Text.length header) (GhcPrelude.map Text.length sections)
    entry :: Int -> Text
    entry offset = [fmt|#{Text.fromInt offset |> Text.padLeft 10 '0'} 00000 n \n|]
    table = Text.concat (Array.fromLinkedList ("xref\n0 7\n0000000000 65535 f \n" : GhcPrelude.zipWith (\offset _ -> entry offset) offsets sections))
    trailer = [fmt|trailer\n<< /Size 7 /Root 1 0 R /Info 6 0 R >>\nstartxref\n#{Text.length body}\n%%EOF\n|]
