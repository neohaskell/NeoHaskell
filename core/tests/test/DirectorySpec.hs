-- | Checks private temporary folders and cleanup across task outcomes.
-- Run in the core suite when changing Directory.withTemporaryFolder.
module DirectorySpec (spec) where

import AsyncTask qualified
import Array qualified
import Basics
import Bytes qualified
import Channel (Channel)
import Channel qualified
import Data.Bits qualified as Bits
import Data.ByteString qualified as ByteString
import Directory qualified
import File qualified
import Maybe (Maybe (..))
import "nh-foundations" Path qualified
import Prelude qualified as GhcPrelude
import Result (Result (..))
import System.Directory qualified as GhcDirectory
import System.FilePath qualified as GhcFilePath
import System.IO.Error qualified as IOError
import System.Posix.Files qualified as PosixFiles
import Task (Task)
import Task qualified
import Test
import Text (Text)
import Text qualified
import ToText (toText)
import Var qualified


spec :: Spec Unit
spec = do
  describe "copy" do
    it "copies nested files and omits empty directories" \_ -> do
      Directory.withTemporaryFolder toText \folder -> do
        let source = folder |> Path.append "source"
        let destination = folder |> Path.append "new/destination"
        let payload = ByteString.replicate 70001 255 |> Bytes.fromLegacy
        Directory.createIfMissing (source |> Path.append "nested/deeper") |> Task.mapError toText
        Directory.create (source |> Path.append "empty") |> Task.mapError toText
        File.writeText (source |> Path.append "root.txt") "root" |> Task.mapError toText
        File.writeBytes (source |> Path.append "nested/deeper/file.bin") payload |> Task.mapError toText

        Directory.copy source destination |> Task.mapError toText

        rootContents <- File.readText (destination |> Path.append "root.txt") |> Task.mapError toText
        nestedContents <- File.readBytes (destination |> Path.append "nested/deeper/file.bin") |> Task.mapError toText
        emptyCopied <- folderExists (destination |> Path.append "empty")
        rootContents |> shouldBe "root"
        nestedContents |> shouldBe payload
        emptyCopied |> shouldBe False

    it "copies into a source subdirectory without copying its own output" \_ -> do
      withOrderedSourceFolders \source firstFolder secondFolder -> do
        let destination = source |> Path.append secondFolder |> Path.append "copy"
        let copiedFile = destination |> Path.append firstFolder |> Path.append "input.txt"

        Directory.copy source destination |> Task.mapError toText

        contents <- File.readText copiedFile |> Task.mapError toText
        contents |> shouldBe "input"
        assertRemoved (destination |> Path.append secondFolder)

    it "leaves the destination untouched when source discovery fails" \_ -> do
      withOrderedSourceFolders \source _ secondFolder -> do
        let unreadableFolder = source |> Path.append secondFolder |> Path.toLinkedList
        let destination = source |> Path.append "copy"
        let restorePermissions = PosixFiles.setFileMode unreadableFolder 0o700 |> Task.fromIO
        Task.finally restorePermissions do
          PosixFiles.setFileMode unreadableFolder 0o100 |> Task.fromIO
          listing <- GhcDirectory.listDirectory unreadableFolder |> Task.fromFailableIO @IOError.IOError |> Task.asResult
          case listing of
            Ok _ -> Test.pending "The test process can list directories without read permission."
            Err err -> do
              IOError.isPermissionError err |> shouldBe True
              assertCopyNotWritable source destination
              assertRemoved destination

    it "leaves existing files untouched when a destination directory cannot be created" \_ -> do
      withOrderedSourceFolders \source firstFolder secondFolder -> do
        Directory.withTemporaryFolder toText \destination -> do
          let existingFolder = destination |> Path.append firstFolder
          let existingFile = existingFolder |> Path.append "input.txt"
          let folderConflict = destination |> Path.append secondFolder
          let secondSourceFile = source |> Path.append secondFolder |> Path.append "input.txt"
          Directory.create existingFolder |> Task.mapError toText
          File.writeText existingFile "original data" |> Task.mapError toText
          File.writeText folderConflict "directory conflict" |> Task.mapError toText
          File.writeText secondSourceFile "second input" |> Task.mapError toText

          assertCopyNotWritable source destination

          contents <- File.readText existingFile |> Task.mapError toText
          contents |> shouldBe "original data"

    it "copies the contents of file and directory symlink targets" \_ -> do
      Directory.withTemporaryFolder toText \folder -> do
        let source = folder |> Path.append "source"
        let target = folder |> Path.append "target"
        let destination = folder |> Path.append "destination"
        Directory.create source |> Task.mapError toText
        Directory.create target |> Task.mapError toText
        File.writeText (target |> Path.append "file.txt") "target contents" |> Task.mapError toText
        let fileLink = source |> Path.append "file-link" |> Path.toLinkedList
        let directoryLink = source |> Path.append "directory-link" |> Path.toLinkedList
        GhcDirectory.createFileLink "../target/file.txt" fileLink |> Task.fromIO
        GhcDirectory.createDirectoryLink "../target" directoryLink |> Task.fromIO

        Directory.copy source destination |> Task.mapError toText

        let copiedFile = destination |> Path.append "file-link"
        let copiedDirectory = destination |> Path.append "directory-link"
        fileContents <- File.readText copiedFile |> Task.mapError toText
        directoryContents <- File.readText (copiedDirectory |> Path.append "file.txt") |> Task.mapError toText
        fileIsLink <- GhcDirectory.pathIsSymbolicLink (Path.toLinkedList copiedFile) |> Task.fromIO
        directoryIsLink <- GhcDirectory.pathIsSymbolicLink (Path.toLinkedList copiedDirectory) |> Task.fromIO
        fileContents |> shouldBe "target contents"
        directoryContents |> shouldBe "target contents"
        fileIsLink |> shouldBe False
        directoryIsLink |> shouldBe False

    it "replaces destination files and symlinks with private copies" \_ -> do
      Directory.withTemporaryFolder toText \folder -> do
        let source = folder |> Path.append "source"
        let destination = folder |> Path.append "destination"
        let readOnlySource = source |> Path.append "read-only"
        let executableSource = source |> Path.append "executable"
        let readOnlyCopy = destination |> Path.append "read-only"
        let executableCopy = destination |> Path.append "executable"
        let linkTarget = folder |> Path.append "keep"
        Directory.create source |> Task.mapError toText
        Directory.create destination |> Task.mapError toText
        File.writeText readOnlySource "read only" |> Task.mapError toText
        File.writeText executableSource "executable" |> Task.mapError toText
        File.writeText readOnlyCopy "old" |> Task.mapError toText
        File.writeText linkTarget "keep this content" |> Task.mapError toText
        GhcDirectory.createFileLink "../keep" (Path.toLinkedList executableCopy) |> Task.fromIO
        PosixFiles.setFileMode (Path.toLinkedList readOnlySource) 0o400 |> Task.fromIO
        PosixFiles.setFileMode (Path.toLinkedList executableSource) 0o700 |> Task.fromIO

        Directory.copy source destination |> Task.mapError toText

        readOnlyContents <- File.readText readOnlyCopy |> Task.mapError toText
        executableContents <- File.readText executableCopy |> Task.mapError toText
        linkTargetContents <- File.readText linkTarget |> Task.mapError toText
        destinationIsLink <- GhcDirectory.pathIsSymbolicLink (Path.toLinkedList executableCopy) |> Task.fromIO
        readOnlyContents |> shouldBe "read only"
        executableContents |> shouldBe "executable"
        linkTargetContents |> shouldBe "keep this content"
        destinationIsLink |> shouldBe False
        assertPrivateFileMode readOnlyCopy
        assertPrivateFileMode executableCopy

    it "keeps the existing destination file when reading the source file fails" \_ -> do
      Directory.withTemporaryFolder toText \folder -> do
        let source = folder |> Path.append "source"
        let destination = folder |> Path.append "destination"
        let sourceLink = source |> Path.append "input.txt" |> Path.toLinkedList
        let destinationFile = destination |> Path.append "input.txt"
        Directory.create source |> Task.mapError toText
        Directory.create destination |> Task.mapError toText
        GhcDirectory.createFileLink "missing" sourceLink |> Task.fromIO
        File.writeText destinationFile "existing data" |> Task.mapError toText

        assertCopyNotWritable source destination

        contents <- File.readText destinationFile |> Task.mapError toText
        entries <- GhcDirectory.listDirectory (Path.toLinkedList destination) |> Task.fromIO
        contents |> shouldBe "existing data"
        entries |> shouldBe ["input.txt"]

    it "removes the temporary file when the destination cannot be replaced" \_ -> do
      Directory.withTemporaryFolder toText \folder -> do
        let source = folder |> Path.append "source"
        let destination = folder |> Path.append "destination"
        let destinationDirectory = destination |> Path.append "input.txt"
        Directory.create source |> Task.mapError toText
        Directory.createIfMissing destinationDirectory |> Task.mapError toText
        File.writeText (source |> Path.append "input.txt") "input" |> Task.mapError toText

        assertCopyNotWritable source destination

        isDirectory <- folderExists destinationDirectory
        entries <- GhcDirectory.listDirectory (Path.toLinkedList destination) |> Task.fromIO
        isDirectory |> shouldBe True
        entries |> shouldBe ["input.txt"]

    it "reports a missing source as NotWritable without creating the destination" \_ -> do
      Directory.withTemporaryFolder toText \folder -> do
        let source = folder |> Path.append "missing"
        let destination = folder |> Path.append "destination"
        assertCopyNotWritable source destination
        assertRemoved destination

  describe "withTemporaryFolder" do
    it "creates a private folder and removes it after success" \_ -> do
      folder <- Directory.withTemporaryFolder toText \folder -> do
        GhcFilePath.isAbsolute (Path.toLinkedList folder) |> shouldBe True
        exists <- folderExists folder
        exists |> shouldBe True
        mode <-
          PosixFiles.getFileStatus (Path.toLinkedList folder)
            |> GhcPrelude.fmap PosixFiles.fileMode
            |> Task.fromIO
        (mode Bits..&. 0o077) |> shouldBe 0
        Task.yield folder
      assertRemoved folder

    it "removes the folder after a typed failure" \_ -> do
      captured <- Var.new Nothing
      outcome <-
        Directory.withTemporaryFolder toText (\folder -> do
          Var.set (Just folder) captured
          Task.throw ("expected failure" :: Text)
        )
          |> Task.asResult
      case outcome of
        Err message -> message |> shouldBe "expected failure"
        Ok _ -> Test.fail "expected a typed failure"
      folder <- capturedFolder captured
      assertRemoved folder

    it "removes the folder after a synchronous exception" \_ -> do
      captured <- Var.new Nothing
      outcome <-
        Directory.withTemporaryFolder toText (\folder -> do
          Var.set (Just folder) captured
          Task.fromIO (GhcPrelude.ioError (GhcPrelude.userError "runtime failure")) :: Task Text Unit
        )
          |> Task.asResultSafe @Text
      case outcome of
        Err message -> message |> shouldSatisfy (Text.contains "runtime failure")
        Ok _ -> Test.fail "expected the runtime exception"
      folder <- capturedFolder captured
      assertRemoved folder

    it "removes the folder when the callback throws while building its task" \_ -> do
      outcome <-
        Directory.withTemporaryFolder toText (\folder -> GhcPrelude.error (Path.toLinkedList folder))
          |> Task.asResultSafe @Text
      case outcome of
        Err message ->
          case Array.first (Text.lines message) of
            Just pathText ->
              case Path.fromText pathText of
                Just folder -> assertRemoved folder
                Nothing -> Test.fail "the callback error did not contain a folder path"
            Nothing -> Test.fail "the callback error was empty"
        Ok _ -> Test.fail "expected the runtime exception"

    it "removes the folder after cancellation" \_ -> do
      ready <- Channel.new
      never <- Channel.newBounded 1 :: Task Text (Channel Unit)
      let work folder = do
            Channel.write folder ready
            Channel.read never
      handle <- AsyncTask.run (Directory.withTemporaryFolder toText work)
      folder <- Channel.read ready
      AsyncTask.cancel handle
      outcome <- AsyncTask.waitOutcome handle
      case outcome of
        AsyncTask.Interrupted -> Task.yield unit
        _ -> Test.fail "expected cancellation"
      assertRemoved folder

    it "reserves a different path for each live folder" \_ -> do
      Directory.withTemporaryFolder toText \first -> do
        Directory.withTemporaryFolder toText \second -> do
          first |> shouldSatisfy (\path -> path GhcPrelude./= second)
          firstExists <- folderExists first
          secondExists <- folderExists second
          firstExists |> shouldBe True
          secondExists |> shouldBe True


assertCopyNotWritable :: Path.Path -> Path.Path -> Task Text Unit
assertCopyNotWritable source destination = do
  outcome <- Directory.copy source destination |> Task.asResult
  case outcome of
    Err Directory.NotWritable -> Task.yield unit
    Err err -> Test.fail [fmt|expected NotWritable, got #{toText err}|]
    Ok _ -> Test.fail "expected the copy to fail"


withOrderedSourceFolders :: (Path.Path -> Path.Path -> Path.Path -> Task Text Unit) -> Task Text Unit
withOrderedSourceFolders use = Directory.withTemporaryFolder toText \folder -> do
  let source = folder |> Path.append "source"
  Directory.createIfMissing (source |> Path.append "a") |> Task.mapError toText
  Directory.create (source |> Path.append "b") |> Task.mapError toText
  entries <- GhcDirectory.listDirectory (Path.toLinkedList source) |> Task.fromIO
  let useFolders firstFolder secondFolder = do
        File.writeText (source |> Path.append firstFolder |> Path.append "input.txt") "input" |> Task.mapError toText
        use source firstFolder secondFolder
  case entries of
    ["a", "b"] -> useFolders "a" "b"
    ["b", "a"] -> useFolders "b" "a"
    _ -> Test.fail "expected two source folders"


assertPrivateFileMode :: Path.Path -> Task Text Unit
assertPrivateFileMode path = do
  mode <-
    PosixFiles.getFileStatus (Path.toLinkedList path)
      |> GhcPrelude.fmap PosixFiles.fileMode
      |> Task.fromIO
  (mode Bits..&. 0o777) |> shouldBe 0o600


folderExists :: Path.Path -> Task err Bool
folderExists folder =
  GhcDirectory.doesDirectoryExist (Path.toLinkedList folder)
    |> Task.fromIO


assertRemoved :: Path.Path -> Task Text Unit
assertRemoved folder = do
  exists <-
    GhcDirectory.doesPathExist (Path.toLinkedList folder)
      |> Task.fromIO
  exists |> shouldBe False


capturedFolder :: Var.Var (Maybe Path.Path) -> Task Text Path.Path
capturedFolder captured = do
  maybeFolder <- Var.get captured
  case maybeFolder of
    Just folder -> Task.yield folder
    Nothing -> Task.throw "the scoped callback did not receive a folder"
