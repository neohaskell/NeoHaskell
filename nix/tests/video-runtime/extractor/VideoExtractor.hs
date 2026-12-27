-- | Run NeoHaskell's video extraction action and return the WAV emitted by its command.
module VideoExtractor (extractWav) where

import Auth.SecretStore.InMemory qualified as InMemorySecretStore
import Bytes qualified
import ConcurrentMap qualified
import Foundation.Prelude
import Integration (ActionContext (..), CommandPayload (..), FileAccessContext (..))
import Integration qualified
import Integration.Video.ExtractAudio (ExtractionResult (..), Request (..))
import Integration.Video.ExtractAudio qualified as ExtractAudio
import Integration.Video.ExtractAudio.Internal ()
import Json qualified
import Map qualified
import Service.Command.Core (NameOf)
import Service.FileUpload.Core (FileAccessError (StorageError), FileCreationError (InvalidFileMetadata), FileRef (..))
import Service.Integration.DispatchRegistry qualified as DispatchRegistry
import Task qualified
import Text qualified


data ExtractionCommand
  = AudioReady Text Text
  | ExtractionFailed Text
  deriving (Generic)


instance Json.ToJSON ExtractionCommand


instance Json.FromJSON ExtractionCommand


type instance NameOf ExtractionCommand = "ExtractionCommand"


extractWav :: Bytes -> Task Text Bytes
extractWav video = do
  secretStore <- InMemorySecretStore.new
  refreshLocks <- ConcurrentMap.new
  let access = FileAccessContext
        { retrieveFile = \_ -> Task.yield video
        , getFileMetadata = \_ -> Task.throw (StorageError "The action only reads video bytes")
        , createFile = \_ -> Task.throw InvalidFileMetadata
        }
  let context = ActionContext
        { secretStore
        , providerRegistry = Integration.fromMap Map.empty
        , refreshLocks
        , fileAccess = Just access
        , eraseErasableKey = Nothing
        , outboundDispatch = DispatchRegistry.empty
        }
  let request = Request
        { fileRef = FileRef "video-fixture"
        , config = ExtractAudio.defaultConfig
        , onSuccess = \result -> AudioReady result.mimeType (Text.fromBytes (Bytes.toBase64 result.audio))
        , onError = ExtractionFailed
        }
  result <- Integration.runAction context (Integration.toAction request) |> Task.mapError toText
  case result of
    Just CommandPayload {commandData} -> readAudio commandData
    Nothing -> Task.throw "The extraction action emitted no command"


readAudio :: Json.Value -> Task Text Bytes
readAudio commandData =
  case Json.decode commandData of
    Ok (AudioReady "audio/wav" audio) ->
      case Bytes.fromBase64 (Text.toBytes audio) of
        Ok bytes -> Task.yield bytes
        Err problem -> Task.throw problem
    Ok (AudioReady mimeType _) -> Task.throw mimeType
    Ok (ExtractionFailed problem) -> Task.throw problem
    Err problem -> Task.throw problem
