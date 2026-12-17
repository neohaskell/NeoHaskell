-- | Configure retained files and upload routes for an application.
-- Use 'withFileUpload' with an in-memory file state store, or supply a
-- backend-specific state store opener with 'withFileUploadUsing'.
module Service.FileUpload.Application (
  withFileUpload,
  withFileUploadUsing,
  hasFileUpload,
) where

import Basics
import Data.Typeable (Typeable)
import Integration qualified
import Log qualified
import Maybe (Maybe (..))
import Service.Application (Application, CapabilityTarget)
import Service.Application qualified as Application
import Service.Application.Capability (Capability (..), ConfigValue, Resources (..))
import Service.Application.Capability qualified as Capability
import Service.FileUpload.BlobStore (BlobStore (..), BlobStoreConfig)
import Service.FileUpload.BlobStore qualified as BlobStore
import Service.FileUpload.Core (FileUploadConfig (..), FileStateStoreBackend (..), InternalFileUploadConfig (..))
import Service.FileUpload.Core qualified as FileUploadCore
import Service.FileUpload.Create qualified as FileCreation
import Service.FileUpload.Lifecycle qualified as FileLifecycle
import Service.FileUpload.Web (FileStateStore (..), FileUploadSetup (..))
import Service.FileUpload.Web qualified as FileUpload
import Task (Task)
import Task qualified
import Text (Text)


type OpenStateStore = FileStateStoreBackend -> Task Text (FileStateStore, Task Text Unit)


data FileUploadSettings where
  FileUploadSettings :: (BlobStoreConfig blobStoreConfig) =>
    OpenStateStore -> ConfigValue (FileUploadConfig blobStoreConfig) -> FileUploadSettings


withFileUpload ::
  (Typeable config, BlobStoreConfig blobStoreConfig, CapabilityTarget target) =>
  (config -> FileUploadConfig blobStoreConfig) ->
  target ->
  target
withFileUpload select app =
  withFileUploadUsing (\_ -> Task.throw "Configure PostgreSQL file state with withFileUploadUsing") select app


withFileUploadUsing ::
  (Typeable config, BlobStoreConfig blobStoreConfig, CapabilityTarget target) =>
  OpenStateStore ->
  (config -> FileUploadConfig blobStoreConfig) ->
  target ->
  target
withFileUploadUsing openStateStore select app =
  Application.withCapability fileUploadCapability (\_ -> FileUploadSettings openStateStore (Capability.configValue select)) app


hasFileUpload :: Application -> Bool
hasFileUpload app =
  case Application.capabilitySettings @FileUploadSettings app of
    Nothing -> False
    Just _ -> True


fileUploadCapability :: FileUploadSettings -> Capability
fileUploadCapability (FileUploadSettings openStateStore factory) = Capability
  { validate = pass
  , withResources = \loaded resources run -> do
      config <- Capability.resolveConfig "withFileUpload" "FileUpload" loaded factory
      Log.info "Initializing file upload..." |> Task.ignoreError
      Task.withCancellationDeferred \restore -> do
        (setup, cleanup) <- initializeFileUpload openStateStore config
        let context = resources.actionContext
        let active = resources {actionContext = context {Integration.fileAccess = Just (createFileAccessContext setup)}}
        let launch = do
              Log.info "File uploads enabled" |> Task.ignoreError
              run (Capability.setResource setup active)
        restore launch |> Task.finally cleanup
  }


initializeFileUpload ::
  (BlobStoreConfig blobStoreConfig) =>
  OpenStateStore ->
  FileUploadConfig blobStoreConfig ->
  Task Text (FileUploadSetup, Task Text Unit)
initializeFileUpload openStateStore fileConfig = do
  let maxSize = fileConfig.maxFileSizeBytes
  let pendingTtl = fileConfig.pendingTtlSeconds
  let cleanupInterval = fileConfig.cleanupIntervalSeconds
  validateFileUploadConfig maxSize pendingTtl cleanupInterval
  blobStore <- BlobStore.createBlobStore fileConfig.blobStore
  (stateStore, cleanup) <- case fileConfig.stateStoreBackend of
    InMemoryStateStore -> do
      store <- FileUpload.newInMemoryFileStateStore
      Task.yield (FileUpload.inMemoryFileStateStore store, pass)
    backend@PostgresStateStore {} -> openStateStore backend
  let config = InternalFileUploadConfig
        { pendingTtlSeconds = pendingTtl
        , cleanupIntervalSeconds = cleanupInterval
        , maxFileSizeBytes = maxSize
        , allowedContentTypes = fileConfig.allowedContentTypes
        , storeOriginalFilename = fileConfig.storeOriginalFilename
        }
  Task.yield (FileUploadSetup {config, blobStore, stateStore}, cleanup)


-- | Validate file upload configuration parameters.
--
-- Checks:
-- * maxFileSizeBytes is positive
-- * pendingTtlSeconds is positive
-- * cleanupIntervalSeconds is positive
-- * cleanupIntervalSeconds < pendingTtlSeconds (cleanup must run before TTL expires)
validateFileUploadConfig :: Int64 -> Int64 -> Int64 -> Task Text ()
validateFileUploadConfig maxSize pendingTtl cleanupInterval = do
  Task.when (maxSize <= 0) do
    Task.throw [fmt|maxFileSizeBytes must be positive, got: #{maxSize}|]

  Task.when (pendingTtl <= 0) do
    Task.throw [fmt|pendingTtlSeconds must be positive, got: #{pendingTtl}|]

  Task.when (cleanupInterval <= 0) do
    Task.throw [fmt|cleanupIntervalSeconds must be positive, got: #{cleanupInterval}|]

  Task.when (cleanupInterval >= pendingTtl) do
    Task.throw [fmt|cleanupIntervalSeconds (#{cleanupInterval}) must be less than pendingTtlSeconds (#{pendingTtl})|]

  Task.yield ()


-- | Create a FileAccessContext from FileUploadSetup.
--
--
-- __Important semantics__:
--
-- * @retrieveFile@ and @getFileMetadata@ treat incomplete uploads as
--   'FileNotFound'. If a file record exists but is missing its blob key
--   or metadata (e.g., upload not yet finalized), callers receive
--   'FileNotFound' rather than a partial state error.
--
-- * This is intentional: integrations should only access committed,
--   complete uploads. Uncommitted files are inaccessible by design.
--
-- * For debugging, check the file's lifecycle state directly via the
--   state store if you need to distinguish "file never existed" from
--   "file exists but is incomplete".
createFileAccessContext :: FileUploadSetup -> Integration.FileAccessContext
createFileAccessContext setup = do
  let blobStore = setup.blobStore
  let stateStore = setup.stateStore
  Integration.FileAccessContext
    { Integration.retrieveFile = \fileRef -> do
        -- Get file state to find the blob key
        maybeState <- stateStore.getState fileRef
          |> Task.mapError (\err -> FileUploadCore.StateLookupFailed fileRef err)
        case maybeState of
          Nothing -> Task.throw (FileUploadCore.FileNotFound fileRef)
          Just state -> case FileLifecycle.getBlobKey state of
            Nothing -> Task.throw (FileUploadCore.FileNotFound fileRef)
            Just blobKey -> do
              blobStore.retrieve blobKey
                |> Task.mapError (\_ -> FileUploadCore.BlobMissing fileRef)
    , Integration.getFileMetadata = \fileRef -> do
        -- Get file state to extract metadata
        maybeState <- stateStore.getState fileRef
          |> Task.mapError (\err -> FileUploadCore.StateLookupFailed fileRef err)
        case maybeState of
          Nothing -> Task.throw (FileUploadCore.FileNotFound fileRef)
          Just state -> case FileLifecycle.getMetadata state of
            Nothing -> Task.throw (FileUploadCore.FileNotFound fileRef)
            Just lifecycleMeta ->
              -- Convert Lifecycle.FileMetadata to Core.FileMetadata
              Task.yield FileUploadCore.FileMetadata
                { FileUploadCore.filename = lifecycleMeta.filename
                , FileUploadCore.contentType = lifecycleMeta.contentType
                , FileUploadCore.sizeBytes = lifecycleMeta.sizeBytes
                }
    , Integration.createFile = FileCreation.create setup
    }
