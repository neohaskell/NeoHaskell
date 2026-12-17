-- | PostgreSQL-backed FileStateStore for production use.
--
-- This module provides a persistent FileStateStore implementation that
-- survives server restarts, unlike the in-memory store.
--
-- = Usage
--
-- @
-- import Service.Infra.Postgres.StoreConfig (PostgresEventStore (..))
-- import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
--
-- -- Use the same config as your event store
-- let dbConfig = PostgresEventStore
--       { host = "localhost"
--       , port = 5432
--       , databaseName = "myapp"
--       , user = "myuser"
--       , password = "mypassword"
--       , erasableApplicationScope = "myapp"
--       }
--
-- stateStore <- PostgresFileStore.new dbConfig
--
-- -- Use in FileUploadSetup
-- let setup = FileUploadSetup
--       { config = ...
--       , blobStore = ...
--       , stateStore = stateStore
--       }
-- @
--
-- = Schema
--
-- The module creates a @file_upload_state@ table if it doesn't exist.
-- See 'initializeTable' for the schema definition.
module Service.FileUpload.FileStateStore.Postgres (
  -- * Initialization
  new,
  newWithCleanup,
  openStateStore,
  toEventStoreConfig,

  -- * Types
  Pool,
  PostgresFileStoreError (..),

  -- * Low-level access (for cleanup workers)
  -- | These functions require a pool obtained from 'newWithCleanup'.
  -- Do NOT create pools per-call - that causes connection leaks.
  findExpiredPendingFiles,
  deleteFileState,
) where

import Basics
import Bytes qualified
import Control.Monad.Except (catchError, throwError)
import Foundation.Prelude
import Data.Functor.Contravariant ((>$<))
import Data.Semigroup ((<>))
import Hasql.Decoders qualified as Decoders
import Hasql.Encoders qualified as Encoders
import Hasql.Pool (Pool)
import Hasql.Pool qualified as HasqlPool
import Hasql.Session qualified as Session
import Prelude qualified
import Hasql.Statement (Statement (..))

import Result qualified
import Service.Infra.Postgres.ConnectionConfig qualified as ConnectionConfig
import Service.Infra.Postgres.StoreConfig (PostgresEventStore (..))
import Service.FileUpload.Core (
  BlobKey (..),
  ContentHash (..),
  FileCreation (..),
  FileRef (..),
  FileStateStoreBackend,
  FileUploadEvent (..),
  OwnerHash (..),
 )
import Service.FileUpload.Core qualified as FileUploadCore
import Service.FileUpload.Lifecycle (FileUploadState (..))
import Service.FileUpload.Lifecycle qualified as Lifecycle
import Service.FileUpload.FileStateStore (FileStateStore (..))
import Task qualified
import Text qualified


-- ==========================================================================
-- Errors
-- ==========================================================================

-- | Errors that can occur when using PostgreSQL FileStateStore
data PostgresFileStoreError
  = PoolError HasqlPool.UsageError
  | DeserializationError Text
  | InvalidPoolSize Text
  | InvalidPort Text
  deriving (Eq, Show)


-- ==========================================================================
-- Initialization
-- ==========================================================================

-- | Create a new PostgreSQL-backed FileStateStore.
--
-- Uses the same connection config as the PostgresEventStore, so you can
-- share database settings across your application.
--
-- Creates the file_upload_state table if it doesn't exist.
--
-- @
-- import Service.Infra.Postgres.StoreConfig (PostgresEventStore (..))
-- import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
--
-- let dbConfig = PostgresEventStore { ... }
-- stateStore <- PostgresFileStore.new dbConfig
-- @
new :: PostgresEventStore -> Task Text FileStateStore
new config = do
  (store, _) <- newWithCleanup config
  Task.yield store


-- | Create a PostgreSQL-backed FileStateStore with access to the connection pool.
--
-- Use this when you need the pool for cleanup operations. The returned pool
-- should be reused for all cleanup calls - never create pools per-call.
--
-- @
-- (stateStore, pool) <- PostgresFileStore.newWithCleanup dbConfig
--
-- -- Use stateStore for normal operations
-- let setup = FileUploadSetup { stateStore = stateStore, ... }
--
-- -- Use pool for cleanup worker (runs periodically)
-- cleanupWorker = do
--   expired <- PostgresFileStore.findExpiredPendingFiles pool currentTime
--   for_ expired $ \\(fileRef, blobKey) -> do
--     blobStore.delete blobKey
--     PostgresFileStore.deleteFileState pool fileRef
-- @
newWithCleanup :: PostgresEventStore -> Task Text (FileStateStore, HasqlPool.Pool)
newWithCleanup config = do
  -- Create connection pool
  pool <- createPool config
    |> Task.mapError (\err -> [fmt|Failed to create database pool: #{show err}|])

  -- Create table if not exists
  initResult <- initializeTable pool
    |> Task.asResult
  case initResult of
    Err err -> do
      Task.fromIO (HasqlPool.release pool)
      Task.throw [fmt|Failed to initialize file state table: #{show err}|]
    Ok _ -> pass

  -- Return the FileStateStore implementation and the pool
  let store = FileStateStore
        { getState = getStateImpl pool
        , setState = setStateImpl pool
        , updateState = updateStateImpl pool
        , findByContentHash = findByContentHashImpl pool
      , reserveCreation = reserveCreationImpl pool
      , publishRetained = publishRetainedImpl pool
        }
  Task.yield (store, pool)


-- | Open the configured PostgreSQL backend and return its shutdown action.
openStateStore :: FileStateStoreBackend -> Task Text (FileStateStore, Task Text ())
openStateStore backend = case toEventStoreConfig backend of
  Nothing -> Task.throw "Expected a PostgreSQL file state store"
  Just config -> do
    (store, pool) <- newWithCleanup config
    Task.yield (store, Task.fromIO (HasqlPool.release pool))


-- | Build the shared 'PostgresEventStore' connection config that the FileUpload
-- state-store pool runs on, from the declarative 'PostgresStateStore' backend.
-- WI-5 (#684): threads the operator's @pgSslMode@/@pgSslRootCert@ through so the
-- FileUpload pool honours DB_SSL_MODE exactly like the EventStore pool, closing
-- the silent-TLS-downgrade gap (ADR-0064). 'InMemoryStateStore' has no Postgres
-- connection config, so it maps to 'Nothing'.
toEventStoreConfig :: FileStateStoreBackend -> Maybe PostgresEventStore
toEventStoreConfig backend =
  case backend of
    FileUploadCore.InMemoryStateStore -> Nothing
    FileUploadCore.PostgresStateStore {pgHost, pgPort, pgDatabase, pgUser, pgPassword, pgSslMode, pgSslRootCert} ->
      Just
        ( def
            { host = pgHost,
              port = pgPort,
              databaseName = pgDatabase,
              user = pgUser,
              password = pgPassword,
              sslMode = pgSslMode,
              sslRootCert = pgSslRootCert
              , erasableApplicationScope = ""
            }
        )


-- | Create a connection pool from PostgresEventStore config.
--
-- The FileUpload state-store pool shares the EventStore config's 'poolSize'
-- field (ADR-0060): there is no independent FileUpload size knob — sizing the
-- shared connection budget once keeps the aggregate B1ms budget coherent.
createPool :: PostgresEventStore -> Task PostgresFileStoreError HasqlPool.Pool
createPool cfg = do
  let size = cfg.poolSize
  if size <= 0
    then
      Task.throw (InvalidPoolSize [fmt|poolSize must be > 0, got #{size}|])
    else
      case ConnectionConfig.toConnectionParams
             ConnectionConfig.ConnectionParams
               { host = cfg.host
               , databaseName = cfg.databaseName
               , user = cfg.user
               , password = cfg.password
               , port = cfg.port
               , sslMode = cfg.sslMode
               , sslRootCert = cfg.sslRootCert
               } of
        Err portErr -> Task.throw (InvalidPort portErr)
        Ok settings -> do
          let poolConfig = ConnectionConfig.toPoolConfig cfg.poolSize settings
          HasqlPool.acquire poolConfig
            |> Task.fromIO


-- | Create the file_upload_state table if it doesn't exist.
initializeTable :: HasqlPool.Pool -> Task PostgresFileStoreError ()
initializeTable pool = do
  let session = createTableSession
  runPool pool session


-- ==========================================================================
-- FileStateStore Implementation
-- ==========================================================================

-- | Get file state by FileRef
getStateImpl :: HasqlPool.Pool -> FileRef -> Task Text (Maybe FileUploadState)
getStateImpl pool (FileRef fileRefText) = do
  let session = selectStateSession fileRefText
  result <- runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])
  case result of
    Nothing -> Task.yield Nothing
    Just row -> do
      case deserializeState row of
        Err err -> Task.throw [fmt|Failed to deserialize state: #{err}|]
        Ok state -> Task.yield (Just state)


-- | Set file state (upsert)
setStateImpl :: HasqlPool.Pool -> FileRef -> FileUploadState -> Task Text ()
setStateImpl pool (FileRef fileRefText) state = do
  let row = serializeState fileRefText state
  let session = upsertStateSession row
  runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])


-- | Update state by applying an event atomically.
-- Uses SELECT FOR UPDATE to prevent race conditions between concurrent updates.
-- Returns an error if the existing row has corrupted state (rather than masking it).
updateStateImpl :: HasqlPool.Pool -> FileRef -> FileUploadEvent -> Task Text ()
updateStateImpl pool (FileRef fileRefText) event = do
  let session = updateStateAtomicSession fileRefText event
  result <- runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])
  case result of
    Err updateErr -> Task.throw updateErr
    Ok _ -> Task.yield ()


-- | Find an existing non-deleted file with matching owner and content hash.
findByContentHashImpl :: HasqlPool.Pool -> OwnerHash -> ContentHash -> Task Text (Maybe FileRef)
findByContentHashImpl pool (OwnerHash ownerHashText) (ContentHash contentHashText) = do
  let session = findByContentHashSession ownerHashText contentHashText
  result <- runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])
  case result of
    Nothing -> Task.yield Nothing
    Just fileRefText -> Task.yield (Just (FileRef fileRefText))


reserveCreationImpl :: HasqlPool.Pool -> FileCreation -> Task Text FileCreation
reserveCreationImpl pool candidate = do
  let session = reserveCreationSession candidate
  maybeCreation <- runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])
  case maybeCreation of
    Nothing -> Task.throw "Failed to read reserved file creation"
    Just creation -> Task.yield creation


publishRetainedImpl :: HasqlPool.Pool -> FileCreation -> Task Text ()
publishRetainedImpl pool creation = do
  let session = publishRetainedSession creation
  result <- runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])
  case result of
    Err err -> Task.throw err
    Ok _ -> Task.yield ()


-- ==========================================================================
-- Cleanup Queries (for external cleanup workers)
-- ==========================================================================

-- | Find all pending files that have expired.
-- Returns list of (FileRef, BlobKey) for cleanup.
--
-- IMPORTANT: Use the pool from 'newWithCleanup'. Do NOT create pools per-call.
--
-- @
-- (stateStore, pool) <- PostgresFileStore.newWithCleanup dbConfig
-- -- ... later in cleanup worker ...
-- expired <- PostgresFileStore.findExpiredPendingFiles pool currentTime
-- for_ expired $ \\(fileRef, blobKey) -> do
--   blobStore.delete blobKey
--   PostgresFileStore.deleteFileState pool fileRef
-- @
findExpiredPendingFiles ::
  HasqlPool.Pool ->
  Int64 ->  -- Current epoch time
  Task Text [(FileRef, BlobKey)]
findExpiredPendingFiles pool currentTime = do
  let session = selectExpiredPendingSession currentTime
  runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])


-- | Delete file state that has no canonical creation identity.
--
-- Canonical creation lifecycles and deletion tombstones are preserved so a
-- cleanup worker cannot erase the identity needed to prevent resurrection.
--
-- IMPORTANT: Use the pool from 'newWithCleanup'. Do NOT create pools per-call.
deleteFileState :: HasqlPool.Pool -> FileRef -> Task Text ()
deleteFileState pool (FileRef fileRefText) = do
  let session = deleteStateSession fileRefText
  runPool pool session
    |> Task.mapError (\err -> [fmt|Database error: #{show err}|])


-- ==========================================================================
-- Internal: Database Row Type
-- ==========================================================================

-- | Database row representation
data FileStateRow = FileStateRow
  { fileRef :: Text
  , status :: Text  -- "initial", "pending", "confirmed", "deleted"
  , blobKey :: Maybe Text
  , ownerHash :: Maybe Text
  , filename :: Maybe Text
  , contentType :: Maybe Text
  , sizeBytes :: Maybe Int64
  , uploadedAt :: Maybe Int64
  , expiresAt :: Maybe Int64
  , confirmedByRequestId :: Maybe Text
  , contentHash :: Maybe Text
  }
  deriving (Generic, Eq, Show)


-- | Serialize FileUploadState to database row
serializeState :: Text -> FileUploadState -> FileStateRow
serializeState fileRefText state = case state of
  Initial -> FileStateRow
    { fileRef = fileRefText
    , status = "initial"
    , blobKey = Nothing
    , ownerHash = Nothing
    , filename = Nothing
    , contentType = Nothing
    , sizeBytes = Nothing
    , uploadedAt = Nothing
    , expiresAt = Nothing
    , confirmedByRequestId = Nothing
    , contentHash = Nothing
    }
  Pending pending -> FileStateRow
    { fileRef = fileRefText
    , status = "pending"
    , blobKey = Just (unwrapBlobKey pending.metadata.blobKey)
    , ownerHash = Just (unwrapOwnerHash pending.ownerHash)
    , filename = Just pending.metadata.filename
    , contentType = Just pending.metadata.contentType
    , sizeBytes = Just pending.metadata.sizeBytes
    , uploadedAt = Just pending.metadata.uploadedAt
    , expiresAt = Just pending.expiresAt
    , confirmedByRequestId = Nothing
    , contentHash = Just (unwrapContentHash pending.metadata.contentHash)
    }
  Confirmed confirmed -> FileStateRow
    { fileRef = fileRefText
    , status = "confirmed"
    , blobKey = Just (unwrapBlobKey confirmed.metadata.blobKey)
    , ownerHash = Just (unwrapOwnerHash confirmed.ownerHash)
    , filename = Just confirmed.metadata.filename
    , contentType = Just confirmed.metadata.contentType
    , sizeBytes = Just confirmed.metadata.sizeBytes
    , uploadedAt = Just confirmed.metadata.uploadedAt
    , expiresAt = Nothing
    , confirmedByRequestId = Just confirmed.confirmedByRequestId
    , contentHash = Just (unwrapContentHash confirmed.metadata.contentHash)
    }
  Retained retained -> FileStateRow
    { fileRef = fileRefText
    , status = "retained"
    , blobKey = Just (unwrapBlobKey retained.metadata.blobKey)
    , ownerHash = Just (unwrapOwnerHash retained.ownerHash)
    , filename = Just retained.metadata.filename
    , contentType = Just retained.metadata.contentType
    , sizeBytes = Just retained.metadata.sizeBytes
    , uploadedAt = Just retained.metadata.uploadedAt
    , expiresAt = Nothing
    , confirmedByRequestId = Nothing
    , contentHash = Just (unwrapContentHash retained.metadata.contentHash)
    }
  Deleted -> FileStateRow
    { fileRef = fileRefText
    , status = "deleted"
    , blobKey = Nothing
    , ownerHash = Nothing
    , filename = Nothing
    , contentType = Nothing
    , sizeBytes = Nothing
    , uploadedAt = Nothing
    , expiresAt = Nothing
    , confirmedByRequestId = Nothing
    , contentHash = Nothing
    }


-- | Deserialize database row to FileUploadState
deserializeState :: FileStateRow -> Result Text FileUploadState
deserializeState row = case row.status of
  "initial" -> Ok Initial
  "deleted" -> Ok Deleted
  "pending" -> do
    blobKey <- requireField "blob_key" row.blobKey
    ownerHash <- requireField "owner_hash" row.ownerHash
    filename <- requireField "filename" row.filename
    contentType <- requireField "content_type" row.contentType
    sizeBytes <- requireField "size_bytes" row.sizeBytes
    uploadedAt <- requireField "uploaded_at" row.uploadedAt
    expiresAt <- requireField "expires_at" row.expiresAt
    let contentHash = case row.contentHash of
          Just ch -> ContentHash ch
          -- Legacy rows without content_hash: mapped to empty ContentHash for
          -- deserialization only. Safe because findByContentHashSession queries
          -- the actual DB column where NULL != any query parameter, so legacy
          -- rows are never returned by dedup lookups.
          Nothing -> ContentHash ""
    Ok (Pending Lifecycle.PendingFile
      { metadata = Lifecycle.FileMetadata
          { ref = FileRef row.fileRef
          , filename = filename
          , contentType = contentType
          , sizeBytes = sizeBytes
          , blobKey = BlobKey blobKey
          , uploadedAt = uploadedAt
          , contentHash = contentHash
          }
      , ownerHash = OwnerHash ownerHash
      , expiresAt = expiresAt
      })
  "confirmed" -> do
    blobKey <- requireField "blob_key" row.blobKey
    ownerHash <- requireField "owner_hash" row.ownerHash
    filename <- requireField "filename" row.filename
    contentType <- requireField "content_type" row.contentType
    sizeBytes <- requireField "size_bytes" row.sizeBytes
    uploadedAt <- requireField "uploaded_at" row.uploadedAt
    confirmedBy <- requireField "confirmed_by_request_id" row.confirmedByRequestId
    let contentHash = case row.contentHash of
          Just ch -> ContentHash ch
          -- Legacy rows without content_hash: mapped to empty ContentHash for
          -- deserialization only. Safe because findByContentHashSession queries
          -- the actual DB column where NULL != any query parameter, so legacy
          -- rows are never returned by dedup lookups.
          Nothing -> ContentHash ""
    Ok (Confirmed Lifecycle.ConfirmedFile
      { metadata = Lifecycle.FileMetadata
          { ref = FileRef row.fileRef
          , filename = filename
          , contentType = contentType
          , sizeBytes = sizeBytes
          , blobKey = BlobKey blobKey
          , uploadedAt = uploadedAt
          , contentHash = contentHash
          }
      , ownerHash = OwnerHash ownerHash
      , confirmedByRequestId = confirmedBy
      })
  "retained" -> do
    blobKey <- requireField "blob_key" row.blobKey
    ownerHash <- requireField "owner_hash" row.ownerHash
    filename <- requireField "filename" row.filename
    contentType <- requireField "content_type" row.contentType
    sizeBytes <- requireField "size_bytes" row.sizeBytes
    uploadedAt <- requireField "uploaded_at" row.uploadedAt
    contentHash <- requireField "content_hash" row.contentHash
    Ok (Retained Lifecycle.RetainedFile
      { metadata = Lifecycle.FileMetadata
          { ref = FileRef row.fileRef
          , filename = filename
          , contentType = contentType
          , sizeBytes = sizeBytes
          , blobKey = BlobKey blobKey
          , uploadedAt = uploadedAt
          , contentHash = ContentHash contentHash
          }
      , ownerHash = OwnerHash ownerHash
      })
  other -> Err [fmt|Unknown status: #{other}|]


-- | Helper to require a field
requireField :: Text -> Maybe a -> Result Text a
requireField fieldName maybeVal = case maybeVal of
  Nothing -> Err [fmt|Missing required field: #{fieldName}|]
  Just val -> Ok val


-- | Unwrap BlobKey
unwrapBlobKey :: BlobKey -> Text
unwrapBlobKey (BlobKey t) = t


unwrapFileRef :: FileRef -> Text
unwrapFileRef fileRef = case fileRef of
  FileRef text -> text


-- | Unwrap OwnerHash
unwrapOwnerHash :: OwnerHash -> Text
unwrapOwnerHash (OwnerHash t) = t


-- | Unwrap ContentHash
unwrapContentHash :: ContentHash -> Text
unwrapContentHash (ContentHash t) = t


-- ==========================================================================
-- Internal: SQL Sessions
-- ==========================================================================

-- | Run a session on the pool
runPool :: HasqlPool.Pool -> Session.Session a -> Task PostgresFileStoreError a
runPool pool session = do
  result <- HasqlPool.use pool session
    |> Task.fromIO
    |> Task.map Result.fromEither
  case result of
    Err err -> Task.throw (PoolError err)
    Ok val -> Task.yield val


-- | Create table if not exists
createTableSession :: Session.Session ()
createTableSession =
  Session.sql
    [fmt|
      CREATE TABLE IF NOT EXISTS file_upload_state (
        file_ref VARCHAR(255) PRIMARY KEY,
        status VARCHAR(20) NOT NULL,
        blob_key VARCHAR(500),
        owner_hash VARCHAR(255),
        filename VARCHAR(1000),
        content_type VARCHAR(255),
        size_bytes BIGINT,
        uploaded_at BIGINT,
        expires_at BIGINT,
        confirmed_by_request_id VARCHAR(255),
        content_hash VARCHAR(64),
        created_at TIMESTAMPTZ DEFAULT NOW(),
        updated_at TIMESTAMPTZ DEFAULT NOW()
      );

      ALTER TABLE file_upload_state
        ADD COLUMN IF NOT EXISTS content_hash VARCHAR(64);

      CREATE INDEX IF NOT EXISTS idx_file_upload_state_status
        ON file_upload_state(status);

      CREATE INDEX IF NOT EXISTS idx_file_upload_state_expires
        ON file_upload_state(expires_at)
        WHERE status = 'pending';

      CREATE INDEX IF NOT EXISTS idx_file_upload_state_owner
        ON file_upload_state(owner_hash);

      CREATE UNIQUE INDEX IF NOT EXISTS idx_file_upload_state_content_dedup
        ON file_upload_state(owner_hash, content_hash)
        WHERE status IN ('pending', 'confirmed')
          AND content_hash IS NOT NULL;

      CREATE TABLE IF NOT EXISTS file_creation (
        owner_hash VARCHAR(255) NOT NULL,
        creation_key VARCHAR(255) NOT NULL,
        file_ref VARCHAR(255) NOT NULL UNIQUE,
        blob_key VARCHAR(500) NOT NULL UNIQUE,
        filename VARCHAR(1000) NOT NULL,
        content_type VARCHAR(255) NOT NULL,
        size_bytes BIGINT NOT NULL,
        content_hash VARCHAR(64) NOT NULL,
        created_at BIGINT NOT NULL,
        PRIMARY KEY (owner_hash, creation_key)
      );
    |]


-- | Select state by file_ref
selectStateSession :: Text -> Session.Session (Maybe FileStateRow)
selectStateSession fileRefText = do
  let sql =
        "SELECT file_ref, status, blob_key, owner_hash, filename, content_type, \
        \size_bytes, uploaded_at, expires_at, confirmed_by_request_id, content_hash \
        \FROM file_upload_state WHERE file_ref = $1"
  let encoder = Encoders.param (Encoders.nonNullable Encoders.text)
  let decoder = Decoders.rowMaybe rowDecoder
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement fileRefText statement


-- | Row decoder for FileStateRow
rowDecoder :: Decoders.Row FileStateRow
rowDecoder = do
  fileRef <- Decoders.column (Decoders.nonNullable Decoders.text)
  status <- Decoders.column (Decoders.nonNullable Decoders.text)
  blobKey <- Decoders.column (Decoders.nullable Decoders.text)
  ownerHash <- Decoders.column (Decoders.nullable Decoders.text)
  filename <- Decoders.column (Decoders.nullable Decoders.text)
  contentType <- Decoders.column (Decoders.nullable Decoders.text)
  sizeBytes <- Decoders.column (Decoders.nullable Decoders.int8)
  uploadedAt <- Decoders.column (Decoders.nullable Decoders.int8)
  expiresAt <- Decoders.column (Decoders.nullable Decoders.int8)
  confirmedByRequestId <- Decoders.column (Decoders.nullable Decoders.text)
  contentHash <- Decoders.column (Decoders.nullable Decoders.text)
  pure FileStateRow
    { fileRef = fileRef
    , status = status
    , blobKey = blobKey
    , ownerHash = ownerHash
    , filename = filename
    , contentType = contentType
    , sizeBytes = sizeBytes
    , uploadedAt = uploadedAt
    , expiresAt = expiresAt
    , confirmedByRequestId = confirmedByRequestId
    , contentHash = contentHash
    }


-- | Upsert state (INSERT ... ON CONFLICT UPDATE)
upsertStateSession :: FileStateRow -> Session.Session ()
upsertStateSession row = do
  let sql =
        "INSERT INTO file_upload_state \
        \(file_ref, status, blob_key, owner_hash, filename, content_type, \
        \size_bytes, uploaded_at, expires_at, confirmed_by_request_id, content_hash, updated_at) \
        \VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, NOW()) \
        \ON CONFLICT (file_ref) DO UPDATE SET \
        \status = EXCLUDED.status, \
        \blob_key = EXCLUDED.blob_key, \
        \owner_hash = EXCLUDED.owner_hash, \
        \filename = EXCLUDED.filename, \
        \content_type = EXCLUDED.content_type, \
        \size_bytes = EXCLUDED.size_bytes, \
        \uploaded_at = EXCLUDED.uploaded_at, \
        \expires_at = EXCLUDED.expires_at, \
        \confirmed_by_request_id = EXCLUDED.confirmed_by_request_id, \
        \content_hash = EXCLUDED.content_hash, \
        \updated_at = NOW()"
  let encoder =
        ((\r -> r.fileRef) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\r -> r.status) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\r -> r.blobKey) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.ownerHash) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.filename) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.contentType) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.sizeBytes) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.uploadedAt) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.expiresAt) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.confirmedByRequestId) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.contentHash) >$< Encoders.param (Encoders.nullable Encoders.text))
  let decoder = Decoders.noResult
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement row statement


-- | Atomically update state by applying an event.
-- Uses a transaction with SELECT FOR UPDATE to prevent race conditions.
-- Returns an error if the existing row has corrupted/invalid state.
updateStateAtomicSession :: Text -> FileUploadEvent -> Session.Session (Result Text ())
updateStateAtomicSession fileRefText event =
  catchError
    (updateStateAtomicTransaction fileRefText event)
    rollbackFailedUpdateStateTransaction


updateStateAtomicTransaction :: Text -> FileUploadEvent -> Session.Session (Result Text ())
updateStateAtomicTransaction fileRefText event = do
  Session.sql "BEGIN"
  
  -- Ensure row exists (INSERT ... ON CONFLICT DO NOTHING) so SELECT FOR UPDATE has something to lock.
  -- This prevents race conditions for new file_refs where no row exists yet.
  ensureRowExistsSession fileRefText
  
  -- Get current state with SELECT FOR UPDATE (locks the row)
  maybeRow <- selectForUpdateSession fileRefText
  
  -- Apply event to get new state
  case maybeRow of
    Nothing -> do
      -- This shouldn't happen after ensureRowExistsSession, but handle gracefully
      Session.sql "ROLLBACK"
      pure (Err [fmt|Row not found after insert for file_ref: #{fileRefText}|])
    Just row -> do
      case deserializeState row of
        Err deserializeErr -> do
          -- Corrupted state - rollback and report error, don't overwrite with initialState
          Session.sql "ROLLBACK"
          pure (Err [fmt|Corrupted state for file_ref #{fileRefText}: #{deserializeErr}|])
        Ok currentState -> do
          let newState = Lifecycle.update event currentState
          let newRow = serializeState fileRefText newState
          -- Upsert new state
          upsertStateSession newRow
          -- Commit transaction
          Session.sql "COMMIT"
          pure (Ok ())


rollbackFailedUpdateStateTransaction :: Session.SessionError -> Session.Session (Result Text ())
rollbackFailedUpdateStateTransaction sessionError = do
  Session.sql "ROLLBACK"
  throwError sessionError


-- | Ensure a row exists for the given file_ref.
-- Uses INSERT ... ON CONFLICT DO NOTHING to create an initial state row if missing.
-- This allows SELECT FOR UPDATE to acquire a lock even for new file_refs.
ensureRowExistsSession :: Text -> Session.Session ()
ensureRowExistsSession fileRefText = do
  let initialRow = serializeState fileRefText Lifecycle.initialState
  let sql =
        "INSERT INTO file_upload_state \
        \(file_ref, status, blob_key, owner_hash, filename, content_type, \
        \size_bytes, uploaded_at, expires_at, confirmed_by_request_id, content_hash, updated_at) \
        \VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, NOW()) \
        \ON CONFLICT (file_ref) DO NOTHING"
  let encoder =
        ((\r -> r.fileRef) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\r -> r.status) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\r -> r.blobKey) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.ownerHash) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.filename) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.contentType) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.sizeBytes) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.uploadedAt) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.expiresAt) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.confirmedByRequestId) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.contentHash) >$< Encoders.param (Encoders.nullable Encoders.text))
  let decoder = Decoders.noResult
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement initialRow statement


-- | Select state with FOR UPDATE lock (for atomic updates)
selectForUpdateSession :: Text -> Session.Session (Maybe FileStateRow)
selectForUpdateSession fileRefText = do
  let sql =
        "SELECT file_ref, status, blob_key, owner_hash, filename, content_type, \
        \size_bytes, uploaded_at, expires_at, confirmed_by_request_id, content_hash \
        \FROM file_upload_state WHERE file_ref = $1 FOR UPDATE"
  let encoder = Encoders.param (Encoders.nonNullable Encoders.text)
  let decoder = Decoders.rowMaybe rowDecoder
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement fileRefText statement


-- | SQL session for content hash lookup.
findByContentHashSession :: Text -> Text -> Session.Session (Maybe Text)
findByContentHashSession ownerHashText contentHashText = do
  let sql =
        "SELECT file_ref FROM file_upload_state \
        \WHERE owner_hash = $1 AND content_hash = $2 \
        \AND status IN ('pending', 'confirmed') \
        \LIMIT 1"
  let encoder =
        (Prelude.fst >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> (Prelude.snd >$< Encoders.param (Encoders.nonNullable Encoders.text))
  let decoder = Decoders.rowMaybe (Decoders.column (Decoders.nonNullable Decoders.text))
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement (ownerHashText, contentHashText) statement


reserveCreationSession :: FileCreation -> Session.Session (Maybe FileCreation)
reserveCreationSession candidate = do
  let insertSql =
        "INSERT INTO file_creation \
        \(owner_hash, creation_key, file_ref, blob_key, filename, content_type, size_bytes, content_hash, created_at) \
        \VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9) \
        \ON CONFLICT (owner_hash, creation_key) DO NOTHING"
  let insertEncoder =
        ((\creation -> unwrapOwnerHash creation.ownerHash) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> creation.creationKey) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> unwrapFileRef creation.fileRef) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> unwrapBlobKey creation.blobKey) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> creation.filename) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> creation.contentType) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> creation.sizeBytes) >$< Encoders.param (Encoders.nonNullable Encoders.int8))
        <> ((\creation -> unwrapContentHash creation.contentHash) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\creation -> creation.createdAt) >$< Encoders.param (Encoders.nonNullable Encoders.int8))
  let insertStatement = Statement (Text.toBytes insertSql |> Bytes.unwrap) insertEncoder Decoders.noResult True
  Session.statement candidate insertStatement
  let selectSql =
        "SELECT owner_hash, creation_key, file_ref, blob_key, filename, content_type, size_bytes, content_hash, created_at \
        \FROM file_creation WHERE owner_hash = $1 AND creation_key = $2"
  let selectEncoder =
        (Prelude.fst >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> (Prelude.snd >$< Encoders.param (Encoders.nonNullable Encoders.text))
  let selectDecoder = Decoders.rowMaybe fileCreationDecoder
  let selectStatement = Statement (Text.toBytes selectSql |> Bytes.unwrap) selectEncoder selectDecoder True
  Session.statement (unwrapOwnerHash candidate.ownerHash, candidate.creationKey) selectStatement


fileCreationDecoder :: Decoders.Row FileCreation
fileCreationDecoder = do
  ownerHash <- Decoders.column (Decoders.nonNullable Decoders.text)
  creationKey <- Decoders.column (Decoders.nonNullable Decoders.text)
  fileRef <- Decoders.column (Decoders.nonNullable Decoders.text)
  blobKey <- Decoders.column (Decoders.nonNullable Decoders.text)
  filename <- Decoders.column (Decoders.nonNullable Decoders.text)
  contentType <- Decoders.column (Decoders.nonNullable Decoders.text)
  sizeBytes <- Decoders.column (Decoders.nonNullable Decoders.int8)
  contentHash <- Decoders.column (Decoders.nonNullable Decoders.text)
  createdAt <- Decoders.column (Decoders.nonNullable Decoders.int8)
  pure FileCreation
    { ownerHash = OwnerHash ownerHash
    , creationKey = creationKey
    , fileRef = FileRef fileRef
    , blobKey = BlobKey blobKey
    , filename = filename
    , contentType = contentType
    , sizeBytes = sizeBytes
    , contentHash = ContentHash contentHash
    , createdAt = createdAt
    }


publishRetainedSession :: FileCreation -> Session.Session (Result Text ())
publishRetainedSession creation = do
  let fileRefText = unwrapFileRef creation.fileRef
  let row = serializeState fileRefText (retainedState creation)
  let sql =
        "INSERT INTO file_upload_state \
        \(file_ref, status, blob_key, owner_hash, filename, content_type, \
        \size_bytes, uploaded_at, expires_at, confirmed_by_request_id, content_hash, updated_at) \
        \VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, NOW()) \
        \ON CONFLICT (file_ref) DO UPDATE SET \
        \status = EXCLUDED.status, \
        \blob_key = EXCLUDED.blob_key, \
        \owner_hash = EXCLUDED.owner_hash, \
        \filename = EXCLUDED.filename, \
        \content_type = EXCLUDED.content_type, \
        \size_bytes = EXCLUDED.size_bytes, \
        \uploaded_at = EXCLUDED.uploaded_at, \
        \expires_at = EXCLUDED.expires_at, \
        \confirmed_by_request_id = EXCLUDED.confirmed_by_request_id, \
        \content_hash = EXCLUDED.content_hash, \
        \updated_at = NOW() \
        \WHERE file_upload_state.status = 'initial'"
  let encoder =
        ((\r -> r.fileRef) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\r -> r.status) >$< Encoders.param (Encoders.nonNullable Encoders.text))
        <> ((\r -> r.blobKey) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.ownerHash) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.filename) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.contentType) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.sizeBytes) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.uploadedAt) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.expiresAt) >$< Encoders.param (Encoders.nullable Encoders.int8))
        <> ((\r -> r.confirmedByRequestId) >$< Encoders.param (Encoders.nullable Encoders.text))
        <> ((\r -> r.contentHash) >$< Encoders.param (Encoders.nullable Encoders.text))
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder Decoders.noResult True
  Session.statement row statement
  maybeRow <- selectStateSession fileRefText
  case maybeRow of
    Nothing -> pure (Err "File state row is missing")
    Just stateRow -> case deserializeState stateRow of
      Err err -> pure (Err err)
      Ok Deleted -> pure (Err "Deleted file cannot be restored")
      Ok (Retained current) ->
        if current == retainedFileFromCreation creation
          then pure (Ok ())
          else pure (Err "File reference already belongs to another retained file")
      Ok _ -> pure (Err "File reference already has another lifecycle state")


retainedState :: FileCreation -> FileUploadState
retainedState creation = Retained (retainedFileFromCreation creation)


retainedFileFromCreation :: FileCreation -> Lifecycle.RetainedFile
retainedFileFromCreation creation = Lifecycle.RetainedFile
  { metadata = Lifecycle.FileMetadata
      { ref = creation.fileRef
      , filename = creation.filename
      , contentType = creation.contentType
      , sizeBytes = creation.sizeBytes
      , blobKey = creation.blobKey
      , uploadedAt = creation.createdAt
      , contentHash = creation.contentHash
      }
  , ownerHash = creation.ownerHash
  }


-- | Select expired pending files for cleanup
selectExpiredPendingSession :: Int64 -> Session.Session [(FileRef, BlobKey)]
selectExpiredPendingSession currentTime = do
  let sql =
        "SELECT file_ref, blob_key FROM file_upload_state \
        \WHERE status = 'pending' AND expires_at < $1 AND blob_key IS NOT NULL"
  let encoder = Encoders.param (Encoders.nonNullable Encoders.int8)
  let decoder = Decoders.rowList do
        fileRef <- Decoders.column (Decoders.nonNullable Decoders.text)
        blobKey <- Decoders.column (Decoders.nonNullable Decoders.text)
        pure (FileRef fileRef, BlobKey blobKey)
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement currentTime statement


-- | Delete a file state record
deleteStateSession :: Text -> Session.Session ()
deleteStateSession fileRefText = do
  let sql =
        "DELETE FROM file_upload_state \
        \WHERE file_ref = $1 \
        \AND NOT EXISTS (\
        \  SELECT 1 FROM file_creation \
        \  WHERE file_creation.file_ref = file_upload_state.file_ref\
        \)"
  let encoder = Encoders.param (Encoders.nonNullable Encoders.text)
  let decoder = Decoders.noResult
  let statement = Statement (Text.toBytes sql |> Bytes.unwrap) encoder decoder True
  Session.statement fileRefText statement
