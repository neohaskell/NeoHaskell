-- | Persist replay positions independently of the query storage backend.
module Service.QueryObjectStore.CheckpointStore (CheckpointStore (..), QueryObjectStoreError (..)) where

import Basics
import Maybe (Maybe)
import Task (Task)
import Text (Text)


-- | Errors produced by the query object store.
data QueryObjectStoreError
  = ConnectionFailed Text
    -- ^ Unable to acquire Postgres connection.
  | StatementFailed Text
    -- ^ Hasql statement execution failed.
  | DecodingFailed Text
    -- ^ Hasql result decoder failed.
  deriving (Eq, Show, Generic)


-- | Operations for hash-aware checkpoint management.
--
-- This is separate from the QueryObjectStore trait (which handles
-- generic per-instance state). Checkpoint operations carry the
-- query_name and query_hash explicitly, which the trait API does not.
--
-- Created by createCheckpointStore from a live Pool; tests may supply
-- a mock CheckpointStore without a real Postgres connection.
data CheckpointStore = CheckpointStore
  { -- | Fetch the minimum persisted position for a query whose hash matches.
    --
    -- Returns Nothing when no rows for (queryName, queryHash) exist —
    -- i.e., the query has never been persisted or the hash has changed.
    resumeFromCheckpoint :: Text -> Text -> Task QueryObjectStoreError (Maybe Int64)
    -- | Delete all rows for a query whose hash does NOT match queryHash.
    --
    -- Called before a full replay when a schema change is detected.
  , deleteStaleHash :: Text -> Text -> Task QueryObjectStoreError Unit
    -- | Persist (query_name, query_hash, position) for checkpoint resume.
    --
    -- Uses CAS-on-position (ADR-0059 §"Concurrency & persistence", hazard H2):
    -- the row is only updated if the incoming position is strictly greater than
    -- the stored position. A nil UUID is used as the checkpoint marker row key,
    -- keeping checkpoint rows separate from per-instance trait rows.
  , writeCheckpoint :: Text -> Text -> Int64 -> Task QueryObjectStoreError Unit
  }
