-- | Supply the state operations used throughout the file lifecycle.
module Service.FileUpload.FileStateStore (FileStateStore (..)) where

import Maybe (Maybe)
import Service.FileUpload.Core (FileRef, FileUploadEvent, FileCreation, OwnerHash, ContentHash)
import Service.FileUpload.Lifecycle (FileUploadState)
import Task (Task)
import Text (Text)


-- | Interface for storing file upload state.
-- This allows different backends (in-memory, event-sourced, database).
data FileStateStore = FileStateStore
  { getState :: FileRef -> Task Text (Maybe FileUploadState)
  -- ^ Get the current state for a file reference
  , setState :: FileRef -> FileUploadState -> Task Text ()
  -- ^ Set the state for a file reference
  , updateState :: FileRef -> FileUploadEvent -> Task Text ()
  -- ^ Apply an event to update state
  , findByContentHash :: OwnerHash -> ContentHash -> Task Text (Maybe FileRef)
  -- ^ Find an existing non-deleted file with matching owner and content hash
  , reserveCreation :: FileCreation -> Task Text FileCreation
  -- ^ Atomically select the canonical reservation for an owner and key
  , publishRetained :: FileCreation -> Task Text ()
  -- ^ Publish a retained lifecycle state after its blob has been stored
  }
