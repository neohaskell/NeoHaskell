-- | Describe validated upload metadata visible to a command.
module Service.FileUpload.ResolvedFile (ResolvedFile (..)) where

import Basics
import DateTime (DateTime)
import Json qualified
import Service.FileUpload.Core (BlobKey, FileRef)
import Text (Text)


-- | A resolved file with validated metadata
-- This is what commands see in RequestContext.files
data ResolvedFile = ResolvedFile
  { ref :: FileRef
  -- ^ The original file reference
  , filename :: Text
  -- ^ Original filename
  , contentType :: Text
  -- ^ MIME content type
  , sizeBytes :: Int64
  -- ^ File size in bytes (Int64 to match FileUploadConfig.maxFileSizeBytes)
  , uploadedAt :: DateTime
  -- ^ When the file was uploaded
  , blobKey :: BlobKey
  -- ^ Internal key for blob retrieval (not exposed to commands)
  }
  deriving (Generic, Eq, Show)


instance Json.ToJSON ResolvedFile


instance Json.FromJSON ResolvedFile
