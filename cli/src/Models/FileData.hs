module Models.FileData where

import MyPrelude

-- | A file whose content is to be written elsewhere, so that no program has to
-- hold it (docs/storage-sync-next/blobs.md: "They never hold a whole blob of
-- more than 1 MiB in memory")
data FileData = FileData
  { path :: FilePath,
    -- | the SHA-256 hash of the content, by which who copies the file sees that
    -- it changed since
    digest :: ByteString,
    size :: Int64
  }
  deriving stock (Eq, Show, Generic)
