-- | The dates that a file system keeps of a file or folder
module Models.FileDates where

import MyPrelude

-- | Each if it is known
data FileDates = FileDates
  { created :: Maybe UTCTime,
    modified :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)

noFileDates :: FileDates
noFileDates = FileDates Nothing Nothing
