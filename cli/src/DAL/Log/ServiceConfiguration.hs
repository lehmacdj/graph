-- | The configuration of the sync service, which @ge@ only reads
-- (docs/storage-sync-next/commands-and-configuration.md, Sync configuration)
module DAL.Log.ServiceConfiguration
  ( Configured (..),
    configured,
    Entry (..),
    Mark (..),
    parseEntry,
    serviceFile,
  )
where

import Data.Aeson (Value (..), withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.Text qualified as T
import MyPrelude
import System.Directory (canonicalizePath, getHomeDirectory)

-- | What the configuration has of a graph, as far as @ge@ needs it
data Entry = Entry
  { directory :: FilePath,
    pausedSince :: Maybe UTCTime,
    recoveries :: [Mark]
  }
  deriving stock (Show, Eq)

-- | A recovery that waits, runs, or was interrupted. Nothing syncs the graph
-- until it ends.
data Mark = Mark {kind :: Text, since :: UTCTime}
  deriving stock (Show, Eq)

instance FromJSON Mark where
  parseJSON = withObject "mark" \o -> do
    _ :: Text <- o .: "id"
    Mark <$> o .: "kind" <*> o .: "since"

data Configured
  = -- | The file can't be read, or there is none.
    Unknown
  | NotConfigured
  | -- | The graph has only an entry that can't be read, and why it can't.
    Unreadable Text
  | Configured Entry
  deriving stock (Show, Eq)

newtype Configuration = Configuration {graphs :: [Value]}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | Reads an entry, or says why it can't be read, such as "it has no bucket",
-- without a value, which can be a secret. The sync service reads the entries by
-- the same rules (SyncService/ServiceConfiguration.swift), and
-- shared/service-configuration.json checks both.
parseEntry :: Value -> Either Text Entry
parseEntry (Object o) = do
  directory <- unpack <$> text "directory"
  addresses <- traverse text ["endpoint", "bucket", "region", "prefix"]
  pausedSince <- field "pausedSince"
  recoveries <- fromMaybe [] <$> field "recoveries"
  when (any ("?" `isInfixOf`) (take 2 addresses) || any hasSignature addresses) $
    Left "it has a query or a signature, which only credentials may have"
  pure Entry {..}
  where
    text :: Text -> Either Text Text
    text key = field key >>= maybe (Left ("it has no " <> key)) Right
    field :: (FromJSON a) => Text -> Either Text (Maybe a)
    field key =
      maybe (Left ("its " <> key <> " can't be read")) Right $
        parseMaybe (.:? Key.fromText key) o
    hasSignature address = "=" `isSuffixOf` address || "sig=" `isInfixOf` T.toLower address
parseEntry _ = Left "it is no JSON object"

configured :: FilePath -> IO Configured
configured dir = handle (\(_ :: IOException) -> pure Unknown) do
  content <- readFile =<< serviceFile "config.json"
  case eitherDecodeStrict content of
    Left _ -> pure Unknown
    Right (Configuration entries) -> do
      place <- canonicalizePath dir
      own <- filterM (fmap (== Just place) . traverse canonicalizePath . directoryOf) entries
      let (unreadable, readable) = partitionEithers (map parseEntry own)
      pure case (readable, unreadable) of
        (entry : _, _) -> Configured entry
        ([], reason : _) -> Unreadable reason
        ([], []) -> NotConfigured
  where
    directoryOf = \case
      Object o | Just (String path) <- KeyMap.lookup "directory" (o :: KeyMap Value) -> Just (unpack path)
      _ -> Nothing

-- | A file of the sync service, which can be missing
serviceFile :: FilePath -> IO FilePath
serviceFile name =
  (</> "Library/Application Support/graph-syncd" </> name) <$> getHomeDirectory
