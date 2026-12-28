-- | The configuration of the sync service, which @ge@ only reads
-- (docs/storage-sync-next/commands-and-configuration.md, Sync configuration)
module DAL.Log.ServiceConfiguration
  ( Configured (..),
    configured,
    Entry (..),
    Mark (..),
    parseEntry,
    timeOf,
    serviceFile,
  )
where

import Data.Aeson (Value (..), withObject, withText, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.Types (parseMaybe)
import Data.Attoparsec.Text (Parser, char, count, endOfInput, option, parseOnly, satisfy, takeWhile1)
import Data.Char (digitToInt)
import Data.Text qualified as T
import Data.Time (fromGregorianValid)
import MyPrelude hiding (second)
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
    kind <- o .: "kind"
    Time since <- o .: "since"
    pure Mark {..}

newtype Time = Time UTCTime

instance FromJSON Time where
  parseJSON = withText "time" $ either (fail . show) (pure . Time) . parseOnly timeOf

-- | A time such as @2027-01-15T08:00:00Z@, also with a fraction of a second or
-- an offset such as @+01:00@ in place of the @Z@. Nothing else, so that the
-- sync service takes the same ones (`strictTime` in SyncService/LockedFile.swift).
timeOf :: Parser UTCTime
timeOf = do
  date <- fromGregorianValid <$> (toInteger <$> digits 4) <* char '-' <*> digits 2 <* char '-' <*> digits 2
  day <- maybe (fail "no such day") pure date
  _ <- char 'T'
  time <- clock
  second <- char ':' *> digits 2
  guard $ second < 60
  fraction <- option "0" $ char '.' *> takeWhile1 isAsciiDigit
  offset <- 0 <$ char 'Z' <|> (id <$ char '+' <|> negate <$ char '-') <*> clock
  endOfInput
  let part = foldl' (\n c -> 10 * n + toRational (digitToInt c)) 0 (unpack fraction) / 10 ^ length fraction
  pure $ addUTCTime (fromRational $ toRational ((time - offset) * 60 + second) + part) (UTCTime day 0)
  where
    -- minutes
    clock = do
      (hour, minute) <- (,) <$> digits 2 <* char ':' <*> digits 2
      guard $ hour < 24 && minute < 60
      pure $ hour * 60 + minute
    digits :: Int -> Parser Int
    digits n = foldl' (\m c -> 10 * m + digitToInt c) 0 <$> count n (satisfy isAsciiDigit)
    isAsciiDigit c = c >= '0' && c <= '9'

data Configured
  = -- | The file can't be read, or there is none.
    Unknown
  | NotConfigured
  | -- | The graph has an entry that can't be read, and why it can't. Whether it
    -- has others too doesn't matter, since nobody knows what this one meant.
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
parseEntry value = do
  directory <- directoryOf value
  o <- fields value
  let text = textOf o
      field :: (FromJSON a) => Text -> Either Text (Maybe a)
      field = fieldOf o
  addresses <- traverse text ["endpoint", "bucket", "region", "prefix"]
  pausedSince <- fmap (\(Time time) -> time) <$> field "pausedSince"
  recoveries <- fromMaybe [] <$> field "recoveries"
  when (any ("?" `isInfixOf`) (take 2 addresses) || any hasSignature addresses) $
    Left "it has a query or a signature, which only credentials may have"
  pure Entry {..}
  where
    hasSignature address = "=" `isSuffixOf` address || "sig=" `isInfixOf` T.toLower address

-- | The entry's directory, also if something else of the entry can't be read
directoryOf :: Value -> Either Text FilePath
directoryOf value = do
  o <- fields value
  directory <- unpack <$> textOf o "directory"
  when (null directory || '\0' `elem` directory) $ Left "its directory can't be read"
  unless ("/" `isPrefixOf` directory) $ Left "its directory is no absolute path"
  pure directory

fields :: Value -> Either Text (KeyMap Value)
fields = \case
  Object o -> Right o
  _ -> Left "it is no JSON object"

fieldOf :: (FromJSON a) => KeyMap Value -> Text -> Either Text (Maybe a)
fieldOf o key =
  maybe (Left ("its " <> key <> " can't be read")) Right $
    parseMaybe (.:? Key.fromText key) o

textOf :: KeyMap Value -> Text -> Either Text Text
textOf o key = fieldOf o key >>= maybe (Left ("it has no " <> key)) Right

configured :: FilePath -> IO Configured
configured dir = handle (\(_ :: IOException) -> pure Unknown) do
  content <- readFile =<< serviceFile "config.json"
  case eitherDecodeStrict content of
    Left _ -> pure Unknown
    Right (Configuration entries) -> do
      place <- canonicalizePath dir
      own <- filterM (either (const (pure False)) (leadsTo place) . directoryOf) entries
      let (unreadable, readable) = partitionEithers (map parseEntry own)
      pure case (unreadable, readable) of
        (reason : _, _) -> Unreadable reason
        ([], entry : _) -> Configured entry
        ([], []) -> NotConfigured
  where
    -- a path that can't be looked at is that of another graph
    leadsTo place path =
      handle (\(_ :: IOException) -> pure False) $ (== place) <$> canonicalizePath path

-- | A file of the sync service, which can be missing
serviceFile :: FilePath -> IO FilePath
serviceFile name =
  (</> "Library/Application Support/graph-syncd" </> name) <$> getHomeDirectory
