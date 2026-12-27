-- | The data of nodes in a graph of the design to build, as commands read it:
-- data that is in conflict is refused with a list of its contents
-- (docs/storage-sync-next/data-conflicts-in-use.md)
module DAL.Log.Versions
  ( nodeContent,
    nodeBytes,
    bytesOf,
    dataContents,
    versionContent,
    contentsHere,
    contentsInConflict,
  )
where

import DAL.Log.Blobs (BlobNotDownloaded (..), blobDamaged, blobLength, hashHex)
import DAL.Log.Database
import DAL.Log.Labels (toNFC)
import DAL.Log.Operation (Content (..))
import DAL.Log.Store
import DAL.SQLite.Database
import Data.Char (isPrint)
import Data.Text qualified as T
import Data.Time (getTimeZone, getZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Error.UserError
import Graph.Versions
import Models.NID
import MyPrelude

-- | The node's data, if it has data. This fails with 'BlobNotDownloaded' if
-- that is not on this device, and if the data is in conflict.
nodeBytes :: Transaction -> NID -> IO (Maybe ByteString)
nodeBytes tx n = nodeContent tx n >>= bytesOf tx n

-- | The bytes of one content of the node's data
bytesOf :: Transaction -> NID -> Content -> IO (Maybe ByteString)
bytesOf tx n = \case
  Deleted -> pure Nothing
  content@(Content digest _ _) ->
    contentBytes tx content >>= maybe (throwIO (BlobNotDownloaded n digest)) (pure . Just)

-- | What the node's data is, which may not be on this device. This fails if
-- the data is in conflict.
nodeContent :: Transaction -> NID -> IO Content
nodeContent tx n =
  nodeData (connection tx) n >>= \case
    NoData -> pure Deleted
    HasData content -> withLengthOfFile tx content
    Conflict _ -> do
      now <- zonedTimeToLocalTime <$> getZonedTime
      throwIO . conflictError now n =<< dataContents tx n

-- | The content of the node's data with this hash (or the deletion), which is
-- a current version of it, and its bytes if it is on this device
versionContent :: Transaction -> NID -> Maybe ByteString -> IO Content
versionContent tx n digest =
  dataVersions (connection tx) n
    >>= withLengthOfFile tx
      . fromMaybe Deleted
      . find ((== digest) . contentDigest)
      . sortOn (not . isInline)
      . map (.content)
  where
    isInline = \case
      Content _ _ (Just _) -> True
      _ -> False

-- | The different contents of the node's data, the earliest first. Data that is
-- not in conflict has one, or none.
dataContents :: Transaction -> NID -> IO [DataContent]
dataContents tx n = do
  versions <- dataVersions conn n
  let firsts = foldl' (\seen v -> if any (same v) seen then seen else seen <> [v]) [] versions
      same v w = contentDigest v.content == contentDigest w.content
  for firsts \v -> do
    let Hlc wall _ = v.hlc
        written = posixSecondsToUTCTime (fromIntegral wall / 1000)
    zone <- getTimeZone written
    -- one version of a content may have it inline and another not
    content <- versionContent tx n (contentDigest v.content)
    here <- contentHere tx n content
    label <- deviceLabel conn v.device
    pure
      DataContent
        { hash = contentDigest v.content,
          size = case content of
            Content _ size _ -> fromIntegral size
            Deleted -> 0,
          start = bytesHere here >>= startOf,
          device = label,
          writtenAt = utcToLocalTime zone written
        }
  where
    conn = connection tx

-- | The bytes of each content that isn't a deletion, by its hash, if they are on
-- this device
contentsHere :: Transaction -> NID -> IO (Map ByteString ContentHere)
contentsHere tx n = do
  versions <- dataVersions (connection tx) n
  mapFromList <$> for (ordNub (mapMaybe (contentDigest . (.content)) versions)) \digest ->
    (digest,) <$> (versionContent tx n (Just digest) >>= contentHere tx n)

contentHere :: Transaction -> NID -> Content -> IO ContentHere
contentHere tx n content =
  try (contentBytes tx content) >>= \case
    Left (e :: UserError) -> pure (NotReadable (OtherError ("the data of " <> tshow n <> ": " <> tshow e)))
    Right (Just bytes) -> pure (Here bytes)
    Right Nothing -> case content of
      Content digest _ Nothing -> do
        isThere <- isJust <$> blobLength dir digest
        pure (if isThere then Damaged (blobDamaged dir (BlobNotDownloaded n digest)) else NotHere)
      _ -> pure NotHere
  where
    dir = graphDirectory tx

-- | How many different contents the node's data is in conflict between, 0 if it
-- is not in conflict
contentsInConflict :: Connection -> NID -> IO Int
contentsInConflict conn n =
  nodeData conn n <&> \case
    Conflict versions ->
      length . asSet . setFromList $ map (contentDigest . (.content)) versions
    _ -> 0

-- | The start of the first line of a text
startOf :: ByteString -> Maybe Text
startOf bytes = case eitherDecodeUtf8 bytes of
  Right text
    | all isPrint firstLine ->
        Just if shown == text then text else shown <> "…"
    where
      firstLine = T.takeWhile (/= '\n') text
      shown = take 24 firstLine
  _ -> Nothing

-- | What the user calls a device: its name, which the sync engine learned, with
-- the first digits of its id where two have that name, or names that only look
-- the same
deviceLabel :: Connection -> ByteString -> IO Text
deviceLabel conn device = do
  own <- ownDevice conn
  names <- query conn "SELECT device, name FROM device" []
  let named = [(d, T.strip name) | [SQLBlob d, SQLText name] <- names]
      shortId = take 6 (hashHex device)
      label = case lookup device named of
        Just name
          | not (null name) ->
              if length (filter ((== toNFC name) . toNFC . snd) named) > 1
                then name <> " (" <> shortId <> ")"
                else name
        _ -> shortId
      labelOfOwn
        | label == shortId = "this device"
        | otherwise = label <> " (this device)"
  pure (if device == own then labelOfOwn else label)
