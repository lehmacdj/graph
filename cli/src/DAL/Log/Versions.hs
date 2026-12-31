-- | The data of nodes in a graph of the design to build, as commands read it:
-- data that is in conflict is refused with a list of its contents
-- (docs/storage-sync-next/data-conflicts-in-use.md)
module DAL.Log.Versions
  ( nodeContent,
    nodeBytes,
    nodeBytesOrFile,
    bytesOrFileOf,
    dataContents,
    quotedContents,
    versionContent,
    contentsHere,
    contentsInConflict,
  )
where

import DAL.Log.Blobs (BlobNotDownloaded (..), hashHex, tryStreamBlob)
import DAL.Log.Database
import DAL.Log.Labels (toNFC)
import DAL.Log.Operation (Content (..))
import DAL.Log.Store
import DAL.SQLite.Database
import Data.ByteString qualified as B
import Data.Text qualified as T
import Data.Text.Encoding
  ( decodeUtf8Chunk,
    startUtf8State,
    strictBuilderToText,
    validateUtf8More,
  )
import Data.Time (getTimeZone, getZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Graph.Versions
import Models.FileData
import Models.NID
import MyPrelude

-- | The node's data, if it has data. This fails with 'BlobNotDownloaded' if
-- that is not on this device, and if the data is in conflict.
nodeBytes :: Transaction -> NID -> IO (Maybe ByteString)
nodeBytes tx n =
  nodeBytesOrFile tx n >>= traverse (either pure (readFile . (.path)))

-- | 'nodeBytes', but the file of a blob, which is intact
nodeBytesOrFile :: Transaction -> NID -> IO (Maybe (Either ByteString FileData))
nodeBytesOrFile tx n = nodeContent tx n >>= bytesOrFileOf tx n

-- | 'nodeBytesOrFile' for one content of the node's data
bytesOrFileOf ::
  Transaction -> NID -> Content -> IO (Maybe (Either ByteString FileData))
bytesOrFileOf tx n = \case
  Deleted -> pure Nothing
  content@(Content digest _ _) ->
    tryContent bytesOrFile tx content
      >>= either throwIO (maybe (throwIO (BlobNotDownloaded n digest)) (pure . Just))

-- | What the node's data is, which may not be on this device. This fails if
-- the data is in conflict.
nodeContent :: Transaction -> NID -> IO Content
nodeContent tx n =
  nodeData (connection tx) n >>= \case
    NoData -> pure Deleted
    HasData content -> withLengthOfIntactFile tx content
    Conflict _ -> do
      now <- zonedTimeToLocalTime <$> getZonedTime
      throwIO . conflictError now n =<< quotedContents tx n

-- | The content of the node's data with this hash (or the deletion), which is
-- a current version of it, and its bytes if it is on this device
versionContent :: Transaction -> NID -> Maybe ByteString -> IO Content
versionContent tx n digest =
  dataVersions (connection tx) n
    >>= withLengthOfIntactFile tx
      . fromMaybe Deleted
      . find ((== digest) . contentDigest)
      . bestFirst
      . map (.content)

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
    content <- versionContent tx n (contentDigest v.content)
    label <- deviceLabel conn v.device
    pure
      DataContent
        { hash = contentDigest v.content,
          size = case content of
            Content _ size _ -> fromIntegral size
            Deleted -> 0,
          device = label,
          writtenAt = utcToLocalTime zone written
        }
  where
    conn = connection tx

-- | 'dataContents' for a list of them, which reads each that is on this device
quotedContents :: Transaction -> NID -> IO [QuotedContent]
quotedContents tx n =
  dataContents tx n >>= traverse \c -> do
    here <- versionContent tx n c.hash >>= contentHere starts tx n
    pure
      QuotedContent
        { content = c,
          start = join (ifHere here),
          isReadable = case here of
            Damaged _ -> False
            NotReadable _ -> False
            _ -> True
        }
  where
    starts =
      ContentReader
        { ofBytes = \bytes -> guard (B.isValidUtf8 bytes) *> startOf bytes,
          ofBlob = \dir digest -> do
            seen <- newIORef (Just ("", startUtf8State))
            found <- tryStreamBlob dir digest \piece ->
              modifyIORef' seen (>>= addPiece piece)
            end <- readIORef seen
            pure (fmap (\_ -> startIfText end) <$> found)
        }
    -- the first KiB, as long as all may be UTF-8
    addPiece piece (begun, state) = do
      state' <- snd (validateUtf8More state piece)
      let begun' = if length begun < 1024 then take 1024 (begun <> piece) else begun
      begun' `seq` Just (begun', state')
    startIfText end = do
      (begun, state) <- end
      guard (state == startUtf8State)
      startOf begun

-- | Each content that isn't a deletion, by its hash, if it is on this device: the
-- bytes, or the file of a blob, which is only read to see that it is intact
contentsHere ::
  Transaction -> NID -> IO (Map ByteString (ContentHere (Either ByteString FileData)))
contentsHere tx n = do
  versions <- dataVersions (connection tx) n
  mapFromList <$> for (ordNub (mapMaybe (contentDigest . (.content)) versions)) \digest ->
    (digest,) <$> (versionContent tx n (Just digest) >>= contentHere bytesOrFile tx n)

-- | The bytes, or the file of a blob, once it has been read to see that it is
-- intact
bytesOrFile :: ContentReader (Either ByteString FileData)
bytesOrFile =
  ContentReader
    { ofBytes = Left,
      ofBlob = \dir digest ->
        fmap (fmap Right) <$> tryStreamBlob dir digest (\_ -> pure ())
    }

-- | How many different contents the node's data is in conflict between, 0 if it
-- is not in conflict
contentsInConflict :: Connection -> NID -> IO Int
contentsInConflict conn n =
  nodeData conn n <&> \case
    Conflict versions ->
      length . asSet . setFromList $ map (contentDigest . (.content)) versions
    _ -> 0

-- | The start of the first line of a text, given that or its first KiB, which can
-- end inside of a character. Data with U+0000 is no text.
startOf :: ByteString -> Maybe Text
startOf bytes
  | '\0' `elem` text = Nothing
  | otherwise = Just (T.map printableChar shown <> if shown == text then "" else "…")
  where
    (decoded, _, _) = decodeUtf8Chunk bytes
    text = strictBuilderToText decoded
    firstLine = T.takeWhile (/= '\n') text
    shown = take 24 (fromMaybe firstLine (stripSuffix "\r" firstLine))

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
