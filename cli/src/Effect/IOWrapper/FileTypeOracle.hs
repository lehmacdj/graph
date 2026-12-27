{-# LANGUAGE TemplateHaskell #-}

-- |
-- Effect for testing the filetype of a data file. Underlyingly uses file(1)
-- shell command.
module Effect.IOWrapper.FileTypeOracle
  ( runFileTypeOracle,
    getFileTypeInfo,
    examineContents,
    examineContent,
    examineFile,
    FileTypeOracle (..),
  )
where

import Control.Lens.Regex.ByteString as ByteString
import Control.Lens.Regex.Text as Text
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import Models.ContentType
import Models.FileTypeInfo
import Models.MimeType
import MyPrelude
import System.Process.Typed

data FileTypeOracle :: Effect where
  GetFileTypeInfo ::
    Either ByteString FilePath -> FileTypeOracle m (Maybe FileTypeInfo)
  -- | What each content shows of its type, given the names or URLs that it is
  -- imported from. None if file(1) can't be asked and the content isn't text.
  -- file(1) is a process for each: not to be waited for in a transaction.
  ExamineContents :: [([Text], ByteString)] -> FileTypeOracle m [Maybe Evidence]

makeEffect ''FileTypeOracle

examineContent :: (FileTypeOracle :> r) => [Text] -> ByteString -> Eff r (Maybe Evidence)
examineContent names content = join . headMay <$> examineContents [(names, content)]

examineIO :: [Text] -> ByteString -> IO (Maybe Evidence)
examineIO names content =
  askForType [] (Left content) >>= \case
    Just answer -> Just <$> evaluate (examine answer names (fromStrict content))
    Nothing -> do
      e <- evaluate (examine (MimeType "application" "octet-stream") names (fromStrict content))
      pure (guard (e.shown /= Unrecognized) $> e)

-- | What file(1) says
askForType :: [String] -> Either ByteString FilePath -> IO (Maybe MimeType)
askForType options source =
  tryAny (readProcessStdout_ (fileCommand ("--mime-type" : options) source)) <&> \case
    -- a program for several architectures has a line for each
    Right output -> headMay (lines (decodeUtf8 (toStrict output))) >>= parseMimeType . toLower . T.strip
    Left _ -> Nothing

-- | What a file's content shows of its type. It is read to its end only if it
-- may be text. None if file(1) can't be asked.
examineFile :: [Text] -> FilePath -> IO (Maybe Evidence)
examineFile names path =
  askForType ["--dereference"] (Right path) >>= traverse \answer ->
    withBinaryFile path ReadMode $
      L.hGetContents >=> \content -> do
        let start = L.take 65536 content
        evaluate (examine answer names (if 0 `L.elem` start || answer == pdf then start else content))

-- | Extension lookup table for mimetypes where file(1) can't determine
-- extension
extensionLookupTable :: Map MimeType Text
extensionLookupTable =
  mapFromList
    [ (MimeType "video" "mp4", "mp4")
    ]

-- | Handle files where the file(1) command cannot identify the type
getHeuristicFileTypeInfo :: Either ByteString FilePath -> IO (Maybe FileTypeInfo)
getHeuristicFileTypeInfo source = withEarlyReturnIO do
  -- Read only first 20 bytes to check for HTML
  contents <- case source of
    Left bs -> pure bs
    Right fp -> readFile fp
  text <-
    eitherDecodeUtf8 contents
      `onLeft_` (returnEarly . Just)
        (FileTypeInfo (MimeType "application" "octet-stream") "")
  _ <-
    eitherDecodeStrict @AesonValue contents
      `onRight_` (returnEarly . Just)
        (FileTypeInfo (MimeType "application" "json") "json")
  -- must check before XML as HTML can match XML regex
  when (has [ByteString.regex|^.{0,20}<!DOCTYPE html|] contents) $
    returnEarly (Just (FileTypeInfo (MimeType "text" "html") "html"))
  when (has [Text.regex|^\s{0,20}<\?xml|] (T.stripStart text)) $
    returnEarly (Just (FileTypeInfo (MimeType "application" "xml") "xml"))
  when (has [Text.regex|^[a-z]{1,10}://|] (T.stripStart text)) $
    returnEarly (Just (FileTypeInfo (MimeType "text" "uri-list") "uri"))
  pure . Just $ FileTypeInfo (MimeType "text" "plain") "txt"

fileCommand ::
  [String] -> Either ByteString FilePath -> ProcessConfig () () ()
fileCommand extraArgs source =
  let fp = case source of
        Left _ -> "-"
        Right path -> path
      -- the path last, since it may start with a dash
      args = "--brief" : extraArgs <> ["--", fp]
      stdinSpec = case source of
        Left bs -> byteStringInput (fromStrict bs)
        Right _ -> nullStream
   in proc "file" args & setStdin stdinSpec

-- | Get mimetype using file(1) command
getMimetypeIO :: (MonadIO m) => Either ByteString FilePath -> m (Maybe MimeType)
getMimetypeIO source = liftIO . withEarlyReturnIO $ do
  let process = fileCommand ["--mime-type"] source
  output <-
    liftIO (try @_ @SomeException (readProcessStdout_ process))
      `onLeftM_` returnEarly @(Maybe MimeType) Nothing
  pure $ parseMimeType (T.strip (decodeUtf8 (toStrict output)))

-- Returns the first extension if multiple are available
getFileExtensionIO :: (MonadIO m) => Either ByteString FilePath -> m (Maybe Text)
getFileExtensionIO source = liftIO . withEarlyReturnIO $ do
  let process = fileCommand ["--extension"] source
  output <-
    liftIO (try @_ @SomeException (readProcessStdout_ process))
      `onLeftM_` returnEarly @(Maybe Text) Nothing
  -- file can return more than one extension (e.g., "jpeg/jpg/jpe/jfif")
  case T.split (== '/') (decodeUtf8 (toStrict output)) of
    (ext : _) -> pure $ Just ext
    [] -> returnEarly @(Maybe Text) Nothing

-- | Get both mimetype and extension with fallback logic
-- Ported from Python's get_mimetype_and_extension function
-- Returns Nothing if the file doesn't exist or we fail to determine the type
getFileTypeInfoIO :: Either ByteString FilePath -> IO (Maybe FileTypeInfo)
getFileTypeInfoIO source = liftIO . withEarlyReturnIO $ do
  m_mimeType <- getMimetypeIO source
  m_extension <- getFileExtensionIO source
  case (m_mimeType, m_extension) of
    (Just mimeType, Just extension) ->
      returnEarly . Just $ FileTypeInfo {..}
    (Just mimeType, Nothing)
      | Just extension <- extensionLookupTable ^. at mimeType ->
          returnEarly . Just $ FileTypeInfo {..}
      | otherwise -> do
          liftIO (getHeuristicFileTypeInfo source) <&> \case
            Just heuristicInfo
              | heuristicInfo.mimeType == mimeType -> Just heuristicInfo
            _ -> Nothing
    (Nothing, Just extension) -> do
      sayErr "warning: identified extension but no mimetype"
      let mimeType = MimeType "application" "octet-stream"
      returnEarly . Just $ FileTypeInfo {..}
    (Nothing, Nothing) ->
      liftIO $ getHeuristicFileTypeInfo source

-- | Run FileTypeOracle effect
runFileTypeOracle ::
  (IOE :> r) =>
  Eff (FileTypeOracle : r) a ->
  Eff r a
runFileTypeOracle = interpret \_ -> \case
  GetFileTypeInfo source -> liftIO $ getFileTypeInfoIO source
  ExamineContents contents -> liftIO $ pooledMapConcurrentlyN 8 (uncurry examineIO) contents
