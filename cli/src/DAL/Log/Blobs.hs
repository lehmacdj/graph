{-# LANGUAGE CPP #-}

-- | The blob files of a graph (docs/storage-sync-next/blobs.md, "The local
-- store"): @blobs/<aa>/<hash>@, each named by the SHA-256 hash of its content.
module DAL.Log.Blobs
  ( contentOf,
    storeBlob,
    storeBlobs,
    storeFiles,
    hashFile,
    readingFile,
    copyOfFile,
    withoutLastByte,
    readingData,
    dataDigest,
    smallOr,
    fileContent,
    contentOfNewGraph,
    flushNewBlobs,
    readBlob,
    tryReadBlob,
    tryStreamBlob,
    blobLength,
    blobIsIntact,
    listBlobs,
    copyBlob,
    maximumBlobSize,
    hashHex,
    blobsDirectory,
    blobPath,
    syncDirectory,

    -- * Blobs that aren't there
    BlobNotDownloaded (..),
    TextsNotDownloaded (..),
    blobGone,
    blobLost,
    blobMissing,
    blobDamaged,

    -- * Tests
    spec_logBlobs,
  )
where

import Control.Concurrent (forkIO, myThreadId, yield)
import Control.Exception (AsyncException (UserInterrupt), allowInterrupt)
import Control.Exception qualified as E
import DAL.Log.ContentHash
import DAL.Log.Operation
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString qualified as B
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Lazy qualified as L
import Error.SystemFailure (systemReason)
import Error.UserError
import Foreign.C.Error (throwErrnoIfMinus1Retry_)
import Foreign.C.Types (CInt (..))
import GHC.Conc (BlockReason (BlockedOnException), ThreadStatus (ThreadBlocked), threadStatus)
import GHC.IO.Exception (IOException (ioe_filename))
import Models.FileData
import Models.NID
import MyPrelude hiding (from, openFile)
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
    listDirectory,
    removeDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameFile,
  )
import System.FilePath (takeDirectory)
import System.IO (openBinaryFile, openBinaryTempFile)
import System.IO.Unsafe (unsafeInterleaveIO)
import System.Posix.Files (fileSize, getFileStatus, isDirectory, isRegularFile, setFdMode, setFileMode, setFileSize)
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadOnly),
    closeFd,
    defaultFileFlags,
    handleToFd,
    openFd,
  )
import System.Posix.Types (Fd (..))
import Utils.Testing.External
#if defined(darwin_HOST_OS)
import Foreign.C.Error (eINTR, getErrno)
#endif

-- | The 64 lowercase hex digits of a hash
hashHex :: ByteString -> Text
hashHex = decodeUtf8 . toStrict . toLazyByteString . byteStringHex

-- | Where the blobs of the graph in this directory are
blobsDirectory :: FilePath -> FilePath
blobsDirectory graphDir = graphDir </> "blobs"

-- | Where the blob with this hash is, in the graph in this directory
blobPath :: FilePath -> ByteString -> FilePath
blobPath graphDir digest =
  blobsDirectory graphDir </> unpack (take 2 hex) </> unpack hex
  where
    hex = hashHex digest

-- | The largest content that a writer takes: 4 GiB
maximumBlobSize :: Int64
maximumBlobSize = 4 * 1024 * 1024 * 1024

-- | Content for a set-data of the graph in this directory: inline if it is at
-- most 1 KiB, and otherwise stored as a blob. Not in a transaction, which
-- would hold up other writers.
contentOf :: FilePath -> LByteString -> IO Content
contentOf graphDir = inlineOr (storeBlob graphDir)

-- | 'contentOf' for a file and a graph that nobody uses yet, whose blobs are on
-- stable storage only after a 'flushNewBlobs' that follows: this only hands them
-- to the drive, since having the drive empty its cache for each of many files
-- takes minutes
contentOfNewGraph :: FilePath -> FilePath -> IO Content
contentOfNewGraph graphDir file = withBinaryFile file ReadMode \h -> do
  -- before any of it is copied, which takes long and may fill the disk
  hFileSize h >>= refuseTooLarge
  readPieces h >>= inlineOr \bytes ->
    fmap fileContent . writeBlob graphDir syncToDrive bytes $ \temporary digest -> do
      let path = blobPath graphDir digest
      createDirectoryIfMissing True (takeDirectory path)
      renameFile temporary path

-- | Fail if a writer takes no content of this size
refuseTooLarge :: (Integral a) => a -> IO ()
refuseTooLarge size =
  when (toInteger size > toInteger maximumBlobSize) . throwIO . OtherError $
    "the data is larger than 4 GiB, the most that a graph can hold in one"
      <> " node (blob-too-large)"

inlineOr :: (LByteString -> IO Content) -> LByteString -> IO Content
inlineOr store = fmap (either inlineContent id) . smallOr store

-- | What travels in a change, or else what the action makes of a blob
smallOr :: (LByteString -> IO a) -> LByteString -> IO (Either ByteString a)
smallOr store bytes
  | L.null (L.drop 1024 bytes) = pure (Left (toStrict bytes))
  | otherwise = Right <$> store bytes

fileContent :: FileData -> Content
fileContent file = Content file.digest file.size Nothing

-- | Get the blobs of a new graph, which were handed to the drive, onto stable
-- storage, with their names
flushNewBlobs :: FilePath -> IO ()
flushNewBlobs graphDir = do
  names <- listDirectory blobs
  syncTogether ([blobs </> name | name <- names] <> [blobs, graphDir])
  where
    blobs = blobsDirectory graphDir

-- | Store a blob in the graph in this directory, reading the content as it is
-- written. When this returns, the file is complete on stable storage, so a
-- transaction that refers to it may commit.
storeBlob :: FilePath -> LByteString -> IO Content
storeBlob graphDir = fmap runIdentity . storeBlobs graphDir . Identity

-- | 'storeBlob' for several, which the drive empties its cache for only twice:
-- before the files get their names, so that no name is there without its
-- content, and after it. If one can't be written, none gets its name. Until then
-- all that are new are temporary files, which stay if the program is killed: so
-- not too many at once.
storeBlobs :: (Traversable t) => FilePath -> t LByteString -> IO (t Content)
storeBlobs graphDir =
  fmap (fmap fileContent) . storeTogether graphDir . fmap (\bytes store -> store bytes)

-- | 'storeBlobs' for those of the files that are blobs, each of which is then
-- given as the blob file. If a file can't be read, this gives the reason, and
-- the others are stored.
storeFiles :: FilePath -> [FilePath] -> IO [Either IOException (Either ByteString FileData)]
storeFiles graphDir files =
  storeTogether graphDir [\store -> readingFile file (smallOr store) | file <- files]

-- | What 'storeFiles' would give for a file, without storing it
hashFile :: FilePath -> IO (Either IOException (Either ByteString FileData))
hashFile file =
  readingFile file . smallOr $
    fmap (uncurry (FileData file)) . hashPieces (\size _ -> refuseTooLarge size)

-- | Give the action the content of the file, which is read as the action uses
-- it, or the reason why it can't be read. An error about another file fails.
readingFile :: FilePath -> (LByteString -> IO a) -> IO (Either IOException a)
readingFile file action =
  (Right <$> withBinaryFile file ReadMode (readPieces >=> action)) `catch` \e ->
    if ioe_filename e == Just file then pure (Left e) else throwIO e

-- | What a file holds that another program can still write to: its bytes, or a new
-- file in the directory if it is a blob, so that all who read that read the same. If
-- the program is killed meanwhile, that stays, so its name says what it is. An
-- interrupt ends this also where interrupts are masked, since it can take seconds.
copyOfFile :: FilePath -> FilePath -> IO (Either ByteString FileData)
copyOfFile file directory = withBinaryFile file ReadMode \h -> do
  -- before any of it is copied
  hFileSize h >>= refuseTooLarge
  readPieces h >>= smallOr \bytes ->
    bracketOnError (openBinaryTempFile directory "ge-copy-possibly-incomplete-.tmp") removeTemporary \(copy, target) -> do
      (digest, size) <-
        hashPieces (\size piece -> allowInterrupt >> refuseTooLarge size >> hPut target piece) bytes
      hClose target
      pure (FileData copy digest size)

-- | Take the last byte off data, a file's in that file
withoutLastByte :: Either ByteString FileData -> IO (Either ByteString FileData)
withoutLastByte = \case
  Left bytes -> pure (Left (B.dropEnd 1 bytes))
  Right file -> do
    setFileSize file.path (fromIntegral file.size - 1)
    hashFile file.path >>= either throwIO pure

-- | Give the action the data, a file's as the action uses it
readingData :: Either ByteString FileData -> (LByteString -> IO a) -> IO a
readingData content action = case content of
  Left bytes -> action (fromStrict bytes)
  Right file -> withBinaryFile file.path ReadMode (readPieces >=> action)

dataDigest :: Either ByteString FileData -> ByteString
dataDigest = either contentHash (.digest)

-- | Run each action with what stores a blob, and have all blobs in place when
-- this returns ('storeBlobs')
storeTogether ::
  (Traversable t) => FilePath -> t ((LByteString -> IO FileData) -> IO a) -> IO (t a)
storeTogether graphDir actions = do
  temporaries <- newIORef []
  digests <- newIORef []
  flip onException (readIORef temporaries >>= traverse_ (removeIfThere . fst)) do
    results <- pooledForConcurrentlyN 8 actions \action -> action \bytes -> do
      stored <- writeBlob graphDir syncToDrive bytes \temporary digest -> do
        isStored <- blobIsIntact graphDir digest
        if isStored
          then removeFile temporary
          else atomicModifyIORef' temporaries \others -> ((temporary, blobPath graphDir digest) : others, ())
      atomicModifyIORef' digests \others -> (stored.digest : others, ())
      pure stored
    new <- readIORef temporaries
    syncTogether (map fst new)
    for_ new \(temporary, path) -> do
      createDirectoryIfMissing True (takeDirectory path)
      renameFile temporary path
    -- also for a file or directory that was there: whoever made it may have been
    -- killed before this
    directories <- ordNub . map (takeDirectory . blobPath graphDir) <$> readIORef digests
    syncTogether (directories <> [blobsDirectory graphDir | not (null directories)])
    pure results

-- | Write a blob to a temporary file, reading the content as it is written, and
-- flush that. The last action, given the file and its hash, moves it to its
-- place.
writeBlob ::
  FilePath -> (Fd -> IO ()) -> LByteString -> (FilePath -> ByteString -> IO ()) -> IO FileData
writeBlob graphDir flush bytes place =
  bracketOnError create removeTemporary \(temporary, h) -> do
    -- (a file can have grown since its size was read)
    (digest, size) <- hashPieces (\size piece -> refuseTooLarge size >> hPut h piece) bytes
    fd <- handleToFd h
    flip finally (closeFd fd) do
      setFdMode fd 0o644
      flush fd
    place temporary digest
    pure (FileData (blobPath graphDir digest) digest size)
  where
    create = openBinaryTempFile (blobsDirectory graphDir) "blob.tmp"

removeTemporary :: (FilePath, Handle) -> IO ()
removeTemporary (temporary, h) = hClose h `finally` removeIfThere temporary

removeIfThere :: FilePath -> IO ()
removeIfThere path =
  removeFile path `catch` \e -> unless (isDoesNotExistError e) (throwIO e)

-- | Whether there is a file for the blob that holds what its name says. One
-- that doesn't counts as absent.
blobIsIntact :: FilePath -> ByteString -> IO Bool
blobIsIntact graphDir digest =
  tryStreamBlob graphDir digest (\_ -> pure ()) >>= either throwIO (pure . isJust)

-- | The hashes of the blobs that the graph in this directory has files for, and
-- the directories that can't be read, each with the reason. Other files, such as
-- the temporary ones of 'storeBlob', are left out.
listBlobs :: FilePath -> IO ([(FilePath, Text)], [ByteString])
listBlobs graphDir = do
  (unreadable, names) <- list (blobsDirectory graphDir)
  below <- for (sort names) \name -> do
    let directory = blobsDirectory graphDir </> name
    -- (this fails if the directory of all blobs can be listed but not entered)
    (notEntered, isDirectory') <-
      (([],) . isDirectory <$> getFileStatus directory) `catch` failed False (blobsDirectory graphDir)
    (notListed, hashes) <-
      if isDirectory' then fmap (mapMaybe (hashIn name)) <$> list directory else pure mempty
    pure (notEntered <> notListed, hashes)
  let (failures, hashes) = concat below
  -- one reason for each directory is enough
  pure (unreadable <> mapToList (mapFromList failures :: Map FilePath Text), hashes)
  where
    list directory = (([],) <$> listDirectory directory) `catch` failed [] directory
    failed :: a -> FilePath -> IOException -> IO ([(FilePath, Text)], a)
    failed none directory e =
      pure ([(directory, systemReason e) | not (isDoesNotExistError e)], none)
    hashIn directory name = case convertFromBase Base16 (encodeUtf8 (pack name :: Text)) of
      Right digest
        | length digest == 32,
          blobPath graphDir digest == blobsDirectory graphDir </> directory </> name ->
            Just digest
      _ -> Nothing

-- | Copy the blob with this hash from the graph in the first directory to the
-- one in the second, which nobody uses yet: a copy that is cut short has the
-- blob's name. If the blob can't be read or is damaged, it isn't there, and this
-- gives the reason.
--
-- The file is on stable storage only after a 'flushNewBlobs' that follows.
copyBlob :: FilePath -> FilePath -> ByteString -> IO (Maybe Text)
copyBlob graphDir newDir digest =
  reading openFile >>= \case
    Left why -> pure (Just why)
    Right Nothing -> pure (Just "it is no regular file (blob-damaged)")
    Right (Just source) -> flip finally (hClose source) do
      createDirectoryIfMissing True (takeDirectory path)
      target <- openBinaryFile path WriteMode
      hashing <- beginHashing
      failure <- copyChunks source target hashing `onException` hClose target
      bracket (handleToFd target) closeFd \fd ->
        when (isNothing failure) $ syncToDrive fd
      when (isJust failure) $ removeFile path
      pure failure
  where
    path = blobPath newDir digest
    -- (reading a pipe could wait for ever)
    openFile = do
      let from = blobPath graphDir digest
      isFile <- isRegularFile <$> getFileStatus from
      if isFile then Just <$> openBinaryFile from ReadMode else pure Nothing
    -- (what writing fails with is no fault of the blob)
    reading action = either (\(e :: IOException) -> Left (systemReason e)) Right <$> try action
    copyChunks source target hashing =
      reading (B.hGetSome source 1048576) >>= \case
        Left why -> pure (Just why)
        Right "" -> do
          actual <- endHashing hashing
          pure $
            justIfTrue
              (actual /= digest)
              "it is damaged: it doesn't hold what its name says (blob-damaged)"
        Right chunk -> do
          hPut target chunk
          hashPiece hashing chunk
          copyChunks source target hashing

-- | The content of the blob with this hash, unless it is absent or damaged
readBlob :: FilePath -> ByteString -> IO (Maybe ByteString)
readBlob graphDir digest =
  tryReadBlob graphDir digest >>= either throwIO pure

-- | 'readBlob', giving the error of a file that is there and can't be read. An
-- error that isn't about the file, as when too many are open, still fails.
tryReadBlob :: FilePath -> ByteString -> IO (Either UserError (Maybe ByteString))
tryReadBlob graphDir digest =
  tryIfPresent path $ withBinaryFile path ReadMode \h -> do
    bytes <- hGetContents h
    pure (justIfTrue (contentHash bytes == digest) bytes)
  where
    path = blobPath graphDir digest

-- | 'tryReadBlob' for a content of any size, whose pieces the action gets as they
-- are read, before it is known whether the blob is intact. If it is, this gives
-- its file.
tryStreamBlob ::
  FilePath -> ByteString -> (ByteString -> IO ()) -> IO (Either UserError (Maybe FileData))
tryStreamBlob graphDir digest each =
  tryIfPresent path $ withBinaryFile path ReadMode \h -> do
    (actual, size) <- readPieces h >>= hashPieces (const each)
    pure (justIfTrue (actual == digest) (FileData path digest size))
  where
    path = blobPath graphDir digest

-- | The length of the blob's file, if there is one. The file may be one that
-- can't be opened.
blobLength :: FilePath -> ByteString -> IO (Maybe Int64)
blobLength graphDir digest =
  ifPresent path (Just . fromIntegral . fileSize <$> getFileStatus path)
  where
    path = blobPath graphDir digest

ifPresent :: FilePath -> IO (Maybe a) -> IO (Maybe a)
ifPresent path action = tryIfPresent path action >>= either throwIO pure

tryIfPresent :: FilePath -> IO (Maybe a) -> IO (Either UserError (Maybe a))
tryIfPresent path action =
  (Right <$> action) `catch` failed
  where
    failed e
      | isDoesNotExistError e = pure (Right Nothing)
      | isFullError e = throwIO notReadable
      | otherwise = pure (Left notReadable)
      where
        notReadable =
          OtherError $ "can't read " <> pack path <> " (blob-not-readable): " <> systemReason e

-- | The data of the node is a blob that is not on this device
data BlobNotDownloaded = BlobNotDownloaded NID ByteString
  deriving stock (Eq, Show, Generic)

instance Exception BlobNotDownloaded where
  displayException (BlobNotDownloaded nid digest) =
    unpack $
      "the data of "
        <> tshow nid
        <> " is not on this device (blob-not-downloaded "
        <> hashHex digest
        <> ")"

-- | The texts of labels with these hashes, each with its label, are to be
-- waited for, and are not on this device
newtype TextsNotDownloaded = TextsNotDownloaded (Map ByteString NID)
  deriving stock (Eq, Show, Generic)

instance Exception TextsNotDownloaded

-- | A blob that was stored in the graph in this directory is not there any
-- more
blobGone :: FilePath -> ByteString -> UserError
blobGone graphDir digest =
  OtherError $
    "a blob that was stored in "
      <> pack (blobsDirectory graphDir)
      <> " is gone again; try again (blob-gone "
      <> hashHex digest
      <> ")"

-- | What 'BlobNotDownloaded' is in a graph in this directory that isn't
-- synced: damage, which this can't repair
blobLost :: FilePath -> BlobNotDownloaded -> IO UserError
blobLost graphDir missing@(BlobNotDownloaded _ digest) = do
  isThere <- doesFileExist (blobPath graphDir digest)
  pure ((if isThere then blobDamaged else blobMissing) graphDir missing)

-- | If there is no file for the blob
blobMissing :: FilePath -> BlobNotDownloaded -> UserError
blobMissing graphDir (BlobNotDownloaded nid digest) =
  OtherError $
    "the data of "
      <> tshow nid
      <> " is missing: there is no file "
      <> pack (blobPath graphDir digest)
      <> " (blob-missing)"

-- | If there is a file for the blob that doesn't hold it
blobDamaged :: FilePath -> BlobNotDownloaded -> UserError
blobDamaged graphDir (BlobNotDownloaded nid digest) =
  OtherError $
    "the data of "
      <> tshow nid
      <> " is damaged on this device: "
      <> pack (blobPath graphDir digest)
      <> " doesn't hold what its name says (blob-damaged "
      <> hashHex digest
      <> ")"

-- | Flush a directory's entries to stable storage: a rename into it is
-- durable once this returns
syncDirectory :: FilePath -> IO ()
syncDirectory directory = withFd directory syncToStableStorage

-- | Flush files and directories to stable storage: each is handed to the drive,
-- which then empties its cache once
syncTogether :: [FilePath] -> IO ()
syncTogether paths = do
  for_ paths (`withFd` syncToDrive)
  for_ (lastMay paths) (`withFd` syncToStableStorage)

withFd :: FilePath -> (Fd -> IO a) -> IO a
withFd path =
  bracket (openFd path ReadOnly defaultFileFlags {cloexec = True}) closeFd

-- | Flush what was written to the file to stable storage: on Apple
-- platforms @fsync@ doesn't, and @F_FULLFSYNC@ does (where the file system
-- doesn't support it, @fsync@ is what there is)
syncToStableStorage :: Fd -> IO ()
#if defined(darwin_HOST_OS)
syncToStableStorage file@(Fd fd) = do
  result <- c_fcntl fd c_F_FULLFSYNC 0
  when (result == -1) $
    getErrno >>= \e -> if e == eINTR then syncToStableStorage file else syncToDrive file
#else
syncToStableStorage = syncToDrive
#endif

-- | Hand what was written to the file to the drive, which on Apple platforms may
-- still have it only in its cache
syncToDrive :: Fd -> IO ()
syncToDrive (Fd fd) = throwErrnoIfMinus1Retry_ "fsync" (c_fsync fd)

-- (safe, so that other threads run while this one waits for the drive)
foreign import capi safe "unistd.h fsync" c_fsync :: CInt -> IO CInt

#if defined(darwin_HOST_OS)
foreign import capi safe "fcntl.h fcntl" c_fcntl :: CInt -> CInt -> CInt -> IO CInt

foreign import capi "fcntl.h value F_FULLFSYNC" c_F_FULLFSYNC :: CInt
#endif

spec_logBlobs :: Spec
spec_logBlobs = do
  let inGraph test = withSystemTempDirectory "blobs" \dir -> do
        createDirectoryIfMissing True (blobsDirectory dir)
        test dir
      large = replicate 3000 7
      digest = contentHash large
  it "keeps content over 1 KiB as a blob, named by SHA-256" $ inGraph \dir -> do
    contentOf dir (L.replicate 1024 7)
      `shouldReturn` inlineContent (replicate 1024 7)
    contentOf dir (L.fromStrict large) `shouldReturn` Content digest 3000 Nothing
    readBlob dir digest `shouldReturn` Just large
    -- and leaves no temporary file
    _ <- storeBlob dir (L.fromStrict large)
    listDirectory (blobsDirectory dir) `shouldReturn` [unpack (take 2 (hashHex digest))]
  it "stores several, also the same one twice, or none if one can't be written" $ inGraph \dir -> do
    let contents = [replicate (1500 + n `mod` 30) (fromIntegral n) | n <- [1 .. 40 :: Int]] <> [large, large]
        failing = L.fromStrict large <> impureThrow (userError "can't be read")
    storeBlobs dir (map L.fromStrict contents <> [failing]) `shouldThrow` anyIOException
    listDirectory (blobsDirectory dir) `shouldReturn` []
    stored <- storeBlobs dir (map L.fromStrict contents)
    stored `shouldBe` [Content (contentHash c) (fromIntegral (length c)) Nothing | c <- contents]
    for_ contents \c -> readBlob dir (contentHash c) `shouldReturn` Just c
    names <- listDirectory (blobsDirectory dir)
    filter ((/= 2) . length) names `shouldBe` []
    storeBlobs dir [] `shouldReturn` []
  it "ends a copy for an interrupt also while those are masked, and leaves nothing of it" $ inGraph \dir -> do
    let file = dir </> "file"
        copies = dir </> "copies"
    writeFile file (replicate 5000000 7)
    createDirectoryIfMissing True copies
    copying <- myThreadId
    copied <- E.try . mask_ $ do
      interrupting <- forkIO (throwTo copying UserInterrupt)
      let untilItWaits = threadStatus interrupting >>= \s -> unless (s == ThreadBlocked BlockedOnException) (yield >> untilItWaits)
      untilItWaits
      void $ copyOfFile file copies
    copied `shouldBe` Left UserInterrupt
    listDirectory copies `shouldReturn` []
  it "stores the files that can be read, and says why another can't be" $ inGraph \dir -> do
    let named name = dir </> name
    writeFile (named "large") large
    writeFile (named "small") ("small" :: ByteString)
    writeFile (named "secret") large
    setFileMode (named "secret") 0
    let files = map named ["large", "missing", "small", "secret"]
        shown = map (first ioe_filename)
        given path = [Right (Right (FileData path digest 3000)), Left (Just (named "missing")), Right (Left "small"), Left (Just (named "secret"))]
    hashed <- traverse hashFile files
    shown hashed `shouldBe` given (named "large")
    listDirectory (blobsDirectory dir) `shouldReturn` []
    stored <- storeFiles dir files
    shown stored `shouldBe` given (blobPath dir digest)
    readBlob dir digest `shouldReturn` Just large
    -- that the graph can't be written is no fault of the file
    removeDirectoryRecursive (blobsDirectory dir)
    storeFiles dir [named "large"] `shouldThrow` \e ->
      ioe_filename e /= Just (named "large")
  it "gives no file its name before all of them are flushed" $ inGraph \dir -> do
    -- while the second is written, what is there under temporary names becomes
    -- files that can't be opened, and so not flushed either
    rest <- unsafeInterleaveIO do
      written <- listDirectory (blobsDirectory dir)
      for_ written \name -> do
        let path = blobsDirectory dir </> name
        removeFile path
        writeFile path ("" :: ByteString)
        setFileMode path 0
      pure "rest"
    storeBlobs dir [L.fromStrict large, L.fromStrict large <> L.fromStrict rest]
      `shouldThrow` isPermissionError
    listDirectory (blobsDirectory dir) `shouldReturn` []
  it "refuses a file above the largest size before it copies any of it" $ inGraph \dir -> do
    let file = dir </> "file"
    writeFile file ("" :: ByteString)
    -- (sparse, so it takes no space)
    setFileSize file (fromIntegral maximumBlobSize + 1)
    -- to begin a copy would fail otherwise, without this directory
    removeDirectory (blobsDirectory dir)
    contentOfNewGraph dir file `shouldThrow` \(e :: UserError) ->
      "(blob-too-large)" `isInfixOf` tshow e
    listDirectory dir `shouldReturn` ["file"]
  it "takes a damaged file for none, and replaces it" $ inGraph \dir -> do
    _ <- storeBlob dir (L.fromStrict large)
    writeFile (blobPath dir digest) ("wrong" :: ByteString)
    readBlob dir digest `shouldReturn` Nothing
    _ <- storeBlob dir (L.fromStrict large)
    readBlob dir digest `shouldReturn` Just large
    readBlob dir (contentHash "absent") `shouldReturn` Nothing
