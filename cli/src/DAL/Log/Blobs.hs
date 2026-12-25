{-# LANGUAGE CPP #-}

-- | The blob files of a graph (docs/storage-sync-next/blobs.md, "The local
-- store"): @blobs/<aa>/<hash>@, each named by the SHA-256 hash of its content.
module DAL.Log.Blobs
  ( contentOf,
    storeBlob,
    readBlob,
    blobLength,
    blobIsIntact,
    maximumBlobSize,
    hashHex,
    blobsDirectory,
    blobPath,
    syncDirectory,

    -- * Blobs that aren't there
    BlobNotDownloaded (..),
    blobGone,
    blobMissing,
    blobDamaged,

    -- * Tests
    spec_logBlobs,
  )
where

import Crypto.Hash (SHA256, hashFinalize, hashInit, hashUpdate, hashlazy)
import Crypto.Hash qualified as Hash
import DAL.Log.Operation
import Data.ByteArray qualified as ByteArray
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Lazy qualified as L
import Error.UserError
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import Models.NID
import MyPrelude
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    listDirectory,
    removeFile,
    renameFile,
  )
import System.FilePath (takeDirectory)
import System.IO (openBinaryTempFile)
import System.Posix.Files (setFdMode)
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
contentOf graphDir bytes
  | L.null (L.drop 1024 bytes) = pure (inlineContent (toStrict bytes))
  | otherwise = storeBlob graphDir bytes

-- | Store a blob in the graph in this directory, reading the content as it is
-- written. When this returns, the file is complete on stable storage, so a
-- transaction that refers to it may commit.
storeBlob :: FilePath -> LByteString -> IO Content
storeBlob graphDir bytes = do
  (temporary, h) <- openBinaryTempFile (blobsDirectory graphDir) "blob.tmp"
  flip onException (hClose h >> ignoringMissing (removeFile temporary)) do
    (digest, size) <- writeChunks h (hashInit @SHA256) 0 (L.toChunks bytes)
    fd <- handleToFd h
    flip finally (closeFd fd) do
      setFdMode fd 0o644
      syncToStableStorage fd
    let path = blobPath graphDir digest
        directory = takeDirectory path
    isStored <- blobIsIntact graphDir digest
    hasDirectory <- doesDirectoryExist directory
    if isStored
      then removeFile temporary
      else createDirectoryIfMissing True directory >> renameFile temporary path
    -- also for a file that was there: whoever stored it may have been killed
    -- before this
    syncDirectory directory
    when (isStored || not hasDirectory) $ syncDirectory (blobsDirectory graphDir)
    pure (Content digest size Nothing)
  where
    writeChunks h context size = \case
      [] -> pure (ByteArray.convert (hashFinalize context), size)
      chunk : chunks -> do
        let size' = size + fromIntegral (length chunk)
        when (size' > maximumBlobSize) . throwIO . OtherError $
          "the data is larger than 4 GiB, the most that a graph can hold in one"
            <> " node (blob-too-large)"
        hPut h chunk
        let context' = hashUpdate context chunk
        context' `seq` writeChunks h context' size' chunks
    ignoringMissing action =
      action `catch` \e -> unless (isDoesNotExistError e) (throwIO e)

-- | Whether there is a file for the blob that holds what its name says. One
-- that doesn't counts as absent.
blobIsIntact :: FilePath -> ByteString -> IO Bool
blobIsIntact graphDir digest =
  ifPresent False (blobPath graphDir digest) \h -> do
    bytes <- L.hGetContents h
    evaluate (ByteArray.convert (hashlazy bytes :: Hash.Digest SHA256) == digest)

-- | The content of the blob with this hash, unless it is absent
readBlob :: FilePath -> ByteString -> IO (Maybe ByteString)
readBlob graphDir digest =
  ifPresent Nothing (blobPath graphDir digest) \h -> do
    bytes <- hGetContents h
    pure (justIfTrue (contentHash bytes == digest) bytes)

-- | The length of the blob's file, if there is one
blobLength :: FilePath -> ByteString -> IO (Maybe Int64)
blobLength graphDir digest =
  ifPresent Nothing (blobPath graphDir digest) (fmap (Just . fromIntegral) . hFileSize)

ifPresent :: a -> FilePath -> (Handle -> IO a) -> IO a
ifPresent absent path action =
  withBinaryFile path ReadMode action `catch` \e ->
    if isDoesNotExistError e then pure absent else throwIO e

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
-- synced, if there is no file for the blob: damage, which this can't repair
blobMissing :: FilePath -> BlobNotDownloaded -> UserError
blobMissing graphDir (BlobNotDownloaded nid digest) =
  OtherError $
    "the data of "
      <> tshow nid
      <> " is missing: there is no file "
      <> pack (blobPath graphDir digest)
      <> " (blob-missing)"

-- | The same if there is a file for the blob that doesn't hold it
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
syncDirectory directory =
  bracket
    (openFd directory ReadOnly defaultFileFlags {cloexec = True})
    closeFd
    syncToStableStorage

-- | Flush what was written to the file to stable storage: on Apple
-- platforms @fsync@ doesn't, and @F_FULLFSYNC@ does (where the file system
-- doesn't support it, @fsync@ is what there is)
syncToStableStorage :: Fd -> IO ()
syncToStableStorage (Fd fd) = do
#if defined(darwin_HOST_OS)
  result <- c_fcntl fd c_F_FULLFSYNC 0
  when (result == -1) $ throwErrnoIfMinus1_ "fsync" (c_fsync fd)
#else
  throwErrnoIfMinus1_ "fsync" (c_fsync fd)
#endif

foreign import capi unsafe "unistd.h fsync" c_fsync :: CInt -> IO CInt

#if defined(darwin_HOST_OS)
foreign import capi unsafe "fcntl.h fcntl" c_fcntl :: CInt -> CInt -> CInt -> IO CInt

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
  it "takes a damaged file for none, and replaces it" $ inGraph \dir -> do
    _ <- storeBlob dir (L.fromStrict large)
    writeFile (blobPath dir digest) ("wrong" :: ByteString)
    readBlob dir digest `shouldReturn` Nothing
    _ <- storeBlob dir (L.fromStrict large)
    readBlob dir digest `shouldReturn` Just large
    readBlob dir (contentHash "absent") `shouldReturn` Nothing
