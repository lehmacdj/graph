-- | The blob files of a graph of the design to build
-- (docs/storage-sync-next/blobs.md, "The local store"):
-- @blobs/<aa>/<hash>@, each named by the SHA-256 hash of its content. (The
-- prototype's, "DAL.SQLite.Blobs", are named by BLAKE3.)
module DAL.Log.Blobs
  ( contentOf,
    storeBlob,
    readBlob,
    maximumBlobSize,
    spec_logBlobs,
  )
where

import Crypto.Hash (SHA256, hashFinalize, hashInit, hashUpdate, hashlazy)
import Crypto.Hash qualified as Hash
import DAL.Log.Operation
import DAL.SQLite.Blobs
  ( blobPath,
    blobsDirectory,
    hashHex,
    syncDirectory,
    syncToStableStorage,
  )
import Data.ByteArray qualified as ByteArray
import Data.ByteString.Lazy qualified as L
import Error.UserError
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
import System.Posix.IO (closeFd, handleToFd)
import Utils.Testing.External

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
    isStored <- blobIsIntact graphDir digest
    if isStored
      then removeFile temporary
      else do
        let path = blobPath graphDir digest
            directory = takeDirectory path
        made <- not <$> doesDirectoryExist directory
        createDirectoryIfMissing True directory
        renameFile temporary path
        syncDirectory directory
        when made $ syncDirectory (blobsDirectory graphDir)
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

ifPresent :: a -> FilePath -> (Handle -> IO a) -> IO a
ifPresent absent path action =
  withBinaryFile path ReadMode action `catch` \e ->
    if isDoesNotExistError e then pure absent else throwIO e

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
