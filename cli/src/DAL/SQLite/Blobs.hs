{-# LANGUAGE CPP #-}

-- | The content-addressed blobs of a SQLite graph (docs/storage-sync.md):
-- the data of a node is a blob named by the BLAKE3 hash of its content, at
-- @blobs/<aa>/<hash>@ in the graph's directory.
module DAL.SQLite.Blobs
  ( BlobHash,
    blobHash,
    hashHex,
    blobsDirectory,
    blobPath,
    writeBlob,
    readBlob,
    spec_blobs,
  )
where

import BLAKE3 qualified
import Data.ByteArray qualified as ByteArray
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import MyPrelude
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    removeFile,
    renameFile,
  )
import System.FilePath (takeDirectory)
import System.IO (openBinaryTempFile)
import System.Posix.Files (fileMode, getFileStatus, intersectFileModes, setFdMode)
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

-- | The BLAKE3 hash of a blob's content: 32 bytes
type BlobHash = ByteString

blobHash :: ByteString -> BlobHash
blobHash content =
  ByteArray.convert (BLAKE3.hash Nothing [content] :: BLAKE3.Digest 32)

-- | The 64 lowercase hex digits of a hash
hashHex :: BlobHash -> Text
hashHex = decodeUtf8 . toStrict . toLazyByteString . byteStringHex

-- | Where the blobs of the graph in this directory are
blobsDirectory :: FilePath -> FilePath
blobsDirectory graphDir = graphDir </> "blobs"

-- | Where the blob with this hash is, in the graph in this directory
blobPath :: FilePath -> BlobHash -> FilePath
blobPath graphDir digest =
  blobsDirectory graphDir </> unpack (take 2 hex) </> unpack hex
  where
    hex = hashHex digest

-- | Store a blob, given with its hash, in the graph in this directory,
-- unless it is there: through a temporary file in @blobs/@ that is flushed
-- to stable storage before it is renamed into place, and the rename is made
-- durable by flushing @blobs/<aa>@ (and @blobs/@ when @<aa>@ was just
-- made), so that a blob's file is either absent or complete, also after a
-- power loss. (A file that is there but does not hold the blob is
-- replaced.) Blob files can be read by everyone, as GraphKit's are (mode
-- 0644). Whether it wrote the file: false if the blob was there.
writeBlob :: FilePath -> BlobHash -> ByteString -> IO Bool
writeBlob graphDir digest content = do
  let path = blobPath graphDir digest
      directory = takeDirectory path
  there <- isJust <$> readBlob graphDir digest
  unless there do
    made <- not <$> doesDirectoryExist directory
    createDirectoryIfMissing True directory
    (temporary, h) <- openBinaryTempFile (blobsDirectory graphDir) "blob.tmp"
    flip onException (hClose h >> removeFile temporary) do
      hPut h content
      fd <- handleToFd h
      flip finally (closeFd fd) do
        setFdMode fd 0o644
        syncToStableStorage fd
      renameFile temporary path
    syncDirectory directory
    when made $ syncDirectory (blobsDirectory graphDir)
  pure (not there)

-- | Flush a directory's entries to stable storage: a rename into it is
-- durable once this returns
syncDirectory :: FilePath -> IO ()
syncDirectory directory =
  bracket
    (openFd directory ReadOnly defaultFileFlags {cloexec = True})
    closeFd
    syncToStableStorage

-- | The content of a blob of the graph in this directory, if it is there. A
-- file whose content doesn't have the blob's hash doesn't count.
readBlob :: FilePath -> BlobHash -> IO (Maybe ByteString)
readBlob graphDir digest =
  ( (\content -> justIfTrue (blobHash content == digest) content)
      <$> readFile (blobPath graphDir digest)
  )
    `catch` \e ->
      if isDoesNotExistError e then pure Nothing else throwIO e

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

spec_blobs :: Spec
spec_blobs = do
  it "names a blob by the BLAKE3 hash of its content" do
    -- the hash of nothing, from the BLAKE3 test vectors
    hashHex (blobHash "")
      `shouldBe` "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262"
  it "keeps a blob at blobs/<aa>/<hash>" $
    withSystemTempDirectory "blobs" \dir -> do
      let digest = blobHash "hello"
      writeBlob dir digest "hello" `shouldReturn` True
      let hex = unpack (hashHex digest)
      doesFileExist (dir </> "blobs" </> take 2 hex </> hex) `shouldReturn` True
      readBlob dir digest `shouldReturn` Just "hello"
  it "writes a blob that is there already once" $
    withSystemTempDirectory "blobs" \dir -> do
      writeBlob dir (blobHash "same") "same" `shouldReturn` True
      writeBlob dir (blobHash "same") "same" `shouldReturn` False
      readBlob dir (blobHash "same") `shouldReturn` Just "same"
  it "takes a file that doesn't hold the blob for none, and replaces it" $
    withSystemTempDirectory "blobs" \dir -> do
      let digest = blobHash "right"
      _ <- writeBlob dir digest "right"
      writeFile (blobPath dir digest) ("wrong" :: ByteString)
      readBlob dir digest `shouldReturn` Nothing
      writeBlob dir digest "right" `shouldReturn` True
      readBlob dir digest `shouldReturn` Just "right"
  it "makes blob files that everyone can read, as GraphKit does" $
    withSystemTempDirectory "blobs" \dir -> do
      let digest = blobHash "readable"
      _ <- writeBlob dir digest "readable"
      mode <- fileMode <$> getFileStatus (blobPath dir digest)
      intersectFileModes mode 0o777 `shouldBe` 0o644
  it "has nothing for a blob that is not there" $
    withSystemTempDirectory "blobs" \dir ->
      readBlob dir (blobHash "absent") `shouldReturn` Nothing
