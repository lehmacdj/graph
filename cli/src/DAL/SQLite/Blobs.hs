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
import MyPrelude
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
    removeFile,
    renameFile,
  )
import System.FilePath (takeDirectory)
import System.IO (openBinaryTempFile)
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

-- | Store a blob in the graph in this directory, unless it is there: through
-- a temporary file in @blobs/@ and a rename, so that a blob's file is either
-- absent or complete. Its hash.
writeBlob :: FilePath -> ByteString -> IO BlobHash
writeBlob graphDir content = do
  let digest = blobHash content
      path = blobPath graphDir digest
  unlessM (doesFileExist path) do
    createDirectoryIfMissing True (takeDirectory path)
    (temporary, h) <- openBinaryTempFile (blobsDirectory graphDir) "blob.tmp"
    (hPut h content >> hClose h >> renameFile temporary path)
      `onException` (hClose h >> removeFile temporary)
  pure digest

-- | The content of a blob of the graph in this directory, if it is there
readBlob :: FilePath -> BlobHash -> IO (Maybe ByteString)
readBlob graphDir digest =
  (Just <$> readFile (blobPath graphDir digest)) `catch` \e ->
    if isDoesNotExistError e then pure Nothing else throwIO e

spec_blobs :: Spec
spec_blobs = do
  it "names a blob by the BLAKE3 hash of its content" do
    -- the hash of nothing, from the BLAKE3 test vectors
    hashHex (blobHash "")
      `shouldBe` "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262"
  it "keeps a blob at blobs/<aa>/<hash>" $
    withSystemTempDirectory "blobs" \dir -> do
      digest <- writeBlob dir "hello"
      let hex = unpack (hashHex digest)
      doesFileExist (dir </> "blobs" </> take 2 hex </> hex) `shouldReturn` True
      readBlob dir digest `shouldReturn` Just "hello"
  it "writes a blob that is there already once" $
    withSystemTempDirectory "blobs" \dir -> do
      written <- writeBlob dir "same"
      rewritten <- writeBlob dir "same"
      written `shouldBe` rewritten
      readBlob dir written `shouldReturn` Just "same"
  it "has nothing for a blob that is not there" $
    withSystemTempDirectory "blobs" \dir ->
      readBlob dir (blobHash "absent") `shouldReturn` Nothing
