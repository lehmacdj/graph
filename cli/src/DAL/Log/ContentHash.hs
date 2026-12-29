{-# LANGUAGE CPP #-}

-- | The SHA-256 hash that names a content. A content can have gigabytes, and
-- crypton doesn't use the processor's instructions for SHA-256 on ARM, which
-- makes it about ten times slower than the system's own code. So on Apple
-- platforms the system hashes, and other threads run meanwhile.
module DAL.Log.ContentHash
  ( contentHash,

    -- * Piece by piece
    Hashing,
    beginHashing,
    hashPiece,
    endHashing,
    hashPieces,

    -- * Tests
    test_contentHash,
  )
where

import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteArray qualified as ByteArray
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import MyPrelude
import System.IO.Unsafe (unsafePerformIO)
import Utils.Testing.External
#if !defined(darwin_HOST_OS)
import Crypto.Hash qualified as Crypton
#endif
#if defined(darwin_HOST_OS)
import Data.ByteString.Internal qualified as B (create)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Foreign (ForeignPtr, Ptr, castPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.C.Types (CInt (..))
#endif

-- | The hash of a content
contentHash :: ByteString -> ByteString
contentHash bytes = unsafePerformIO do
  hashing <- beginHashing
  hashPiece hashing bytes
  endHashing hashing

#if defined(darwin_HOST_OS)

-- | A hash of what came so far, to which 'hashPiece' adds
newtype Hashing = Hashing (ForeignPtr CommonCryptoContext)

data CommonCryptoContext

beginHashing :: IO Hashing
beginHashing = do
  -- the size of a CC_SHA256_CTX, which is 26 words of 32 bits
  context <- mallocForeignPtrBytes (26 * 4)
  _ <- withForeignPtr context c_init
  pure (Hashing context)

hashPiece :: Hashing -> ByteString -> IO ()
hashPiece hashing@(Hashing context) bytes = do
  -- the system takes the length as 32 bits
  let (piece, rest) = B.splitAt 0x40000000 bytes
  _ <- withForeignPtr context \c -> unsafeUseAsCStringLen piece \(p, n) ->
    c_update c (castPtr p) (fromIntegral n)
  unless (null rest) $ hashPiece hashing rest

-- | The hash. What was given can't be used any more.
endHashing :: Hashing -> IO ByteString
endHashing (Hashing context) =
  B.create 32 \digest -> void $ withForeignPtr context (c_final digest)

foreign import capi unsafe "CommonCrypto/CommonDigest.h CC_SHA256_Init"
  c_init :: Ptr CommonCryptoContext -> IO CInt

-- (safe, so that other threads run meanwhile)
foreign import capi safe "CommonCrypto/CommonDigest.h CC_SHA256_Update"
  c_update :: Ptr CommonCryptoContext -> Ptr () -> Word32 -> IO CInt

foreign import capi unsafe "CommonCrypto/CommonDigest.h CC_SHA256_Final"
  c_final :: Ptr Word8 -> Ptr CommonCryptoContext -> IO CInt

#else

-- | A hash of what came so far, to which 'hashPiece' adds
newtype Hashing = Hashing (IORef (Crypton.Context SHA256))

beginHashing :: IO Hashing
beginHashing = Hashing <$> newIORef Crypton.hashInit

hashPiece :: Hashing -> ByteString -> IO ()
hashPiece (Hashing context) bytes = modifyIORef' context (`Crypton.hashUpdate` bytes)

-- | The hash. What was given can't be used any more.
endHashing :: Hashing -> IO ByteString
endHashing (Hashing context) = ByteArray.convert . Crypton.hashFinalize <$> readIORef context

#endif

-- | The hash and the size of what is read piece by piece, each of which goes to
-- the action too, after the size up to its end
hashPieces :: (Int64 -> ByteString -> IO ()) -> LByteString -> IO (ByteString, Int64)
hashPieces each bytes = do
  hashing <- beginHashing
  let go size = \case
        [] -> pure size
        piece : pieces -> do
          let size' = size + fromIntegral (length piece)
          each size' piece
          hashPiece hashing piece
          size' `seq` go size' pieces
  size <- go 0 (L.toChunks bytes)
  (,size) <$> endHashing hashing

test_contentHash :: TestTree
test_contentHash =
  testProperty "is the SHA-256 that crypton computes, also in pieces" \pieces' -> ioProperty do
    let pieces = map B.pack pieces' :: [ByteString]
        whole = concat pieces
        expected = ByteArray.convert (hashWith SHA256 whole)
    hashing <- beginHashing
    traverse_ (hashPiece hashing) pieces
    inPieces <- endHashing hashing
    pure (inPieces === expected .&&. contentHash whole === expected)
