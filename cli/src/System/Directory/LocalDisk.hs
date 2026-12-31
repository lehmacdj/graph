{-# LANGUAGE CPP #-}

-- | What the system says of the disk that a file is on, which no portable library
-- tells.
module System.Directory.LocalDisk (isOnLocalDisk, freeSpace, spec_isOnLocalDisk) where

import MyPrelude
import Utils.Testing hiding ((.&.))

#ifdef darwin_HOST_OS
import Data.Bits ((.&.))
import Data.ByteString (useAsCString)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff)
import System.Process.Typed (proc, readProcessStdout_)
#endif

-- | Whether the file system of what is at the path is on a disk of this
-- computer, and not on a network drive. Nothing if nothing is there, or if that
-- can't be told, as on other systems than macOS.
isOnLocalDisk :: FilePath -> IO (Maybe Bool)

-- | How many bytes are free for this user on the disk of what is at the path.
-- Nothing in the same cases.
freeSpace :: FilePath -> IO (Maybe Int64)
#ifdef darwin_HOST_OS
isOnLocalDisk path = withVolume path \volume -> do
  -- f_flags
  flags :: CUInt <- peekByteOff volume 64
  pure (flags .&. c_MNT_LOCAL /= 0)

freeSpace path = withVolume path \volume -> do
  -- f_bavail and f_bsize
  blocks :: Word64 <- peekByteOff volume 24
  size :: Word32 <- peekByteOff volume 0
  pure (fromIntegral blocks * fromIntegral size)

-- | With the @struct statfs@ of the disk, which has 2168 bytes
withVolume :: FilePath -> (Ptr () -> IO a) -> IO (Maybe a)
withVolume path action =
  useAsCString (encodeUtf8 (pack path)) \cPath ->
    allocaBytes 4096 \volume ->
      c_statfs cPath volume >>= \case
        0 -> Just <$> action volume
        _ -> pure Nothing

foreign import capi unsafe "sys/mount.h statfs"
  c_statfs :: CString -> Ptr () -> IO CInt

foreign import capi unsafe "sys/mount.h value MNT_LOCAL" c_MNT_LOCAL :: CUInt
#else
isOnLocalDisk _ = pure Nothing

freeSpace _ = pure Nothing
#endif

spec_isOnLocalDisk :: Spec
spec_isOnLocalDisk = do
#ifdef darwin_HOST_OS
  it "says as much free space as df" $ withSystemTempDirectory "local-disk" \dir -> do
    said <- decodeUtf8 . toStrict <$> readProcessStdout_ (proc "df" ["-k", dir])
    let available = do
          line <- headMay (drop 1 (lines said))
          readMay =<< headMay (drop 3 (words line))
    free <- freeSpace dir
    -- other programs write meanwhile
    (\a b -> abs (a * 1024 - b)) <$> available <*> free `shouldSatisfy` maybe False (< 10000000000)
    freeSpace (dir </> "missing") `shouldReturn` Nothing
#endif
  it "tells a local disk from what is none" $
    withSystemTempDirectory "local-disk" \dir -> do
#ifdef darwin_HOST_OS
      isOnLocalDisk dir `shouldReturn` Just True
      -- where macOS mounts its automounter, which has no disk, as a network
      -- drive has none
      isOnLocalDisk "/System/Volumes/Data/home" `shouldReturn` Just False
#endif
      isOnLocalDisk (dir </> "missing") `shouldReturn` Nothing
