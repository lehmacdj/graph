{-# LANGUAGE CPP #-}

-- | Whether a file is on a disk of this computer, which no portable library
-- tells.
module System.Directory.LocalDisk (isOnLocalDisk, spec_isOnLocalDisk) where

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
#endif

-- | Whether the file system of what is at the path is on a disk of this
-- computer, and not on a network drive. Nothing if nothing is there, or if that
-- can't be told, as on other systems than macOS.
isOnLocalDisk :: FilePath -> IO (Maybe Bool)
#ifdef darwin_HOST_OS
isOnLocalDisk path =
  useAsCString (encodeUtf8 (pack path)) \cPath ->
    -- struct statfs has 2168 bytes, and its f_flags are at the 64th
    allocaBytes 4096 \volume ->
      c_statfs cPath volume >>= \case
        0 -> do
          flags :: CUInt <- peekByteOff volume 64
          pure (Just (flags .&. c_MNT_LOCAL /= 0))
        _ -> pure Nothing

foreign import capi unsafe "sys/mount.h statfs"
  c_statfs :: CString -> Ptr () -> IO CInt

foreign import capi unsafe "sys/mount.h value MNT_LOCAL" c_MNT_LOCAL :: CUInt
#else
isOnLocalDisk _ = pure Nothing
#endif

spec_isOnLocalDisk :: Spec
spec_isOnLocalDisk =
  it "tells a local disk from what is none" $
    withSystemTempDirectory "local-disk" \dir -> do
#ifdef darwin_HOST_OS
      isOnLocalDisk dir `shouldReturn` Just True
      -- where macOS mounts its automounter, which has no disk, as a network
      -- drive has none
      isOnLocalDisk "/System/Volumes/Data/home" `shouldReturn` Just False
#endif
      isOnLocalDisk (dir </> "missing") `shouldReturn` Nothing
