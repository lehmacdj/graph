{-# LANGUAGE CPP #-}

-- | What iCloud Drive keeps from who only lists a directory.
module System.Directory.ICloud (isEvicted, spec_isEvicted) where

import MyPrelude
import Utils.Testing hiding ((.&.))

#ifdef darwin_HOST_OS
import Data.Bits ((.&.))
import Data.ByteString (useAsCString)
import Foreign.C.Error (throwErrnoPathIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff)
import System.Process.Typed (proc, runProcess_)
#endif

-- | Whether the content of the file (or of what a symbolic link leads to) isn't
-- on this device, though the file has its name, size and dates here. Reading it
-- downloads it, or fails with EDEADLK in a program that the system doesn't let
-- do that (IOPOL_TYPE_VFS_MATERIALIZE_DATALESS_FILES in setiopolicy_np(3)).
-- This does neither. Always False on other systems than macOS.
isEvicted :: FilePath -> IO Bool
#ifdef darwin_HOST_OS
isEvicted path = (/= 0) . (.&. c_SF_DATALESS) <$> flagsOf path

-- | As `ls -lO` shows them
flagsOf :: FilePath -> IO CUInt
flagsOf path =
  useAsCString (encodeUtf8 (pack path)) \cPath ->
    -- struct stat has 144 bytes, and its st_flags are at the 116th
    allocaBytes 1024 \status -> do
      throwErrnoPathIfMinus1_ "stat" path (c_stat cPath status)
      peekByteOff status 116

foreign import capi unsafe "sys/stat.h stat"
  c_stat :: CString -> Ptr () -> IO CInt

foreign import capi unsafe "sys/stat.h value SF_DATALESS" c_SF_DATALESS :: CUInt
#else
isEvicted _ = pure False
#endif

-- | Only the system can take the content of a file away, so this looks at
-- another flag
spec_isEvicted :: Spec
spec_isEvicted =
  it "reads the flags of a file" $
    withSystemTempDirectory "flags" \dir -> do
      let file = dir </> "é"
      writeFile file ("x" :: ByteString)
      isEvicted file `shouldReturn` False
#ifdef darwin_HOST_OS
      flagsOf file `shouldReturn` 0
      runProcess_ (proc "/usr/bin/chflags" ["hidden", file])
      flagsOf file `shouldReturn` c_UF_HIDDEN
      isEvicted (dir </> "missing") `shouldThrow` anyIOException

foreign import capi unsafe "sys/stat.h value UF_HIDDEN" c_UF_HIDDEN :: CUInt
#endif
