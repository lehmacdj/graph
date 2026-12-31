{-# LANGUAGE CPP #-}

-- | What iCloud Drive keeps from who only lists a directory.
module System.Directory.ICloud
  ( isInICloud,
    isEvicted,
    isOutdated,
    forbidDownloads,
    forbidsDownloads,
    conflictVersions,
    spec_isInICloud,
    spec_isEvicted,
    spec_isOutdated,
    spec_conflictVersions,
  )
where

import MyPrelude
import Utils.Testing hiding ((.&.))

#ifdef darwin_HOST_OS
import Data.Bits ((.&.))
import Data.ByteString (useAsCString)
import Foreign.C.Error (throwErrnoIfMinus1_, throwErrnoPathIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (toBool)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff)
import GHC.IO.Exception (IOErrorType (SystemError), IOException (IOError))
import System.MacOS.NSFileCoordinator.RawBindings (countUnresolvedConflictVersions, isNotCurrent, isUbiquitousItem)
import System.Posix.Files (getFileStatus, isRegularFile)
import System.Process.Typed (proc, runProcess_)
#endif

-- | Whether the system says that iCloud syncs this file or directory, which can
-- be anywhere: also in Documents and on the Desktop. Always False on other
-- systems than macOS.
isInICloud :: FilePath -> IO Bool
#ifdef darwin_HOST_OS
isInICloud path = toBool <$> useAsCString (encodeUtf8 (pack path)) isUbiquitousItem
#else
isInICloud _ = pure False
#endif

-- | Whether the content of the file (or of what a symbolic link leads to) isn't
-- on this device, though the file has its name, size and dates here. Reading it
-- downloads it, or fails with EDEADLK in a program that the system doesn't let
-- do that (IOPOL_TYPE_VFS_MATERIALIZE_DATALESS_FILES in setiopolicy_np(3)).
-- This does neither. Always False on other systems than macOS.
isEvicted :: FilePath -> IO Bool
#ifdef darwin_HOST_OS
isEvicted path = isDataless <$> flagsOf path

isDataless :: CUInt -> Bool
isDataless flags = flags .&. c_SF_DATALESS /= 0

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

-- | Whether iCloud has a newer version of the file than the content here, as far
-- as this device knows. Also for a file that 'isEvicted'. This downloads
-- nothing. Nothing if the system says neither, as outside of iCloud, and on
-- other systems than macOS.
isOutdated :: FilePath -> IO (Maybe Bool)
#ifdef darwin_HOST_OS
isOutdated path = outdatedBy path =<< useAsCString (encodeUtf8 (pack path)) isNotCurrent

-- | Given what 'isNotCurrent' says of the file
outdatedBy :: FilePath -> CInt -> IO (Maybe Bool)
outdatedBy path = \case
  0 -> pure (Just False)
  1 -> pure (Just True)
  2 -> pure Nothing
  _ -> throwIO (IOError Nothing SystemError "isOutdated" "it doesn't say whether iCloud has a newer version" Nothing (Just path))
#else
isOutdated _ = pure Nothing
#endif

-- | From now on, reading a file that 'isEvicted' fails with EDEADLK, also in the
-- programs that this one starts. setiopolicy_np(3) says that of files that the
-- process accesses. It doesn't say it of a coordinated read, for which another
-- process may do the download. Nothing on other systems than macOS.
forbidDownloads :: IO ()
#ifdef darwin_HOST_OS
forbidDownloads = setDownloads c_OFF

setDownloads :: CInt -> IO ()
setDownloads = throwErrnoIfMinus1_ "setiopolicy_np" . c_setiopolicy_np c_DATALESS_FILES c_PROCESS

foreign import capi unsafe "sys/resource.h setiopolicy_np"
  c_setiopolicy_np :: CInt -> CInt -> CInt -> IO CInt

foreign import capi unsafe "sys/resource.h value IOPOL_TYPE_VFS_MATERIALIZE_DATALESS_FILES" c_DATALESS_FILES :: CInt

foreign import capi unsafe "sys/resource.h value IOPOL_SCOPE_PROCESS" c_PROCESS :: CInt

foreign import capi unsafe "sys/resource.h value IOPOL_MATERIALIZE_DATALESS_FILES_OFF" c_OFF :: CInt
#else
forbidDownloads = pure ()
#endif

-- | How many other versions of the file iCloud keeps since it was changed on
-- several devices at once. They aren't in the directory, and stay until a
-- program says that the conflict is resolved. Nothing if the system can't say it:
-- where no file is, it says that there are none. None on other systems than macOS.
conflictVersions :: FilePath -> IO (Maybe Int)
#ifdef darwin_HOST_OS
conflictVersions path =
  tryIO (isRegularFile <$> getFileStatus path) >>= \case
    Right True -> do
      count <- useAsCString (encodeUtf8 (pack path)) countUnresolvedConflictVersions
      pure (justIfTrue (count >= 0) (fromIntegral count))
    _ -> pure Nothing
#else
conflictVersions _ = pure (Just 0)
#endif

-- | Only a directory of iCloud can give the other answer
spec_isInICloud :: Spec
spec_isInICloud =
  it "says that iCloud doesn't sync a directory outside of it" $
    withSystemTempDirectory "é" \dir -> do
      isInICloud dir `shouldReturn` False
      isInICloud (dir </> "missing") `shouldReturn` False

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
      -- (SF_DATALESS and SF_ARCHIVED of sys/stat.h)
      map isDataless [0x40000000, 0x40000000 + c_UF_HIDDEN, 0x00010000, c_UF_HIDDEN] `shouldBe` [True, True, False, False]
      isEvicted (dir </> "missing") `shouldThrow` anyIOException

foreign import capi unsafe "sys/stat.h value UF_HIDDEN" c_UF_HIDDEN :: CUInt
#endif

-- | Only iCloud can have a newer one
spec_isOutdated :: Spec
spec_isOutdated =
  it "tells a newer version from none, from no answer and from a failure" $
    withSystemTempDirectory "outdated" \dir -> do
      writeFile (dir </> "é") ("x" :: ByteString)
      isOutdated (dir </> "é") `shouldReturn` Nothing
#ifdef darwin_HOST_OS
      traverse (outdatedBy dir) [0, 1, 2] `shouldReturn` [Just False, Just True, Nothing]
      outdatedBy dir (-1) `shouldThrow` ((== Just dir) . ioeGetFileName)
#endif

-- | Whether downloads are forbidden after the action, if they weren't before.
-- Whether the system keeps to it shows only with a file that iCloud evicted. For
-- a single test: nothing else may allow them meanwhile.
forbidsDownloads :: IO () -> IO Bool
#ifdef darwin_HOST_OS
forbidsDownloads action = do
  setDownloads c_ON
  action
  (== c_OFF) <$> c_getiopolicy_np c_DATALESS_FILES c_PROCESS

foreign import capi unsafe "sys/resource.h getiopolicy_np"
  c_getiopolicy_np :: CInt -> CInt -> IO CInt

foreign import capi unsafe "sys/resource.h value IOPOL_MATERIALIZE_DATALESS_FILES_ON" c_ON :: CInt
#else
forbidsDownloads action = action $> True
#endif

-- | Only iCloud can make such a version
spec_conflictVersions :: Spec
spec_conflictVersions =
  it "finds no other versions of a file that iCloud doesn't have" $
    withSystemTempDirectory "versions" \dir -> do
      writeFile (dir </> "é") ("x" :: ByteString)
      conflictVersions (dir </> "é") `shouldReturn` Just 0
#ifdef darwin_HOST_OS
      for_ ["", "missing"] \name -> conflictVersions (dir </> name) `shouldReturn` Nothing
#endif
