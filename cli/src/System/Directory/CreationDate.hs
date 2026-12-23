{-# LANGUAGE CPP #-}

-- | When a file was created, which no portable library tells.
module System.Directory.CreationDate (creationDate, spec_creationDate) where

import Data.Time.Clock (getCurrentTime)
import MyPrelude
import Utils.Testing

#ifdef darwin_HOST_OS
import Data.ByteString (useAsCString)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word16)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff, pokeByteOff)
#endif

-- | When the file or directory (or what a symbolic link leads to) was
-- created, to the millisecond. Nothing if that can't be told, as on other
-- systems than macOS.
creationDate :: FilePath -> IO (Maybe UTCTime)
#ifdef darwin_HOST_OS
creationDate path =
  useAsCString (encodeUtf8 (pack path)) \cPath ->
    -- struct attrlist: the count of attribute sets, and the first of them,
    -- which asks for ATTR_CMN_CRTIME
    allocaBytes 24 \wanted -> do
      fillBytes wanted 0 24
      pokeByteOff wanted 0 (5 :: Word16)
      pokeByteOff wanted 4 (0x200 :: Word32)
      -- the size of the answer, and a struct timespec
      allocaBytes 20 \answer ->
        c_getattrlist cPath wanted answer 20 0 >>= \case
          0 -> do
            seconds :: Int64 <- peekByteOff answer 4
            nanoseconds :: Int64 <- peekByteOff answer 12
            let milliseconds = seconds * 1000 + nanoseconds `div` 1000000
            pure . Just . posixSecondsToUTCTime $ fromIntegral milliseconds / 1000
          _ -> pure Nothing

foreign import ccall "getattrlist"
  c_getattrlist :: CString -> Ptr () -> Ptr () -> CSize -> CUInt -> IO CInt
#else
creationDate _ = pure Nothing
#endif

spec_creationDate :: Spec
spec_creationDate =
  it "tells when a file was created, but not of one that isn't there" $
    withSystemTempDirectory "creation-date" \dir -> do
      before <- getCurrentTime
      writeFile (dir </> "é") ("" :: ByteString)
      created <- creationDate (dir </> "é")
#ifdef darwin_HOST_OS
      fmap (\t -> abs (diffUTCTime t before) < 5) created `shouldBe` Just True
#else
      (created, before) `shouldBe` (Nothing, before)
#endif
      creationDate (dir </> "no") `shouldReturn` Nothing
