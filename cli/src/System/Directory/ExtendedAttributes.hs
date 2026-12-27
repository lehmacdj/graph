{-# LANGUAGE CPP #-}

-- | The extended attributes of a file, in which macOS keeps its Finder tags,
-- say.
module System.Directory.ExtendedAttributes
  ( extendedAttributes,
    spec_extendedAttributes,
  )
where

import MyPrelude
import Utils.Testing

#ifdef darwin_HOST_OS
import Data.ByteString (packCStringLen, useAsCString)
import Data.ByteString qualified as B
import Foreign.C.Error (eNOTSUP, eRANGE, getErrno, throwErrnoPath)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (nullPtr)
import System.Posix.Types (CSsize (..))
import System.Process.Typed (proc, runProcess_)
#endif

-- | The names of the extended attributes of the file (or of what a symbolic link
-- leads to). None on other systems than macOS.
extendedAttributes :: FilePath -> IO [Text]
#ifdef darwin_HOST_OS
extendedAttributes path = useAsCString (encodeUtf8 (pack path)) names
  where
    names cPath =
      c_listxattr cPath nullPtr 0 0 >>= \case
        0 -> pure []
        size | size > 0 -> do
          found <- allocaBytes (fromIntegral size) \buffer ->
            c_listxattr cPath buffer (fromIntegral size) 0 >>= \case
              -1 -> pure Nothing
              written -> Just <$> packCStringLen (buffer, fromIntegral written)
          case found of
            Just bytes -> pure (map decodeUtf8 (filter (not . null) (B.split 0 bytes)))
            -- there are more by now
            Nothing -> ifErrno eRANGE (names cPath)
        _ -> ifErrno eNOTSUP (pure [])
    ifErrno expected action = do
      errno <- getErrno
      if errno == expected then action else throwErrnoPath "listxattr" path

foreign import capi unsafe "sys/xattr.h listxattr"
  c_listxattr :: CString -> CString -> CSize -> CInt -> IO CSsize
#else
extendedAttributes _ = pure []
#endif

spec_extendedAttributes :: Spec
spec_extendedAttributes =
  it "names the extended attributes of a file" $
    withSystemTempDirectory "extended-attributes" \dir -> do
      let file = dir </> "é"
          own = filter (not . ("com.apple." `isPrefixOf`)) <$> extendedAttributes file
      writeFile file ("" :: ByteString)
      own `shouldReturn` []
#ifdef darwin_HOST_OS
      for_ ["one", "zwei é"] \name -> runProcess_ (proc "/usr/bin/xattr" ["-w", name, "x", file])
      own >>= (`shouldMatchList` ["one", "zwei é"])
      extendedAttributes (dir </> "no") `shouldThrow` anyIOException
#endif
