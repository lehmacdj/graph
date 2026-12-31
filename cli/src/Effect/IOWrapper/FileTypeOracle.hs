{-# LANGUAGE TemplateHaskell #-}

-- |
-- Effect for testing the filetype of a data file. Underlyingly uses file(1)
-- shell command.
module Effect.IOWrapper.FileTypeOracle
  ( runFileTypeOracle,
    examineContents,
    examineContent,
    askForTypes,
    examineFile,
    FileTypeOracle (..),
    spec_askForTypes,
    spec_outputOf,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception qualified as E
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import Models.ContentType
import Models.MimeType
import MyPrelude
import System.Process (terminateProcess)
import System.Process.Typed
import Utils.Testing

data FileTypeOracle :: Effect where
  -- | What each content shows of its type, given the names or URLs that it is
  -- imported from. None if file(1) can't be asked and the content isn't text.
  -- file(1) is a process for each: not to be waited for in a transaction.
  ExamineContents ::
    [([Text], Either ByteString FilePath)] -> FileTypeOracle m [Maybe Evidence]

makeEffect ''FileTypeOracle

examineContent ::
  (FileTypeOracle :> r) => [Text] -> Either ByteString FilePath -> Eff r (Maybe Evidence)
examineContent names content =
  join . headMay <$> examineContents [(names, content)]

examineIO :: [Text] -> Either ByteString FilePath -> IO (Maybe Evidence)
examineIO names source =
  askForType source >>= \case
    Just answer -> Just <$> examined answer
    Nothing -> do
      e <- examined (MimeType "application" "octet-stream")
      pure (guard (e.shown /= Unrecognized) $> e)
  where
    examined answer = case source of
      Left content -> evaluate (examine answer names (fromStrict content))
      Right path -> examineFile answer names path

-- | What file(1) says of the content or the file
askForType :: Either ByteString FilePath -> IO (Maybe MimeType)
askForType source =
  tryAny (outputOf (fileCommand ["--mime-type"] source)) <&> \case
    -- a program for several architectures has a line for each
    Right output -> headMay (lines (decodeUtf8 (toStrict output))) >>= parseType
    Left _ -> Nothing

-- | What the process prints, if it succeeds. What stops this from outside ends the
-- process before 'stopProcess' closes its output: that waits for the thread that reads
-- the output, and so for as long as the process has it open.
outputOf :: ProcessConfig stdin stdout stderr -> IO LByteString
outputOf config =
  bracket (startProcess (config & setStdout byteStringOutput)) stopProcess \running ->
    (atomically (getStdout running) <* checkExitCode running)
      `E.onException` (terminateProcess (unsafeProcessHandle running) `E.catch` \(_ :: IOException) -> pure ())

spec_outputOf :: Spec
spec_outputOf = do
  it "gives the output of a process that succeeds" $ do
    outputOf (proc "echo" ["some text"]) `shouldReturn` "some text\n"
    outputOf (proc "false" []) `shouldThrow` \(_ :: ExitCodeException) -> True
  it "ends the process when it is interrupted, and doesn't wait for its output to end" do
    withSystemTempDirectory "output-of" \dir -> do
      let ready = dir </> "ready"
      reader <- async (outputOf (proc "sh" ["-c", "echo $ > \"$0\"; exec sleep 60", ready]))
      let started = (`catch` \(_ :: IOException) -> pure False) $ (/= "") <$> (readFile ready :: IO ByteString)
      timeout 20000000 (untilTrue started) `shouldReturn` Just ()
      E.throwTo (asyncThreadId reader) E.UserInterrupt
      outcome <- timeout 20000000 (waitCatch reader)
      fmap (either (Left . E.fromException @E.AsyncException) Right) outcome
        `shouldBe` Just (Left (Just E.UserInterrupt))
  where
    untilTrue condition = condition >>= \isTrue -> unless isTrue (threadDelay 10000 >> untilTrue condition)

parseType :: Text -> Maybe MimeType
parseType = parseMimeType . toLower . T.strip

-- | What file(1) says of each of the files, none if it can't be asked. One
-- process is asked for all of them, since starting it takes much longer than
-- its answer. If that fails, each is asked about by itself: the arguments may be
-- too long together, or this file(1) may lack the option.
askForTypes :: [FilePath] -> IO [Maybe MimeType]
askForTypes = \case
  [] -> pure []
  [path] -> pure <$> askForType (Right path)
  paths ->
    tryAny (outputOf (together paths)) >>= \case
      -- a program for several architectures has a line for each
      Right output
        | answers <- B.split 0 (toStrict output),
          length answers == length paths + 1 ->
            pure (zipWith (const (parseType <=< headMay . lines . decodeUtf8)) paths answers)
      _ -> traverse (askForType . Right) paths
  where
    -- (each answer ends with a zero byte)
    together paths =
      proc "file" (["--brief", "--mime-type", "--dereference", "-00", "--"] <> paths)
        & setStdin nullStream
        & setStderr nullStream

spec_askForTypes :: Spec
spec_askForTypes =
  it "says of many files what it says of each" $
    withSystemTempDirectory "file-types" \dir -> do
      let contents =
            [ ("text", "some text"),
              ("-dash", "{\"a\": 1}"),
              ("two\nlines", "\137PNG\r\n\SUB\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1\8\2\0\0\0"),
              ("empty", ""),
              ("zeros", "\0\0\0")
            ]
          paths = [dir </> name | (name, _) <- contents <> [("missing", "")]]
      for_ contents \(name, content) -> writeFile (dir </> name) content
      each <- traverse (askForType . Right) paths
      take 1 each `shouldBe` [Just (MimeType "text" "plain")]
      askForTypes paths `shouldReturn` each
      askForTypes [] `shouldReturn` []

-- | What a file's content shows of its type, given what file(1) says of it. It
-- is read to its end only if it may be text.
examineFile :: MimeType -> [Text] -> FilePath -> IO Evidence
examineFile answer names path =
  withBinaryFile path ReadMode $
    L.hGetContents >=> \content -> do
      let start = L.take 65536 content
      evaluate (examine answer names (if 0 `L.elem` start || answer == pdf then start else content))

fileCommand ::
  [String] -> Either ByteString FilePath -> ProcessConfig () () ()
fileCommand extraArgs source =
  let fp = case source of
        Left _ -> "-"
        Right path -> path
      -- the path last, since it may start with a dash
      args = "--brief" : extraArgs <> ["--", fp]
      stdinSpec = case source of
        Left bs -> byteStringInput (fromStrict bs)
        Right _ -> nullStream
   in proc "file" args & setStdin stdinSpec

-- | Run FileTypeOracle effect
runFileTypeOracle ::
  (IOE :> r) =>
  Eff (FileTypeOracle : r) a ->
  Eff r a
runFileTypeOracle = interpret \_ -> \case
  ExamineContents contents -> liftIO $ pooledMapConcurrentlyN 8 (uncurry examineIO) contents
