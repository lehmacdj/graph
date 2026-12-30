{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE TemplateHaskell #-}

module Effect.IOWrapper.FileSystem where

import Error.UserError
import Models.FileDates
import MyPrelude
import System.Directory qualified as Directory
import System.Directory.CreationDate qualified as Directory
import System.Directory.Tree (DirTree (..), sortDirShape)
import System.FilePath qualified as FilePath
import System.Posix.Files
  ( FileStatus,
    deviceID,
    fileID,
    getFileStatus,
    getSymbolicLinkStatus,
    isDirectory,
    isRegularFile,
    isSymbolicLink,
  )
import Utils.Testing

data FileSystem :: Effect where
  -- | In each directory the directories and then the files, each by name: file
  -- systems list them in orders of their own, and an import creates nodes in the
  -- order given here. Of files with the same content, the first gives the node
  -- its dates. The files are given by their paths, with their size and which
  -- files they are, and none is opened, so one that can't be read isn't among
  -- the failures. Links are followed. The failures have all else that is there:
  -- what is no file, and links that lead nowhere or back.
  ReadDirectory :: FilePath -> FileSystem m (DirTree (FilePath, FileStatus))
  CanonicalizePath ::
    -- | filepath to convert
    FilePath ->
    FileSystem m (Either IOError FilePath)
  -- | The dates of a file or directory, those that can be told
  DatesOfFile :: FilePath -> FileSystem m FileDates
  -- | The user's home directory, for a path that the user writes with a
  -- @~@ ('expandHome').
  HomeDirectory :: FileSystem m (Either IOError FilePath)

makeEffect ''FileSystem

runFileSystemIO ::
  (IOE :> effs, Error UserError :> effs) =>
  Eff (FileSystem : effs) ~> Eff effs
runFileSystemIO = interpret \_ -> \case
  ReadDirectory fp ->
    liftIO $ sortDirShape <$> readTree fp
  CanonicalizePath fp ->
    liftIO . try . Directory.canonicalizePath $ fp
  DatesOfFile fp ->
    liftIO $
      FileDates
        <$> Directory.creationDate fp
        <*> (either (const Nothing) Just <$> try @_ @IOError (Directory.getModificationTime fp))
  HomeDirectory -> liftIO (try Directory.getHomeDirectory)

-- | What 'ReadDirectory' gives, but in any order
readTree :: FilePath -> IO (DirTree (FilePath, FileStatus))
readTree = go []
  where
    go above path = either (Failed name) id <$> try (treeAt above name path)
      where
        name = FilePath.takeFileName path
    -- given the directories that it is in
    treeAt above name path = do
      status <- getFileStatus path `catch` noStatus path
      let this = (deviceID status, fileID status)
      if
        | isRegularFile status -> pure (File name (path, status))
        | not (isDirectory status) ->
            ioError (userError "it is neither a file nor a directory (not-a-file)")
        | this `elem` above ->
            ioError (userError "it leads back to a directory that it is in (directory-cycle)")
        | otherwise ->
            Dir name
              <$> (Directory.listDirectory path >>= traverse (go (this : above) . (path </>)))
    noStatus path e = do
      isBroken <-
        (isSymbolicLink <$> getSymbolicLinkStatus path) `catch` \(_ :: IOError) -> pure False
      ioError $
        if isBroken && isDoesNotExistError e
          then userError "it is a link to what isn't there (broken-link)"
          else e

-- | What follows the home directory in a path that starts there: one that
-- starts with a @~@ that is all of it or that a @/@ follows. A @~@ with a
-- user's name after it is not one.
homeRelative :: FilePath -> Maybe FilePath
homeRelative = \case
  "~" -> Just ""
  '~' : '/' : rest -> Just rest
  _ -> Nothing

-- | The path, with a @~@ at its start ('homeRelative') as the home
-- directory that is given. The home directory is only asked for then.
expandHome :: (Applicative m) => m FilePath -> FilePath -> m FilePath
expandHome home path =
  maybe (pure path) (\rest -> (</> rest) <$> home) (homeRelative path)

spec_expandHome :: Spec
spec_expandHome = it "reads a ~ at the start as the home directory" do
  let expanded = expandHome (Just "/home/u")
  expanded "~" `shouldBe` Just "/home/u"
  expanded "~/a b" `shouldBe` Just "/home/u/a b"
  -- and asks for no home directory where there is no ~
  for_ ["~user/a", "a/~/b", "./~", "~a", "a"] \path ->
    expandHome Nothing path `shouldBe` Just path
