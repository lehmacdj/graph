{-# LANGUAGE TemplateHaskell #-}

module Effect.IOWrapper.FileSystem where

import Data.Foldable qualified as Foldable
import Error.UserError
import Models.FileDates
import MyPrelude
import System.Directory qualified as Directory
import System.Directory.CreationDate qualified as Directory
import System.Directory.Tree hiding (readDirectory, writeDirectory)
import System.Posix.Files (FileStatus, getFileStatus)
import Utils.Testing

data FileSystem :: Effect where
  -- | In each directory the directories and then the files, each by name: file
  -- systems list them in orders of their own, and an import creates nodes in the
  -- order given here. Of files with the same content, the first gives the node
  -- its dates.
  ReadDirectory :: FilePath -> FileSystem m (DirTree ByteString)
  -- | Every file in the directory, or the file itself, by its path, with its
  -- size and which file it is. None is opened, and links are followed. What
  -- can't be found out is left out.
  StatusOfFiles :: FilePath -> FileSystem m [(FilePath, FileStatus)]
  WriteDirectory :: FilePath -> DirTree ByteString -> FileSystem m (DirTree ())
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
    liftIO $ sortDirShape . dirTree <$> readDirectoryWithL readFile fp
  StatusOfFiles fp ->
    liftIO $ Foldable.toList . zipPaths <$> readDirectoryWith getFileStatus fp
  WriteDirectory fp dt ->
    liftIO $ dirTree <$> writeDirectoryWith writeFile (fp :/ dt)
  CanonicalizePath fp ->
    liftIO . try . Directory.canonicalizePath $ fp
  DatesOfFile fp ->
    liftIO $
      FileDates
        <$> Directory.creationDate fp
        <*> (either (const Nothing) Just <$> try @_ @IOError (Directory.getModificationTime fp))
  HomeDirectory -> liftIO (try Directory.getHomeDirectory)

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
