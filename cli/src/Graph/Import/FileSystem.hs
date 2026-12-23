-- |
--   Import directories from filesystems as nodes.
--   Data is automatically deduplicated.
--   Each file is hashed and stored in a node: by-hash/{hash}.
--   Other instances of files with that data are stored as a link to that node
--   from their place in the directory tree.
module Graph.Import.FileSystem where

import Data.List.NonEmpty qualified as NonEmpty
import Effect.IOWrapper.FileSystem
import Effect.IOWrapper.GetTime
import Error.Missing
import Error.UserError
import Error.Warn
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.Import.ByteString
import Graph.Labels
import Graph.Time (taggingFreshNodesWithTime)
import Graph.Utils
import Models.Label
import Models.NID
import MyPrelude
import System.Directory.Tree hiding (readDirectory)
import System.FilePath qualified as FilePath

-- | A file or directory to import, with when it was created, if that is known
data ImportTree a
  = ImportedFile Text (Maybe UTCTime) a
  | ImportedDirectory Text (Maybe UTCTime) [ImportTree a]
  deriving stock (Foldable)

-- | Read the directory to import, before the transaction that imports it
-- ('addDirectories'): every file, with its hash. A directory that can't be
-- read fails; the parts of it that can't be read are skipped, with a
-- warning that names them.
readImport ::
  (Members [FileSystem, Warn UserError, Error UserError] effs) =>
  FilePath ->
  Eff effs (ImportTree Imported)
readImport base = do
  fileTree <- readDirectory base
  case fileTree of
    Failed _ e -> throwError (UnreadableDirectory base e)
    File name content -> file base name content
    Dir name children -> do
      for_ (NonEmpty.nonEmpty (unreadableParts fileTree)) $
        warn . UnreadablePartsSkipped base
      directory base name children
  where
    file path name content = do
      created <- creationDate path
      -- the file is read, and hashed, now
      let i = imported content
      i.sha `seq` pure (ImportedFile (pack name) created i)
    directory path name children = do
      created <- creationDate path
      ImportedDirectory (pack name) created . catMaybes
        <$> for children \case
          File child content -> Just <$> file (path FilePath.</> child) child content
          Dir child below -> Just <$> directory (path FilePath.</> child) child below
          Failed _ _ -> pure Nothing

-- | The parts of a directory tree that could not be read, each by its path
-- below the root of the tree, with why.
unreadableParts :: DirTree a -> [(FilePath, IOError)]
unreadableParts = \case
  Dir _ children -> concatMap (go "") children
  _ -> []
  where
    go above = \case
      Failed name e -> [(above FilePath.</> name, e)]
      Dir name children -> concatMap (go (above FilePath.</> name)) children
      File _ _ -> []

-- | Import the directory read by 'readImport' under the node
addDirectories ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  ImportTree Imported ->
  NID ->
  Eff effs ()
addDirectories tree parent = case tree of
  -- TODO: possibly add handling of filename extensions, to categorize
  ImportedFile name created d -> void (importUnder parent name created d)
  ImportedDirectory name created children -> do
    n <- directory name created
    traverse_ (`addDirectories` n) children
  where
    directory name created =
      labelsAreNodes >>= \case
        False -> do
          label <- plainLabelFor name
          taggingFreshNodesWithTime $ parent `transitionsVia` label
        True ->
          childrenNamed parent name >>= \case
            n : _ -> pure n
            [] -> newChild parent name created
