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
import Graph.GraphMetadataEditing
import Graph.Import.ByteString
import Graph.Labels
import Graph.Time (taggingFreshNodesWithTime)
import Graph.Utils
import Models.Edge
import Models.Label
import Models.NID
import MyPrelude
import System.Directory.Tree hiding (readDirectory)
import System.FilePath qualified as FilePath

-- | Read the directory to import, before the transaction that imports it
-- ('addDirectories'): every file, with its hash. A directory that can't be
-- read fails; the parts of it that can't be read are skipped, with a
-- warning that names them.
readImport ::
  (Members [FileSystem, Warn UserError, Error UserError] effs) =>
  FilePath ->
  Eff effs (DirTree Imported)
readImport base = do
  fileTree <- readDirectory base
  case fileTree of
    Failed _ e -> throwError (UnreadableDirectory base e)
    _ -> do
      for_ (NonEmpty.nonEmpty (unreadableParts fileTree)) $
        warn . UnreadablePartsSkipped base
      -- each file is read, and hashed, now
      traverse (\d -> let i = imported d in i.sha `seq` pure i) fileTree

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
  DirTree Imported ->
  NID ->
  Eff effs ()
addDirectories dt' root = do
  let go dt nid = case dt of
        File fn cs -> do
          nid' <- importData cs
          -- TODO: possibly add handling of filename extensions, to categorize
          label <- plainLabelFor (pack fn)
          insertEdge (Edge nid label nid')
        Dir fn [] -> do
          label <- plainLabelFor (pack fn)
          void . taggingFreshNodesWithTime $ nid `transitionsVia` label
        Dir fn (x : xs) -> do
          label <- plainLabelFor (pack fn)
          nid' <- taggingFreshNodesWithTime $ nid `transitionsVia` label
          -- dfs down x
          go x nid'
          -- then continue evaluating at this point
          go (Dir fn xs) nid
        Failed _ _ -> pure ()
  go dt' root
