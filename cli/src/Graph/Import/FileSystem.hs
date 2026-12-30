-- |
--   Import directories from filesystems as nodes.
--   Data is automatically deduplicated.
--   Each file is hashed and stored in a node: by-hash/{hash}.
--   Other instances of files with that data are stored as a link to that node
--   from their place in the directory tree.
module Graph.Import.FileSystem where

import Crypto.Hash (hashFinalize, hashInit, hashUpdate)
import DAL.Interpreters.SQLiteGraphEditing (storingFor)
import DAL.Log.Blobs (maximumBlobSize, readingFile, smallOr)
import DAL.Log.ContentHash (contentHash, hashPieces)
import DAL.Log.Database (LogGraph (..), filesToImport)
import DAL.RawGraph
import Data.Foldable qualified as Foldable
import Data.List.NonEmpty qualified as NonEmpty
import Data.Traversable (mapAccumL)
import Effect.IOWrapper.FileSystem
import Effect.IOWrapper.FileTypeOracle
import Effect.IOWrapper.GetTime
import Effectful.State.Dynamic (State)
import Error.Missing
import Error.UserError
import Error.Warn
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.Import.ByteString
import Graph.Labels
import Graph.Time (taggingFreshNodesWithTime)
import Graph.TypeTree (TypeTree)
import Graph.Types (newChild)
import Graph.Utils
import Models.FileData
import Models.FileDates
import Models.Label
import Models.NID
import MyPrelude
import System.Directory.Tree hiding (readDirectory)
import System.FilePath qualified as FilePath
import System.Posix.Files (FileStatus, deviceID, fileID, fileSize)

-- | A file or directory to import, with its dates
data ImportTree a
  = ImportedFile Text FileDates a
  | ImportedDirectory Text FileDates [ImportTree a]
  deriving stock (Functor, Foldable, Traversable)

-- | Fail before any file is opened if a SQLite graph can't import one of them.
-- None is skipped, since an import without it would look complete.
--
-- * The files of its own database: only SQLite may open them, since closing one
--   drops all locks that this process has on it, SQLite's too. Another program
--   could then write at the same time, and an edit would be lost.
-- * Files larger than what it can hold in a node. Node files have no such limit.
refuseUnfitFiles ::
  (Members [RawGraph, Error UserError] effs) => [(FilePath, FileStatus)] -> Eff effs ()
refuseUnfitFiles files =
  getGraphStore >>= \case
    NodeFiles -> pure ()
    SQLiteStore g -> do
      refuse
        [path | (path, status) <- files, (deviceID status, fileID status) `elem` g.openFiles]
        "part of the database of this graph, which is open"
        "open-database"
      refuse
        [path | (path, status) <- files, toInteger (fileSize status) > toInteger maximumBlobSize]
        "larger than 4 GiB, the most that a graph can hold in one node"
        "blob-too-large"
  where
    refuse unfit why code =
      unless (null unfit) . throwText $
        (if length unfit == 1 then "this file is " else "these files are ")
          <> why
          <> ", so nothing was imported ("
          <> code
          <> "):"
          <> concatMap (("\n- " <>) . pack) (sort unfit)

-- | Read the directory to import, before the transaction that imports it
-- ('addDirectories'), which may wait for none of this: hash every file, and
-- for a SQLite graph find its type and store it. A directory that can't be
-- read fails; the parts of it that can't be read are skipped, with a
-- warning that names them.
readImport ::
  (Members [FileSystem, FileTypeOracle, RawGraph, Warn UserError, Error UserError, IOE] effs) =>
  FilePath ->
  Eff effs (ImportTree Imported)
readImport base = do
  found <- readDirectory base
  refuseUnfitFiles (Foldable.toList found)
  let listed = fst <$> found
  contents <- readFiles base (Foldable.toList listed)
  let next = \case
        content : later -> (later, content)
        [] -> ([], Left (userError "it was not read"))
      fileTree = unreadFailed . snd $ mapAccumL (\later _ -> next later) contents listed
  case fileTree of
    Failed _ e -> throwError (UnreadableDirectory base e)
    File name content -> file base name content
    Dir name children -> do
      for_ (NonEmpty.nonEmpty (unreadableParts fileTree)) $
        warn . UnreadablePartsSkipped base
      directory base name children
  where
    file path name content = do
      dates <- datesOfFile path
      pure (ImportedFile (pack name) dates content)
    directory path name children = do
      dates <- datesOfFile path
      ImportedDirectory (pack name) dates . catMaybes
        <$> for children \case
          File child content -> Just <$> file (path FilePath.</> child) child content
          Dir child below -> Just <$> directory (path FilePath.</> child) child below
          Failed _ _ -> pure Nothing

-- | What each of the files in the directory holds, or why it can't be read
readFiles ::
  (Members [FileTypeOracle, RawGraph, Error UserError, IOE] effs) =>
  FilePath ->
  [FilePath] ->
  Eff effs [Either IOError Imported]
readFiles base files =
  getGraphStore >>= \case
    NodeFiles -> liftIO (traverse hashForNodeFiles files)
    SQLiteStore g -> do
      contents <- storingFor ("a file of " <> pack base) g (filesToImport g files)
      evidence <-
        examineContents
          [ ([pack (FilePath.takeFileName file)], (.path) <$> content)
          | (file, Right content) <- zip files contents
          ]
      let withEvidence found = \case
            Left e -> (found, Left e)
            Right content ->
              ( drop 1 found,
                Right (Imported content (either contentHash (.digest) content) (join (headMay found)))
              )
      pure . snd $ mapAccumL withEvidence evidence contents

hashForNodeFiles :: FilePath -> IO (Either IOError Imported)
hashForNodeFiles file = readingFile file \bytes -> do
  sha512 <- newIORef hashInit
  let toFileData =
        fmap (uncurry (FileData file))
          . hashPieces (\_ piece -> modifyIORef' sha512 (`hashUpdate` piece))
  smallOr toFileData bytes >>= \case
    Left content -> pure (importedToNodeFiles content)
    Right content -> do
      digest <- digestBytes . hashFinalize <$> readIORef sha512
      pure (Imported (Right content) digest Nothing)

-- | With the files that couldn't be read as parts that couldn't
unreadFailed :: DirTree (Either IOError a) -> DirTree a
unreadFailed = \case
  Failed name e -> Failed name e
  File name content -> either (Failed name) (File name) content
  Dir name children -> Dir name (map unreadFailed children)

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
  (Members [FreshNID, Error Missing, GetTime, Labels, State TypeTree, Warn UserError] effs, HasGraph LabelRef effs) =>
  ImportTree Imported ->
  NID ->
  Eff effs ()
addDirectories tree parent = case tree of
  ImportedFile name dates d -> void (importUnder parent name dates d)
  ImportedDirectory name dates children -> do
    n <- directory name dates
    traverse_ (`addDirectories` n) children
  where
    directory name dates =
      labelsAreNodes >>= \case
        False -> do
          label <- plainLabelFor name
          taggingFreshNodesWithTime $ parent `transitionsVia` label
        True ->
          childrenNamed parent name >>= \case
            n : _ -> pure n
            [] -> newChild parent name dates
