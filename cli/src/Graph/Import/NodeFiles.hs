-- | Making a SQLite graph from a graph of node files
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files")
module Graph.Import.NodeFiles (importNodeFiles) where

import DAL.DirectoryFormat (legacyNodeDataFile)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes, plainLabelFor)
import DAL.Log.Operation (Content)
import DAL.Log.Store qualified as Store
import DAL.RawGraph (runRawGraphWithPath)
import DAL.SQLite.Database (Hlc (..), databaseFailure, isSQLiteGraph)
import Data.ByteString.Lazy qualified as L
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Effect.IOWrapper.FileTypeOracle (findTypeOfFile)
import Error.UserError
import Graph.Fsck
import Graph.Import.NodeFiles.Plan
import Graph.SystemNodes
import Graph.SystemNodes.Shared (fixedNodes, nodesWithFixedData, systemNodeNamed)
import Models.Edge
import Models.MimeType
import Models.NID
import MyPrelude
import System.Directory
  ( doesDirectoryExist,
    doesPathExist,
    listDirectory,
    makeAbsolute,
    renameDirectory,
  )
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName)
import System.Random (getStdRandom, uniform)

-- | Make a SQLite graph in the second directory, where nothing may be, from
-- the graph of node files in the first, which stays as it is. If this fails,
-- there is still nothing.
importNodeFiles :: Text -> FilePath -> FilePath -> IO ()
importNodeFiles program source target' = handle (throwIO . databaseFailure) do
  target <- dropTrailingPathSeparator <$> makeAbsolute target'
  let parent = takeDirectory target
      failWith = throwIO . OtherError
  unlessM (nothingIsAt target) . failWith $
    "there is something at "
      <> pack target'
      <> " already (target-exists): node files are imported only to where nothing is"
  unlessM (doesDirectoryExist parent) . failWith $
    "there is no directory " <> pack parent <> " to make the graph in (no-parent-directory)"
  unlessM (doesDirectoryExist source) . failWith $
    "there is no graph of node files at " <> pack source <> " (no-graph-directory)"
  whenM (isSQLiteGraph source) . failWith $
    "the graph at " <> pack source <> " is a SQLite graph, not one of node files (not-node-files)"
  scan <-
    runEff (runErrorNoCallStack @UserError (runRawGraphWithPath source scanGraph))
      >>= either throwIO pure
  let damage = length (scanDamage scan.files)
  when (damage > 0) . failWith $
    "the graph at "
      <> pack source
      <> " is damaged ("
      <> counted damage "problem"
      <> "), so it wasn't imported (damaged-graph); `fsck` lists what is wrong with it, and `fix` repairs it"
  let dataFiles =
        setFromList
          [n | (n, names) <- mapToList scan.files.others, takeFileName (legacyNodeDataFile source n) `member` names]
      nodes = readableNodes scan.files
      withData = dataFiles `Set.intersection` Map.keysSet nodes
      orphans = dataFiles `difference` withData
  let unchangeable = withData `Set.intersection` nodesWithFixedData
  unless (null unchangeable) . failWith $
    "the graph at "
      <> pack source
      <> " wasn't imported: it has data on system nodes, whose data can't be"
      <> " changed in a SQLite graph (system-node-data). Move the data of these to"
      <> " other nodes in the graph of node files, and import it again: "
      <> intercalate ", " (map tshow (toList unchangeable))
  plan <- either (failWith . describeAll) pure (planImport nodes withData)
  unless (null orphans) . sayErr $
    "warning: these data files belong to no node, so they are not imported and stay only where they are (data-without-node): "
      <> intercalate ", " [pack (legacyNodeDataFile source n) | n <- toList orphans]
  sayErr $
    "importing "
      <> counted (length plan.nodes) "node"
      <> " and "
      <> counted (length withData) "data file"
      <> "; this can take minutes"
  -- of the name so that whoever finds it after a loss of power knows it
  withTempDirectory parent ("." <> takeFileName target <> ".importing") \temporary -> do
    let new = temporary </> "graph"
    createLogGraph new
    contents <-
      fmap (mapFromList @(Map NID (Content, MimeType))) $
        pooledForConcurrentlyN 8 (toList withData) \n ->
          (n,) <$> importData new (toList (findWithDefault mempty n plan.names)) n
    withLogGraph program (pure ()) new \g -> do
      -- (long label texts are blobs)
      let texts =
            [t | e <- toList plan.edges, PlainText t <- [e.transition]]
              <> [rest | (_, rest, _) <- toList plan.urls]
      for_ (filter ((> 1024) . length) (map encodeUtf8 texts)) (storeBlobFor g)
      withTransaction g Importing id \tx -> writePlan tx plan contents
    unlessM (nothingIsAt target) . failWith $
      "something was put at " <> pack target' <> " during the import (target-exists)"
    renameDirectory new target
    syncDirectory parent
  sayErr $
    "imported "
      <> counted (length plan.nodes) "node"
      <> ", "
      <> counted (length plan.edges + length plan.urls) "edge"
      <> " and "
      <> counted (length withData) "data value"
      <> ( if null plan.emptyDates
             then ""
             else
               "; left out "
                 <> counted (length plan.emptyDates) "node"
                 <> " of the tree of dates that led to no node any more"
         )
  where
    nothingIsAt path =
      doesPathExist path >>= \case
        False -> pure True
        True -> doesDirectoryExist path <&&> (null <$> listDirectory path)
    counted :: Int -> Text -> Text
    counted 1 what = "1 " <> what
    counted count what = tshow count <> " " <> what <> "s"
    describeAll uses =
      intercalate "\n" $
        "the graph at "
          <> pack source
          <> " wasn't imported (nodes-left-out-in-use). A SQLite graph has no tree"
          <> " of dates and no index of file hashes, and it stores imported URLs by"
          <> " their domains, so these have no place in it. Move or remove them in"
          <> " the graph of node files, and import it again:"
          : map (("- " <>) . describeInUse) (toList uses)
    importData new names n =
      ( do
          content <- withBinaryFile file ReadMode (L.hGetContents >=> contentOf new)
          findTypeOfFile names file >>= \case
            Just mime -> pure (content, mime)
            Nothing ->
              throwIO . OtherError $
                "its type can't be found, since file(1) gave no answer (no-file-type)"
      )
        `catch` \e ->
          if isAsyncException e
            then throwIO (e :: SomeException)
            else
              throwIO . OtherError $
                "the data of " <> tshow n <> " can't be imported (data-not-imported): " <> pack (displayException e)
      where
        file = legacyNodeDataFile source n

writePlan :: Transaction -> Plan -> Map NID (Content, MimeType) -> IO ()
writePlan tx plan contents = do
  ensureSystemNodes tx
  for_ plan.nodes \n -> case toList (findWithDefault mempty n plan.times) of
    [] -> Store.addNode tx n Nothing
    times -> for_ times \t -> Store.addNode tx n (Just (Hlc t 0))
  labels <- newIORef (mempty :: Map Text NID)
  let label = \case
        SystemLabel l -> pure l
        PlainText t ->
          remembered labels t $ fst <$> plainLabelFor tx (getStdRandom uniform) t
      child (parent, t) = do
        n <- freshNode
        l <- label (PlainText t)
        Store.insertEdge tx (Edge parent l n)
        pure n
  -- some of them are in the hierarchy already
  for_ plan.edges \e -> label e.transition >>= Store.ensureEdge tx . (e $>)
  -- the first by id of those that have the text
  children <-
    newIORef $
      Map.fromListWith
        min
        [ ((e.source, t), e.sink)
        | e <- toList plan.edges,
          PlainText t <- [e.transition]
        ]
  let childOf parent t = remembered children (parent, t) (child (parent, t))
  for_ plan.urls \(domain, rest, n) -> do
    d <- childOf (systemNodeNamed "https") domain
    l <- label (PlainText rest)
    Store.insertEdge tx (Edge d l n)
  for_ (mapToList contents) \(n, (content, mime)) -> do
    Store.setData tx n content
    unless (n `member` fixedNodes) do
      kind <- childOf mimeTypesNID mime.type'
      t <- childOf kind mime.subtype
      Store.ensureEdge tx (Edge t memberLabelNID n)
  where
    freshNode = do
      n <- getStdRandom uniform
      taken <- Store.nodeExists (connection tx) n
      if taken then freshNode else pure n

remembered :: (Ord k) => IORef (Map k v) -> k -> IO v -> IO v
remembered ref k make =
  lookup k <$> readIORef ref >>= \case
    Just v -> pure v
    Nothing -> do
      v <- make
      modifyIORef' ref (insertMap k v)
      pure v
