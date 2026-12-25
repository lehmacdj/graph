-- | Making a SQLite graph from a graph of node files
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files")
module Graph.Import.NodeFiles
  ( importNodeFiles,

    -- * Tests
    Stage (..),
    importNodeFilesWith,
  )
where

import Control.Exception (fromException)
import DAL.DirectoryFormat (legacyNodeDataFile)
import DAL.FileSystemOperations.Metadata (isNameTaken)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes, plainLabelFor)
import DAL.Log.Operation (Content)
import DAL.Log.Store qualified as Store
import DAL.RawGraph (runRawGraphWithPath)
import DAL.SQLite.Database (Hlc (..), databaseFailure, isSQLiteGraph)
import Data.ByteString.Lazy qualified as L
import Data.Char (isDigit)
import Data.List (scanl1)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (utcToLocalZonedTime)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, posixSecondsToUTCTime)
import Effect.IOWrapper.FileTypeOracle (findTypeOfFile)
import Error.UserError
import Foreign.C.Error (Errno (..), eNOSPC)
import GHC.IO.Exception (IOException (..))
import Graph.Fsck
import Graph.Import.NodeFiles.Plan
import Graph.Import.NodeFiles.Source
import Graph.SystemNodes
import Graph.SystemNodes.Shared (fixedNodes, nodesWithFixedData, systemNodeNamed)
import Models.Edge
import Models.MimeType
import Models.NID
import MyPrelude
import System.Directory
  ( canonicalizePath,
    doesDirectoryExist,
    findExecutable,
    getHomeDirectory,
    listDirectory,
    makeAbsolute,
    renameDirectory,
  )
import System.FilePath
  ( dropTrailingPathSeparator,
    splitDirectories,
    takeDirectory,
    takeFileName,
  )
import System.Posix.Files (deviceID, fileAccess, fileID, getFileStatus)
import System.Random (getStdRandom, uniform)

-- | How far an import is. Tests change the source there.
data Stage
  = -- | the state of the source's files is noted
    SourceNoted
  | NodeFilesRead
  | -- | the data of this node is read and stored
    DataRead NID
  | -- | all is written but the graph isn't in place
    GraphBuilt
  deriving stock (Eq, Show)

-- | Make a SQLite graph in the second directory, where nothing may be, from
-- the graph of node files in the first, which stays as it is. If this fails
-- or is interrupted, there is still nothing.
--
-- It is refused if a node has a time later than now, unless the second argument
-- says that such nodes are to show the moment of the import. The first is what
-- the change says of the program.
importNodeFiles :: Text -> Bool -> FilePath -> FilePath -> IO ()
importNodeFiles = importNodeFilesWith \_ -> pure ()

importNodeFilesWith :: (Stage -> IO ()) -> Text -> Bool -> FilePath -> FilePath -> IO ()
importNodeFilesWith reached program cutFutureTimes source target' = readably do
  target <- dropTrailingPathSeparator <$> makeAbsolute target'
  checkPlaces source target
  noted <- sourceFiles source
  reached SourceNoted
  unless (any isNodeFile (keys noted)) . failWith $
    "there is no graph of node files at "
      <> pack source
      <> " (no-graph-directory)"
  let checkUnchanged = do
        changes <- changesBetween noted <$> sourceFiles source
        unless (null changes) . failWith $
          "the graph at "
            <> pack source
            <> " changed while it was imported, so it wasn't (source-changed): "
            <> intercalate ", " (take 10 changes)
            <> (if length changes > 10 then ", and " <> tshow (length changes - 10) <> " more" else "")
            <> ". Import it again while nothing edits or syncs it"
      -- what seems to be wrong may only come from a change
      orChanged :: IO a -> IO a
      orChanged action =
        readably action `catch` \(e :: UserError) -> checkUnchanged >> throwIO e
  (plan, withData) <- orChanged (readSource reached cutFutureTimes source noted)
  sayErr $
    "importing "
      <> counted (length plan.nodes) "node"
      <> " and "
      <> counted (length withData) "data file"
      <> "; this can take minutes"
  -- of the name so that whoever finds it after a loss of power knows it
  withTempDirectory (takeDirectory target) (buildPrefix target) \temporary -> do
    let new = temporary </> "graph"
    types <- orChanged . noticingFullDisk temporary $ build reached program source new plan withData
    reached GraphBuilt
    checkUnchanged
    checkNothingAt target
    -- once the graph is in place, nothing hides that it is
    mask_ do
      renameDirectory new target `catch` \(e :: IOException) -> checkNothingAt target >> throwIO e
      sayErr (summary plan types (length withData))
      uninterruptibleMask_ $ syncDirectory (takeDirectory target)

failWith :: Text -> IO a
failWith = throwIO . OtherError

counted :: Int -> Text -> Text
counted 1 what = "1 " <> what
counted count what = tshow count <> " " <> what <> "s"

-- | A paragraph with these lines, unless there are none
listing :: Text -> [Text] -> [Text]
listing heading items = [intercalate "\n- " (heading <> ":" : items) | not (null items)]

-- * Failures

-- | Make a user error of what the system or the database fails with
readably :: IO a -> IO a
readably action =
  action
    `catches` [ Handler (throwIO . databaseFailure),
                Handler \(e :: IOException) ->
                  if isFullDisk e
                    then failWith (fullDisk (tshow e))
                    else failWith ("the import failed (import-failed): " <> tshow e)
              ]

-- | Not 'isFullError', which is also true for too many open files
isFullDisk :: IOException -> Bool
isFullDisk e = (Errno <$> ioe_errno e) == Just eNOSPC

fullDisk :: Text -> Text
fullDisk reason = "the disk with the new graph is full (disk-full): " <> reason

-- | Say so if the disk with this directory is full when the action fails.
-- SQLite often says only that writing failed. To be used before what was
-- written is removed.
noticingFullDisk :: FilePath -> IO a -> IO a
noticingFullDisk directory action =
  action `catchAny` \e -> do
    isFull <-
      (writeFile (directory </> "room") (replicate 1048576 0) $> False)
        `catch` (pure . isFullDisk)
    if isFull then failWith (fullDisk (reasonOf e)) else throwIO e

-- | An exception without the call stack that 'displayException' adds
reasonOf :: SomeException -> Text
reasonOf (SomeException e) = pack (displayException e)

-- * The places

checkNothingAt :: FilePath -> IO ()
checkNothingAt target =
  whenM (isNameTaken target) . failWith $
    "there is something at "
      <> pack target
      <> " already (target-exists): node files are imported only to where nothing is, not even \
         \an empty directory"

-- | The name of the directory in which a graph is built, up to a number
buildPrefix :: FilePath -> FilePath
buildPrefix target = "." <> takeFileName target <> ".importing"

-- | Refuse places that can't be used, before any work, and name what a killed
-- import to the same place left
checkPlaces :: FilePath -> FilePath -> IO ()
checkPlaces source target = do
  checkNothingAt target
  unlessM (doesDirectoryExist parent) . failWith $
    "there is no directory "
      <> pack parent
      <> " to make the graph in (no-parent-directory)"
  unlessM (doesDirectoryExist source) . failWith $
    "there is no graph of node files at "
      <> pack source
      <> " (no-graph-directory)"
  whenM (isSQLiteGraph source) . failWith $
    "the graph at "
      <> pack source
      <> " is a SQLite graph, not one of node files (not-node-files)"
  whenM (parent `isWithin` source) . failWith $
    pack target
      <> " is inside the graph of node files, which an import doesn't change \
         \(target-inside-source): choose another place"
  iCloud <- (</> "Library/Mobile Documents") <$> getHomeDirectory
  whenM (doesDirectoryExist iCloud) . whenM (parent `isWithin` iCloud) . failWith $
    pack target
      <> " is in iCloud Drive, which would damage the graph's database (target-in-icloud): \
         \choose another place"
  left <-
    ( do
        withTempDirectory parent (buildPrefix target) \_ -> pure ()
        filter isLeft . sort <$> listDirectory parent
    )
      `catch` \e ->
        if isFullDisk e
          then throwIO e
          else
            failWith $
              "the graph can't be made at "
                <> pack target
                <> " (target-not-writable): "
                <> pack (ioe_description e)
  for_ left \name ->
    sayErr $
      "warning: "
        <> pack (parent </> name)
        <> " is left from an import that was killed, unless one to the same place is running \
           \now (unfinished-import). Nothing uses it, so you can delete it"
  where
    parent = takeDirectory target
    isLeft name = maybe False (all isDigit) (stripPrefix (buildPrefix target) name)

-- | Whether the first directory is the second one or somewhere in it, by what
-- they are and not by their names, which can be written in several ways
isWithin :: FilePath -> FilePath -> IO Bool
isWithin path directory = do
  outer <- identity directory
  above <- scanl1 (</>) . splitDirectories <$> canonicalizePath path
  elem outer <$> traverse identity above
  where
    identity p = (\s -> (deviceID s, fileID s)) <$> getFileStatus p

-- * Reading and writing

-- | In local time
shownTime :: POSIXTime -> IO Text
shownTime t =
  pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M" <$> utcToLocalZonedTime (posixSecondsToUTCTime t)

-- | What to import, and the nodes with data. All that stops the import and can
-- be known without the contents of data files is said at once, but for damage,
-- with which the rest can't be told.
readSource :: (Stage -> IO ()) -> Bool -> FilePath -> SourceFiles -> IO (Plan, Set NID)
readSource reached cutFutureTimes source noted = do
  let unknown = unknownFiles noted
      ofUnknown =
        listing
          "the import doesn't know these files, and nothing of them would be in the new graph \
          \(unknown-files). Move what doesn't belong to the graph elsewhere"
          (map describeUnknown (keys unknown))
      refuse :: [Text] -> IO a
      refuse problems =
        failWith . intercalate "\n" $
          "the graph at "
            <> pack source
            <> " wasn't imported. See to this, and import it again:"
            : problems
  -- reading a pipe would wait for good
  when (any (\(name, f) -> isNodeFile name && f.kind == Waiting) (mapToList unknown)) $ refuse ofUnknown
  scan <-
    runEff (runErrorNoCallStack @UserError (runRawGraphWithPath source scanGraph))
      >>= either throwIO pure
  reached NodeFilesRead
  let damage = length (scanDamage scan.files)
  when (damage > 0) . failWith $
    "the graph at "
      <> pack source
      <> " is damaged ("
      <> counted damage "problem"
      <> "), so it wasn't imported (damaged-graph); `fsck` lists what is wrong with it, and \
         \`fix` repairs it"
      <> if null unknown
        then ""
        else
          ". There "
            <> (if length unknown == 1 then "is " else "are ")
            <> counted (length unknown) "file"
            <> " in it that ge doesn't know, such as one that iCloud hasn't downloaded. Look at \
               \that first, since `fix` removes the edges to a node whose file is missing"
  now <- getPOSIXTime
  clock <- shownTime now
  let nodes = readableNodes scan.files
      dataFiles = setFromList [n | n <- keys scan.files.others, dataFile n `member` noted, dataFile n `notMember` unknown]
      withData = dataFiles `Set.intersection` Map.keysSet nodes
      orphans = dataFiles `difference` Map.keysSet scan.files.nodes
      planned = planImport nodes withData (justIfTrue (not cutFutureTimes) (floor (now * 1000)))
      obstacles = either id (const (Obstacles mempty mempty mempty)) planned
      tooLarge n = maybe False ((> maximumBlobSize) . (.size)) (lookup (dataFile n) noted)
  unreadable <- filterM (fmap not . mayRead) (toList withData)
  hasFileProgram <- isJust <$> findExecutable "file"
  tooLate <- for (mapToList obstacles.tooLate) \(n, times) -> do
    shown <- traverse (shownTime . (/ 1000) . fromIntegral) (toList times)
    pure (tshow n <> ": " <> intercalate ", " (ordNub shown))
  let problems =
        ofUnknown
          <> listing
            "fields that ge doesn't know, which would be lost (unknown-fields)"
            (concatMap (uncurry unknownFields) (mapToList scan.contents))
          <> listing
            "data on system nodes, which can't be changed in a SQLite graph \
            \(system-node-data). Move it to other nodes"
            (map tshow (toList (withData `Set.intersection` nodesWithFixedData)))
          <> listing
            "a SQLite graph has no tree of dates and no index of file hashes, and it stores \
            \imported URLs by their domains, so these have no place in it \
            \(nodes-left-out-in-use). Move or remove them"
            (map describeInUse (toList obstacles.inUse))
          <> listing
            "labels can't have the character U+0000 (label-with-nul). Rename these"
            (map shownEdge (toList obstacles.withNul))
          <> listing
            ( "this device's clock shows "
                <> clock
                <> ", and these nodes have times later than that (times-in-the-future). If \
                   \the clock is wrong, set it. If the times are, --cut-future-times imports \
                   \the nodes, which then show the moment of the import"
            )
            tooLate
          <> listing
            "data that can't be read (data-not-imported)"
            ( [tshow n <> ": there is no permission to read " <> pack (dataFile n) | n <- unreadable]
                <> [ tshow n
                       <> ": it is larger than 4 GiB, the most that a node can hold \
                          \(blob-too-large)"
                   | n <- toList withData,
                     tooLarge n
                   ]
            )
          <> [ "the program `file`, which finds the types of data, isn't there (no-file-type)"
             | not (null withData || hasFileProgram)
             ]
  case planned of
    Right plan | null problems -> do
      unless (null orphans) . sayErr $
        "warning: these data files belong to no node, so they are not imported and stay \
        \only where they are (data-without-node): "
          <> intercalate ", " [pack (legacyNodeDataFile source n) | n <- toList orphans]
      pure (plan, withData)
    _ -> refuse problems
  where
    dataFile = takeFileName . legacyNodeDataFile source
    mayRead n = fileAccess (legacyNodeDataFile source n) True False False

-- | Make the graph in this directory. Returns the edges from types to files
-- that it added.
build :: (Stage -> IO ()) -> Text -> FilePath -> FilePath -> Plan -> Set NID -> IO [(NID, NID)]
build reached program source new plan withData = do
  createLogGraph new
  contents <-
    fmap (mapFromList @(Map NID (Content, Maybe MimeType))) $
      pooledForConcurrentlyN 8 (toList withData) \n ->
        (n,) <$> importData n <* reached (DataRead n)
  withLogGraph program (pure ()) new \g -> do
    -- (long label texts are blobs)
    let texts =
          [t | e <- toList plan.edges, PlainText t <- [e.transition]]
            <> [rest | (_, rest, _) <- toList plan.urls]
    for_ (filter ((> 1024) . length) (map encodeUtf8 texts)) (storeBlobFor g)
    withTransaction g {onLargeChange = sayErr largeChangeWarning} Importing id \tx ->
      writePlan tx plan contents
  where
    importData n =
      ( do
          content <- withBinaryFile file ReadMode (L.hGetContents >=> contentOf new)
          (content,) <$> if needsType n then Just <$> typeOf n else pure Nothing
      )
        `catchAny` \e ->
          if maybe False isFullDisk (fromException e)
            then throwIO e
            else failWith $ "the data of " <> tshow n <> " can't be imported (data-not-imported): " <> reasonOf e
      where
        file = legacyNodeDataFile source n
    needsType n = n `notMember` plan.typed && n `notMember` fixedNodes
    typeOf n =
      findTypeOfFile (toList (findWithDefault mempty n plan.names)) (legacyNodeDataFile source n)
        >>= maybe (failWith "its type can't be found, since file(1) gave no answer (no-file-type)") pure

writePlan :: Transaction -> Plan -> Map NID (Content, Maybe MimeType) -> IO [(NID, NID)]
writePlan tx plan contents = do
  ensureSystemNodes tx
  for_ plan.nodes \n -> case toList (findWithDefault mempty n plan.times) of
    [] -> Store.addNode tx n Nothing
    times -> for_ times \t -> Store.addNode tx n (Just (Hlc t 0))
  labels <- newIORef (mempty :: Map Text NID)
  let label = \case
        SystemLabel l -> pure l
        PlainText t ->
          lookup t <$> readIORef labels >>= \case
            Just l -> pure l
            Nothing -> do
              (l, _) <- plainLabelFor tx (getStdRandom uniform) t
              modifyIORef' labels (insertMap t l)
              pure l
  -- some of them are in the hierarchy already
  for_ plan.edges \e -> label e.transition >>= Store.ensureEdge tx . (e $>)
  children <-
    newIORef $
      Map.fromListWith
        (<>)
        [ ((e.source, t), Set.singleton e.sink)
        | e <- toList plan.edges,
          PlainText t <- [e.transition]
        ]
  let childrenOf parent t = findWithDefault mempty (parent, t) <$> readIORef children
      -- the first by id of those that have the text
      childOf parent t =
        Set.lookupMin <$> childrenOf parent t >>= \case
          Just n -> pure n
          Nothing -> do
            n <- freshNode
            l <- label (PlainText t)
            Store.insertEdge tx (Edge parent l n)
            modifyIORef' children (insertMap (parent, t) (Set.singleton n))
            pure n
  for_ plan.urls \(domain, rest, n) -> do
    d <- childOf (systemNodeNamed "https") domain
    l <- label (PlainText rest)
    Store.insertEdge tx (Edge d l n)
  fmap catMaybes . for (mapToList contents) $ \(n, (content, type')) -> do
    Store.setData tx n content
    for type' \mime -> do
      kinds <- childrenOf mimeTypesNID mime.type'
      types <- fold <$> traverse (`childrenOf` mime.subtype) (toList kinds)
      t <- case Set.lookupMin types of
        Just t -> pure t
        Nothing -> childOf mimeTypesNID mime.type' >>= (`childOf` mime.subtype)
      Store.ensureEdge tx (Edge t memberLabelNID n) $> (t, n)
  where
    freshNode = do
      n <- getStdRandom uniform
      taken <- Store.nodeExists (connection tx) n
      if taken then freshNode else pure n

-- | What was imported, and what looks different in the new graph
summary :: Plan -> [(NID, NID)] -> Int -> Text
summary plan types dataCount =
  intercalate "\n" $
    ( "imported "
        <> counted (length plan.nodes) "node"
        <> ", "
        <> counted (length plan.edges + length plan.urls) "edge"
        <> " and "
        <> counted dataCount "data value"
    )
      : [ "left out " <> counted (length plan.emptyDates) "node" <> " of the tree of dates that led to no node any more"
        | not (null plan.emptyDates)
        ]
        <> [ "left out " <> counted plan.linksLeftOut "link" <> " from system-nodes and sequence-ids to the tree of dates and the file hashes"
           | plan.linksLeftOut > 0
           ]
        <> [ counted plan.linksInOne "link" <> " became one with another between the same nodes"
           | plan.linksInOne > 0
           ]
        <> listing
          "these edges lead from a tag or a list of favorites or worse nodes and have a label \
          \of their own, so the new graph doesn't show the nodes that they lead to with the tag \
          \or in the list (edges-not-members)"
          (map shownEdge (notMembers plan types))
