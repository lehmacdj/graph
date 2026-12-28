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
import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes, plainLabelFor)
import DAL.Log.NewGraph
import DAL.Log.Operation (Content)
import DAL.Log.Store qualified as Store
import DAL.Log.SyncWarnings (shellWord)
import DAL.RawGraph (runRawGraphWithPath)
import DAL.SQLite.Database (Hlc (..), SQLData (..), isSQLiteGraph, query)
import Data.ByteString.Lazy qualified as L
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import Effect.IOWrapper.FileTypeOracle (askForTypes, examineFile)
import Error.Catching (exceptionAsUserError)
import Error.UserError
import GHC.IO.Exception (IOException (ioe_filename))
import Graph.Fsck
import Graph.Import.NodeFiles.Plan
import Graph.Import.NodeFiles.Source
import Graph.SystemNodes
import Graph.SystemNodes.Shared (SystemNode (..), fixedNodes, kindOfNID, nodesWithFixedData, systemNodeNamed, systemNodes)
import Graph.TypeTree
import Models.Connect
import Models.ContentType (Evidence)
import Models.Edge
import Models.MimeType
import Models.NID
import Models.Node
import Models.Path.Parse (quoteLabel)
import MyPrelude
import System.Directory (doesDirectoryExist, findExecutable, getHomeDirectory, listDirectory, makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, splitExtension, takeFileName)
import System.IO.Error (modifyIOError)
import System.Info (os)
import System.Posix.Files (fileAccess)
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
importNodeFiles program cutFutureTimes source =
  void . importNodeFilesWith getPOSIXTime (\_ -> pure ()) program cutFutureTimes source

-- | Given the clock that the source is checked with. Returns the edges of which
-- it says that they don't give a tag or a place in a list any more.
importNodeFilesWith ::
  IO POSIXTime -> (Stage -> IO ()) -> Text -> Bool -> FilePath -> FilePath -> IO [Edge Text]
importNodeFilesWith clock reached program cutFutureTimes source' target' = readably Import do
  -- commands for a shell must work in any directory
  source <- dropTrailingPathSeparator <$> makeAbsolute source'
  target <- dropTrailingPathSeparator <$> makeAbsolute target'
  unlessM (doesDirectoryExist source) . failWith $
    "there is no graph of node files at "
      <> pack source
      <> " (no-graph-directory)"
  whenM (isSQLiteGraph source) . failWith $
    "the graph at "
      <> pack source
      <> " is a SQLite graph, not one of node files (not-node-files)"
  checkPlaces Import source target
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
        readably Import action `catch` \(e :: UserError) -> checkUnchanged >> throwIO e
  (plan, withData) <- orChanged (readSource clock reached cutFutureTimes source noted)
  attributes <- orChanged . for (toList withData) $ \n ->
    (n,) <$> userAttributes (legacyNodeDataFile source n)
  sayErr $
    "importing "
      <> counted (length plan.nodes) "node"
      <> " and "
      <> counted (length withData) "data file"
      <> "; this can take minutes"
  let buildUnchanged new = do
        -- (not every failure to write says where)
        typesGiven <- orChanged . noticingFullDisk new . modifyIOError (naming new) $ build reached program cutFutureTimes source new plan withData
        reached GraphBuilt
        checkUnchanged
        pure (lostEdges plan typesGiven)
      naming path e = e {ioe_filename = ioe_filename e <|> Just path}
  buildInPlace Import target buildUnchanged $ \lost ->
    sayErr (summary plan lost attributes)

failWith :: Text -> IO a
failWith = throwIO . OtherError

counted :: Int -> Text -> Text
counted 1 what = "1 " <> what
counted count what = tshow count <> " " <> what <> "s"

-- | A paragraph with these lines, unless there are none
listing :: Text -> [Text] -> [Text]
listing heading items = [intercalate "\n- " (heading <> ":" : items) | not (null items)]

-- * Reading and writing

-- | A paragraph with these nodes and their times, which are later than the clock
timesInTheFuture :: POSIXTime -> Map NID (Set Int64) -> IO [Text]
timesInTheFuture now tooLate = do
  clock <- shownTime now
  listing
    ( "this device's clock shows "
        <> clock
        <> ", and these nodes have times later than that (times-in-the-future). If \
           \the clock is wrong, set it. If the times are, --cut-future-times imports \
           \the nodes, which then show the moment of the import"
    )
    <$> for (mapToList tooLate) \(n, times) -> do
      shown <- traverse (shownTime . (/ 1000) . fromIntegral) (toList times)
      pure (tshow n <> ": " <> intercalate ", " (ordNub shown))

-- | Say what stops the import, in paragraphs
refuse :: FilePath -> [Text] -> IO a
refuse source problems = do
  copying <- copyFirst source
  failWith . intercalate "\n\n" $
    [ "the graph at "
        <> pack source
        <> " wasn't imported. This has to be settled first. Do the steps once each, in the order in \
           \which they are here. If one gives an error, or you skip one, stop there, import again and \
           \follow the new list.",
      copying
    ]
      <> problems
      <> [ "Nothing was written, and nothing in "
             <> pack source
             <> " was changed. Once all of this is settled, import the graph in which you did the steps with the \
                \same command, so with the path of the copy if you made one."
         ]

-- | What to do before any step that changes the graph
copyFirst :: FilePath -> IO Text
copyFirst source = do
  home <- getHomeDirectory
  there <- listDirectory home `catch` \(_ :: IOError) -> pure []
  let (name, extension) = splitExtension (takeFileName source)
      names = [name <> "-copy" <> number <> extension | number <- "" : ["-" <> show i | i <- [2 :: Int ..]]]
      copy = home </> fromMaybe name (find (`notElem` there) names)
      -- on macOS, a copy that takes no space
      program = if os == "darwin" then "cp -Rpc " else "cp -Rp "
  pure $
    "Don't do this in the only copy of the graph. If this is it, make another first, outside iCloud \
    \Drive, in a shell: "
      <> program
      <> shellWord (pack (source </> "."))
      <> " "
      <> shellWord (pack copy)
      <> "\nThen import that copy, follow the list that this prints, and keep the original as it is \
         \until you have checked the new graph."

-- | What to import, and the nodes with data. All that stops the import and can
-- be known without the contents of data files is said at once, but for damage,
-- with which the rest can't be told.
readSource :: IO POSIXTime -> (Stage -> IO ()) -> Bool -> FilePath -> SourceFiles -> IO (Plan, Set NID)
readSource clock reached cutFutureTimes source noted = do
  let unknown = unknownFiles noted
  asideAlready <- listDirectory asideDirectory `catch` \(_ :: IOError) -> pure []
  let -- one for each file, so that no two steps have the same target
      asideNames = newLabels (setFromList (map pack asideAlready)) [(name, pack name) | name <- keys noted]
      aside name =
        "mv -n "
          <> inShell (source </> name)
          <> " "
          <> inShell (asideDirectory </> unpack (findWithDefault (pack name) name asideNames))
  described <- traverse (uncurry (describeUnknownIn aside source noted)) (mapToList unknown)
  let withDirectory problems
        | any (pack asideSuffix `isInfixOf`) problems =
            ( "No step here deletes a file. Those that aren't needed are moved aside, to a directory \
              \beside the graph. This makes it, in a shell: mkdir -p "
                <> inShell asideDirectory
            )
              : problems
        | otherwise = problems
      ofUnknown =
        listing
          ( "ge knows only the node files (<id>.json) and data files (<id>.data) of a graph, so \
            \nothing of these in "
              <> pack source
              <> " would be in the new graph (unknown-files)"
          )
          described
  -- reading a pipe would wait for good
  when (any (\(name, f) -> isNodeFile name && f.kind == Waiting) (mapToList unknown)) $ refuse source (withDirectory ofUnknown)
  scan <-
    runEff (runErrorNoCallStack @UserError (runRawGraphWithPath source scanGraph))
      >>= either throwIO pure
  reached NodeFilesRead
  let damage = length (scanDamage scan.files)
  copying <- copyFirst source
  when (damage > 0) . failWith $
    "the graph at "
      <> pack source
      <> " is damaged ("
      <> counted damage "problem"
      <> "), so it wasn't imported (damaged-graph); `fsck` lists what is wrong with it, and \
         \`fix` repairs it\n\n"
      <> copying
      <> if null unknown
        then ""
        else
          "\n\nThere "
            <> (if length unknown == 1 then "is " else "are ")
            <> counted (length unknown) "file"
            <> " in it that ge doesn't know, such as one that iCloud hasn't downloaded. Look at \
               \that first, since `fix` removes the edges to a node whose file is missing:\n- "
            <> intercalate "\n- " (withDirectory described)
  now <- clock
  let nodes = readableNodes scan.files
      dataFiles = setFromList [n | n <- keys scan.files.others, dataFile n `member` noted, dataFile n `notMember` unknown]
      withData = dataFiles `Set.intersection` Map.keysSet nodes
      orphans = dataFiles `difference` Map.keysSet scan.files.nodes
      -- where the file system ignores capitals, the old ge reads these files
      -- as the data of such nodes
      otherCapitals =
        [ quoteLabel (pack (dataFile o))
            <> " and "
            <> tshow n
            <> ": "
            -- (where capitals are ignored, the second name is that of the file)
            <> "mv -n "
            <> unwords (map inShell [file o, file o <> ".renamed"])
            <> " && mv -n "
            <> unwords (map inShell [file o <> ".renamed", file n])
        | o <- toList orphans,
          n <- findWithDefault [] (ignoringCapitals o) withoutData
        ]
      file = legacyNodeDataFile source
      withoutData = Map.fromListWith (<>) [(ignoringCapitals n, [n]) | n <- keys nodes, n `notMember` withData]
      ignoringCapitals = toLower . nidRepresentation
      planned = planImport nodes withData (justIfTrue (not cutFutureTimes) (floor (now * 1000)))
      obstacles = either id (const (Obstacles mempty mempty mempty mempty)) planned
      tooLarge n = maybe False ((> maximumBlobSize) . (.size)) (lookup (dataFile n) noted)
  unreadable <- filterM (fmap not . mayRead) (toList withData)
  hasFileProgram <- isJust <$> findExecutable "file"
  tooLate <- timesInTheFuture now obstacles.tooLate
  let ownIds = (fixedNodes `difference` systemNodeNIDs) `Set.intersection` Map.keysSet nodes
      systemData = (withData `Set.intersection` nodesWithFixedData) `difference` ownIds
      inUse = filterSet ((`notMember` ownIds) . (.node)) obstacles.inUse
      -- of one message, all new nodes get different labels
      -- also those that the commands give
      atOrigin = labelsFrom nilNID <> setFromList [label | (e, label) <- withoutNul, e.source == nilNID]
      withoutNul = labelsWithoutNul labelsBetween (toList obstacles.withNul)
      -- the names of system nodes are theirs alone
      labelsBetween source sink
        | source == systemNodeNID = labelsFrom source <> setFromList (map (.name) systemNodes)
        | otherwise = setFromList [c.transition | Just node <- [lookup source nodes], c <- toList node.outgoing, c.node == sink]
      dataLabels = newLabels atOrigin [(n, "data of " <> nidRepresentation n) | n <- toList systemData]
      ownLabels = newLabels (atOrigin <> setFromList (toList dataLabels)) [(n, "instead of " <> nidRepresentation n) | n <- toList ownIds]
      inUseLabels = newLabels (atOrigin <> setFromList (toList dataLabels <> toList ownLabels)) (labelsWanted inUse)
      newFor n = newNode . findWithDefault "" n
      labelsFrom :: NID -> Set Text
      labelsFrom n = setFromList [c.transition | Just node <- [lookup n nodes], c <- toList node.outgoing]
  attributes <-
    fmap (mapFromList @(Map NID [Text])) . for (toList (withData `Set.intersection` (systemData <> ownIds <> setFromList [u.node | u <- toList inUse]))) $ \n ->
      (n,) <$> (userAttributes (file n) `catch` \(_ :: IOError) -> pure [])
  let problems =
        ofUnknown
          <> listing
            "fields that ge doesn't know, or that are there twice, of which ge reads only one, \
            \so they would be lost (unknown-fields). Remove them from the node files with a text \
            \editor, once you have what you need of them"
            (concatMap (uncurry unknownFields) (mapToList scan.contents))
          <> listing
            "these data files belong to no node, but their names differ only in capitals from \
            \those of nodes without data (data-without-node). If a file is the data of its node, \
            \rename it with the command, in a shell. Otherwise move it away"
            otherCapitals
          <> tooLate
          <> listing
            "data that can't be read (data-not-imported)"
            ( [ tshow n
                  <> ": there is no permission to read "
                  <> pack (dataFile n)
                  <> ", which this gives in a shell: chmod u+r "
                  <> shellWord (pack (legacyNodeDataFile source n))
              | n <- unreadable
              ]
                <> [ tshow n
                       <> ": it is larger than 4 GiB, the most that a node can hold \
                          \(blob-too-large). This moves it aside, in a shell: "
                       <> aside (dataFile n)
                   | n <- toList withData,
                     tooLarge n
                   ]
            )
          <> [ "the program `file`, which finds the types of data, isn't there (no-file-type)"
             | not (null withData || hasFileProgram)
             ]
          <> ( if null forGe
                 then []
                 else
                   ( "The rest can be settled in ge. This opens the graph: ge "
                       <> inShell source
                       <> "\nThe indented lines below are commands for ge, to be typed as they are, but \
                          \for those marked as for a shell."
                   )
                     : forGe
             )
      forGe =
        listing
          "data on system nodes, which can't be changed in a SQLite graph (system-node-data). \
          \These commands move it to new nodes"
          [ withCommands (tshow n <> lackingOn n) [making new (Just n)]
          | n <- toList systemData,
            let new = newFor n dataLabels
          ]
          <> listing
            "labels can't have the character U+0000 (label-with-nul). These commands take it out"
            [ withCommands (shownEdge e) ["rn " <> path e.transition <> "/" <> tshow e.sink <> " " <> path label']
            | (e, label') <- withoutNul,
              let path label = tshow e.source <> "/" <> quoteLabel label
            ]
          <> listing
            "these edges from system-nodes have the names of system nodes, but lead to other nodes, so \
            \each name would lead to two nodes in the new graph (system-name-in-use). These commands \
            \give them other names"
            [ withCommands (shownEdge e) ["rn " <> path e.transition <> "/" <> tshow e.sink <> " " <> path (unusedLabel (labelsFrom systemNodeNID) e.transition)]
            | e <- toList obstacles.namesInUse,
              let path label = tshow e.source <> "/" <> quoteLabel label
            ]
          <> ( if null inUse
                 then []
                 else
                   "a SQLite graph has no nodes for days, months and years, only the times that they \
                   \give to other nodes. It has no index of file hashes, and stores imported URLs by \
                   \their domains. So these edges and data would be lost (nodes-left-out-in-use). For \
                   \each node, choose one of the two blocks, to move them to a new node or to \
                   \remove them:"
                     : describeInUse (aside . dataFile) inUseLabels attributes inUse
             )
          -- last, since edges of the nodes above can lead to them
          <> listing
            "these nodes have ids that a SQLite graph gives to nodes of its own \
            \(fixed-ids-in-use). These commands move all that they hold to new nodes. The one for a \
            \shell then moves the node's file aside, which ge itself doesn't do for such nodes, \
            \but only if nothing is left in it"
            [ withCommands (tshow n <> lackingOn n) $
                [making new (justIfTrue (n `member` withData) n)]
                  -- first the ends that lead to it, also of its edges to itself
                  <> ["mv " <> tshow n <> "/~* " <> new, "mv " <> tshow n <> "/* " <> new]
                  <> [ "in a shell: [ ! -e "
                         <> inShell (file n)
                         <> " ] && tr -d '[:space:]' < "
                         <> inShell (source </> nodeFile n)
                         <> " | grep -qxF '{\"id\":\""
                         <> nidRepresentation n
                         <> "\",\"incoming\":[],\"outgoing\":[]}' && "
                         <> aside (nodeFile n)
                     ]
            | n <- toList ownIds,
              let new = newFor n ownLabels
            ]
      lackingOn n = lacking (findWithDefault [] n attributes)
      withCommands what commands = intercalate "\n  " (what : commands)
  case planned of
    Right plan | null problems -> do
      unless (null orphans) . sayErr $
        "warning: these data files belong to no node, so they are not imported and stay \
        \only where they are (data-without-node): "
          <> intercalate ", " [pack (legacyNodeDataFile source n) | n <- toList orphans]
      pure (plan, withData)
    _ -> refuse source (withDirectory problems)
  where
    asideDirectory = source <> asideSuffix
    asideSuffix = ".moved-aside"
    inShell = shellWord . pack
    nodeFile = takeFileName . metadataFile source
    dataFile = takeFileName . legacyNodeDataFile source
    mayRead n = fileAccess (legacyNodeDataFile source n) True False False

-- | Make the graph in this directory. Returns the types that it gave files.
build :: (Stage -> IO ()) -> Text -> Bool -> FilePath -> FilePath -> Plan -> Set NID -> IO (Map NID NID)
build reached program cutFutureTimes source new plan withData = do
  createLogGraph new
  types <-
    fmap (mapFromList @(Map NID (Maybe MimeType)) . concat) $
      pooledForConcurrentlyN 8 (chunksOf 100 (filter needsType (toList withData))) \ns ->
        zip ns <$> askForTypes (map (legacyNodeDataFile source) ns)
  contents <-
    fmap (mapFromList @(Map NID (Content, Maybe Evidence))) $
      pooledForConcurrentlyN 8 (toList withData) \n ->
        (n,) <$> importData n (lookup n types) <* reached (DataRead n)
  flushNewBlobs new
  withLogGraph program (pure ()) new \g -> do
    -- (long label texts are blobs)
    let texts =
          [t | e <- toList plan.edges, PlainText t <- [e.transition]]
            <> concat [[domain, rest] | (domain, rest, _) <- toList plan.urls]
    storeBlobsFor g (filter ((> 1024) . length) (map encodeUtf8 texts))
    withTransaction g {onLargeChange = sayErr largeChangeWarning} Importing id \tx -> do
      ensureSystemNodes tx
      unless cutFutureTimes (checkTimes tx)
      writePlan tx plan contents
  where
    -- The clock may have been set back since the source was checked, and the
    -- times are cut to that of the change, which has one by now.
    checkTimes tx =
      query (connection tx) "SELECT hlc_wall FROM change" [] >>= traverse_ \case
        [SQLInteger wall] -> do
          problems <- timesInTheFuture (fromIntegral wall / 1000) (laterThan wall plan.times)
          unless (null problems) (refuse source problems)
        row -> fail ("a change has the time " <> show row)
    importData n answer =
      ( do
          content <- withBinaryFile file ReadMode (L.hGetContents >=> contentOfNewGraph new)
          (content,) <$> traverse (evidenceOf n) answer
      )
        `catchAny` \e ->
          -- an error about another file is of the new graph, so not of the data
          if maybe False ((/= Just file) . ioe_filename) (fromException e)
            then throwIO e
            else failWith $ "the data of " <> tshow n <> " can't be imported (data-not-imported): " <> tshow (exceptionAsUserError e)
      where
        file = legacyNodeDataFile source n
    needsType n = n `notMember` plan.typed && n `notMember` fixedNodes
    -- the labels in code point order, whose first usable extension counts
    evidenceOf :: NID -> Maybe MimeType -> IO Evidence
    evidenceOf n = \case
      Just answer ->
        examineFile answer (toList (findWithDefault mempty n plan.names)) (legacyNodeDataFile source n)
      Nothing -> failWith "its type can't be found, since file(1) gave no answer (no-file-type)"

-- | Returns the types that it gave files
writePlan :: Transaction -> Plan -> Map NID (Content, Maybe Evidence) -> IO (Map NID NID)
writePlan tx plan contents = do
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
  let https = systemNodeNamed "https"
  domains <- newIORef (mempty :: Map Text NID)
  let domainNode name =
        lookup name <$> readIORef domains >>= \case
          Just n -> pure n
          Nothing -> do
            n <- freshNode
            l <- label (PlainText name)
            Store.insertEdge tx (Edge https l n)
            modifyIORef' domains (insertMap name n)
            pure n
  for_ plan.urls \(domain, rest, n) -> do
    d <- domainNode domain
    l <- label (PlainText rest)
    Store.insertEdge tx (Edge d l n)
  types <- newIORef plan.types
  let writeTypeEdge e = do
        l <- case e.transition of
          Named t -> label (PlainText t)
          KindOf -> pure kindOfNID
        Store.insertEdge tx (e $> l)
  Map.mapMaybe id <$> flip Map.traverseWithKey contents \n (content, found) -> do
    Store.setData tx n content
    for found \evidence -> do
      tree <- readIORef types
      let (type', note) = findType tree evidence
      for_ note \text -> sayErr ("warning: " <> text)
      t <- case type' of
        Right t -> pure t
        Left mime -> do
          (tree', t) <- ensureType freshNode writeTypeEdge tree mime
          writeIORef types tree' $> t
      -- the plan may have it already, for an edge with a label of its own
      Store.ensureEdge tx (Edge t memberLabelNID n)
      pure t
  where
    freshNode = do
      n <- getStdRandom uniform
      taken <- Store.nodeExists (connection tx) n
      if taken then freshNode else pure n

-- | What was imported, and what looks different in the new graph
summary :: Plan -> [Edge Text] -> [(NID, [Text])] -> Text
summary plan lost attributes =
  intercalate "\n" $
    ( "imported "
        <> counted (length plan.nodes) "node"
        <> ", "
        <> counted (length plan.edges - plan.membersAdded + length plan.urls) "edge"
        <> " and "
        <> counted (length attributes) "data value"
    )
      : [ "left out " <> counted (length plan.emptyDates) "node" <> " of the tree of dates that led to no node any more"
        | not (null plan.emptyDates)
        ]
        <> [ "left out " <> counted plan.timesLeftOut "time" <> " that the tree of dates gave to its own nodes or to file-hashes"
           | plan.timesLeftOut > 0
           ]
        <> [ "left out " <> counted plan.linksLeftOut "link" <> " from system-nodes and sequence-ids to the tree of dates and the file hashes"
           | plan.linksLeftOut > 0
           ]
        <> [ counted plan.linksInOne "link" <> " became one with another between the same nodes"
           | plan.linksInOne > 0
           ]
        <> [ "added "
               <> counted plan.membersAdded "member edge"
               <> " where a tag or a list of favorites or worse nodes led to a node only by edges \
                  \with labels of their own, which don't give a tag or a place in a list in the new graph"
           | plan.membersAdded > 0
           ]
        <> listing
          "these edges gave a node a tag or a place in a list of favorites or worse nodes, which it \
          \doesn't have in the new graph, since only member edges give these there (edges-not-members)"
          (map shownEdge lost)
        <> listing
          ( counted (length (filter (not . null . snd) attributes)) "data file"
              <> " with Finder tags or other extended attributes that a user sets, which aren't \
                 \imported and stay with the old files (attributes-not-imported)"
          )
          [ name <> ": " <> intercalate ", " (map tshow nodes)
          | (name, nodes) <- mapToList (Map.fromListWith (flip (<>)) [(name, [n]) | (n, names) <- attributes, name <- names])
          ]
        <> listing
          "these nodes are tags without a name, and the node tags is itself a tag, a type or a list \
          \of favorites or worse nodes, whose edges without a label make members, so the new graph \
          \shows the name of these tags as \".\" (tags-without-name)"
          (map tshow (toList plan.namelessTags))
