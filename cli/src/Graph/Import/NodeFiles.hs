-- | Making a SQLite graph from a graph of node files
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files")
module Graph.Import.NodeFiles
  ( importNodeFiles,

    -- * Tests
    Stage (..),
    System (..),
    theSystem,
    importNodeFilesWith,
    withoutDownloading,
  )
where

import Control.Exception (fromException)
import DAL.DirectoryFormat (legacyNodeDataFile)
import DAL.FileSystemOperations.Metadata (isNameTaken)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes, plainLabelFor)
import DAL.Log.NewGraph
import DAL.Log.Operation (Content)
import DAL.Log.Places (isInSyncedFolder)
import DAL.Log.Store qualified as Store
import DAL.RawGraph (runRawGraphWithPath)
import DAL.SQLite.Database (Hlc (..), SQLData (..), isSQLiteGraph, query, refuseMissingDatabase)
import Data.Map.Strict qualified as Map
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import Effect.IOWrapper.FileTypeOracle (askForTypes, examineFile)
import Error.Catching (exceptionAsUserError)
import Error.Interrupt (isInterrupt)
import Error.UserError
import GHC.IO.Exception (IOException (ioe_filename))
import Graph.Fix hiding (counted)
import Graph.Fsck
import Graph.Import.NodeFiles.Fixes
import Graph.Import.NodeFiles.Plan
import Graph.Import.NodeFiles.Questions
import Graph.Import.NodeFiles.Source
import Graph.SystemNodes
import Graph.SystemNodes.Shared (fixedNodes, kindOfNID, systemNodeNamed)
import Graph.TypeTree
import Models.Command (FixScope (..))
import Models.Connect
import Models.ContentType (Evidence)
import Models.Damage
import Models.Edge
import Models.MimeType
import Models.NID
import Models.Node
import MyPrelude hiding (ask)
import System.Directory (doesDirectoryExist, findExecutable, makeAbsolute)
import System.Directory.ICloud qualified as ICloud
import System.FileCoordination (ReadingOptions (..), defaultReadingOptions)
import System.FilePath (dropTrailingPathSeparator, takeFileName)
import System.Posix.Files (fileAccess)
import System.Random (getStdRandom, newStdGen, uniform)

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

-- | What the system says to an import, and what takes what the import says.
-- Tests have others.
data System = System
  { -- | what the times of the source are checked with
    clock :: IO POSIXTime,
    -- | whether iCloud syncs the directory
    isInICloud :: FilePath -> IO Bool,
    -- | have the system download no file for this program
    forbidDownloads :: IO (),
    -- | whether iCloud has taken the content of the file off this device
    isEvicted :: FilePath -> IO Bool,
    -- | whether iCloud has a newer version of the file, if the system says it
    isOutdated :: FilePath -> IO (Maybe Bool),
    -- | how many other versions of the file iCloud keeps after a conflict, if
    -- the system can say it
    conflictVersions :: FilePath -> IO (Maybe Int),
    say :: Text -> IO ()
  }

theSystem :: System
theSystem =
  System
    { clock = getPOSIXTime,
      isInICloud = ICloud.isInICloud,
      forbidDownloads = ICloud.forbidDownloads,
      isEvicted = ICloud.isEvicted,
      isOutdated = ICloud.isOutdated,
      conflictVersions = ICloud.conflictVersions,
      say = sayErr
    }

-- | Make a SQLite graph in the second directory, where nothing may be, from
-- the graph of node files in the first, which stays as it is. If this fails
-- or is interrupted, there is still nothing.
--
-- What has to be settled first is asked at the terminal, and settled only in
-- the new graph. Without a terminal, such an import is refused. If the second
-- argument says so, nodes with times later than now show the moment of the
-- import, without a question. The first is what the change says of the program.
importNodeFiles :: Text -> Bool -> FilePath -> FilePath -> IO ()
importNodeFiles program cutFutureTimes source target = do
  ask <- askTerminal
  void $ importNodeFilesWith theSystem (\_ -> pure ()) ask program cutFutureTimes source target

-- | What the user has settled so far
data Session = Session
  { answers :: Answers,
    -- | the damage that is to be repaired, and how. The answer holds only for
    -- exactly this.
    toRepair :: Maybe (Set Damage, Maybe Repairs)
  }

-- | Why an import has to look at the source again
data SourceChanged
  = -- | these files changed while it was imported
    SourceChanged [Text]
  | -- | something failed, and by then iCloud had taken away the content of a file
    ContentTaken
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Given who answers questions, if anyone does. Returns the edges of which it
-- says that they don't give a tag or a place in a list any more.
importNodeFilesWith ::
  System -> (Stage -> IO ()) -> Maybe Ask -> Text -> Bool -> FilePath -> FilePath -> IO [Edge Text]
importNodeFilesWith system reached ask program cutFutureTimes source' target' = readably Import do
  -- what isn't on this device is asked about, also if iCloud takes it away later
  system.forbidDownloads
  source <- dropTrailingPathSeparator <$> makeAbsolute source'
  target <- dropTrailingPathSeparator <$> makeAbsolute target'
  -- (this fails without permission to look, and the next takes that for absence)
  whenM (isSQLiteGraph source) . failWith $
    "the graph at "
      <> pack source
      <> " is a SQLite graph, not one of node files (not-node-files)"
  unlessM (doesDirectoryExist source) $ noGraphAt source
  checkPlaces Import source target
  isSynced <- (||) <$> isInSyncedFolder source <*> system.isInICloud source
  when isSynced . system.say $
    "warning: "
      <> pack source
      <> " is in a folder that iCloud or another service syncs, so only what has arrived on this\
         \ device is imported (source-synced). First let that finish on every device where the graph\
         \ was changed. What is changed in it from now on, on any device, isn't in the new graph"
  session <- newIORef (Session noAnswers Nothing)
  isDone <- newIORef False
  -- the same for every reading, so that the answers fit
  random <- newStdGen
  let attempt =
        try once >>= \case
          Right lost -> pure lost
          Left ContentTaken -> lookAgain
          Left (SourceChanged changes) -> case ask of
            Just ask' -> askOfChanges ask' changes *> lookAgain
            Nothing ->
              failWith $
                pack source
                  <> " changed while it was imported, so it wasn't (source-changed): "
                  <> intercalate ", " (take 3 changes)
                  <> (if length changes > 3 then ", and " <> tshow (length changes - 3) <> " more" else "")
                  <> ". Import it again while nothing edits or syncs it"
      lookAgain = sayErr "reading the graph again" *> attempt
      once = do
        noted <- filesNow
        reached SourceNoted
        unless (any isNodeFile (keys noted)) $ noGraphAt source
        if any (\(name, f) -> isNodeFile name && isAway f.kind) (mapToList noted)
          then askToDownload ask source (casesNotDownloaded noted) *> lookAgain
          else importNoted noted
      filesNow = sourceFiles lacking source
      -- (which takes longer to ask than all else about a file)
      lacking path =
        system.isEvicted path >>= \case
          True -> pure (Just Evicted)
          False | isSynced -> (`justIfTrue` Outdated) . (== Just True) <$> system.isOutdated path
          False -> pure Nothing
      unchangedSince noted = do
        now <- filesNow
        let changes = changesBetween noted now
        unless (null changes) $ throwIO (SourceChanged changes)
        pure now
      -- what is wrong may only come from a change, or from what isn't here
      checkReadable noted = do
        now <- unchangedSince noted
        unless (null (awayAmong now `difference` awayAmong noted)) $ throwIO ContentTaken
      awayAmong = Map.keysSet . Map.filter (isAway . (.kind))
      orLookAgain :: SourceFiles -> IO a -> IO a
      orLookAgain noted action =
        readably Import action `catch` \(e :: UserError) -> do
          -- (to make room, macOS takes away what the user would download again,
          -- and that would fill the disk again)
          unless (isOfFullDisk e) $ checkReadable noted
          throwIO e
      sayingWhatTakesRoom action =
        readably Import action `catch` \(e :: UserError) ->
          if isSynced && isOfFullDisk e
            then
              failWith $
                tshow e
                  <> ". The new graph takes about as much space as the old one. macOS may also have made room by\
                     \ taking files of the old one off this device, which then have to be downloaded again. To\
                     \ keep it from that, turn off Optimize Mac Storage in the settings of iCloud until the import\
                     \ is done"
            else throwIO e
      importNoted noted = do
        let checkUnchanged = void (unchangedSince noted)
        now <- system.clock
        scan <- orLookAgain noted (readSource source noted)
        reached NodeFilesRead
        case scan of
          Left (nodes, problems) -> do
            checkReadable noted
            conflicts <- conflictsOf nodes noted
            _ <- askOfDamage ask source problems conflicts (besideMissingNodeFiles source noted) Nothing
            lookAgain
          Right (files, nodeFiles) -> do
            let damage = scanDamage files
                mended = repairOf files
                proceed = do
                  found <- orLookAgain noted (contentsOf source noted (applyPlan (planFix AllDamage files) files) nodeFiles)
                  settleAndBuild now noted checkUnchanged (guard (not (null damage)) *> mended) $
                    found {latest = justIfTrue (not cutFutureTimes) (floor (now * 1000)), random}
            toRepair <- (.toRepair) <$> readIORef session
            if null damage || toRepair == Just (damage, mended)
              then proceed
              else do
                checkUnchanged
                conflicts <- conflictsOf (nodesOf damage) noted
                doRepair <-
                  askOfDamage
                    ask
                    source
                    (map (pack . describeDamage) (toList damage))
                    conflicts
                    (besideMissingNodeFiles source noted)
                    ((\r -> (r.inShort, r.all')) <$> mended)
                if doRepair
                  then modifyIORef' session (\s -> s {toRepair = Just (damage, mended)}) *> proceed
                  else lookAgain
      -- The node files of these nodes that several devices changed at once. A
      -- copy with the same content holds nothing that is missing.
      conflictsOf nodes noted = do
        let isTheirs name = or [isNode && n `member` nodes | Just (n, isNode) <- [classifyFileName name]]
        copies <- describeConflictCopies source (Map.filterWithKey (\name _ -> isTheirs (fromMaybe name (originalOf name))) noted)
        let copied = setFromList [original | (original, False, _) <- copies] :: Set FilePath
        filterM
          (\name -> if name `member` copied then pure True else any (> 0) <$> system.conflictVersions (source </> name))
          (filter isTheirs (keys noted))
      settleAndBuild now noted checkUnchanged mended found = do
        shown <- shownTime now
        before <- (.answers) <$> readIORef session
        (outcome, answers) <- settleAll ask source shown found before
        modifyIORef' session \s -> s {answers}
        case outcome of
          LookAgain -> lookAgain
          Settled settled -> do
            let plan = planWithNew now settled
            for_ ask \ask' -> when (answers.asked > 0 || isJust mended) do
              checkUnchanged
              confirm ask' settled ((.inShort) <$> mended) (length plan.nodes)
            copies <- describeConflictCopies source noted
            (kept, unknown) <- otherFiles source
            attributes <- orLookAgain noted . for (mapToList settled.dataFiles) $ \(n, path) -> (n,) <$> userAttributes path
            system.say $
              "importing "
                <> counted (length plan.nodes) "node"
                <> " and "
                <> counted (length settled.dataFiles) "data file"
                <> "; this can take minutes"
            when isSynced . system.say $ "asking for other versions of " <> counted (length noted) "file" <> ", which iCloud keeps after a conflict"
            withoutStatus <-
              orLookAgain noted . filterM (fmap isNothing . system.isOutdated . (source </>)) $
                [name | isSynced, (name, f) <- mapToList noted, f.kind == File, isNodeFile name || isDataFile name]
            versions <- for (zip [1 :: Int ..] (keys noted)) \(i, name) -> do
              when (isSynced && i `mod` 10000 == 0) . system.say $ "asked for " <> tshow i
              (name,) <$> system.conflictVersions (source </> name)
            let conflicts = [shownName name <> ": " <> counted count "other version" | (name, Just count) <- versions, count > 0]
                unanswered = [shownName name | (name, Nothing) <- versions]
                naming path e = e {ioe_filename = ioe_filename e <|> Just path}
                buildUnchanged new = do
                  -- (not every failure to write says where)
                  typesGiven <- orLookAgain noted . noticingFullDisk new . modifyIOError (naming new) $ build reached program new plan settled
                  reached GraphBuilt
                  checkUnchanged
                  pure typesGiven
            fmap (lostEdges plan . map fst) . buildInPlace Import target buildUnchanged $ \typesGiven -> do
              writeIORef isDone True
              changes <- describeChanges settled
              report
                system.say
                source
                target
                ( "imported "
                    <> counted (length plan.nodes) "node"
                    <> ", "
                    <> counted (length plan.edges - plan.membersAdded + length plan.urls) "edge"
                    <> " and "
                    <> counted (length settled.dataFiles) "data value"
                )
                $ foldMap (repairedLines settled) mended
                  <> [ Line ToSee "a service syncs the source: what hadn't arrived on this device isn't in the new graph, and neither is what changes there from now on, on any device (source-synced)" []
                     | isSynced
                     ]
                  <> [ Line ToSee (counted (length withoutStatus) "file" <> " of which the system doesn't say whether there is a newer version than the one here, which was read (newest-unknown)") (map shownName withoutStatus)
                     | not (null withoutStatus)
                     ]
                  <> [Line (if isMissing then ToSee else Few) what cases | (isMissing, what, cases) <- changes]
                  <> [Line Few ("all new nodes are under migrated-nodes, " <> tshow n) [] | n <- toList settled.migrated]
                  <> details plan typesGiven attributes settled.strays copies
                  <> [ Line ToSee (counted (length conflicts) "file" <> " of which iCloud keeps other versions, from changes on several devices at once, not imported (conflict-versions)") conflicts
                     | not (null conflicts)
                     ]
                  <> [ Line ToSee (counted (length unanswered) "file" <> " of which the system can't say whether iCloud keeps other versions (conflict-versions)") unanswered
                     | not (null unanswered)
                     ]
                  <> [ Line ToSee (counted (length kept) "file" <> " that fix kept, since it couldn't read " <> (if length kept == 1 then "it" else "them") <> ", not imported: edges may be only there") kept
                     | not (null kept)
                     ]
                  <> [Line UpToThree (counted (length unknown) "file" <> " that ge doesn't know, not imported") unknown | not (null unknown)]
  sayingWhatTakesRoom attempt `withException` \e ->
    whenM ((isInterrupt e &&) . not <$> readIORef isDone) $
      sayErr "\nnothing was imported, and nothing was changed"
  where
    noGraphAt source = do
      refuseMissingDatabase source
      failWith $ "there is no graph of node files at " <> pack source <> " (no-graph-directory)"

failWith :: Text -> IO a
failWith = throwIO . OtherError

-- * Reading and writing

-- | The files of the source with the bytes of its node files, or why node files
-- can't be read, with the nodes that the problems are about
readSource :: FilePath -> SourceFiles -> IO (Either (Set NID, [Text]) (GraphFiles, Map NID ByteString))
readSource source noted
  -- reading one would wait for good, also in ge
  | not (null waiting) = pure (Left (mempty, [pack name <> " is a pipe, a socket or a device" | name <- waiting]))
  | otherwise = do
      scan <-
        runEff (runErrorNoCallStack @UserError (runRawGraphWithPath source (scanGraphReading withoutDownloading)))
          >>= either throwIO pure
      pure
        if null scan.failures
          then Right (scan.files, scan.contents)
          else Left let damage = toList (scanDamage scan.files) in (nodesOf damage, map (pack . describeDamage) damage)
  where
    waiting = [name | (name, f) <- mapToList noted, isNodeFile name, f.kind == Waiting]

nodesOf :: (MonoFoldable damage, Element damage ~ Damage) => damage -> Set NID
nodesOf = setFromList . concatMap damagedNodes

-- | How the import reads node files: otherwise it is iCloud's program that
-- downloads one, which 'forbidDownloads' may not stop
withoutDownloading :: ReadingOptions
withoutDownloading = defaultReadingOptions {immediatelyAvailableMetadataOnly = True}

-- | What the repairs of `fix` do to the graph
data Repairs = Repairs
  { inShort :: Text,
    all' :: [Text],
    -- | the nodes whose files were lost or can't be read. They have only the
    -- edges that other nodes record.
    rebuilt :: [NID]
  }
  deriving stock (Eq)

-- | The repairs of these files, if they leave no damage
repairOf :: GraphFiles -> Maybe Repairs
repairOf files = do
  guard (looksLikeGraph files && null plan.notRepaired)
  pure
    Repairs
      { inShort =
          intercalate ", " . catMaybes $
            [ count [() | AddRecord _ _ <- plan.repairs] \n -> "add " <> counted n "edge" <> " to the other node",
              count rebuilt \n -> "rebuild " <> counted n "node" <> " from the edges of others, without what only the lost file had",
              count [() | CorrectId _ _ <- plan.repairs] \n -> "correct " <> counted n "id",
              count [() | RemoveLeftOver _ _ <- plan.repairs] \n -> "leave out what is left of " <> counted n "deleted node"
            ],
        all' = mapMaybe described plan.repairs,
        rebuilt
      }
  where
    plan = planFix AllDamage files
    rebuilt = [n | Rebuild n _ <- plan.repairs]
    count xs what = justIfTrue (not (null xs)) (what (length xs))
    described = \case
      -- the source keeps its files
      SetAside _ _ -> Nothing
      RemoveLeftOver n _ -> Just ("leave out what is left of the deleted node " <> tshow n)
      r -> Just (pack (describeRepair files r))

-- | What to say of the repairs at the end. The nodes that may have lost edges
-- are for the user to look at.
repairedLines :: Contents -> Repairs -> [Line]
repairedLines settled repairs =
  [ Line ToSee (counted (length repairs.rebuilt) "node" <> " rebuilt, without the edges that only the lost file had (damaged-graph)") (map shownNode repairs.rebuilt)
  | not (null repairs.rebuilt)
  ]
    <> [Line OnlyInFile ("repairs of the damage: " <> repairs.inShort) repairs.all']
  where
    shownNode n = tshow n <> (if n `member` ledTo then "" else ": nothing leads to it")
    ledTo = setFromList [c.node | out <- toList settled.outgoing, c <- toList out] :: Set NID

-- | What the import has of an undamaged source, before anything is settled
contentsOf :: FilePath -> SourceFiles -> GraphFiles -> Map NID ByteString -> IO Contents
contentsOf source noted files nodeFiles = do
  let nodes = readableNodes files
      dataFiles = mapFromList [(n, file n) | n <- keys files.others, ((.kind) <$> lookup (name n) noted) == Just File] :: Map NID FilePath
      isTooLarge n = maybe False ((> maximumBlobSize) . (.size)) (lookup (name n) noted)
  forbidden <- filterM (\path -> not <$> fileAccess path True False False) (toList dataFiles)
  hasFileProgram <- isJust <$> findExecutable "file"
  random <- newStdGen
  pure . withMissingData (\n -> lookup (name n) copies) $
    Contents
      { outgoing = map (.outgoing) nodes,
        dataFiles = dataFiles `Map.intersection` nodes,
        strays = dataFiles `Map.difference` nodes,
        forbidden = setFromList forbidden,
        tooLarge = setFromList [path | (n, path) <- mapToList dataFiles, isTooLarge n],
        hasFileProgram,
        found =
          casesNotDownloaded noted
            <> map (uncurry NoFile) (notFiles noted)
            <> map UnknownField (concatMap (uncurry unknownFields) (mapToList nodeFiles)),
        latest = Nothing,
        settled = mempty,
        changes = [],
        migrated = Nothing,
        made = mempty,
        random
      }
  where
    file = legacyNodeDataFile source
    name = takeFileName . file
    copies = copiesOfMissing source noted

casesNotDownloaded :: SourceFiles -> [Case]
casesNotDownloaded noted = [NotDownloaded n isNode kind name | (n, isNode, kind, name) <- notDownloaded noted]

-- | What the import writes. Its new nodes have the time at which they were
-- made, as every node that ge makes.
planWithNew :: POSIXTime -> Contents -> Plan
planWithNew now settled = plan {times = Map.unionWith (<>) plan.times made}
  where
    (_, plan) = planOf settled
    made = Map.fromSet (const (singletonSet (floor (now * 1000)))) (settled.made `intersection` plan.nodes)

-- | Make the graph in this directory. Returns the types that it gave files.
build :: (Stage -> IO ()) -> Text -> FilePath -> Plan -> Contents -> IO (Map NID (NID, Maybe Text))
build reached program new plan settled = do
  createLogGraph new
  types <-
    fmap (mapFromList @(Map NID (Maybe MimeType)) . concat) $
      pooledForConcurrentlyN 8 (chunksOf 100 (filter (needsType . fst) (mapToList settled.dataFiles))) \files ->
        zip (map fst files) <$> askForTypes (map snd files)
  contents <-
    fmap (mapFromList @(Map NID (Content, Maybe Evidence))) $
      pooledForConcurrentlyN 8 (mapToList settled.dataFiles) \(n, file) ->
        (n,) <$> importData n file (lookup n types) <* reached (DataRead n)
  flushNewBlobs new
  withLogGraph program (pure ()) new \g -> do
    -- (long label texts are blobs)
    let texts =
          [t | e <- toList plan.edges, PlainText t <- [e.transition]]
            <> concat [[domain, rest] | (domain, rest, _) <- toList plan.urls]
    storeBlobsFor g (filter ((> 1024) . length) (map encodeUtf8 texts))
    withTransaction g {onLargeChange = sayErr largeChangeWarning} Importing id \tx -> do
      ensureSystemNodes tx
      when (isJust settled.latest) (checkTimes tx)
      writePlan tx plan contents
  where
    -- The clock may have been set back since the source was checked, and the
    -- times are cut to that of the change, which has one by now.
    checkTimes tx =
      query (connection tx) "SELECT hlc_wall FROM change" [] >>= traverse_ \case
        [SQLInteger wall] ->
          for_ (headMay (mapToList (laterThan wall plan.times `Map.withoutKeys` accepted))) \late -> do
            shown <- shownTime (fromIntegral wall / 1000)
            node <- describeCase (called settled) (uncurry LaterThanNow late)
            failWith $
              "this device's clock was set back to "
                <> shown
                <> ", and there are nodes with later times, such as "
                <> node
                <> " (times-in-the-future). Import again"
        row -> fail ("a change has the time " <> show row)
    importData n file answer =
      ( do
          content <- contentOfNewGraph new file
          (content,) <$> traverse (evidenceOf n file) answer
      )
        `catchAny` \e ->
          -- an error about another file is of the new graph, so not of the data
          if maybe False ((/= Just file) . ioe_filename) (fromException e)
            then throwIO e
            else failWith $ pack file <> " can't be imported (data-not-imported): " <> tshow (exceptionAsUserError e)
    -- the user knows that these show the moment of the import
    accepted = setFromList [n | LaterThanNow n _ <- toList settled.settled] :: Set NID
    needsType n = n `notMember` plan.typed && n `notMember` fixedNodes
    -- the labels in code point order, whose first usable extension counts
    evidenceOf :: NID -> FilePath -> Maybe MimeType -> IO Evidence
    evidenceOf n file = \case
      Just answer ->
        examineFile answer (toList (findWithDefault mempty n plan.names)) file
      Nothing -> failWith "its type can't be found, since file(1) gave no answer (no-file-type)"

-- | Returns the types that it gave files, with what to say about them
writePlan :: Transaction -> Plan -> Map NID (Content, Maybe Evidence) -> IO (Map NID (NID, Maybe Text))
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
      t <- case type' of
        Right t -> pure t
        Left mime -> do
          (tree', t) <- ensureType freshNode writeTypeEdge tree mime
          writeIORef types tree' $> t
      -- the plan may have it already, for an edge with a label of its own
      Store.ensureEdge tx (Edge t memberLabelNID n)
      pure (t, note)
  where
    freshNode = do
      n <- getStdRandom uniform
      taken <- Store.nodeExists (connection tx) n
      if taken then freshNode else pure n

-- * What an import says at the end

-- | One thing to say, with its cases
data Line = Line Extent Text [Text]

-- | How much of it is said. All of it is in the file with the details.
data Extent
  = -- | the user should look at it: the cases, unless there are very many
    ToSee
  | -- | the cases if there are only a few
    Few
  | -- | up to three of the cases
    UpToThree
  | CountOnly
  | OnlyInFile
  deriving stock (Eq)

-- | What looks different in the new graph, beside what the user decided
details :: Plan -> Map NID (NID, Maybe Text) -> [(NID, [Text])] -> Map NID FilePath -> [(FilePath, Bool, Text)] -> [Line]
details plan typesGiven attributes strays copies' =
  [Line extent what cases | (extent, what, cases) <- different, not (null cases)]
    <> [Line OnlyInFile (counted count what <> more) [] | (count, what, more) <- routine, count > 0]
  where
    different =
      [ (ToSee, counted (length strays) "data file" <> " of no node, not imported (data-without-node)", map (pack . takeFileName) (toList strays)),
        (ToSee, counted (length otherCopies) "file" <> " that iCloud copied in a conflict, not imported", otherCopies),
        ( ToSee,
          counted (length lost) "edge" <> (if length lost == 1 then " no longer gives" else " no longer give") <> " a tag or a place in a list (edges-not-members)",
          map shownEdge lost
        ),
        (ToSee, counted (length plan.namelessTags) "tag" <> " without a name, shown as \".\" (tags-without-name)", map tshow (toList plan.namelessTags)),
        ( CountOnly,
          -- in the old graph, any edge from a tag gives the tag
          "lists and descriptions no longer have the tag that they belong to, as it should be: " <> counted (length asMeant) "edge" <> " (edges-not-members)",
          map shownEdge asMeant
        ),
        ( CountOnly,
          counted (length sameCopies) "file" <> " that iCloud copied in a conflict, with the same content as the original, so you can delete " <> (if length sameCopies == 1 then "it" else "them"),
          sameCopies
        ),
        ( Few,
          counted (length attributed) "data file" <> " with Finder tags or other attributes, which only the old files keep (attributes-not-imported)",
          [tshow n <> ": " <> intercalate ", " names | (n, names) <- attributed]
        ),
        (Few, counted (length notes) "data file" <> " with an extension that several types have: the first was used (several-types)", notes)
      ]
    (sameCopies, otherCopies) = partitionEithers [if isSame then Left what else Right what | (_, isSame, what) <- copies']
    (asMeant, lost) = partition ((`member` systemLabels) . (.transition)) (lostEdges plan (map fst typesGiven))
    attributed = filter (not . null . snd) attributes
    notes = [tshow n <> ": " <> note | (n, (_, Just note)) <- mapToList typesGiven]
    routine =
      [ (plan.membersAdded, "member edge", " added where a tag or a list led to a node only by edges with labels of their own"),
        (plan.linksInOne, "link", " became one with another between the same nodes"),
        (length plan.emptyDates, "node", " left out, of the tree of dates, that led to no node any more"),
        (plan.timesLeftOut, "time", " left out that the tree of dates gave to its own nodes or to file-hashes"),
        (plan.linksLeftOut, "link", " left out from system-nodes and sequence-ids to the tree of dates and the file hashes")
      ]

-- | Say in short what was imported, what the user should look at, and what else
-- changed. If there is more, all of it is in a file beside the new graph, in the
-- same order.
report :: (Text -> IO ()) -> FilePath -> FilePath -> Text -> [Line] -> IO ()
report out source target imported ls = do
  out (intercalate "\n" (reportOf inShort))
  (earlier, path) <- firstFree [target <> ".import" <> number <> ".txt" | number <- "" : ["-" <> show i | i <- [2 :: Int ..]]]
  when (any hasMore ls) do
    written <- tryIO do
      writeFile path . encodeUtf8 . unlines $
        ("The import of " <> pack source <> " to " <> pack target) : reportOf (\(Line _ what cases) -> saying what cases)
    out case written of
      Right () -> "details: " <> pack path
      Left e -> "the details couldn't be written: " <> tshow (exceptionAsUserError (toException e))
  -- also if this one has no details, since such a file would seem to have them
  unless (null earlier) . out $
    intercalate " and " (map (pack . takeFileName) earlier)
      <> " beside the new graph "
      <> (if length earlier == 1 then "is from an earlier import" else "are from earlier imports")
  where
    reportOf shown =
      [imported]
        <> (if null toSee then ["nothing needs you"] else "please look at:" : concatMap shown toSee)
        <> case concatMap shown others of
          [] -> []
          changed -> "what changed:" : changed
    (toSee, others) = partition (\(Line extent _ _) -> extent == ToSee) ls
    saying what cases = ("- " <> what) : map ("  " <>) cases
    inShort (Line extent what cases) = case extent of
      OnlyInFile -> []
      ToSee
        | length cases > 20 -> saying what (map short (take 10 cases) <> ["and " <> tshow (length cases - 10) <> " more"])
      UpToThree -> saying what (upToThree (map short cases))
      _
        | length cases > 3 && extent == Few || extent == CountOnly -> saying what []
        | otherwise -> saying what (map short cases)
    hasMore (Line extent _ cases) = case extent of
      OnlyInFile -> True
      CountOnly -> True
      ToSee -> length cases > 20 || any isLong cases
      _ -> length cases > 3 || any isLong cases
    -- with those before it, which are taken
    firstFree = \case
      [] -> fail "no name is free"
      path : rest -> isNameTaken path >>= bool (pure ([], path)) (first (path :) <$> firstFree rest)
