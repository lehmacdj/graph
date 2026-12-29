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
import DAL.Log.NewGraph
import DAL.Log.Operation (Content)
import DAL.Log.Store qualified as Store
import DAL.RawGraph (runRawGraphWithPath)
import DAL.SQLite.Database (Hlc (..), SQLData (..), isSQLiteGraph, query)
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
import Models.ContentType (Evidence)
import Models.Damage
import Models.Edge
import Models.MimeType
import Models.NID
import Models.Node
import MyPrelude hiding (ask)
import System.Directory (doesDirectoryExist, findExecutable, makeAbsolute)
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
  void $ importNodeFilesWith getPOSIXTime (\_ -> pure ()) ask program cutFutureTimes source target

-- | What the user has settled so far
data Session = Session
  { answers :: Answers,
    -- | the damage that is to be repaired
    toRepair :: Set Damage
  }

-- | These files of the source changed while it was imported
newtype SourceChanged = SourceChanged [Text]
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Given the clock that the source is checked with, and who answers questions.
-- Returns the edges of which it says that they don't give a tag or a place in a
-- list any more.
importNodeFilesWith ::
  IO POSIXTime -> (Stage -> IO ()) -> Maybe Ask -> Text -> Bool -> FilePath -> FilePath -> IO [Edge Text]
importNodeFilesWith clock reached ask program cutFutureTimes source' target' = readably Import do
  source <- dropTrailingPathSeparator <$> makeAbsolute source'
  target <- dropTrailingPathSeparator <$> makeAbsolute target'
  unlessM (doesDirectoryExist source) $ noGraphAt source
  whenM (isSQLiteGraph source) . failWith $
    "the graph at "
      <> pack source
      <> " is a SQLite graph, not one of node files (not-node-files)"
  checkPlaces Import source target
  session <- newIORef (Session noAnswers mempty)
  isDone <- newIORef False
  -- the same for every reading, so that the answers fit
  random <- newStdGen
  let attempt =
        try once >>= \case
          Right lost -> pure lost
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
        noted <- sourceFiles source
        reached SourceNoted
        unless (any isNodeFile (keys noted)) $ noGraphAt source
        let checkUnchanged = do
              changes <- changesBetween noted <$> sourceFiles source
              unless (null changes) $ throwIO (SourceChanged changes)
        now <- clock
        scan <- unlessChanged checkUnchanged (readSource source noted)
        reached NodeFilesRead
        case scan of
          Left problems -> do
            checkUnchanged
            _ <- askOfDamage ask source problems (besideMissingNodeFiles source noted) Nothing
            lookAgain
          Right (files, nodeFiles) -> do
            let damage = scanDamage files
                proceed = do
                  found <- unlessChanged checkUnchanged (contentsOf source noted (applyPlan (planFix AllDamage files) files) nodeFiles)
                  settleAndBuild now noted checkUnchanged (not (null damage)) $
                    found {latest = justIfTrue (not cutFutureTimes) (floor (now * 1000)), random}
            toRepair <- (.toRepair) <$> readIORef session
            if all (`member` toRepair) damage
              then proceed
              else do
                checkUnchanged
                doRepair <-
                  askOfDamage
                    ask
                    source
                    (map (pack . describeDamage) (toList damage))
                    (besideMissingNodeFiles source noted)
                    (repairOf files)
                if doRepair
                  then modifyIORef' session (\s -> s {toRepair = damage}) *> proceed
                  else lookAgain
      settleAndBuild now noted checkUnchanged isRepaired found = do
        shown <- shownTime now
        before <- (.answers) <$> readIORef session
        (outcome, answers) <- settleAll ask source shown found before
        modifyIORef' session \s -> s {answers}
        case outcome of
          LookAgain -> lookAgain
          Settled settled -> do
            let plan = planWithNew now settled
            for_ ask \ask' -> when (answers.asked > 0 || isRepaired) do
              checkUnchanged
              confirm ask' settled (length plan.nodes)
            copies <- describeConflictCopies source noted
            attributes <- unlessChanged checkUnchanged . for (mapToList settled.dataFiles) $ \(n, path) -> (n,) <$> userAttributes path
            sayErr $
              "importing "
                <> counted (length plan.nodes) "node"
                <> " and "
                <> counted (length settled.dataFiles) "data file"
                <> "; this can take minutes"
            let naming path e = e {ioe_filename = ioe_filename e <|> Just path}
                buildUnchanged new = do
                  -- (not every failure to write says where)
                  typesGiven <- unlessChanged checkUnchanged . noticingFullDisk new . modifyIOError (naming new) $ build reached program new plan settled
                  reached GraphBuilt
                  checkUnchanged
                  pure (lostEdges plan typesGiven)
            buildInPlace Import target buildUnchanged \lost -> do
              writeIORef isDone True
              changes <- describeChanges settled
              report source target $
                Imported (length plan.nodes) (length plan.edges - plan.membersAdded + length plan.urls) (length settled.dataFiles)
                  : [Shown what cases | (what, cases) <- changes]
                    <> [Shown ("all new nodes are under migrated-nodes, " <> tshow n) [] | n <- toList settled.migrated]
                    <> details plan lost attributes settled.strays copies
  attempt `withException` \e ->
    whenM ((isInterrupt e &&) . not <$> readIORef isDone) $
      sayErr "\nnothing was imported, and nothing was changed"
  where
    noGraphAt source =
      failWith $ "there is no graph of node files at " <> pack source <> " (no-graph-directory)"

-- | If this action fails, first run the other, which fails if the source has
-- changed: what seems to be wrong may only come from that
unlessChanged :: IO () -> IO a -> IO a
unlessChanged checkUnchanged action =
  readably Import action `catch` \(e :: UserError) -> checkUnchanged >> throwIO e

failWith :: Text -> IO a
failWith = throwIO . OtherError

-- * Reading and writing

-- | The files of the source with the bytes of its node files, or why node files
-- can't be read
readSource :: FilePath -> SourceFiles -> IO (Either [Text] (GraphFiles, Map NID ByteString))
readSource source noted
  -- reading one would wait for good, also in ge
  | not (null waiting) = pure (Left [pack name <> " is a pipe, a socket or a device" | name <- waiting])
  | otherwise = do
      scan <-
        runEff (runErrorNoCallStack @UserError (runRawGraphWithPath source scanGraph))
          >>= either throwIO pure
      pure
        if null scan.failures
          then Right (scan.files, scan.contents)
          else Left (map (pack . describeDamage) (toList (scanDamage scan.files)))
  where
    waiting = [name | (name, f) <- mapToList noted, isNodeFile name, f.kind == Waiting]

-- | What the repairs of `fix` do to these files, in short and in full, if they
-- leave no damage
repairOf :: GraphFiles -> Maybe (Text, [Text])
repairOf files = do
  guard (looksLikeGraph files && null plan.notRepaired)
  pure
    ( intercalate ", " . catMaybes $
        [ count [() | AddRecord _ _ <- plan.repairs] \n -> "add " <> counted n "edge" <> " to the other node",
          count [() | Rebuild _ _ <- plan.repairs] \n -> "rebuild " <> counted n "node" <> " from the edges of others, without what only the lost file had",
          count [() | CorrectId _ _ <- plan.repairs] \n -> "correct " <> counted n "id",
          count [() | RemoveLeftOver _ _ <- plan.repairs] \n -> "leave out what is left of " <> counted n "deleted node"
        ],
      -- the others are about copies of the files
      [pack (describeRepair files r) | r <- plan.repairs, case r of SetAside _ _ -> False; RemoveLeftOver _ _ -> False; _ -> True]
    )
  where
    plan = planFix AllDamage files
    count xs what = justIfTrue (not (null xs)) (what (length xs))

-- | What the import has of an undamaged source, before anything is settled
contentsOf :: FilePath -> SourceFiles -> GraphFiles -> Map NID ByteString -> IO Contents
contentsOf source noted files nodeFiles = do
  let nodes = readableNodes files
      dataFiles = mapFromList [(n, file n) | n <- keys files.others, ((.kind) <$> lookup (name n) noted) == Just File] :: Map NID FilePath
      isTooLarge n = maybe False ((> maximumBlobSize) . (.size)) (lookup (name n) noted)
  forbidden <- filterM (\path -> not <$> fileAccess path True False False) (toList dataFiles)
  hasFileProgram <- isJust <$> findExecutable "file"
  random <- newStdGen
  pure
    Contents
      { outgoing = map (.outgoing) nodes,
        dataFiles = dataFiles `Map.intersection` nodes,
        strays = dataFiles `Map.difference` nodes,
        forbidden = setFromList forbidden,
        tooLarge = setFromList [path | (n, path) <- mapToList dataFiles, isTooLarge n],
        hasFileProgram,
        found =
          [NotDownloaded n isNode placeholder | (n, isNode, placeholder) <- placeholders noted]
            <> map (uncurry NoFile) (notFiles noted)
            <> map UnknownField (concatMap (uncurry unknownFields) (mapToList nodeFiles)),
        latest = Nothing,
        settled = mempty,
        changes = [],
        migrated = Nothing,
        random
      }
  where
    file = legacyNodeDataFile source
    name = takeFileName . file

-- | What the import writes. Its new nodes have the time at which they were
-- made, as every node that ge makes.
planWithNew :: POSIXTime -> Contents -> Plan
planWithNew now settled = plan {times = Map.unionWith (<>) plan.times made}
  where
    (_, plan) = planOf settled
    made =
      Map.fromSet (const (singletonSet (floor (now * 1000)))) . Map.keysSet $
        mapFromList [(n, ()) | n <- toList settled.migrated <> [n | Change {new = Just (Right n)} <- settled.changes], n `member` plan.nodes]

-- | Make the graph in this directory. Returns the types that it gave files.
build :: (Stage -> IO ()) -> Text -> FilePath -> Plan -> Contents -> IO (Map NID NID)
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
          for_ (headMay (mapToList (laterThan wall plan.times))) \late -> do
            shown <- shownTime (fromIntegral wall / 1000)
            node <- describeCase (uncurry LaterThanNow late)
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
    needsType n = n `notMember` plan.typed && n `notMember` fixedNodes
    -- the labels in code point order, whose first usable extension counts
    evidenceOf :: NID -> FilePath -> Maybe MimeType -> IO Evidence
    evidenceOf n file = \case
      Just answer ->
        examineFile answer (toList (findWithDefault mempty n plan.names)) file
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

-- * What an import says at the end

data Line
  = -- | how many nodes, edges and data values
    Imported Int Int Int
  | -- | what differs in the new graph, with the cases
    Shown Text [Text]
  | -- | what only the file with the details has
    Detail Text

-- | What looks different in the new graph, beside what the user decided
details :: Plan -> [Edge Text] -> [(NID, [Text])] -> Map NID FilePath -> [Text] -> [Line]
details plan lost attributes strays copies =
  [Shown what cases | (what, cases) <- shown, not (null cases)]
    <> [Detail (counted count what <> more) | (count, what, more) <- routine, count > 0]
  where
    shown =
      [ ( counted (length lost) "edge" <> (if length lost == 1 then " no longer gives" else " no longer give") <> " a tag or a place in a list, since only member edges do (edges-not-members)",
          map shownEdge lost
        ),
        ( counted (length (filter (not . null . snd) attributes)) "data file"
            <> " with Finder tags or other attributes, which aren't imported (attributes-not-imported)",
          [ name <> ": " <> intercalate ", " (map tshow nodes)
          | (name, nodes) <- mapToList (Map.fromListWith (flip (<>)) [(name, [n]) | (n, names) <- attributes, name <- names])
          ]
        ),
        (counted (length plan.namelessTags) "tag" <> " without a name: shown as \".\" (tags-without-name)", map tshow (toList plan.namelessTags)),
        (counted (length strays) "data file" <> " of no node, not imported (data-without-node)", map (pack . takeFileName) (toList strays)),
        (counted (length copies) "file" <> " that iCloud copied in a conflict, not imported", copies)
      ]
    routine =
      [ (plan.membersAdded, "member edge", " added where a tag or a list led to a node only by edges with labels of their own"),
        (plan.linksInOne, "link", " became one with another between the same nodes"),
        (length plan.emptyDates, "node", " left out, of the tree of dates, that led to no node any more"),
        (plan.timesLeftOut, "time", " left out that the tree of dates gave to its own nodes or to file-hashes"),
        (plan.linksLeftOut, "link", " left out from system-nodes and sequence-ids to the tree of dates and the file hashes")
      ]

-- | Say in a few lines what was imported. The rest is in a file beside the new
-- graph, if there is more.
report :: FilePath -> FilePath -> [Line] -> IO ()
report source target ls = do
  sayErr . intercalate "\n" $ concatMap inShort ls
  when (any hasMore ls) do
    written <- tryIO do
      let names = [target <> ".import" <> number <> ".txt" | number <- "" : ["-" <> show i | i <- [2 :: Int ..]]]
      path <- firstFree names
      writeFile path . encodeUtf8 . unlines $
        ("The import of " <> pack source <> " to " <> pack target) : concatMap inFull ls
      pure path
    sayErr case written of
      Right path -> "details: " <> pack path
      Left e -> "the details couldn't be written: " <> tshow (exceptionAsUserError (toException e))
  where
    inShort = \case
      Shown what cases ->
        ("- " <> what) : if length cases > 3 then [] else map (("  " <>) . short) cases
      Detail _ -> []
      l -> inFull l
    inFull = \case
      Imported nodes edges datas ->
        ["imported " <> counted nodes "node" <> ", " <> counted edges "edge" <> " and " <> counted datas "data value"]
      Shown what cases -> ("- " <> what) : map ("  " <>) cases
      Detail what -> ["- " <> what]
    hasMore = \case
      Shown _ cases -> length cases > 3 || any (\c -> short c /= c) cases
      Detail _ -> True
      Imported {} -> False
    firstFree = \case
      [] -> fail "no name is free"
      path : rest -> isNameTaken path >>= bool (pure path) (firstFree rest)
