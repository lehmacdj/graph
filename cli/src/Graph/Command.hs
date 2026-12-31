module Graph.Command where

import Control.Exception qualified as E
import DAL.DirectoryFormat (legacyNodeDataFile)
import DAL.FileSystemOperations.Metadata
  ( GraphMetadataFilesystemOperations,
    onlyDescribesWrites,
  )
import DAL.Interpreters.SQLiteGraphEditing (inOneTransaction, storingBlobs, storingFor)
import DAL.Log.Blobs (copyOfFile, dataDigest, readingData, withoutLastByte)
import DAL.Log.Check (checkSQLiteGraph)
import DAL.Log.Database (Access (..), LogGraph (..), checkCanWrite, checkNotMoved, filesToImport, inTransaction)
import DAL.Log.Labels (composeLabelText, longestShownText, whyNoLabelText)
import DAL.Log.Wants (wantIfFree)
import DAL.RawGraph
import DAL.SQLite.Database (catchingDatabaseErrors)
import DAL.Serialization (doesNodeExist)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.List.NonEmpty qualified as NonEmpty
import Data.Sequence qualified as Seq
import Data.Text.Encoding (startUtf8State, validateUtf8More)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Effect.IOWrapper.DisplayImage
import Effect.IOWrapper.Echo
import Effect.IOWrapper.Editor
import Effect.IOWrapper.FileSystem
import Effect.IOWrapper.FileTypeOracle
import Effect.IOWrapper.GetTime
import Effect.IOWrapper.Web
import Effectful.Provider.List
import Effectful.Readline
import Effectful.State.Dynamic hiding (state)
import Error.Catching (exceptionAsUserError)
import Error.Interrupt (fromExceptionVia, notingWhatInterruptLeaves)
import Error.Missing
import Error.UserError
import Error.Warn
import Graph.Augmentation
import Graph.Dualizeable
import Graph.Fix (fix)
import Graph.FreshNID
import Graph.Fsck (fsck)
import Graph.GraphDataEditing
import Graph.GraphEditing
import Graph.GraphMetadataEditing
import Graph.Import.ByteString
import Graph.Import.FileSystem
import Graph.Labels
import Graph.NodeLocated
import Graph.PathPattern.AllOf
import Graph.PathPattern.Execution qualified as Paths
import Graph.PathPattern.ForOne
import Graph.PathPattern.Resolve
  ( ResolvedPath (..),
    describeResolvedPath,
    resolvePath,
    resolveQuery,
  )
import Graph.Stubs
import Graph.SystemNodes (systemNodeNIDs, tagsNID)
import Graph.SystemNodes.Shared (descriptionLabelNID, fixedNodes, labelsNID, mergedIntoNID)
import Graph.Time (tagNodesWithTime, taggingFreshNodesWithTime)
import Graph.TypeCorrection
import Graph.TypeNames
import Graph.TypeTree
import Graph.Types
import Graph.Utils
import Graph.Versions
import Models.Augmentation.Fetcher
import Models.Augmentation.Preview
import Models.Augmentation.Standing
import Models.Augmentation.Tags
import Models.Augmentation.Timestamps
import Models.Command
import Models.Connect
import Models.ContentType (Evidence (..), Shown (..))
import Models.Damage
import Models.Edge
import Models.FileData
import Models.FileTypes (knownType)
import Models.History
import Models.Label
import Models.MimeType
import Models.NID
import Models.Node (Direction (In), Node, nodeEdges)
import Models.Path.Parse (pPath)
import Models.Path.ParsedPath
import Models.Path.Simple (Path)
import Models.Path.Simple qualified as Simple
import Models.PathPattern.Admit (checkExpansion)
import Models.PathPattern.Compile
  ( CopiedMeetingPoint (..),
    IdleJoin (..),
    UnionReading (..),
    WalksAcross (..),
    checkCopies,
    compilePath,
  )
import Models.PathPattern.Match
  ( ConcreteHop (..),
    ConcreteRoute (..),
    concreteRoutes,
    routeLastEdges,
    selectedRoutes,
    witnesses,
  )
import Models.PathPattern.Suggest (renderSurfacePath)
import MyPrelude hiding (at, indexed, to)
import System.Console.Terminal.Size qualified as Terminal
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, listDirectory, removeDirectory, removeFile, removePathForcibly, setModificationTime)
import System.Environment.XDG.BaseDir (getUserDataDir)
import System.FilePath (takeFileName)
import System.Posix.Temp (mkdtemp)
import Utils.Parsing.Common (showSpan)
import Utils.Prettyprinter qualified as PP
import Utils.PrintedCommand (geCommand)
import Utils.SettledFile
import Utils.Singleton
import Utils.Testing hiding (node)

singleErr :: Text -> Set NID -> UserError
singleErr cmd xs =
  OtherError $
    cmd
      ++ " needs a path that resolves to a single node\n"
      ++ "but it resolved to: "
      ++ tshow (setToList xs)

targetsForOne ::
  (Paths.PathReading effs, Error UserError :> effs) => NID -> ForOne -> Eff effs (Set NID)
targetsForOne nid p = resolvingOne OneNode p (Paths.queryTargets nid)

-- | The node that the path leads to
targetOf ::
  (Paths.PathReading effs, Error UserError :> effs) =>
  -- | what needs it, for the error
  Text ->
  NID ->
  ForOne ->
  Eff effs NID
targetOf what nid = targetsForOne nid >=> the' (singleErr what)

-- | Print the lines that say what is about to happen, then ask whether to
-- proceed until answered: no, or the end of the input, cancels the command
-- with 'OperationCancelled'.
confirmOrCancel ::
  (Members [Readline, Error UserError] r) =>
  [String] ->
  Eff r ()
confirmOrCancel message = do
  mapM_ outputStrLn message
  asking "proceed (y/n): "
  where
    asking prompt =
      getInputLine prompt >>= \case
        Just answer
          | answer `elem` ["yes", "y", "Y"] -> pure ()
          | answer `elem` ["n", "no", "N"] -> throwError OperationCancelled
          | otherwise -> asking "please enter (y/n): "
        Nothing -> throwError OperationCancelled

spec_confirmOrCancel :: Spec
spec_confirmOrCancel = do
  -- the prompts asked and whether the command went on, answering them from
  -- a script (Nothing for the end of the input); a prompt after the script
  -- fails the test instead of hanging it
  let confirming :: [Maybe String] -> IO ([String], Either String ())
      confirming answers = do
        script <- newIORef answers
        said <- newIORef []
        let scripted :: (IOE :> r) => Eff (Readline : r) a -> Eff r a
            scripted = interpret \_ -> \case
              GetInputLine prompt -> liftIO do
                modifyIORef said (prompt :)
                readIORef script >>= \case
                  [] -> fail "asked again after the script"
                  next : rest -> writeIORef script rest $> next
              OutputStr s -> modifyIORef said (s :)
              _ -> error "unused"
        result <-
          runEff . runErrorNoCallStack @UserError . scripted $
            confirmOrCancel ["about to do something"]
        (,first show result) . reverse <$> readIORef said
      cancelled = Left "cancelled!"
      asked n =
        "about to do something\n"
          : "proceed (y/n): "
          : replicate n "please enter (y/n): "
  it "proceeds on yes" $
    confirming [Just "y"] `shouldReturn` (asked 0, Right ())
  it "cancels on no" $
    confirming [Just "no"] `shouldReturn` (asked 0, cancelled)
  it "asks again after another answer" do
    confirming [Just "maybe", Just "Y"] `shouldReturn` (asked 1, Right ())
    confirming [Just "", Just "N"] `shouldReturn` (asked 1, cancelled)
  it "cancels at the end of the input" do
    confirming [Nothing] `shouldReturn` (asked 0, cancelled)
    confirming [Just "maybe", Nothing] `shouldReturn` (asked 1, cancelled)

-- | Check to make sure that the current state of the graph is not dualized
guardDangerousDualizedOperation ::
  (Members [Readline, Error UserError, Dualizeable] r) => Eff r ()
guardDangerousDualizedOperation = do
  isDual' <- view #isDual <$> get @IsDual
  when isDual' $
    confirmOrCancel
      [ "the graph is currently dualized",
        "the operation you are attempting may be dangerous in that state"
      ]

-- | URLs already imported by the current command line, so that a URL
-- (e.g. inside @at@ or repeated in a @;@ sequence) is fetched at most once
-- per command line: the nodes that they became, and what was fetched of
-- them (which a SQLite graph imports in the transaction of a command, after
-- fetching it before: 'inOneOperation').
data ImportedUrls = ImportedUrls
  { nodes :: Map HttpUrl NID,
    fetched :: Map HttpUrl Imported
  }

noImportedUrls :: ImportedUrls
noImportedUrls = ImportedUrls mempty mempty

-- | The @%targets(…)@ and @%all(…)@ directives the current command expanded
-- to nothing, rendered with their position (newest first); mentioned if it
-- fails.
newtype EmptyTargets = EmptyTargets [Text]

-- | The warnings about paths that the current command line has shown, so
-- that a path that is expanded more than once (inside @at@, or written
-- twice) is warned about once.
newtype ShownWarnings = ShownWarnings (Set Text)

interpretDirective ::
  ( Members
      [ GraphMetadataReading,
        Labels,
        State History,
        State ImportedUrls,
        State EmptyTargets,
        State ShownWarnings,
        Warn UserError,
        GetLocation,
        Error UserError,
        GetTime,
        Web,
        FileTypeOracle,
        FreshNID,
        Dualizeable,
        Readline
      ]
      effs,
    HasGraph LabelRef effs
  ) =>
  SourceRange ->
  Directive 'WithDirectives ->
  Eff effs ParsedPath
interpretDirective sourceRange = \case
  LocationFromHistory i -> gets @History (Absolute . fst . backInTime i)
  Targets p0 -> do
    currentNid <- currentLocation
    (p, p') <- expandWith (InArgument "%targets(…)") p0
    checkPath (plusWrittenIn "%targets(…)" p) p'
    targets <- Paths.queryTargets currentNid p'
    when (null targets) $
      let shown =
            "%targets("
              ++ tshow p0
              ++ ") at "
              ++ pack (showSpan sourceRange.startPos sourceRange.endPos)
       in modify \(EmptyTargets xs) -> EmptyTargets (shown : xs)
    -- this is a little bit inefficient of an embedding, but not too bad;
    -- it is a + union, lowered like a + written where %targets is
    pure $ foldl' (:+) Zero (mapSet Absolute targets)
  -- imported before the transaction that expands the path
  -- ('expandDirectivesAs')
  HttpResource uri ->
    gets (\(urls :: ImportedUrls) -> lookup uri urls.nodes) >>= \case
      Just nid -> pure (Absolute nid)
      Nothing ->
        throwError . OtherError $
          "the URL " <> httpUrlText uri <> " was not imported (url-not-imported)"
  Splice expr ->
    throwError
      $ OtherError
      $ "The splice directive %{"
        ++ pack expr
        ++ "} only works in the path quasiquoter, not the CLI; remove the"
        ++ " one at "
        ++ pack (showSpan sourceRange.startPos sourceRange.endPos)
        ++ "."
  -- 'handleDirectivesWith' lowers these itself
  Override settings p -> pure (Directive sourceRange (Override settings p))
  -- 'expandWith' makes these steps before the path comes here
  AllOf _ ->
    throwError . OtherError $
      "the %all(…) at "
        <> pack (showSpan sourceRange.startPos sourceRange.endPos)
        <> " was not expanded (all-not-expanded)"

-- | A path with its directives expanded, and the path as typed that the
-- places of the expanded path are places of: the path itself, or, for a
-- path with a @%all(…)@, the expanded path.
--
-- A @%all(…)@ is made a step first ('markAllOf'), and the path with those
-- steps is checked as a command checks its path, since the path that
-- 'expandAllOf' makes of it has every meeting point written apart
-- already. Each copy that the compiler makes of such a step is then
-- expanded for the walk it stands in.
expandWith ::
  ( Members
      [ GraphMetadataReading,
        Labels,
        State History,
        State ImportedUrls,
        State EmptyTargets,
        State ShownWarnings,
        Warn UserError,
        GetLocation,
        Error UserError,
        GetTime,
        Web,
        FileTypeOracle,
        FreshNID,
        Dualizeable,
        Readline
      ]
      effs,
    HasGraph LabelRef effs
  ) =>
  PathUse ->
  ParsedPath ->
  Eff effs (ParsedPath, Path)
expandWith use p0 = do
  let (marked, marks) = markAllOf (markingMissingTexts p0)
      (plus, written) = case use of
        Queried -> (Relational, plusWritten)
        QueriedForOne -> (Relational, plusWritten)
        InArgument directive -> (Relational, plusWrittenIn directive)
        Built _ -> (Shared, plusWritten)
      -- mk chooses one node of a %targets(…), but takes each match of a
      -- %all(…)
      (expandingTargets, expandingAllOf) = case use of
        QueriedForOne -> (needingOne OneNode, needingOne OneNode)
        Built _ -> (needingOne OneNode, id)
        _ -> (id, id)
  p <- expandingTargets (handleDirectivesWith (pure plus) interpretDirective marked)
  if null marks
    then pure (p0, p)
    else do
      -- No @ of a conjunct with a %all is called idle: an @ before a
      -- %all(@N/…) makes the @N a test of the node, which would be a root
      -- without it.
      checkPathWith (unmarked marks) (not . anyMarked marks) (written marked) p
      current <- currentLocation
      notes <- get @EmptyTargets
      let ctx =
            AllOfContext
              { ends = Paths.queryTargets current,
                matches = \at q0 -> do
                  (q, q') <-
                    expandWith (InArgument "%all(…)") (maybe q0 (\n -> Absolute n :/ q0) at)
                  checkPath (plusWrittenIn "%all(…)" q) q'
                  resolutions <- Paths.resolveCommandQuery current q'
                  pure . ordNub $
                    [ route
                    | r <- resolutions,
                      w <- witnesses r,
                      route <- concreteRoutes r w
                    ],
                current,
                admit = \q -> case use of
                  Built name ->
                    for_ (checkExpansion q) $
                      throwError
                        . OtherError
                        . unmarked marks
                        . Paths.renderRefusal name Just (asTyped marked) current q
                  _ -> pure (),
                refuse = throwError . OtherError,
                noteEmpty = \case
                  -- nor what was noted for the argument of a %all, which
                  -- is expanded at each node
                  [] -> put notes
                  empties -> for_ empties \(range, q) ->
                    let shown =
                          "%all("
                            ++ tshow q
                            ++ ") at "
                            ++ pack (showSpan range.startPos range.endPos)
                     in modify \(EmptyTargets xs) ->
                          EmptyTargets (if shown `elem` xs then xs else shown : xs)
              }
      expanded <- expandingAllOf (expandAllOf ctx marks p)
      pure (typedAs expanded, expanded)

-- | A path without directives as a path that was typed.
typedAs :: Path -> ParsedPath
typedAs = \case
  Simple.One -> One
  Simple.Zero -> Zero
  Simple.Wild -> Wild
  Simple.RegexMatch r -> RegexMatch r
  Simple.Literal t -> Literal t
  Simple.Absolute n -> Absolute n
  Simple.ExcludingNIDs ns -> ExcludingNIDs ns
  Simple.Backwards q -> Backwards (typedAs q)
  l Simple.:/ r -> typedAs l :/ typedAs r
  l Simple.:& r -> typedAs l :& typedAs r
  Simple.Union k l r -> Union k (typedAs l) (typedAs r)

-- | Import a URL unless this command line already imported it (and that
-- node still exists: @mk x/URL ; rmnf x ; mk y/URL@ imports it again). It
-- asks the user (on a dualized graph) and fetches the URL before the
-- transaction that adds what it fetched, unless 'prefetchUrl' did both
-- before the transaction of the command that this is part of.
importUrlOnce ::
  ( Members
      [ ProviderList_ GraphEditing Access,
        RawGraph,
        Echo,
        Warn UserError,
        IOE,
        State ImportedUrls,
        Error UserError,
        GetTime,
        Web,
        FileTypeOracle,
        FreshNID,
        Dualizeable,
        Readline
      ]
      effs
  ) =>
  HttpUrl ->
  Eff effs NID
importUrlOnce uri = do
  known <- get @ImportedUrls
  let importing content =
        editing (subsumeUserError @Missing (importUrl uri content))
  (nid, nodes') <-
    reuseOrImport
      (\nid -> readingGraph (isJust <$> getNodeMetadata @LabelRef nid))
      case lookup uri known.fetched of
        Just content -> importing content
        Nothing -> do
          checkingWritable
          fetchingFirst uri >>= importing
      uri
      known.nodes
  modify @ImportedUrls \i -> ImportedUrls {nodes = nodes', fetched = i.fetched}
  pure nid

-- | Fetch a URL that a command will import, unless this command line has
-- imported it (and that node still exists) or fetched it already, asking
-- the user first on a dualized graph, and store it as a blob of the SQLite
-- graph (unless in a dry run): before the transaction of the command, which
-- may wait for neither, and imports it with what it was fetched as
-- ('importUrlOnce').
prefetchUrl ::
  ( Members
      [ ProviderList_ GraphEditing Access,
        RawGraph,
        Echo,
        Warn UserError,
        IOE,
        State ImportedUrls,
        Error UserError,
        GetTime,
        Web,
        FileTypeOracle,
        FreshNID,
        Dualizeable,
        Readline
      ]
      effs
  ) =>
  HttpUrl ->
  Eff effs ()
prefetchUrl uri = do
  known <- get @ImportedUrls
  hasNode <- isImported uri
  unless (hasNode || member uri known.fetched) $ void (fetchingFirst uri)

-- | Whether this command line has imported the URL, and that node still exists
isImported ::
  ( Members [ProviderList_ GraphEditing Access, RawGraph, Echo, Warn UserError] effs,
    Members [State ImportedUrls, FreshNID, GetTime, IOE, Error UserError] effs
  ) =>
  HttpUrl ->
  Eff effs Bool
isImported uri =
  gets @ImportedUrls (lookup uri . (.nodes)) >>= \case
    Just nid -> readingGraph (isJust <$> getNodeMetadata @LabelRef nid)
    Nothing -> pure False

-- | What was fetched from the path's URLs that the command is yet to import.
-- What the node of another one was imported with may not be its data any more.
fetchedForImport ::
  (CommandEffects effs, State ImportedUrls :> effs) => ParsedPath -> Eff effs (Map HttpUrl Imported)
fetchedForImport p = do
  prefetchingUrls (urlsIn p)
  yetToImport <- filterM (fmap not . isImported) (urlsIn p)
  known <- get @ImportedUrls
  pure $ mapFromList [(uri, new) | uri <- yetToImport, Just new <- [lookup uri known.fetched]]

-- | Fetch a URL before the transaction that imports it, for this whole command
-- line
fetchingFirst ::
  ( Members
      [ RawGraph,
        Echo,
        IOE,
        State ImportedUrls,
        Error UserError,
        Web,
        FileTypeOracle,
        Dualizeable,
        Readline
      ]
      effs
  ) =>
  HttpUrl ->
  Eff effs Imported
fetchingFirst uri = do
  guardDangerousDualizedOperation
  content <- fetching uri
  storingBlobsFirst (fetchedFrom uri) content
  modify @ImportedUrls \i -> i {fetched = insertMap uri content i.fetched}
  pure content

-- | What was fetched from a URL, for an error
fetchedFrom :: HttpUrl -> Text
fetchedFrom uri = "what was fetched from " <> httpUrlText uri

-- | Fetch a URL to import, hash what it fetched, and find its type
fetching ::
  (Members [Web, RawGraph, FileTypeOracle, Error UserError] effs) =>
  HttpUrl ->
  Eff effs Imported
fetching uri = do
  store <- getGraphStore
  case store of
    SQLiteStore _
      | hasUserName uri ->
          throwText
            "a URL with a user name or password isn't imported, since it would be stored with it (url-with-user-name)"
    _ -> pure ()
  content <- getHttp uri
  case store of
    NodeFiles -> pure $! importedToNodeFiles content
    SQLiteStore _ -> do
      evidence <- examineContent [httpUrlText uri] (Left content)
      pure $! (imported content) {evidence}

-- | What data that a command writes shows of its type, for a SQLite graph
examineNew ::
  (Members [RawGraph, FileTypeOracle] effs) => Either ByteString FilePath -> Eff effs (Maybe Evidence)
examineNew content =
  getGraphStore >>= \case
    NodeFiles -> pure Nothing
    SQLiteStore _ -> examineContent [] content

-- | 'writeType' for one node. Its edges are the same ones while the graph is
-- dualized.
givingType ::
  (Members [FreshNID, Labels, GraphMetadataEditing, GraphDataEditing, Dualizeable, Warn UserError, IOE] effs) =>
  NID ->
  Evidence ->
  Eff effs ()
givingType n evidence =
  withoutDualizing (withTypeTree (writeType n evidence))

-- | On a SQLite graph, store the blobs of data that a transaction will set
-- before it, which may not wait for that, so that it doesn't have to run
-- again to store them ('inOneTransaction'): not in a dry run, which
-- stores nothing, and not in a transaction, which stores what it lacks
-- itself, between two runs. If the transaction then fails, the blobs stay,
-- unreferenced: they only take space (docs/storage-sync-next/blobs.md). The
-- first argument says what the data is, for an error.
storingBlobsFirst ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  Text ->
  Imported ->
  Eff effs ()
storingBlobsFirst what i =
  getGraphStore >>= \case
    SQLiteStore g -> do
      transacting <- liftIO (inTransaction g)
      unless (isJust g.dryRun || transacting) $
        -- what is shorter travels in the change
        storingBlobs what g [content | Left content <- [i.content], length content > 1024]
    NodeFiles -> pure ()

-- | Whether this is a part of a transaction of a SQLite graph
inGraphTransaction :: (Members [RawGraph, IOE] effs) => Eff effs Bool
inGraphTransaction =
  getGraphStore >>= \case
    SQLiteStore g -> liftIO (inTransaction g)
    NodeFiles -> pure False

-- | On a SQLite graph, refuse at once while the graph can't be written
-- ('checkCanWrite'), as the transaction that is to write it would be when
-- it begins: before the work that comes before that transaction (reading,
-- hashing and storing files, asking the user, fetching), which would be
-- for nothing
checkingWritable :: (Members [RawGraph, IOE, Error UserError] effs) => Eff effs ()
checkingWritable =
  getGraphStore >>= \case
    SQLiteStore g -> catchingDatabaseErrors (checkCanWrite g)
    NodeFiles -> pure ()

-- | Run a command on a SQLite graph as one transaction, which is one
-- operation of a synced graph (docs/storage-sync-next/commands-and-configuration.md,
-- "How `ge` behaves"), so that it writes to what its paths reach then. URLs in
-- its paths are fetched (and the user asked) before it ('prefetchUrl'), and
-- imported in it, where the path is expanded. (@at@ is not one: what it runs
-- at each target is a change of its own, and so is the import of a URL in its
-- path.) On a graph of node files the import stays a change of its own.
inOneOperation ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State ShownWarnings, State EmptyTargets] effs
  ) =>
  -- | the URLs of the command's paths
  [HttpUrl] ->
  Eff effs a ->
  Eff effs a
inOneOperation urls action =
  getGraphStore >>= \case
    NodeFiles -> action
    SQLiteStore _ -> do
      prefetchingUrls urls
      -- a run that runs again (for blobs) prints nothing, and so is
      -- undone with what it noted of the command line: what it warned
      -- of, what it imported, which %targets(…) matched nothing, where it is
      noted <-
        (,,,) <$> get @ImportedUrls <*> get @ShownWarnings <*> get @EmptyTargets <*> get @History
      let fromNoted (urls', warnings, empties, history) =
            put urls' >> put warnings >> put empties >> put history
      editing (raise (raise (raise (fromNoted noted >> action))))

-- | 'inOneOperation' for a command that only reads unless its paths have URLs,
-- and then waits for no writer, or that asks the user something before its
-- transaction, which it can't if they have
inOneOperationWithUrls ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State ShownWarnings, State EmptyTargets] effs
  ) =>
  [HttpUrl] ->
  Eff effs a ->
  Eff effs a
inOneOperationWithUrls urls
  | null urls = id
  | otherwise = inOneOperation urls

-- | Fetch the URLs that a command will import ('prefetchUrl'), unless the
-- transaction that is to import them would be refused
prefetchingUrls ::
  (CommandEffects effs, State ImportedUrls :> effs) => [HttpUrl] -> Eff effs ()
prefetchingUrls urls = unless (null urls) do
  checkingWritable
  traverse_ prefetchUrl (ordNub urls)

-- | Run the command as its paths need it ('inOneOperation'), but for those
-- that make their transactions themselves: @at@, whose command is run at each
-- target as a command of its own, @ls@, which prints once its transaction has
-- ended, and @sd@ and @swd@, which read contents before it
asItsOperation ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State ShownWarnings, State EmptyTargets] effs
  ) =>
  Command ->
  Eff effs a ->
  Eff effs a
asItsOperation = \case
  Make _ p -> writing [p]
  Tag _ p q -> writing [p, q]
  Remove _ p -> writing [p]
  RemoveNode _ p -> writing [p]
  Move p q -> writing [p, q]
  Rename _ p q -> writing [p, q]
  Copy p q -> writing [p, q]
  Alias _ p q -> writing [p, q]
  ChangeNode p -> inOneOperationWithUrls (urlsIn p)
  -- without URLs it plans the merge in the transaction that does it
  Merge _ args -> inOneOperationWithUrls (concatMap (urlsIn . mergeArgumentPath) args)
  _ -> id
  where
    writing = inOneOperation . concatMap urlsIn

-- | The URLs of a path, also inside of its @%targets(…)@
urlsIn :: ParsedPath -> [HttpUrl]
urlsIn =
  concatMap snd . placesIn \_ -> \case
    Directive _ (HttpResource uri) -> Just [uri]
    Directive _ (Targets q) -> Just (urlsIn q)
    Directive _ (AllOf q) -> Just (urlsIn q)
    _ -> Nothing

-- | The cache logic of 'importUrlOnce': reuse a cached node if it still
-- exists, otherwise import (again) and cache the result.
reuseOrImport ::
  (Monad m) =>
  -- | does the node still exist?
  (NID -> m Bool) ->
  -- | import the URL
  m NID ->
  HttpUrl ->
  Map HttpUrl NID ->
  m (NID, Map HttpUrl NID)
reuseOrImport exists importIt uri cache = do
  reusable <- case lookup uri cache of
    Just nid -> bool Nothing (Just nid) <$> exists nid
    Nothing -> pure Nothing
  case reusable of
    Just nid -> pure (nid, cache)
    Nothing -> do
      nid <- importIt
      pure (nid, insertMap uri nid cache)

test_reuseOrImport :: TestTree
test_reuseOrImport =
  testGroup
    "reuseOrImport"
    [ testCase "imports an uncached URL" $
        run (const True) mempty @?= ((fresh, singletonMap uri fresh), 1),
      testCase "reuses a cached node that exists" $
        run (const True) (singletonMap uri cached)
          @?= ((cached, singletonMap uri cached), 0),
      testCase "imports again when the cached node was deleted" $
        run (const False) (singletonMap uri cached)
          @?= ((fresh, singletonMap uri fresh), 1)
    ]
  where
    uri = [qurl|https://example.com/x|]
    cached = smallNID 1
    fresh = smallNID 2
    -- counts the imports
    run exists cache =
      runPureEff . runStateLocal (0 :: Int) $
        reuseOrImport
          (pure . exists)
          (modify @Int (+ 1) $> fresh)
          uri
          cache

-- | What expanding a path needs
type Expanding effs =
  Members
    [ ProviderList_ GraphEditing Access,
      RawGraph,
      Echo,
      IOE,
      State History,
      State ImportedUrls,
      State EmptyTargets,
      State ShownWarnings,
      Warn UserError,
      GetLocation,
      Error UserError,
      GetTime,
      Web,
      FileTypeOracle,
      FreshNID,
      Dualizeable,
      Readline
    ]
    effs

-- | Expand a command path's directives when the command runs: relative to
-- the current location (so inside @at p cmd@ they are relative to each of
-- @p@'s targets) and the history at that moment. A URL is imported here,
-- before the command does anything else, so the import stays even if the
-- command then fails (e.g. an ambiguous @mk@). Each URL is imported at
-- most once per command line. Parsing finishes before any command runs, so
-- a parse error never imports anything.
expandDirectives ::
  (Expanding effs) =>
  ParsedPath ->
  Eff effs Path
expandDirectives = expandDirectivesAs Queried

expandForOne :: (Expanding effs) => ParsedPath -> Eff effs ForOne
expandForOne p0 = expandedForOne (`expandDirectivesAs` p0)

expandDirectivesAs ::
  (Expanding effs) =>
  PathUse ->
  ParsedPath ->
  Eff effs Path
expandDirectivesAs use p0 = snd <$> expandTyped use p0

-- | 'expandDirectivesAs', also giving the path as typed that the places
-- of the expanded path are places of ('expandWith').
expandTyped ::
  (Expanding effs) =>
  PathUse ->
  ParsedPath ->
  Eff effs (ParsedPath, Path)
expandTyped use p0 = do
  -- what the path imports is fetched (and asked for) first, since the
  -- transaction that expands the path may wait for neither
  traverse_ importUrlOnce (urlsIn p0)
  (typed, p) <- readingGraph (resolvingStubs survivingId p0 >>= expandWith use)
  checkPath (plusWritten typed) p
  pure (typed, p)

-- | The node that an id which was typed means: the survivor, if the node was
-- merged into another, which is said
survivingId ::
  (Members [Labels, Error UserError, Warn UserError, State ShownWarnings] effs) =>
  NID ->
  Eff effs NID
survivingId n =
  survivorOf getRedirects n >>= \case
    NotMerged -> pure n
    MergedInto survivor -> do
      warnOnce $ tshow n ++ " was merged into " ++ tshow survivor
      pure survivor
    NameOne candidates -> throwError (severalSurvivors n candidates)

-- | Go to this place of the history. If the node there was merged into another,
-- that is its survivor, as for an id that is typed ('survivingId'): what a
-- command wrote to the stub would show under none of the node's names. Then this
-- says so. What the user has typed already was meant for the other node, and
-- mustn't run at the survivor: @rmnf \@@ would delete it.
goInHistory ::
  ( Members [ProviderList_ GraphEditing Access, RawGraph, Echo, FreshNID, GetTime, IOE] effs,
    Members [State History, Warn UserError, Error UserError] effs
  ) =>
  History ->
  Eff effs (Maybe Text)
goInHistory history = do
  let n = history ^. #now
  survivor <- readingGraph (survivorOf getRedirects n) >>= either throwError pure . meantBy n
  put @History (history & #now .~ survivor)
  pure $
    guard (survivor /= n)
      $> (tshow n ++ " was merged into " ++ tshow survivor ++ ", which is the current node now")

-- | Leave the current node for its survivor if it was merged away since this was
-- last asked, by another program or by a command that ran at another node, and
-- what to say then. A stub that the user walked to is left alone. The reference
-- has the node of the last time, and whether it was a stub then. To be asked
-- before and after each command line.
leaveIfMerged ::
  ( Members [ProviderList_ GraphEditing Access, RawGraph, Echo, FreshNID, GetTime, IOE] effs,
    Members [State History, Warn UserError, Error UserError] effs
  ) =>
  IORef (NID, Bool) ->
  Eff effs (Maybe Text)
leaveIfMerged known = do
  history <- get @History
  let n = history ^. #now
  before <- readIORef known
  -- (what is wrong with a graph that can't be read is for the commands to say)
  isStub <- either (const False) (not . null) <$> tryError @UserError (readingGraph (getRedirects n))
  writeIORef known (n, isStub)
  if isStub && before == (n, False) then goInHistory history else pure Nothing

-- | The nodes that a path which is nothing but ids names, where a stub means
-- itself, if it is such a path. (Those of them that are there.)
nodesNamed :: (LabelledReading effs) => NID -> ParsedPath -> Eff effs (Maybe (Set NID))
nodesNamed nid p =
  for (bareIds p) $
    fmap concat . traverse (Paths.queryTargets nid . Simple.Absolute) . toList

-- | Edit the graph as one transaction: the edits are written to the graph
-- when the action finishes, and not at all if it fails. On a SQLite graph
-- it is refused at once, also if it would change nothing, while the graph
-- can't be written (the sync service maintains it, or its schema is newer);
-- what the action prints is printed once the transaction has ended, and
-- the action runs again from the start once blobs that it set are stored
-- ('inOneTransaction'). An action that only reads takes
-- 'readingGraph' instead.
editing ::
  (Members [ProviderList_ GraphEditing Access, RawGraph, Echo, Warn UserError, FreshNID, GetTime, IOE, Error UserError] effs) =>
  Eff (GraphMetadataEditing : Labels : GraphDataEditing : effs) a ->
  Eff effs a
editing = transaction Writing

-- | 'editing' for an action that only reads the graph: on a SQLite graph a
-- transaction that waits for no writer, goes on while the graph can't be
-- written, and in which no change can be made
readingGraph ::
  (Members [ProviderList_ GraphEditing Access, RawGraph, Echo, Warn UserError, FreshNID, GetTime, IOE, Error UserError] effs) =>
  Eff (GraphMetadataEditing : Labels : GraphDataEditing : effs) a ->
  Eff effs a
readingGraph = transaction Reading

transaction ::
  (Members [ProviderList_ GraphEditing Access, RawGraph, Echo, Warn UserError, FreshNID, GetTime, IOE, Error UserError] effs) =>
  Access ->
  Eff (GraphMetadataEditing : Labels : GraphDataEditing : effs) a ->
  Eff effs a
transaction access action =
  getGraphStore >>= \case
    NodeFiles -> run
    SQLiteStore g ->
      -- one inside another transaction is part of that one
      liftIO (inTransaction g) >>= \case
        True -> run
        False -> do
          sameRun <- sameInEveryRun
          inOneTransaction g (sameRun run)
  where
    run = provideListWith_ @GraphEditing access action

-- | Make the runs of an action that may run again (a transaction that
-- runs again for blobs, 'inOneTransaction') draw the same node ids and
-- read the same times: each run is given what the runs before it were,
-- and what none was is drawn and read anew. So a run again does what the
-- first one would have done, given what was stored or downloaded since.
sameInEveryRun ::
  (Members [FreshNID, GetTime, IOE] effs) =>
  Eff effs (Eff effs a -> Eff effs a)
sameInEveryRun = do
  nids <- newIORef (Seq.empty :: Seq NID)
  times <- newIORef (Seq.empty :: Seq UTCTime)
  pure \action -> do
    nidsUsed <- newIORef (0 :: Int)
    timesUsed <- newIORef (0 :: Int)
    let next :: (IOE :> es) => IORef (Seq x) -> IORef Int -> Eff es x -> Eff es x
        next drawn used draw = do
          i <- readIORef used
          writeIORef used (i + 1)
          Seq.lookup i <$> readIORef drawn >>= \case
            Just x -> pure x
            Nothing -> do
              x <- draw
              modifyIORef' drawn (Seq.|> x)
              pure x
    action
      & interpose @FreshNID (\_ FreshNID -> next nids nidsUsed freshNID)
      & interpose @GetTime \_ -> \case
        CurrentTime -> next times timesUsed currentTime
        CurrentTimeZone -> currentTimeZone

-- | Where the path as expanded has a union written @+@, and where it has
-- what a @%targets(…)@ became, a @+@ of nodes; each with the
-- @%override({plus = …}, …)@ around it that says what kind of union that
-- @+@ is, if one does and not the command. A union is told by where it
-- is, not by what it looks like: a @|@ of nodes can be typed beside a
-- @%targets(…)@.
data PlusWritten = PlusWritten
  { unions :: [(Place, Maybe SourceRange)],
    targets :: [(Place, Maybe SourceRange)],
    -- | the directive that the path is the argument of, a @%targets(…)@ or
    -- a @%all(…)@, where a @+@ is a @|@ whatever the command
    insideArgument :: Maybe Text
  }

plusWritten :: ParsedPath -> PlusWritten
plusWritten p =
  PlusWritten
    { unions = placesIn (\overridden -> \case DefaultUnion {} -> Just overridden; _ -> Nothing) p,
      targets = placesIn (\overridden -> \case Directive _ (Targets _) -> Just overridden; _ -> Nothing) p,
      insideArgument = Nothing
    }

-- | 'plusWritten' for the argument of this directive.
plusWrittenIn :: Text -> ParsedPath -> PlusWritten
plusWrittenIn directive p =
  (plusWritten p) {insideArgument = Just directive}

-- | For a union shown in an error, at a place of the path as expanded:
-- whether it was written with @+@ (typed so, or inside what a
-- @%targets(…)@ became), and if so, which @%override({plus = …}, …)@
-- around it says what kind of union it is, if one does.
plusAt :: PlusWritten -> Place -> Maybe (Maybe SourceRange)
plusAt written place =
  lookup place written.unions
    <|> (snd <$> find ((`isPrefixOf` place) . fst) written.targets)

-- | Whether a union shown in an error was written with @+@ ('plusAt').
writtenPlus :: PlusWritten -> Place -> Bool
writtenPlus written = isJust . plusAt written

-- | Whether a union written with @+@ ('writtenPlus') has its kind from
-- an @%override({plus = …}, …)@ around it, and not from the command.
plusOverridden :: PlusWritten -> Place -> Bool
plusOverridden written place = isJust (join (plusAt written place))

-- | The part of a path at a place.
partAt :: Place -> Path -> Maybe Path
partAt place p = case (place, p) of
  ([], _) -> Just p
  (0 : rest, Simple.Backwards q) -> partAt rest q
  (i : rest, l Simple.:/ r) -> partAt rest =<< [l, r] `index` i
  (i : rest, l Simple.:& r) -> partAt rest =<< [l, r] `index` i
  (i : rest, Simple.Union _ l r) -> partAt rest =<< [l, r] `index` i
  _ -> Nothing

-- | The union at a place of the path as expanded, as 'checkCopies' reads
-- it: with the unions of its kind right inside it (also under @~@) read
-- as one with it. The places of its operators, and of its sides.
readUnionAt :: Path -> Place -> ([Place], [Place])
readUnionAt p here = case partAt here p of
  Just u@(Simple.Union kind _ _) -> go kind here u
  _ -> ([], [])
  where
    go kind place = \case
      Simple.Union kind' l r
        | kind' == kind ->
            ([place], []) <> go kind (operand 0 place) l <> go kind (operand 1 place) r
      Simple.Backwards q -> go kind (operand 0 place) q
      _ -> ([], [place])

-- | Whether a place of the path as expanded is in what a @%targets(…)@
-- became.
inTargets :: PlusWritten -> Place -> Bool
inTargets written place = any ((`isPrefixOf` place) . fst) written.targets

-- | Whether the union at a place of the path as expanded, read as one
-- ('readUnionAt'), is or has beside it what a @%targets(…)@ became.
besideTargets :: PlusWritten -> Path -> Place -> Bool
besideTargets written p here =
  any (inTargets written) (here : uncurry (<>) (readUnionAt p here))

-- | Whether writing @++@ for every @|@ and @+@ of the union at a place of
-- the path as expanded, read as one ('readUnionAt'), leaves no part of it
-- a @|@: whether none of its operators is one of what a @%targets(…)@ of
-- several nodes became, which cannot be written so. (A @%targets(…)@
-- becomes a union of @%never@ and its first node, then of that and each
-- other node: the first union is its first node alone.)
plusPlusThere :: PlusWritten -> Path -> Place -> Bool
plusPlusThere written p here =
  not $
    any
      (\place -> inTargets written place && twoSides (partAt place p))
      (fst (readUnionAt p here))
  where
    twoSides = \case
      Just (Simple.Union _ Simple.Zero _) -> False
      Just (Simple.Union _ _ Simple.Zero) -> False
      _ -> True

-- | For a union at a place of the path as expanded that is read as @|@
-- and written with @+@: whether writing @++@ for that @+@, or saying
-- @plus = shared@ where its kind comes from, is known to make it a @++@
-- ('readUnionAt'). That is a union written all with @+@ (no @|@ or
-- @++@ read as one with it), not inside or beside a @%targets(…)@ (whose
-- union the user cannot write as @++@, and whose argument the override
-- of the path does not reach), whose @+@ all take their kind from one
-- place. If it is, that place: the @%override({plus = …}, …)@ around
-- it, or the command.
plusAdvisable :: PlusWritten -> Path -> Place -> Maybe (Maybe SourceRange)
plusAdvisable written p here
  | isJust written.insideArgument || besideTargets written p here = Nothing
  | otherwise =
      case traverse (`lookup` written.unions) (fst (readUnionAt p here)) of
        Just (source : others) | all (== source) others -> Just source
        _ -> Nothing

-- | What a path had as typed that it does not show once its directives
-- are expanded, for what a refusal of its shape suggests. The path is one
-- that mk or tag builds: a + is a ++ unless an override says otherwise.
asTyped :: ParsedPath -> Paths.AsTyped
asTyped p0 =
  Paths.AsTyped
    { override = anywhere overrides p0,
      targets = directivePlaces targets' p0,
      relationalPlus = relational Shared p0
    }
  where
    -- whether a directive of the path (outside a %targets(…), whose path
    -- is only looked up) is one of these
    anywhere :: (Directive 'WithDirectives -> Bool) -> ParsedPath -> Bool
    anywhere ok = \case
      Directive _ d@(Override _ p) -> ok d || anywhere ok p
      Directive _ d -> ok d
      Backwards' p -> anywhere ok p
      l ::/ r -> anywhere ok l || anywhere ok r
      l ::& r -> anywhere ok l || anywhere ok r
      Union _ l r -> anywhere ok l || anywhere ok r
      DefaultUnion () l r -> anywhere ok l || anywhere ok r
      _ -> False
    overrides = \case
      Override _ _ -> True
      _ -> False
    targets' = \case
      Targets _ -> True
      _ -> False
    -- whether a + of the path is read as |, given how a + is read here
    relational plus = \case
      DefaultUnion () l r -> plus == Relational || relational plus l || relational plus r
      Directive _ (Override settings p) -> relational (fromMaybe plus settings.plus) p
      Directive _ _ -> False
      Backwards' p -> relational plus p
      l ::/ r -> relational plus l || relational plus r
      l ::& r -> relational plus l || relational plus r
      Union _ l r -> relational plus l || relational plus r
      _ -> False

spec_asTyped :: Spec
spec_asTyped =
  it "has the places where the path as expanded has what each %targets(…) became" do
    let -- with each %targets(…) expanded to this mark
        marked p = handleDirectivesWith (Just Shared) (\_ -> mark) p
        mark = \case
          Targets _ -> Just (Literal "%targets")
          _ -> Nothing
        marksAt t = do
          p <- parseForTest "path" pPath t
          let places = (asTyped p).targets
          pure
            ( length places,
              all (\place -> (marked p >>= partAt place) == Just (Literal "%targets")) places
            )
    -- how many %targets each has, outside a %targets
    for_
      [ ("(%targets(a/b) | @000000000001)/(c & d)", 1),
        ("(%never ++ @000000000001 ++ @000000000002)/c & %targets(a)", 1),
        ("%override({plus = relational}, %targets(a)/b)", 1),
        ("%override({plus = shared}, x/%targets(a) & ~(%targets(b)/c))", 2),
        ("%override({}, %override({plus = relational}, ~(%targets(a)) + b) & %targets(c))", 2),
        ("%targets(%targets(a))/b", 1),
        ("(a ++ b)/c", 0)
      ]
      \(t, n) -> marksAt t `shouldReturn` (n, True)

-- | Fail readably, before a path is compiled for a command, if no
-- command runs it: a product in it would copy a meeting point
-- ('checkCopies'). Warn, once for each path of a command line, about an
-- @ that does nothing because a product copies it. The first argument
-- says which unions of the path were written @+@. Nothing here looks at
-- how large the path is: a path that is run is compiled however long
-- that takes (docs/path-route-ir.md 6).
checkPath ::
  (Members [Error UserError, Warn UserError, State ShownWarnings] effs) =>
  PlusWritten ->
  Path ->
  Eff effs ()
checkPath = checkPathWith id (const True)

-- | 'checkPath', with what is said about the path changed by the first
-- argument: a path that has steps standing for something else is quoted
-- as it was typed.
checkPathWith ::
  (Members [Error UserError, Warn UserError, State ShownWarnings] effs) =>
  -- | what the messages are changed by
  (Text -> Text) ->
  -- | the conjuncts in which an \@ may be said to do nothing
  (Path -> Bool) ->
  PlusWritten ->
  Path ->
  Eff effs ()
checkPathWith saying known written p = case checkCopies p of
  Left refusal ->
    throwError . OtherError . saying $ renderCopiedMeetingPoint written p refusal
  Right idle ->
    for_ (saying <$> renderIdleJoins (filter (known . (.conjunct)) idle)) warnOnce

-- | Warn, unless the command line has shown this warning
warnOnce ::
  (Members [Warn UserError, State ShownWarnings] effs) => Text -> Eff effs ()
warnOnce warning = do
  ShownWarnings shown <- get
  unless (warning `member` shown) do
    put (ShownWarnings (insertSet warning shown))
    warnText warning

-- | A path as part of a sentence: as it would be typed, with parentheses
-- around a conjunction or a union.
quoted :: Path -> Text
quoted p = "`" ++ shown ++ "`"
  where
    shown = case p of
      _ Simple.:& _ -> "(" ++ renderSurfacePath p ++ ")"
      Union {} -> "(" ++ renderSurfacePath p ++ ")"
      _ -> renderSurfacePath p

-- | A path as part of a sentence, as it would be typed.
plain :: Path -> Text
plain p = "`" ++ renderSurfacePath p ++ "`"

-- | Why no command runs a path in which a product would copy a meeting
-- point, and what to write instead. Commands before it on the line have
-- run, and the directives of the path are expanded already (a URL in it
-- is imported), so the error says only that this command was not run.
-- The path is the one refused, as expanded.
renderCopiedMeetingPoint :: PlusWritten -> Path -> CopiedMeetingPoint -> Text
renderCopiedMeetingPoint written p r =
  "This path would copy a meeting point, which has no clear meaning, so"
    ++ " the command was not run. "
    ++ ( case r.across of
           Nothing ->
             "In "
               ++ quoted r.meeting
               ++ " several walks meet at the "
               ++ quoted r.join
               ++ " or leave it"
               ++ ( if r.copied == r.meeting
                      then ""
                      else ", inside " ++ quoted r.copied
                  )
               ++ ", and "
               ++ quoted r.copier
               ++ " would copy it, once for each of its conjuncts: it"
               ++ " stands next to the group "
               ++ quoted r.group
               ++ " with no join of their chain between the two."
           Just walks ->
             quoted r.copier
               ++ " would copy "
               ++ quoted r.meeting
               ++ ", once for each of its conjuncts: it stands next to"
               ++ " the group "
               ++ quoted r.group
               ++ " with no join of their chain between the two. In the"
               ++ " copy for "
               ++ quoted walks.from
               ++ ", which holds several walks together, those walks "
               ++ (if walks.arriving then "meet at" else "all leave from")
               ++ " the "
               ++ quoted r.join
               ++ " of "
               ++ quoted r.meeting
               ++ ", and in the other copies they do not."
       )
    ++ concatMap reading r.readings
    ++ " If the walks should come together between the two groups, put a"
    ++ " join between them"
    ++ maybe " (/@)" ((": " ++) . plain) r.joinedFirst
    ++ ". Otherwise write the copies out, one conjunct for each pair"
    ++ maybe "" ((": " ++) . plain) r.writtenApart
    ++ "."
    ++ plusNote
    ++ " (CopiedMeetingPoint)"
  where
    reading = \case
      SideInPlace u side here
        | isShared u ->
            " That is the path with "
              ++ quoted side
              ++ " chosen in "
              ++ quoted u
              ++ ( if writtenPlus written here
                     then " (written with +, which is ++ " ++ plusFrom here ++ ")"
                     else ""
                 )
              ++ ": a path is refused when one choice of its ++ unions is."
        | otherwise ->
            " That is how the path reads for a route that takes the side "
              ++ quoted side
              ++ " of "
              ++ quoted u
              ++ plusAs here
              ++ ": a path is refused when one way to take the sides of"
              ++ " its | unions is."
      AsOneStep u here ->
        " Routes that take different sides of "
          ++ quoted u
          ++ plusAs here
          ++ " pass it as one step, so it keeps the two groups apart for"
          ++ " none of them"
          ++ ( if plusPlusThere written p here
                 then "; write ++ there to choose one side for the whole path."
                 else "."
             )
    plusAs here
      | writtenPlus written here =
          " (written with +, which is | " ++ plusFrom here ++ ")"
      | otherwise = ""
    -- what makes a + the kind of union it is
    plusFrom here
      | plusOverridden written here = "by the %override({plus = …}, …) around it"
      | Just directive <- written.insideArgument = "inside " ++ directive
      | otherwise = "in this command"
    isShared = \case
      Union Shared _ _ -> True
      _ -> False
    stepped = [here | AsOneStep _ here <- r.readings, writtenPlus written here]
    -- the advice only where it is known to work ('plusAdvisable'), for
    -- every + read as one step, all with their kind from one place
    plusNote = case traverse (plusAdvisable written p) stepped of
      Just (source : others)
        | all (== source) others ->
            " For that +, write ++ instead, or "
              ++ ( case source of
                     Just _ -> "say plus = shared in the %override around it"
                     Nothing -> "wrap the path in %override({plus = shared}, …)"
                 )
              ++ "."
      _ -> ""

spec_renderCopiedMeetingPoint :: Spec
spec_renderCopiedMeetingPoint = do
  it "says that a union was written with + only where a + or a %targets(…) was" do
    let noted t = fmap (isInfixOf "(written with +") <$> message t
    for_
      [ -- what a %targets(…) became, and a + typed
        (twoGroups "%targets(t)", True),
        (twoGroups "(@000000000001 + @000000000002)", True),
        (twoGroups "~(x/%targets(t))", True),
        (twoGroups "(@000000000001 + @000000000002)" <> " & (@000000000001 | @000000000002)", True),
        -- a | typed, though a %targets(…) or a + elsewhere in the path
        -- becomes a union written the same
        (twoGroups "(@000000000001 | @000000000002)" <> " & %targets(t)", False),
        ("%override({plus = shared}, " <> twoGroups "(@000000000001 | @000000000002)" <> " & %targets(t))", False),
        (twoGroups "(@000000000001 | @000000000002)" <> " & (@000000000001 + @000000000002)", False),
        (twoGroups "~(x/(@000000000001 | @000000000002))" <> " & ~(x/%targets(t))", False)
      ]
      \(t, plus) -> do
        said <- noted t
        (t, said) `shouldBe` (t, Just plus)
    -- and an %override that says what a + is, around what a %targets(…)
    -- became but not around a | typed
    let overridden = "by the %override({plus = …}, …) around it"
    fmap (isInfixOf overridden)
      <$> message ("%override({plus = relational}, " <> twoGroups "%targets(t)" <> ")")
        `shouldReturn` Just True
    fmap (isInfixOf overridden)
      <$> message (twoGroups "(@000000000001 | @000000000002)" <> " & %override({plus = relational}, %targets(t))")
        `shouldReturn` Just False
  it "advises ++ or plus = shared for a + only where that makes it a ++" do
    let wrap = "For that +, write ++ instead, or wrap the path in %override({plus = shared}, …)."
        sayShared = "For that +, write ++ instead, or say plus = shared in the %override around it."
        there = "write ++ there"
        -- which of these the message for the path has
        says t = fmap (\m -> [s | s <- [wrap, sayShared, there], s `isInfixOf` m]) <$> message t
    for_
      [ -- a union written all with +, its kind from one place
        (twoGroups "(x/@ + w/@)", [wrap, there]),
        ("%override({plus = relational}, " <> twoGroups "(x/@ + w/@)" <> ")", [sayShared, there]),
        -- an %override that does not say plus says nothing about a +
        ("%override({}, " <> twoGroups "(x/@ + w/@)" <> ")", [wrap, there]),
        -- and does not hide what one around it says
        ("%override({plus = relational}, %override({}, " <> twoGroups "(x/@ + w/@)" <> "))", [sayShared, there]),
        -- a | read as one union with the +: ++ for the + alone keeps the |
        (twoGroups "((x/@ | y/@) + w/@)", [there]),
        -- beside a %targets(…), which cannot be written as ++
        (twoGroups "(@000000000009 + %targets(t))", []),
        (twoGroups "(@000000000009 | %targets(t))", []),
        (twoGroups "%targets(t)", []),
        -- a %targets(…) of one node is not a union: ++ for the + is a ++
        -- there, but nothing is advised for a + beside a %targets(…)
        (twoGroups "(%targets(v) + @000000000009 + x/@)", [there]),
        -- a + whose kind comes from two places, an %override inside it
        -- and the command
        (twoGroups "(x/@ + %override({plus = relational}, y/@ + w/@))", [there]),
        -- a route that takes a side: a ++ would be refused with that side
        -- too, and nothing is advised for the +
        ("((a & b) + z)/((c & y)/@/e & d)", []),
        (twoGroups "(@000000000005 + (@000000000001 ++ (@000000000007 + @000000000004)))", [])
      ]
      \(t, advice) -> do
        said <- says t
        (t, said) `shouldBe` (t, Just advice)
    -- the sentence that said that neither helps is gone
    fmap (isInfixOf "does not help")
      <$> message "((a & b) + z)/((c & y)/@/e & d)"
        `shouldReturn` Just False
    -- the facts of the note are kept
    message (twoGroups "((x/@ | y/@) + w/@)")
      `shouldReturn` Just "This path would copy a meeting point, which has no clear meaning, so the command was not run. In `(c & y)/@/e` several walks meet at the `@` or leave it, and `(a & b)` would copy it, once for each of its conjuncts: it stands next to the group `((c & y)/@/e & d)` with no join of their chain between the two. Routes that take different sides of `(x/@ | y/@ | w/@)` (written with +, which is | in this command) pass it as one step, so it keeps the two groups apart for none of them; write ++ there to choose one side for the whole path. If the walks should come together between the two groups, put a join between them (/@). Otherwise write the copies out, one conjunct for each pair. (CopiedMeetingPoint)"
  it "says that a + is | inside %targets(…), and advises nothing for it there" do
    said <- messageWith (plusWrittenIn "%targets(…)") (twoGroups "(x/@ + w/@)")
    fmap (isInfixOf "(written with +, which is | inside %targets(…))") said `shouldBe` Just True
    fmap (isInfixOf "For that +") said `shouldBe` Just False
  it "finds a union inside an & under ~" do
    -- the place of a union under ~ in a conjunct: an & keeps its order
    -- there, a sequence does not
    fmap (isInfixOf "(written with +, which is | in this command)")
      <$> message ("~(" <> twoGroups "(x1/@ + x2/@)" <> " & k1)")
        `shouldReturn` Just True
  where
    -- the message for a path that ls refuses, with %targets(v) finding
    -- @000000000003 and each other %targets(…) @000000000001 and
    -- @000000000002
    message = messageWith plusWritten
    messageWith written t = do
      p0 <- parseForTest "path" pPath t
      let found = \case
            Targets q ->
              Just . foldl' (\u n -> DefaultUnion () u (Absolute (smallNID n))) Zero $
                case q of
                  Literal "v" -> [3]
                  _ -> [1, 2]
            _ -> Nothing
      p <- maybe (fail "a directive other than %targets") pure (handleDirectivesWith (Just Relational) (const found) p0)
      pure (either (Just . renderCopiedMeetingPoint (written p0) p) (const Nothing) (checkCopies p))
    twoGroups u = "(a & b)/" <> u <> "/((c & y)/@/e & d)"

-- | The warning about the joins of a path that do nothing, if it has any.
renderIdleJoins :: [IdleJoin] -> Maybe Text
renderIdleJoins = \case
  [] -> Nothing
  j : more ->
    Just $
      "Warning: the @ that "
        ++ ( case (j.begins, j.ends) of
               (True, False) -> "begins "
               (False, True) -> "ends "
               _ -> "begins and ends "
           )
        ++ quoted j.conjunct
        ++ " does nothing here: "
        ++ quoted j.copier
        ++ " copies "
        ++ quoted j.conjunct
        ++ " whole, once for each of its conjuncts, so the @ joins nothing"
        ++ " and pins nothing."
        ++ concatMap reading j.readings
        ++ ( case j.pinned of
               Just p ->
                 " If one node was meant, write "
                   ++ plain p
                   ++ "; otherwise leave the @ out."
               Nothing ->
                 " An @ pins only in the chain it is written in, as in"
                   ++ " x/@/(c & d): leave this one out, or write out"
                   ++ " what it should join."
           )
        ++ ( case length more of
               0 -> ""
               1 -> " The same holds for one more @ in this path."
               n -> " The same holds for " ++ tshow n ++ " more @ in this path."
           )
        ++ " (JoinDoesNothing)"
  where
    reading = \case
      SideInPlace u side _ ->
        " (That is with the side " ++ quoted side ++ " of " ++ quoted u ++ ".)"
      AsOneStep u _ ->
        " (Routes that take different sides of "
          ++ quoted u
          ++ " pass it as one step.)"

type CommandEffects effs =
  ( Members [DisplayImage, Echo, Error UserError, SetLocation, GetLocation, Dualizeable] effs,
    Members [FileSystem, Web, FreshNID, GetTime, Editor, State History] effs,
    Members [FileTypeOracle, Readline, Warn UserError, ProviderList_ GraphEditing Access] effs,
    -- TODO: remove this inclusion of RawGraph + IOE here; probably the
    -- best way to do this is to allow commands to be defined as @stack@
    -- scripts, and then rewrite resolve and any other commands that
    -- require this outside of
    Members [RawGraph, IOE, State DamageReadPast] effs,
    -- for fix, which repairs node files that no transaction accepts
    GraphMetadataFilesystemOperations :> effs
  )

-- | Run one command line. Damage that the commands of the line read past is
-- warned of once, when the line is done (see 'warningOfDamageReadPast').
--
-- The first argument is asked to make the graph ready before each command
-- that needs it open ('needsOpenGraph'), and fails if it can't. That is not
-- done for the line as a whole: @fsck@ and @fix@ run on a graph that can't be
-- opened, and a command after @fix@ finds the graph repaired.
interpretCommand ::
  (CommandEffects effs) => (Opening -> Eff effs ()) -> Command -> Eff effs ()
interpretCommand open command =
  warningOfDamageReadPast
    . evalStateLocal noImportedUrls
    . evalStateLocal (ShownWarnings mempty)
    $ do
      -- An interrupt is no error and says nothing by itself: when it stops
      -- a line that has changed files of the graph, the user is told so,
      -- unless a part of the line has said it more exactly (at, a ; line,
      -- fix).
      start <- graphFilesChanged
      notingWhatInterruptLeaves
        ( untoldGraphChanges start <&> \untold ->
            [interruptedAfterChanging | untold > 0]
        )
        (runCommand (raise . raise . open) command)

-- | What an interrupted command line says when files of the graph were
-- changed before the interrupt stopped it. Whether they were is known from
-- where they are changed ('untoldGraphChanges'), not from what the command
-- is: a command that only reads says nothing, and one that reads a URL has
-- imported it.
interruptedAfterChanging :: Text
interruptedAfterChanging =
  "Note: the command that was interrupted had already changed the graph;"
    <> " what it did stays."

-- | What the commands ask of whoever opens the graph for them
data Opening
  = -- | Make the graph ready for commands, if that hasn't been done
    EnsureOpen
  | -- | Do so again for the next command that needs it: the node files were
    -- repaired, and what opening adds to the graph may be missing again
    OpenAgain
  deriving stock (Eq, Show)

-- | Run a command, noting in its error any @%targets(…)@ that it expanded
-- to nothing (it then means @%never@, which is easy to miss).
--
-- A command is one decision ('asOneDecision'): once it has read past damage,
-- in resolving its arguments or the targets of @at@, say, it writes nothing.
runCommand ::
  (CommandEffects effs, Members [State ImportedUrls, State ShownWarnings] effs) =>
  -- | open the graph (see 'interpretCommand')
  (Opening -> Eff effs ()) ->
  Command ->
  Eff effs ()
runCommand open c = evalStateLocal (EmptyTargets []) do
  -- no part of the command's decision: the REPL has opened the graph before
  -- it runs any command
  when (needsOpenGraph c) (raise (open EnsureOpen))
  result <-
    tryError @UserError $
      deciding do
        files <- filesToType c
        asItsOperation c (typingFiles files c (runCommand' (raise . open)))
  -- a %all(…) is expanded once for each walk that comes to it
  EmptyTargets empties <- gets \(EmptyTargets noted) -> EmptyTargets (ordNub noted)
  case result of
    Right () -> pure ()
    Left (_, e)
      | null empties -> throwError e
      | otherwise ->
          throwError . (e <>) . OtherError $
            "Note: "
              ++ intercalate ", " (reverse empties)
              ++ " matched no nodes, so "
              ++ (if length empties == 1 then "it" else "they")
              ++ " expanded to %never."
  where
    -- Each command of a @;@ line is a decision of its own, and so is a
    -- command that is no part of another one. What a command runs (@at@ its
    -- command at each target) is part of its decision.
    deciding = case c of
      Seq _ -> id
      _ -> asOneDecision

-- | A path of a command that can put files under a type, how to change it, and
-- the path to the files. @mk@ has them in the same path.
data ToTypes = ToTypes
  { destination :: ParsedPath,
    withDestination :: ParsedPath -> Command,
    files :: Maybe ParsedPath,
    -- | how to call that path when it matches nothing, if the command then
    -- changes nothing and doesn't fail
    canMatchNothing :: Maybe Text,
    -- | whether the last step of the destination is the new label of an edge
    isRelabeling :: Bool
  }

toTypes :: Command -> Maybe ToTypes
toTypes = \case
  Make limit p -> Just (ToTypes p (Make limit) Nothing Nothing False)
  Tag limit p q -> Just (ToTypes p (\p' -> Tag limit p' q) (Just q) Nothing False)
  Move p q -> Just (ToTypes q (Move p) (Just p) (Just "the first argument of mv") False)
  Copy p q -> Just (ToTypes q (Copy p) (Just p) (Just "the first argument of cp") False)
  Rename parents p q -> Just (ToTypes q (Rename parents p) (Just p) Nothing True)
  Alias parents p q -> Just (ToTypes q (Alias parents p) (Just p) Nothing True)
  _ -> Nothing

-- | A file that a command may put under a type
data FileToType = FileToType
  { -- | not known of what a URL in a longer path leads to
    place :: Maybe (Either HttpUrl NID),
    -- | unless its data isn't on this device or is in conflict
    shown' :: Maybe Evidence
  }

-- | The files that the command may put under a type, with what they show, which
-- is found before its transaction. None if its path leads nowhere near the
-- types, which is so for most commands.
filesToType ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs
  ) =>
  Command ->
  Eff effs (Maybe [FileToType])
filesToType c = do
  store <- getGraphStore
  dual <- get @IsDual
  nid <- currentLocation
  case (store, toTypes c) of
    (SQLiteStore _, Just to) | not dual.isDual -> do
      let ids = nid : concatMap snd (placesIn (\_ -> idAt) to.destination)
      isNearTypes <- readingGraph (or <$> traverse isInTypeTrees (ordNub ids))
      if isNearTypes
        then do
          checkingWritable
          Just <$> maybe (atNodes (filesOfMk nid to.destination)) atPath to.files
        else pure Nothing
    _ -> pure Nothing
  where
    idAt = \case
      Absolute n -> Just [n]
      _ -> Nothing
    filesOfMk nid p =
      [n | (_, [Literal l, Absolute n]) <- typeNamesIn nid p, l == memberLabel]
    atPath p = do
      fetched <- fetchedForImport p
      case p of
        Directive _ (HttpResource uri)
          | Just new <- lookup uri fetched ->
              pure [FileToType (Just (Left uri)) new.evidence]
        _
          | not (null fetched) -> pure [FileToType Nothing Nothing]
          | otherwise -> do
              nid <- currentLocation
              readingGraph (expandDirectives p >>= Paths.queryTargets nid) >>= atNodes . toList
    atNodes ns = do
      contents <- readingGraph (traverse contentsHere ns)
      let one (n, found) = (n,) <$> single (map ifHere (toList found))
          -- a node without data counts as an empty file
          single = \case
            [] -> Just (Left "")
            [content] -> content
            _ -> Nothing
          known = mapMaybe one (zip ns contents)
      shown <- examineContents [([], (.path) <$> content) | (_, content) <- known]
      let evidences = mapFromList (zip (map fst known) shown) :: Map NID (Maybe Evidence)
      pure [FileToType (Just (Right n)) (join (lookup n evidences)) | n <- ns]

-- | Run a command that may put these files under a type. A name of a type in its
-- path is that of the type that an import would use, which is made if only the
-- programs' table has it. Warns of a new type that contradicts the data.
typingFiles ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs
  ) =>
  Maybe [FileToType] ->
  Command ->
  (Command -> Eff effs ()) ->
  Eff effs ()
typingFiles placed c run = case (placed, toTypes c) of
  (Just files, Just to) -> do
    nid <- currentLocation
    tree0 <- readingGraph typeTree
    let choice tree = typeToUse tree to.isRelabeling (map (.shown') files)
        isMade = either (const True) (any isLeft)
        makesType = any (isMade . uncurry (choice tree0)) (typeNamesIn nid to.destination)
    -- no type is made before it is known that there is something to do
    unmatched <- case (,) <$> to.canMatchNothing <*> to.files of
      Just (what, p0) | makesType -> do
        p <- expandDirectives p0
        targets <- readingGraph (Paths.queryTargets nid p)
        pure (guard (null targets) $> (what, p0))
      _ -> pure Nothing
    case unmatched of
      Just (what, p0) -> noticeNoMatch what p0 nid
      Nothing -> do
        (destination, before) <- editing . withTypeTree $ do
          before <- typesOfFiles files =<< get
          let nodeToUse name after' =
                get >>= \tree ->
                  either throwText (traverse (either nodeOfType pure)) (choice tree name after')
          (,before) <$> onTypeNames nid nodeToUse to.destination
        run (to.withDestination destination)
        warnOfNewTypes files before
  _ -> run c
  where
    warnOfNewTypes files before = do
      warnings <- readingGraph do
        tree <- typeTree
        now <- typesOfFiles files tree
        pure
          [ "the data of "
              <> tshow n
              <> " is "
              <> either tshow (describeType tree) (fst (findType tree e))
              <> ", which its new type "
              <> describeType tree t
              <> " doesn't fit; programs go on showing what the data is (type-contradicts-data)"
          | (n, (Just e, types)) <- mapToList now,
            t <- types,
            t `notElem` maybe [] snd (lookup n before),
            contradicts tree e t
          ]
      traverse_ warnText warnings
    typesOfFiles :: (LabelledReading r, State ImportedUrls :> r) => [FileToType] -> TypeTree -> Eff r (Map NID (Maybe Evidence, [NID]))
    typesOfFiles files tree = do
      imports <- gets \(urls :: ImportedUrls) -> urls.nodes
      let nodes = [(n, f.shown') | f <- files, Just n <- [f.place >>= either (`lookup` imports) Just]]
      mapFromList <$> for nodes \(n, e) -> (n,) . (e,) <$> typesOf tree n
    -- none if the path is to be taken as it is
    typeToUse :: TypeTree -> Bool -> [Maybe Evidence] -> TypeName -> [ParsedPath] -> Either Text (Maybe FoundType)
    typeToUse tree isRelabeling evidences name after'
      -- a new name for a type, and not a type for a file
      | isRelabeling && null after' = Right Nothing
      | otherwise = case name of
          ByMimeType m -> Right case lookup m tree.byMimeType of
            Nothing -> Left m <$ knownType m
            ts | several ts -> Just (typeNamed tree m)
            _ -> Nothing
          ByExtension e ->
            typeForExtension tree e evidences <&> \case
              Just (Right _) | not (several (lookup e tree.byExtension)) -> Nothing
              found -> found
    several = maybe False ((> 1) . length)

-- | Merge the nodes of @mg@'s arguments in a graph of node files, and return the
-- survivor
mergeInNodeFiles ::
  (CommandEffects effs, Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs) =>
  NonEmpty MergeArgument ->
  Eff effs NID
mergeInNodeFiles args = do
  nid <- currentLocation
  targets <- forM (zip [1 :: Int ..] (toList args)) $ \(i, arg) -> do
    let p0 = mergeArgumentPath arg
        name = "argument " ++ tshow i ++ " of mg (" ++ tshow p0 ++ ")"
    p <- expandDirectives p0
    nids <- readingGraph (Paths.queryTargets nid p)
    when (null nids) . throwError . OtherError $
      name
        ++ " needs a path that resolves to at least one node\n"
        ++ "but it resolved to: []"
    when (isKept arg) . void $
      the' (singleErr (name ++ ", marked --keep,")) nids
    pure (arg, nids)
  editing (mergeTargets targets)

-- | Merge the nodes of @mg@'s arguments (paired with the nodes each
-- resolved to, at least one, and one for a @--keep@ argument) and return the
-- survivor. A node reached more than once counts once; fewer than two
-- distinct nodes is an error. The @--keep@ node survives with its NID and
-- data, and the others' data is discarded with a warning. Without @--keep@
-- the first node of the first argument survives, and at most one node may
-- have data, which the survivor then takes; otherwise nothing changes and
-- the error asks for @--keep@. An empty file is data too. A system node
-- ('systemNodeNIDs', e.g. the origin) is never merged away: it survives
-- without @--keep@, and @--keep@ on another node, or merging two system
-- nodes, is an error.
mergeTargets ::
  (CommandEffects effs, HasGraph LabelRef effs) =>
  [(MergeArgument, Set NID)] ->
  Eff effs NID
mergeTargets targets = do
  prompt <- gets @History (view #now)
  nid <- currentLocation
  let pairs = [(a, n) | (a, ns) <- targets, n <- toList ns]
      nids = ordNub (map snd pairs)
      describeNode n =
        tshow n
          ++ " ("
          ++ intercalate
            ", "
            [ tshow (mergeArgumentPath a)
            | (a, n') <- pairs,
              n' == n
            ]
          ++ ")"
  when (length nids < 2) . throwError . OtherError $
    "mg needs at least two distinct nodes to merge\n"
      ++ "but its arguments all resolved to "
      ++ intercalate ", " (map tshow nids)
  -- the sizes of the nodes' data, which is not read: on a SQLite graph it
  -- may not be on this device
  sizes <-
    subsumeUserError @Missing $
      for nids \n -> getNodeSem @LabelRef n >> getRawDataSize n
  let withData = [n | (n, Just _) <- zip nids sizes]
      -- the arguments again, keeping the first node with data: --keep goes
      -- before its argument if that reaches only it, else names the node
      indexed = zip [0 :: Int ..] targets
      argText = tshow . mergeArgumentPath
      suggestion =
        unwords . ("mg" :) $
          case firstWithData of
            Just (i, ns, _)
              | length ns == 1 ->
                  [ (if j == i then "--keep " else "") ++ argText a
                  | (j, (a, _)) <- indexed
                  ]
            Just (_, _, n) -> ("--keep " ++ tshow n) : map (argText . fst) targets
            Nothing -> map (argText . fst) targets
      firstWithData =
        listToMaybe
          [ (i, ns, n)
          | (i, (_, ns)) <- indexed,
            n <- toList ns,
            n `elem` withData
          ]
      kept = snd <$> find (isKept . fst) pairs
      systemNodes = systemNodesAmong nids
      systemError =
        throwError
          . systemNodeError "mg cannot merge a system node away" "keep their NIDs"
  -- a system node (the origin, tags, …) must survive the merge
  systemSurvivor <- case systemNodes of
    [] -> pure Nothing
    [n]
      | maybe True (== n) kept -> pure (Just n)
      | otherwise ->
          systemError $
            "--keep would merge away the system node "
              ++ describeNode n
              ++ "; keep it instead"
    _ ->
      systemError $
        "more than one system node: "
          ++ intercalate ", " (map describeNode systemNodes)
  (survivor, dropped) <- case kept of
    Just k -> pure (k, filter (/= k) withData)
    Nothing -> do
      let s = fromMaybe (headEx nids) systemSurvivor
      case withData of
        [] -> pure ()
        -- the survivor's own data stays as it is
        [d] -> when (d /= s) $ copyRawData d s
        _ ->
          throwError . OtherError $
            "mg would discard data: more than one of the nodes has data\n"
              ++ "nodes with data: "
              ++ intercalate ", " (map describeNode withData)
              ++ "\nmark the node to keep (with its data) with --keep, e.g. "
              ++ geCommand (Paths.atLocation prompt nid suggestion)
              ++ "\n(the others' data is discarded)"
      pure (s, [])
  subsumeUserError @Missing $
    mergeNodes @LabelRef survivor (filter (/= survivor) nids)
  unless (null dropped) . warnText $
    "mg --keep "
      ++ tshow survivor
      ++ " discarded the data of "
      ++ intercalate ", " (map describeNode dropped)
  pure survivor

-- | Merge the nodes of @mg@'s arguments in a graph whose labels are nodes, and
-- return the survivor: a system node, or else the first by id. The others
-- become stubs, and the location is then the survivor
-- (docs/storage-sync-next/commands-that-rearrange-facts.md, "`mg`").
mergeIntoStubs ::
  (CommandEffects effs, Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs) =>
  LargeMerge ->
  NonEmpty MergeArgument ->
  Eff effs NID
mergeIntoStubs large args = do
  nid <- currentLocation
  -- asked before the transaction, which would hold up other programs while
  -- it waits
  dry <- onlyDescribesWrites
  when (large == AskIfLarge && not dry) do
    checkingWritable
    plan <- readingGraph (plannedAt nid)
    when (plan.copies > 10000) do
      -- a command that imports a URL is a transaction already
      whenM inGraphTransaction . throwText $
        sizeOf plan
          <> ". mg can't ask whether to go on when a path of it has a URL; to"
          <> " merge them, write mg --yes (large-merge)"
      confirmOrCancel [unpack (sizeOf plan)]
  editing do
    plan <- plannedAt nid
    typesLeft <- for plan.dataFrom \source -> do
      tree <- typeTree
      own <- typesOf tree source
      types <- concat <$> traverse (typesOf tree) plan.discarded
      pure . map (describeType tree) $ filter (`notElem` own) (ordNub types)
    mergeAsPlanned plan
    when (isJust plan.dataFrom) $
      composedCopyOfData plan.survivor plan.survivor
        >>= traverse_ (writeComposed plan.survivor)
    for_ plan.dropped \(stub, other) ->
      echo . unpack $ tshow stub ++ " no longer leads to " ++ tshow other
    unless (null plan.discarded) . warnText $
      "mg --keep discarded the data of "
        ++ intercalate ", " (map tshow plan.discarded)
        ++ case concat typesLeft of
          [] -> ""
          types ->
            "\nthe types of that data stay on "
              ++ tshow plan.survivor
              ++ ": "
              ++ intercalate ", " types
    pure plan.survivor
  where
    sizeOf plan =
      "merging "
        ++ intercalate ", " (map tshow (toList plan.merged))
        ++ " into "
        ++ tshow plan.survivor
        ++ " copies "
        ++ withCommas plan.copies
        ++ " edges (about "
        -- an edge takes about 120 bytes
        ++ tshow (max 1 (round (fromIntegral plan.copies * 120 / 1000000 :: Double) :: Int))
        ++ " MB to sync)"
    withCommas = pack . reverse . intercalate "," . chunksOf 3 . reverse . show :: Int -> Text
    plannedAt nid = do
      prompt <- gets @History (view #now)
      targets <- mergeArguments nid (toList args)
      let nodes = foldMap snd targets
          reaching n =
            intercalate ", " [tshow (mergeArgumentPath a) | (a, ns) <- targets, n `member` ns]
      when (length nodes < 2) . throwError . OtherError $
        "mg needs at least two distinct nodes to merge\n"
          ++ "but its arguments all resolved to "
          ++ intercalate ", " (map tshow (toList nodes))
      planMerge
        Merging
          { nodes,
            kept = listToMaybe [n | (Kept _, ns) <- targets, n <- toList ns],
            describe = \n ->
              if reaching n == tshow n then tshow n else tshow n ++ " (" ++ reaching n ++ ")",
            -- --keep goes before the argument if that reaches only the node
            keeping = \n ->
              let isOnly ns = ns == singletonSet n
                  marked = [isOnly ns | (_, ns) <- targets]
                  one = length (filter id marked) == 1
               in Paths.atLocation prompt nid . unwords $
                    "mg"
                      : ["--keep " ++ tshow n | not one]
                      ++ [ (if one && isOnly ns then "--keep " else "") ++ tshow (mergeArgumentPath a)
                         | (a, ns) <- targets
                         ]
          }

-- | The nodes that each argument of @mg@ reaches. The id of a stub names the
-- stub itself where something that it leads to is merged too, which finishes
-- its merge, and otherwise the survivor.
mergeArguments ::
  ( Members [ProviderList_ GraphEditing Access, RawGraph, Echo, IOE] effs,
    Members [State History, State ImportedUrls, State EmptyTargets, State ShownWarnings] effs,
    Members [Warn UserError, GetLocation, Error UserError, GetTime, Web, FileTypeOracle, FreshNID, Dualizeable, Readline] effs,
    LabelledReading effs
  ) =>
  NID ->
  [MergeArgument] ->
  Eff effs [(MergeArgument, Set NID)]
mergeArguments nid args = do
  -- with whether an argument is nothing but ids
  reached <- for args \arg -> do
    let p0 = mergeArgumentPath arg
    named <- nodesNamed nid p0
    (arg,isJust named,) <$> case named of
      Just ns -> pure ns
      Nothing
        | isKept arg -> expandForOne p0 >>= targetsForOne nid
        | otherwise -> expandDirectives p0 >>= Paths.queryTargets nid
  let everything = foldMap (\(_, _, ns) -> ns) reached
      meant n = do
        leads <- everySurvivor getRedirects n
        if any (/= n) (toList (leads `intersect` everything))
          then pure n
          else survivingId n
  for (zip [1 :: Int ..] reached) \(i, (arg, areIds, ns)) -> do
    targets <- if areIds then traverseSetInOrder meant ns else pure ns
    let name = "argument " ++ tshow i ++ " of mg (" ++ tshow (mergeArgumentPath arg) ++ ")"
    when (null targets) . throwError . OtherError $
      name
        ++ " needs a path that resolves to at least one node\n"
        ++ "but it resolved to: []"
    when (isKept arg) . void $
      the' (singleErr (name ++ ", marked --keep,")) targets
    pure (arg, targets)

-- | The system nodes among some nodes ('systemNodeNIDs': the origin and the
-- special nodes such as tags). @ge@ needs them to open the graph, so no
-- command takes one out of it: @mg@ never merges one away and @rmnf@ doesn't
-- delete one.
systemNodesAmong :: [NID] -> [NID]
systemNodesAmong = filter (`member` (systemNodeNIDs <> fixedNodes))

-- | The error of a command that would take a system node out of the graph:
-- what it can't do, what the system nodes must do instead, and which nodes
-- of the command this is about.
systemNodeError :: Text -> Text -> Text -> UserError
systemNodeError cannot must which =
  OtherError $
    cannot
      ++ " (the origin and the special nodes such as tags must "
      ++ must
      ++ ")\n"
      ++ which

spec_systemNodeError :: Spec
spec_systemNodeError =
  it "says what can't be done to a system node, why, and to which" $
    lines
      ( show $
          systemNodeError
            "mg cannot merge a system node away"
            "keep their NIDs"
            "more than one system node: @000000000000 (a), @0daCJjMrQel8 (b)"
      )
      `shouldBe` [ "mg cannot merge a system node away (the origin and the"
                     <> " special nodes such as tags must keep their NIDs)",
                   "more than one system node: @000000000000 (a),"
                     <> " @0daCJjMrQel8 (b)"
                 ]

-- | Tell the user that the path @rm@, @mv@ or @cp@ takes its edges from
-- matched nothing (as it was written, before its directives were expanded),
-- so the command did nothing. This is a warning, not an error: the rest of
-- a @;@ sequence still runs, and so does @at p cmd@ at its other targets,
-- where the path may well match. Inside @at@ the notice names the target.
noticeNoMatch ::
  (Members [Warn UserError, State History] effs) =>
  Text ->
  ParsedPath ->
  NID ->
  Eff effs ()
noticeNoMatch what p cur = do
  prompt <- gets @History (view #now)
  warnText $
    what
      ++ " ("
      ++ tshow p
      ++ ") matched nothing"
      ++ (if cur == prompt then "" else " at " ++ tshow cur)
      ++ "; nothing was changed."

-- | What @rmnf@ says when it deletes the node, among these: that it was a stub,
-- or which entries of the label index went with it
notesOfDeletion :: (LabelledReading effs) => Set NID -> NID -> Eff effs [Text]
notesOfDeletion deleted n = do
  survivors <- getRedirects n
  entries <- filter ((== labelsNID) . (.source)) . toList <$> getLabelUses n
  key <- maybe (tshow n) (labelAsTyped . Label n) . lookup n <$> getLabelInfos (singletonSet n)
  let kept = filter (`notMember` deleted) survivors
      names = intercalate " and " . map tshow
  pure $
    [ "removed stub "
        ++ tshow n
        ++ " (merged into "
        ++ names survivors
        ++ ")"
        ++ (if null kept then "" else "; " ++ names kept ++ (if length kept == 1 then " is" else " are") ++ " unchanged")
    | not (null survivors)
    ]
      ++ ["un-indexed " ++ tshow e.sink ++ " from " ++ key | e <- entries]

-- | The line that @rm --dry-run@ and @rmnf --dry-run@ print for an edge
wouldDeleteEdge :: Edge KnownLabel -> String
wouldDeleteEdge e = "would delete edge " <> describeEdge (labelAsTyped <$> e)

-- | Say how many nodes and edges @mk@ created; in a dry run, how many it
-- would create.
reportConstructed ::
  (Members [Echo, GraphMetadataFilesystemOperations] effs) =>
  Paths.Constructed ->
  Eff effs ()
reportConstructed made = do
  dry <- onlyDescribesWrites
  echo . unpack $
    (if dry then "would create " else "created ")
      ++ counted (length made.nodes) "new node"
      ++ " and "
      ++ counted made.edges "new edge"

-- | Say how many plain labels a command created for its edges, if it did
reportPlainLabels ::
  (Members [Echo, GraphMetadataFilesystemOperations] effs) => Int -> Eff effs ()
reportPlainLabels labels = unless (labels == 0) do
  dry <- onlyDescribesWrites
  echo . unpack $
    (if dry then "would create " else "created ") ++ counted labels "plain label"

counted :: Int -> Text -> Text
counted k what = tshow k ++ " " ++ what ++ (if k == 1 then "" else "s")

-- | The targets of the path from the node (the first two arguments), among
-- the given ones, that have no node file, if any do, each with the edges
-- that lead to it as the damage that they are ('filelessTargets'). Only
-- whether there is anything under the file's name is looked at (what is
-- there may not be usable as a node, which the command finds out when it
-- reads it): reading the targets here as well would read each of them
-- twice. (A SQLite graph has every node that a path can reach.)
withoutNodeFile ::
  (CommandEffects effs) =>
  NID ->
  Path ->
  [NID] ->
  Eff effs (Maybe (NonEmpty (NID, [Damage])))
withoutNodeFile nid p targets = do
  graphDir <- getGraphFilePath
  missing <-
    getGraphStore >>= \case
      NodeFiles -> filterM (fmap not . doesNodeExist graphDir) targets
      SQLiteStore _ -> pure []
  for (NonEmpty.nonEmpty missing) \missing' -> do
    -- the path is resolved once more for the edges that led to them; this
    -- only happens on a damaged graph
    lastEdges <-
      readingGraph $
        foldMap (fold . routeLastEdges) <$> Paths.resolveCommandQuery nid p
    pure (filelessTargets missing' (mapSet (fmap labelAsTyped) lastEdges))

-- | For each target that has no node file, the edges among the ones that
-- the path can end with that lead to it, as the damage that they are.
filelessTargets :: NonEmpty NID -> Set (Edge Text) -> NonEmpty (NID, [Damage])
filelessTargets missing lastEdges =
  missing <&> \target -> (target, mapMaybe (leadingTo target) (toList lastEdges))
  where
    -- the other node of the edge records it: that is how the path got here
    leadingTo target e
      | e.sink == target = Just (EdgeToMissingNode OutgoingRecord e)
      | e.source == target = Just (EdgeToMissingNode IncomingRecord e)
      | otherwise = Nothing

spec_targetsWithoutFile :: Spec
spec_targetsWithoutFile = do
  let n = smallNID
      -- what at fails with
      withoutFile missing = TargetsWithoutFile . filelessTargets missing
      b = Edge (n 0) "b" (n 2)
  it "names the edge that leads to a target without a file, and its file" $
    lines
      ( show $
          withoutFile
            (n 2 :| [])
            (setFromList [b, Edge (n 0) "a" (n 1)])
      )
      `shouldBe` [ "at did nothing: a target has no node file (damaged-graph)",
                   "- the edge @000000000000 -\"b\"-> @000000000002 is among"
                     <> " the outgoing edges in 000000000000.json but there is"
                     <> " no 000000000002.json",
                   "fsck lists all such damage; fix repairs it, or says why it"
                     <> " can't"
                 ]
  it "names an edge that was followed backwards by the file that records it" $
    lines
      (show (withoutFile (n 2 :| []) (singletonSet (Edge (n 2) "d" (n 1)))))
      `shouldBe` [ "at did nothing: a target has no node file (damaged-graph)",
                   "- the edge @000000000002 -\"d\"-> @000000000001 is among"
                     <> " the incoming edges in 000000000001.json but there is"
                     <> " no 000000000002.json",
                   "fsck lists all such damage; fix repairs it, or says why it"
                     <> " can't"
                 ]
  it "says which targets no edge led to" $
    lines (show (withoutFile (n 2 :| [n 3]) (singletonSet b)))
      `shouldBe` [ "at did nothing: targets have no node file (damaged-graph)",
                   "- the edge @000000000000 -\"b\"-> @000000000002 is among"
                     <> " the outgoing edges in 000000000000.json but there is"
                     <> " no 000000000002.json",
                   "- there is no 000000000003.json, the file of the target"
                     <> " @000000000003",
                   "fsck lists all such damage; fix repairs it, or says why it"
                     <> " can't"
                 ]
  it "is a refusal for the damage that it names, like that of a change" do
    -- so that a line that read past that damage doesn't warn of it as well
    let refusal = withoutFile (n 2 :| [n 3]) (singletonSet b)
        damage = singletonSet (EdgeToMissingNode OutgoingRecord b)
    damageRefusedBy refusal `shouldBe` damage
    -- as the error of a later command of a line, which says so in a note
    damageRefusedBy (refusal <> OtherError "Note: the command before…")
      `shouldBe` damage
    damageRefusedBy
      (DamagedGraph (EdgeToMissingNode OutgoingRecord b :| []) <> OtherError "Note")
      `shouldBe` damage
    damageRefusedBy (OtherError "another failure") `shouldBe` mempty

-- | What @ls@ shows
data Listing = Listing
  { nonexistent :: Set NID,
    -- | the labels on the way to each node, and the node if it exists
    targets :: [([TypedLabel], NID, Maybe (Node LabelRef PreviewAugmentation))],
    -- | the labels that are listed by their ids because their texts can't be
    -- had
    withoutText :: Set KnownLabel,
    -- | the labels with a name in conflict, as they are listed, each with the
    -- node of the name and its contents
    nameConflicts :: [(Text, NID, [QuotedContent])]
  }

-- | What @ls@ lists of a path at a node: the nodes that the path met that
-- aren't there, and the target of each route with the labels of the route, as
-- they are typed back (each once: routes that differ only in which of the
-- plain labels with a text their edges have are one), and the node with its tags and timestamps, if it is there.
-- Of the nodes that tag and date a target it reads only the few edges
-- that lead there, not their others, which can be many. Last, the labels that
-- are listed by their ids because their texts can't be had.
listingOf ::
  (LabelledReading r) =>
  -- | whether to wait for the texts of the labels that it lists
  Bool ->
  NID ->
  Path ->
  Eff r Listing
listingOf waits nid p = do
  -- preview joins its outputs like every other query
  mp <- resolvePath nid (p Simple.:/ One)
  let routes = sortOn routeOrder (concatMap selectedRoutes mp.resolutions)
      labels = [h.label | route <- routes, h <- route.hops]
      typed = typedIn labels
      listed route = (route.root, [(typed h.label, h.target) | h <- route.hops])
      withoutText = setFromList (filter lacksText labels)
  when (waits && not (null withoutText)) $ textsNotRead (Just WaitForTexts) withoutText
  let listedNodes =
        [ (map fst hops, maybe root snd (lastMay hops))
        | (root, hops) <- ordNub (map listed routes)
        ]
  nodes <- getNodesWith fetchPreview (setFromList (map snd listedNodes))
  let targets = [(transitions, n, lookup n nodes) | (transitions, n) <- listedNodes]
  let disputedNames =
        [ (tshow (typedLabel l), n)
        | l <- toList (asSet (setFromList labels)),
          OtherLabel {disputed} <- [l.augmentation],
          n <- toList disputed
        ]
  nameConflicts <- for disputedNames \(l, n) -> (l,n,) <$> getQuotedContents n
  pure
    Listing
      { nonexistent = mp.nonexistentNodes,
        targets,
        withoutText,
        nameConflicts
      }
  where
    routeOrder route = [(listingOrder h.label, h.target) | h <- route.hops]

fetchPreview :: (LabelledReading r) => Fetcher (Eff r) PreviewAugmentation
fetchPreview = fetchTags ## perNode fetchTimestamps #| perNode getStanding

-- | Have the sync engine fetch the texts of labels with these hashes, which
-- nothing waits for. Whether one runs; nothing if they can't be fetched.
wantingTexts ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  Set ByteString ->
  Eff effs (Maybe Bool)
wantingTexts hashes =
  getGraphStore >>= \case
    NodeFiles -> pure Nothing
    SQLiteStore g -> catchingDatabaseErrors (wantIfFree g hashes)

-- | How to write a line of a listing for the terminal, given the time zone and
-- the time
listingLine ::
  (Members [GetTime, IOE] effs) =>
  Eff effs ((TimeZone -> UTCTime -> PP.Doc Style) -> Text)
listingLine = do
  tz <- currentTimeZone
  now <- currentTime
  width <- maybe 80 Terminal.width <$> liftIO Terminal.size
  pure \line -> renderNodeListing width (line tz now)

-- | Run the first action on a graph of node files, and the second on a SQLite
-- graph
byStore ::
  (RawGraph :> effs) => Eff effs a -> (LogGraph -> Eff effs a) -> Eff effs a
byStore onNodeFiles onSQLite =
  getGraphStore >>= \case
    NodeFiles -> onNodeFiles
    SQLiteStore g -> onSQLite g

-- | @vi@ on a SQLite graph: the editor edits a copy of the node's data (a
-- blob, which never changes), in a file of its own, and what it saved
-- there becomes the node's data when it ends, also when it fails or is
-- interrupted (as it would be in the node's data file of a graph of node
-- files). Removing the file removes the data, unless the editor failed: then it
-- may have ended between moving the old file away and writing the new one
-- ('readingSettled' is for one that hasn't failed). That file is in a folder in
-- @unsaved/@ in ge's data directory, which goes once the editor is done with it
-- and the graph has what it holds. So whatever ends ge before that leaves the
-- edit there: a closed terminal gives it little time to wait for another writer
-- ('endingBySignal'). If the data can't be set (the sync service began to
-- maintain the graph while the editor ran, say), the error says where the file
-- is. (That the graph can be written at all is checked before the editor
-- starts, by the transaction of @vi@ that makes sure the node is there.)
--
-- What ge or a signal stops can be only the client of an editor (@code
-- --wait@), whose window stays open and can still save. And an editor that
-- fails may leave more than it saved: vim and nano put the text that wasn't
-- saved beside the file when the terminal closes. So then the folder stays.
editingCopyOfData ::
  forall effs.
  ( Members
      [ProviderList_ GraphEditing Access, RawGraph, Echo, Warn UserError, Editor, FileTypeOracle, FreshNID, GetTime, Dualizeable, IOE, Error UserError]
      effs
  ) =>
  LogGraph ->
  NID ->
  Maybe VersionName ->
  Eff effs ()
editingCopyOfData g n version = do
  -- no transaction may wait for the editor: it would keep every other
  -- writer from the database
  whenM (liftIO (inTransaction g)) $
    throwText "vi can't edit data inside of a transaction (vi-in-transaction)"
  (original, seen, contents, versions, tree, types, isLabel, place) <- readingGraph . withoutDualizing $ do
    tree <- typeTree
    original <- case version of
      Nothing -> getRawData n
      Just v -> contentOf n v >>= readContent n
    contents <- getDataContents n
    (original,,contents,,,,,)
      <$> getSeenVersions n
      <*> (if length contents > 1 then getQuotedContents n else pure [])
      <*> pure tree
      <*> typesOf tree n
      <*> holdsTextOfLabel n
      <*> placeOf tree n
  found <- case (types, original) of
    ([], Just content) -> do
      names <- readingGraph (namesOf n)
      map (fst . findType tree) . toList <$> examineContent names ((.path) <$> content)
    _ -> pure (map Right types)
  -- nothing reads the old data after the editor: the graph can be gone by then
  knownBefore <- if null types then pure mempty else examined (toList original)
  -- one can have arrived since the user listed them; 'seen' is of the same read
  when (length contents > 1) do
    now <- currentLocalTime
    echo
      . unpack
      . intercalate "\n"
      $ ("saving replaces these versions of the data of " <> tshow n <> ":")
        : listContents now versions
  mask \restore -> do
    dir <- liftIO newUnsavedFolder
    -- an editor shows text, so a type of text goes first
    let extension = fromMaybe "data" (extensionToEdit tree found)
        file = dir </> unpack (nidRepresentation n <> "." <> extension)
        removeCopy = liftIO $ removePathForcibly dir `catch` \(_ :: IOException) -> pure ()
        -- as old as no file that an editor saves, to see whether it did
        untouched = 1000000000
        isOld state = state.modified == untouched
    endedInNewline <-
      liftIO (maybe (pure False) (\content -> readingData content (L.writeFile file) >> setModificationTime file (posixSecondsToUTCTime untouched) >> endsInNewline file) original)
        `onException` removeCopy
    ownCopy <- liftIO (newIORef Nothing)
    changed <- graphFilesChanged
    let isStored = (/= changed) <$> graphFilesChanged
        saveEdit hasSucceeded = do
          -- (that of an editor that failed can come back while this waits)
          isGone <- liftIO $ not <$> doesFileExist file
          settled <- if isGone && not hasSucceeded then pure Nothing else noting stillInFolder readSettled
          when (isNothing settled && not hasSucceeded && isJust original) $ throwError filesLeft
          unless (isGone && not hasSucceeded) $ saveSettled hasSucceeded settled
          pure (fst <$> settled)
        -- the editor can still be saving, so all that follows is about one copy
        removeEditCopy = do
          readIORef ownCopy >>= traverse_ \path -> removeFile path `catch` \(_ :: IOException) -> pure ()
          writeIORef ownCopy Nothing
        reading state = do
          -- of a reading during which the file changed
          removeEditCopy
          copied <- copyOfFile file dir
          writeIORef ownCopy (either (const Nothing) (Just . (.path)) copied)
          pure (state, copied)
        readSettled =
          fromExceptionVia exceptionAsUserError (readingSettled file reading) >>= \case
            Settled saved -> pure (Just saved)
            Absent -> pure Nothing
            Unsettled ->
              throwText "the editor's file didn't stop changing within 3 seconds after the editor had ended"
        saveSettled hasSucceeded settled = do
          let saved = snd <$> settled
              isUntouched = maybe (isNothing original) (isOld . fst) settled
          notingUnless isStored (if isJust saved then editKept else notDeleted) $
            do
              given <- restore (traverse withoutAddedNewline saved)
              let isNew = (dataDigest <$> given) /= (dataDigest <$> original)
              -- composing alone is no reason to write what the user didn't save
              composed <-
                if isLabel && (isNew || not isUntouched)
                  then restore (liftIO (join <$> traverse composedText given))
                  else pure Nothing
              let edited = maybe given (Just . Left) composed
                  -- saving one of several versions chooses it, also unchanged
                  isChoice = length contents > 1 && not isUntouched
              when ((dataDigest <$> edited) /= (dataDigest <$> original) || isChoice) do
                restore (setEdited (isJust composed) edited)
                -- (the data is deleted by now, also if nobody can be told)
                when (isNothing edited && isNothing g.dryRun) $
                  warn (OtherError ("Note: the data of " <> tshow n <> " was deleted, since the editor removed its file"))
                    `catch` \(_ :: IOException) -> pure ()
              `onException` whenM ((hasSucceeded &&) <$> isStored) (removeFolder (fst <$> settled) >>= traverse_ warn)
        -- text of the type text/noeol without the newline that the editor put at its
        -- end, with which it would be another text. A file that isn't text can have
        -- a newline for its last byte that belongs to it.
        withoutAddedNewline content
          -- (the text of a label has this type without an edge)
          | (isLabel || any (hasKind tree (MimeType "text" "noeol")) types)
              && not endedInNewline
              && Just (dataDigest content) /= (dataDigest <$> original) = do
              evidence <- examineNew ((.path) <$> content)
              hasNewline <- liftIO $ readingData content (evaluate . isTextWithNewline)
              if hasNewline && maybe False ((`elem` [Bookmark, OtherText]) . (.shown)) evidence
                then liftIO $ withoutLastByte content
                else pure content
          | otherwise = pure content
        noting :: Eff effs UserError -> Eff effs a -> Eff effs a
        noting = notingUnless (pure False)
        -- what fails other than with a user error (an interrupt) is passed
        -- on, with the note printed before it. An interrupt can arrive when the
        -- edit has just been stored: then the note would be wrong.
        notingUnless :: Eff effs Bool -> Eff effs UserError -> Eff effs a -> Eff effs a
        notingUnless isDone note action = do
          let unlessDone telling = isDone >>= \done -> unless done (note >>= telling)
          result <-
            tryError @UserError action `withException` \(_ :: SomeException) -> unlessDone warn
          either (\(_, e) -> unlessDone (throwError . (e <>)) >> throwError e) pure result
        -- nobody saved anything, and the editor left nothing beside the file
        isAsGiven =
          liftIO $
            ( do
                names <- listDirectory dir
                case original of
                  Nothing -> pure (null names)
                  Just _ -> (names == [takeFileName file] &&) . any isOld <$> stateOfFile file
            )
              `catch` \(_ :: IOException) -> pure False
        -- Once the graph has the edit, given the file's state when that was read: a
        -- window can have saved again since then, and an editor can have moved its
        -- file away, or have saved under another name. What a program left beside the
        -- file doesn't count if the editor saved the file too: it can be a backup.
        removeFolder settled = do
          isRemoved <- liftIO . handle (pure . isDoesNotExistError) $ do
            removeEditCopy
            stateOfFile file >>= \case
              Nothing -> removeDirectory dir $> True
              now -> do
                names <- listDirectory dir
                let isDone = now == settled && (not (any isOld now) || names == [takeFileName file])
                when isDone $ removePathForcibly dir
                pure isDone
          hasStored <- isStored
          pure $ if isRemoved then Nothing else Just (editorLeft (isJust settled && hasStored))
        editorLeft hasStoredFile =
          OtherError $
            "Note: "
              <> ( if hasStoredFile
                     then "what vi read is stored, but the editor left something else"
                     else "the editor left something"
                 )
              <> " that is not in the graph; it is in "
              <> pack dir
              <> " (vi-files-left)"
        folderStays =
          OtherError $
            "Note: the editor's file and what is beside it stay in "
              <> pack dir
              <> "; what is saved there from now on isn't put into the graph (vi-files-left)"
        setEdited isComposed copied = do
          edited <- for copied \case
            Left bytes -> pure (Left bytes)
            Right blob -> do
              -- as the transaction would be: in a directory that has taken the
              -- place of the graph, nothing may be stored
              checkingWritable
              catchingDatabaseErrors (checkNotMoved g)
              stored <- storingFor "the data" g (filesToImport g [blob.path])
              liftIO $ either throwIO pure (headEx stored)
          known <- examined (toList edited)
          -- (a node that had data keeps the types it had)
          let firstEvidence = do
                guard (all (isNothing . (.hash)) contents)
                new <- edited
                lookup (dataDigest new) known
          editing . correctingTypes (if null types then mempty else known <> knownBefore) [(n, Nothing)] $ do
            replaceSeen edited
            when isComposed (noteComposed n)
            traverse_ (givingType n) firstEvidence
        -- what another device wrote since then stays, in conflict with it
        replaceSeen edited = do
          writeDataOver n seen edited
          traverse_ (warnOfNoLabelText n) edited
          now <- getDataContents n
          let others = filter ((/= (dataDigest <$> edited)) . (.hash)) now
          unless (null others) . warnText $
            "the data of "
              <> tshow n
              <> " changed on "
              <> intercalate " and " (ordNub (map (.device) others))
              <> " while you edited it; it is now in conflict between "
              <> tshow (length now)
              <> " versions"
          (survivors, isLinked) <- withoutDualizing (placeOf tree n)
          let (survivorsBefore, wasLinked) = place
              isUnlinked = wasLinked && not isLinked && null survivors
          when (isJust edited && null survivorsBefore && not (null survivors)) $
            warnText ("while you edited it, " <> unfinishedMerge n survivors)
          when (isJust edited && isUnlinked) . warnText $
            "while you edited "
              <> tshow n
              <> ", it was deleted or the last edge to it was removed; what you saved"
              <> " is its data, but nothing leads to it; "
              <> geCommand ("mk " <> tshow nilNID <> "/edited/" <> tshow n)
              <> " links it to the origin"
        filesLeft =
          OtherError $
            "Note: the data of "
              <> tshow n
              <> " was not deleted, although the editor's file is gone; what the editor left is in "
              <> pack dir
              <> " (vi-files-left)"
        stillInFolder = do
          isThere <- liftIO (doesFileExist file)
          if isThere then editKept else pure folderStays
        notDeleted = do
          remaining <- removeFolder Nothing
          let note =
                OtherError $
                  "Note: the data of "
                    <> tshow n
                    <> " was not deleted, although the editor removed its file"
          pure $ maybe note (note <>) remaining
        editKept = do
          -- (the editor can have moved it away since it was read)
          isThere <- liftIO (doesFileExist file)
          pure . OtherError $
            "Note: what the editor saved was not made the data of "
              <> tshow n
              <> "; it is kept in "
              <> pack (if isThere then file else dir)
              <> " (vi-edit-kept)"
    -- However the editor ends, what it saved is stored next. An interrupt
    -- finds that either not begun, in the editor, or in 'saveEdit', which can
    -- take long and leaves the edit in its file then.
    ended <- withRunInIO \run -> E.try (run (restore (invokeEditor [file])))
    asGiven <- isAsGiven
    saved <-
      first snd
        <$> tryError @UserError (saveEdit (either (const False) isNothing ended) `finally` liftIO removeEditCopy)
    case ended of
      Left (interrupt :: SomeException) -> do
        warn (either id (const folderStays) saved)
        liftIO (E.throwIO interrupt)
      Right (Just failure)
        | Left e <- saved -> throwError (OtherError failure.message <> e)
        | asGiven && not failure.bySignal -> removeCopy >> throwError (failedAfterSaving failure)
        | otherwise -> throwError (failedAfterSaving failure <> folderStays)
      Right Nothing -> either throwError (removeFolder >=> traverse_ throwError) saved

-- | Whether a file's last byte is a newline
endsInNewline :: FilePath -> IO Bool
endsInNewline file = withBinaryFile file ReadMode \h ->
  hFileSize h >>= \case
    0 -> pure False
    size -> (== "\n") <$> (hSeek h AbsoluteSeek (size - 1) >> B.hGet h 1)

-- | A new folder for what an editor saves, in ge's data directory
newUnsavedFolder :: IO FilePath
newUnsavedFolder = do
  unsaved <- (</> "unsaved") <$> getUserDataDir "ge"
  createDirectoryIfMissing True unsaved
  -- (the error doesn't say where)
  modifyIOError (`ioeSetFileName` unsaved) $ mkdtemp (unsaved </> "vi-")

-- | The nodes that the node was merged into, and whether an edge leads to it, not
-- counting those from its types, which list every file
placeOf :: (LabelledReading r) => TypeTree -> NID -> Eff r ([NID], Bool)
placeOf tree n = do
  types <- typesOf tree n
  (,)
    <$> getRedirects n
    <*> (any ((`notElem` types) . (.node)) <$> edgesOn In n Nothing)

-- | What is said of a stub that has reappeared, given where its redirects lead
unfinishedMerge :: NID -> [NID] -> Text
unfinishedMerge stub survivors =
  tshow stub
    ++ " was merged into "
    ++ intercalate " and " (map tshow survivors)
    ++ " and has new changes; mg "
    ++ tshow stub
    ++ " "
    ++ intercalate " or " (map tshow survivors)
    ++ " finishes the merge"

-- | Whether the node's data is the text of a label, which is stored composed
storesLabelText ::
  (LabelledReading effs, Members [Dualizeable, IOE] effs) => NID -> Eff effs Bool
storesLabelText n = labelsAreNodes <&&> withoutDualizing (holdsTextOfLabel n)

-- | Say that the bytes stored aren't those that the user gave
noteComposed :: (Warn UserError :> effs) => NID -> Eff effs ()
noteComposed n =
  warnText $
    "Note: the data of "
      <> tshow n
      <> " is the text of a label, so it was stored composed (Unicode NFC), as typed"
      <> " text is (label-text-composed)"

-- | The text of a label composed, if it isn't yet. This holds all of it.
composedText :: Either ByteString FileData -> IO (Maybe ByteString)
composedText content = readingData content \pieces -> do
  let given = toStrict pieces
      composed = composeLabelText given
  evaluate $ justIfTrue (composed /= given) composed

-- | One of the contents of the first node, composed, if it is to become the text of
-- a label, the second node, and isn't composed yet. A content that isn't on this
-- device, or is longer than what labels are shown by, isn't read for this.
composedCopy ::
  (LabelledReading effs, Members [Dualizeable, IOE, Error UserError] effs) =>
  NID -> Maybe ByteString -> NID -> Eff effs (Maybe ByteString)
composedCopy source digest target =
  storesLabelText target >>= \case
    False -> pure Nothing
    True -> do
      contents <- getDataContents source
      let isShort c = c.hash == digest && fromIntegral c.size <= longestShownText
          -- the size that a version names can be wrong
          isHeld = (<= longestShownText) . either (fromIntegral . length) (.size)
      content <-
        if isJust digest && any isShort contents
          then either (const Nothing) id <$> tryError @UserError (readContent source digest)
          else pure Nothing
      liftIO $ join <$> traverse composedText (content >>= \c -> justIfTrue (isHeld c) c)

-- | 'composedCopy' of the data of a node that isn't in conflict
composedCopyOfData ::
  (LabelledReading effs, Members [Dualizeable, IOE, Error UserError] effs) =>
  NID -> NID -> Eff effs (Maybe ByteString)
composedCopyOfData source target =
  getDataContents source >>= \case
    [c] -> composedCopy source c.hash target
    _ -> pure Nothing

writeComposed ::
  (Members [GraphDataEditing, Warn UserError] effs) => NID -> ByteString -> Eff effs ()
writeComposed n composed = writeRawData n composed >> noteComposed n

-- | 'copyRawData', composing the text of a label
copyData ::
  ( LabelledReading effs,
    Members [GraphDataEditing, Dualizeable, IOE, Error UserError, Warn UserError] effs
  ) =>
  NID -> NID -> Eff effs ()
copyData source target =
  composedCopyOfData source target
    >>= maybe (copyRawData source target) (writeComposed target)

-- | 'copyContent', composing the text of a label
copyVersion ::
  ( LabelledReading effs,
    Members [GraphDataEditing, Dualizeable, IOE, Error UserError, Warn UserError] effs
  ) =>
  NID -> Maybe ByteString -> NID -> Eff effs ()
copyVersion source digest target =
  composedCopy source digest target
    >>= maybe (copyContent source digest target) (writeComposed target)

-- | 'swapRawData', composing the texts of labels
swapData ::
  ( LabelledReading effs,
    Members [GraphDataEditing, Dualizeable, IOE, Error UserError, Warn UserError] effs
  ) =>
  NID -> NID -> Eff effs ()
swapData a b =
  ((,) <$> composedCopyOfData b a <*> composedCopyOfData a b) >>= \case
    (Nothing, Nothing) -> swapRawData a b
    (Just forA, Nothing) -> copyRawData a b >> writeComposed a forA
    (Nothing, Just forB) -> copyRawData b a >> writeComposed b forB
    (Just forA, Just forB) -> writeComposed a forA >> writeComposed b forB

-- | Say so if the user has given a label this data for its text, and no typed text
-- finds the label by it
warnOfNoLabelText ::
  (LabelledReading effs, Members [Dualizeable, IOE, Warn UserError] effs) =>
  NID -> Either ByteString FileData -> Eff effs ()
warnOfNoLabelText n content =
  whenM (storesLabelText n) do
    -- (this holds all of the text, which 'whyNoLabelText' normalizes)
    problem <- liftIO $ readingData content (evaluate . whyNoLabelText . toStrict)
    for_ problem \why ->
      warnText $
        "warning: the data of "
          <> tshow n
          <> " was stored as it is, but it is the text of a label, and "
          <> why
          <> ", so no typed text finds the label by it, and lists may show the label's id"
          <> " instead; "
          <> commandAt n "vi"
          <> " edits it again (label-not-text)"

-- | The current node's data, or a version of it, to show it. A deletion can't
-- be shown.
dataToShow ::
  (CommandEffects effs) => Maybe VersionName -> Eff effs (Maybe (Either ByteString FileData))
dataToShow version = do
  n <- currentLocation
  sayingUnreadable . readingGraph $ do
    subsumeUserError @Missing (checkNodeThere @LabelRef n)
    case version of
      Nothing -> getRawData n
      Just v ->
        contentOf n v >>= \case
          Nothing ->
            throwText $
              "^deleted is the version of "
                <> tshow n
                <> " that has no data, so there is nothing to show"
                <> " (deleted-version)"
          digest -> readContent n digest
  where
    -- nothing is written that this could harm, so at goes on to the other nodes
    sayingUnreadable reading =
      reading `catchError` \_ -> \case
        e@UnreadableNodeData {} -> warnText ("warning: " <> tshow e) $> Nothing
        e -> throwError e

-- | What a command that sets the data of the current node knows of its types: the
-- contents that it has now, for 'examined'. Nothing if it has no types.
contentsToCompare :: (CommandEffects effs) => NID -> Eff effs (Maybe Contents)
contentsToCompare nid =
  readingGraph
    . withoutDualizing
    $ groupsOf nid
      >>= \case
        [] -> pure Nothing
        _ -> Just <$> contentsHere nid

-- | What @check-types@ counts
data TypeCheck = Misfit | DataAbsent | InConflict
  deriving stock (Eq)

-- | Contents by their hashes
type Contents = Map ByteString (ContentHere (Either ByteString FileData))

-- | The contents of the one node that the path of @sd@ or @swd@ reaches, read
-- before its transaction, which may not read blobs. Nothing is known of them if
-- the path has a URL that is yet to be imported, unless it is that URL. Fails if
-- one can't be read.
contentsAtPath ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs
  ) =>
  ParsedPath ->
  Eff effs Contents
contentsAtPath p0 =
  getGraphStore >>= \case
    NodeFiles -> pure mempty
    SQLiteStore _ -> do
      fetched <- fetchedForImport p0
      case p0 of
        Directive _ (HttpResource uri)
          | Just new <- lookup uri fetched ->
              pure (singletonMap new.digest (Here new.content))
        _
          | not (null fetched) -> pure mempty
          | otherwise -> do
              nid <- currentLocation
              readingGraph do
                p <- expandForOne p0
                -- (the command refuses any other number)
                toList <$> targetsForOne nid p >>= \case
                  [n] -> readableContents n
                  _ -> pure mempty

readableContents :: (Members [Labels, Error UserError] effs) => NID -> Eff effs Contents
readableContents n = do
  contents <- contentsHere n
  headMay [e | NotReadable e <- toList contents] & traverse_ throwError
  pure contents

-- | The hash of the version of the node's data that the user named, or none if
-- that is the deletion
contentOf ::
  (Members [Labels, GraphDataEditing, Error UserError, GetTime] effs) =>
  NID ->
  VersionName ->
  Eff effs (Maybe ByteString)
contentOf n version =
  labelsAreNodes >>= \case
    True -> do
      contents <- getDataContents n
      now <- currentLocalTime
      either (\refused -> getQuotedContents n >>= throwError . refused) (pure . (.hash)) $
        contentNamed now n contents version
    False -> do
      size <- getRawDataSize n
      if version == DeletedVersion && isNothing size
        then pure Nothing
        else throwText noVersions

noVersions :: Text
noVersions =
  "a graph of node files keeps no versions of a node's data"
    <> " (no-versions-on-node-files)"

-- | Run what sets the node's data, and if that was in conflict, say which
-- contents it replaced: one may have arrived since the user last looked
tellingReplaced ::
  (Members [Labels, Echo, GetTime] effs) => NID -> Eff effs a -> Eff effs a
tellingReplaced n action = do
  before <- getDataContents n
  result <- action
  after <- getDataContents n
  now <- currentLocalTime
  when (length before > 1) $
    for_ (filter ((`notElem` map (.hash) after) . (.hash)) before) \c ->
      echo . unpack $ "replaced " <> describeContent now before c
  pure result

-- | For @#t@: the first by id of the nodes that are the tag @t@, if there are
-- several. In a graph whose labels are nodes they are read as one tag, so none
-- has to be chosen (docs/storage-sync-next/labels-and-system-nodes.md, Tags).
firstTagNode :: (Paths.PathReading effs) => Path -> Eff effs Path
firstTagNode p = case p of
  Simple.Absolute root Simple.:/ Simple.Literal _ | root == tagsNID -> do
    isOneTag <- labelsAreNodes
    tags <- if isOneTag then Paths.queryTargets root p else pure mempty
    pure case toList tags of
      tag : _ : _ -> p Simple.:/ Simple.Absolute tag
      _ -> p
  _ -> pure p

-- | Give each content of the node's data but one a node of its own, with copies
-- of the node's edges. The node keeps the one that is named, or else the oldest
-- that is no deletion. Data that is not in conflict is copied to one new node.
splitNode ::
  (Members [GraphMetadataEditing, Labels, GraphDataEditing, FreshNID, Echo, GetTime, Dualizeable, IOE, Error UserError, Warn UserError] effs) =>
  NID ->
  Maybe VersionName ->
  Eff effs ()
splitNode n version = do
  unlessM labelsAreNodes $ throwText noVersions
  whenM (maybe False (isPlain . Label n) . lookup n <$> getLabelInfos (singletonSet n)) . throwText $
    tshow n
      <> " is a plain label, which its text makes one, so it can't be split;"
      <> " choose one text with sd, and give edges another one with rn"
      <> " (split-plain-label)"
  contents <- getDataContents n
  named <- traverse (contentOf n) version
  now <- currentLocalTime
  let written = [c | c <- contents, isJust c.hash]
      described = describeContent now contents
      kept = fromMaybe (listToMaybe written >>= (.hash)) named
  when (named == Just Nothing) . throwText $
    "a node can't keep the version that has no data; to delete the data, write "
      <> commandAt n "sd ^deleted"
      <> " (deleted-version)"
  if length contents > 1
    then do
      when (length written == 1) . throwText $
        "only one of the versions has data, so there is nothing to split"
          <> " (nothing-to-split); keep it with "
          <> commandAt n ("sd " <> foldMap (versionName contents) (take 1 written))
          <> ", or delete it with "
          <> commandAt n "sd ^deleted"
      others <- for (filter ((/= kept) . (.hash)) written) \c -> do
        new <- copyOfNode
        copyVersion n c.hash new
        pure (tshow new <> " has " <> described c)
      copyVersion n kept n
      for_ (filter ((== kept) . (.hash)) written) \c ->
        echo . unpack $ tshow n <> " keeps " <> described c
      traverse_ (echo . unpack) others
    else do
      new <- copyOfNode
      for_ written \c -> copyVersion n c.hash new
      echo . unpack $ tshow new <> " is a copy of " <> tshow n
  where
    copyOfNode = do
      new <- freshNID
      touchNode @LabelRef new
      edges <- maybe mempty nodeEdges <$> getNodeMetadata @LabelRef n
      dual <- get @IsDual
      let moved x = if x == n then new else x
          isIndexEntry e = (ifDualized dual dualizeEdge e).source == labelsNID
      -- a copied redirect would lead an id to two nodes, and a copied entry of
      -- the index would make its key ambiguous
      for_ edges \e ->
        unless (e.transition.nid == mergedIntoNID || isIndexEntry e) $
          insertEdge (Edge (moved e.source) e.transition (moved e.sink))
      pure new

-- | Whether this is text that ends in a newline: UTF-8 without U+0000. In other
-- text, that byte can be half of a character.
isTextWithNewline :: LByteString -> Bool
isTextWithNewline = go startUtf8State False . L.toChunks
  where
    go !state !hasNewline = \case
      [] -> hasNewline && state == startUtf8State
      piece : later
        | 0 `notElem` piece,
          Just state' <- snd (validateUtf8More state piece) ->
            go state' (B.last piece == newline) later
        | otherwise -> False
    newline = 10

spec_isTextWithNewline :: Spec
spec_isTextWithNewline =
  it "says whether UTF-8 without U+0000 ends in a newline, however it is read" do
    for_ [("a\n", True), ("\n", True), ("\195\169\n", True), ("a", False), ("", False)] says
    for_ ["\255\n", "\195\n", "\0a\0\n", "\n\195"] \other -> says (other, False)
  where
    says (bytes :: ByteString, expected) =
      for_ [[bytes | not (null bytes)], map B.singleton (B.unpack bytes)] \pieces ->
        isTextWithNewline (L.fromChunks pieces) `shouldBe` expected

-- | Whether an error is how @fsck@ or @fix@ says that it found or left
-- damage. They fail for the exit code, having done all they do.
isDamageReport :: UserError -> Bool
isDamageReport = \case
  DamageFound _ -> True
  SQLiteCheckFailed _ _ -> True
  DamageNotRepaired _ -> True
  _ -> False

-- | What @fix@ says of a SQLite graph
nothingToFix :: String
nothingToFix =
  "fix repairs nothing here: the graph is stored in SQLite, and fix is for damage between node"
    <> " files. fsck checks the graph, and says what helps if it is damaged"

-- | @rn@, or @cl@ if the first argument is false
relabel ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs
  ) =>
  Bool ->
  DestinationParents ->
  ParsedPath ->
  ParsedPath ->
  Eff effs ()
relabel removeOriginal parents p0 q0 = do
  p <- expandForOne p0
  q <- case parents of
    OneParent -> Paths.UnderOne <$> expandForOne q0
    AllParents -> Paths.UnderAll <$> expandDirectives q0
  nid <- currentLocation
  editing (Paths.relabelPath removeOriginal nid p q)

runCommand' ::
  ( CommandEffects effs,
    Members [State ImportedUrls, State EmptyTargets, State ShownWarnings] effs
  ) =>
  -- | open the graph (see 'interpretCommand')
  (Opening -> Eff effs ()) ->
  Command ->
  Eff effs ()
runCommand' open = \case
  ChangeNode p0 -> do
    p <- expandDirectives p0
    nid <- currentLocation
    let err = singleErr "cd"
    nid' <- readingGraph do
      target <- the' err =<< Paths.queryTargets nid p
      -- every later command would start from a node that isn't there; an
      -- edge can only lead to one in a damaged graph
      subsumeUserError @Missing (checkNodeThere @LabelRef target)
      standing <- getStanding target
      when (standing.contents > 0) . warnText $
        "the data of "
          ++ tshow target
          ++ " is in conflict between "
          ++ tshow standing.contents
          ++ " versions; vi lists them"
      when standing.isReappeared $
        warnText . unfinishedMerge target =<< getRedirects target
      pure target
    changeLocation nid'
  NodeId -> currentLocation >>= echo . show
  Dualize -> dualize
  Make maxRepairs p0 -> do
    (typed, p) <- expandTyped (Built "mk") p0
    nid <- currentLocation
    prompt <- gets @History (view #now)
    (made, labels) <- editing do
      made <- Paths.constructPath maxRepairs prompt nid (asTyped typed) p
      subsumeUserError @Missing (tagNodesWithTime made.nodes)
      (made,) <$> createdPlainLabels
    reportConstructed made
    reportPlainLabels labels
  Merge large args -> do
    areNodes <- readingGraph labelsAreNodes
    survivor <- if areNodes then mergeIntoStubs large args else mergeInNodeFiles args
    changeLocation survivor
  Remove mode p0 -> do
    p <- expandDirectives p0
    nid <- currentLocation
    editing do
      selected <- case mode of
        DeleteSelected -> Paths.removeSelectedEdges nid p
        ListDeletions -> do
          edges <- Paths.edgesToRemove nid p
          edges <$ traverse_ (echo . wouldDeleteEdge) edges
      when (null selected) $ noticeNoMatch "the path of rm" p0 nid
  RemoveNode mode p0 -> do
    -- the id of a stub deletes the stub
    p <- case bareIds p0 of
      Just ns -> pure (foldr (Simple.Union Relational . Simple.Absolute) Simple.Zero ns)
      Nothing -> expandDirectives p0
    nid <- currentLocation
    editing do
      nids <- Paths.queryTargets nid p
      -- like mg, which never merges one away; nothing is deleted then
      unless (null (systemNodesAmong (toList nids))) . throwError $
        systemNodeError
          "rmnf cannot delete a system node"
          "stay in the graph"
          ( "the path of rmnf ("
              ++ tshow p0
              ++ ") resolves to "
              ++ intercalate ", " (map tshow (systemNodesAmong (toList nids)))
          )
      case mode of
        DeleteSelected -> for_ nids \n -> do
          notes <- notesOfDeletion nids n
          deleteNode @LabelRef n
          traverse_ (echo . unpack) notes
        ListDeletions -> do
          -- a node's edges go with it; one between two deleted nodes, or
          -- from a node to itself, is listed once
          nodes <-
            catMaybes <$> traverse (getNodeMetadata >=> knowingLabels) (toList nids)
          for_ nids \n -> echo ("would delete node " <> show n)
          -- the edges that it labels go too
          labelled <- foldMap toList <$> traverse getLabelUses (toList nids)
          infos <- fetchAll fetchLabelInfo (setFromList (map (.transition.nid) labelled))
          let uses = [Label e.transition.nid info <$ e | e <- labelled, Just info <- [lookup e.transition.nid infos]]
          traverse_ (echo . wouldDeleteEdge) . setToList @(Set (Edge KnownLabel)) $
            foldMap nodeEdges nodes <> setFromList uses
  Tag maxRepairs p0 q0 -> do
    (typed, p) <- expandTyped (Built "tag") p0
    q <- expandForOne q0
    nid <- currentLocation
    prompt <- gets @History (view #now)
    target <- readingGraph (targetOf "the last argument of tag" nid q)
    -- an edge to a node that has no file is not written: the damage that
    -- leads to it is what refuses the change
    missing <- withoutNodeFile nid (expandedPath q) [target]
    for_ (NonEmpty.nonEmpty (foldMap (concatMap snd) missing)) $
      throwError . DamagedGraph
    labels <- editing do
      tag <- firstTagNode p
      made <- Paths.constructTag maxRepairs prompt nid (asTyped typed) tag target
      -- the target and the created nodes share one timestamp, if anything
      -- was created
      when (made.edges > 0) . subsumeUserError @Missing $
        tagNodesWithTime (insertSet target made.nodes)
      createdPlainLabels
    reportPlainLabels labels
  Text t s -> do
    nid <- currentLocation
    let bytes = encodeUtf8 s
    evidence <- examineNew (Left bytes)
    -- text always adds a fresh data node, even if the label already exists
    editing do
      label <- Paths.labelFromTyped nid t
      vNid <-
        (subsumeUserError @Missing . taggingFreshNodesWithTime)
          (transitionsFreshVia nid label)
      isLabel <- storesLabelText vNid
      let stored = if isLabel then composeLabelText bytes else bytes
      writeRawData vNid stored
      when (stored /= bytes) (noteComposed vNid)
      warnOfNoLabelText vNid (Left stored)
      traverse_ (givingType vNid) evidence
  Describe d -> runCommand' open (Text (ById Nothing descriptionLabelNID) d)
  At p0 c -> do
    p <- expandDirectives p0
    nid <- currentLocation
    locations <- readingGraph (Paths.queryTargets nid p)
    -- a command run at a node that has no file would mostly do nothing and
    -- say nothing
    traverse_ (throwError . TargetsWithoutFile)
      =<< withoutNodeFile nid p (toList locations)
    -- c's directives are expanded per target, relative to that target,
    -- and each target starts from the same history; at leaves the history
    -- (and so the location) as it found it
    history <- get @History
    let alreadyRan done =
          "Note: at had already run the command at "
            ++ intercalate ", " (map tshow done)
            ++ "; what it did there stays."
    -- The targets that the command was started at, the last one first,
    -- each with the number of files of the graph that had been changed when
    -- it was.
    started <- newIORef []
    start <- graphFilesChanged
    let -- An interrupt is no error, and it can stop the command at a target
        -- where it has written already: the note names every target at
        -- which something was written, that one too. (What a target
        -- changed is what was changed until the next one was started.)
        changedWhenInterrupted = do
          now <- graphFilesChanged
          _ <- untoldGraphChanges start
          -- a target that an at in the command has named already is not
          -- named again: the changes up to this count are not named
          unnamedUpTo <- (start +) <$> unnamedAtTargetChanges start
          starts <- readIORef started
          let changedAt =
                [ nid'
                | ((nid', since), upTo) <- zip starts (now : map snd starts),
                  min upTo unnamedUpTo > since
                ]
          pure
            [ "Note: at had already changed the graph at "
                ++ intercalate ", " (map tshow (reverse changedAt))
                ++ "; what it did there stays."
            | not (null changedAt)
            ]
    notingWhatInterruptLeaves changedWhenInterrupted $
      forM_ (zip (inits (toList locations)) (toList locations)) $ \(done, nid') -> do
        since <- graphFilesChanged
        modifyIORef started ((nid', since) :)
        -- also when the command is interrupted: the REPL goes on where it
        -- was
        result <-
          tryError @UserError (local @NID (const nid') (runCommand open c))
            `finally` put history
        case result of
          Right () -> pure ()
          -- each target is a change of its own: what was done at the targets
          -- before it stays, and what failed here was not written, unless
          -- its error says what of it was (a change that could be written
          -- only in part, data that could not be changed)
          Left (_, e)
            | null done -> throwError e
            | otherwise -> throwError (e <> OtherError (alreadyRan done))
  Dedup t -> do
    nid <- currentLocation
    editing do
      edges <- Paths.edgesToRemove nid (Literal (ByText t))
      let ambiguities = setFromList (map (.sink) edges) :: Set NID
      -- with one target there is nothing to tell apart, and nothing
      -- changes: an edge that stays is never removed and added again
      when (length ambiguities >= 2) do
        renamed <-
          for (zip (toList ambiguities) [1 :: Int ..]) \(a, i) ->
            plainLabelFor (t <> tshow i) <&> \label -> Edge nid label a
        for_ edges (deleteEdge . fmap withoutInfo)
        -- also those that are there, as for any edge that a command moves
        traverse_ insertEdge renamed
  Cat version -> do
    content <- dataToShow version
    -- unchanged, so not as a line; once the transaction has ended
    for_ content \c -> liftIO (readingData c (L.hPut stdout) >> hFlush stdout)
  ShowImage version -> do
    n <- currentLocation
    shown <- dataToShow version
    for_ shown \content -> do
      evidence <- examineContent [] ((.path) <$> content)
      for_ (evidence <&> fst . findType emptyTree) \found ->
        unless (either ((== "image") . (.type')) (const False) found) . throwText $
          "the data of "
            <> tshow n
            <> " is "
            <> either tshow tshow found
            <> ", which si can't show as an image (not-an-image)"
      withRunInIO \run ->
        readingData content (run . subsumeUserError @Missing . displayImage)
  -- it probably would make sense to factor these commands out into separate
  -- layers of commands that can be handled at different levels
  Import fp -> do
    -- refused before it reads a file, if its transaction would be
    checkingWritable
    guardDangerousDualizedOperation
    -- the path as the user writes it, with a ~ for the home directory
    expanded <- subsumeUserError @IOError (expandHome (untry homeDirectory) fp)
    fp' <- subsumeUserError @IOError . untry $ canonicalizePath expanded
    tree <- readImport fp'
    editing . subsumeUserError @Missing . withTypeTree $ addDirectories tree nilNID
    changeLocation nilNID
  Debug -> do
    echo "current node:"
    currentLocation
      >>= ( \nid ->
              readingGraph . subsumeUserError @Missing $
                getNodeSem @LabelRef nid >>= labelsWith fetchLabelInfo
          )
      >>= echo
        . unpack
        . nshowWith (\x -> x {showAugmentation = Nothing})
        . mapLabels labelAsTyped
    echo "history:"
    get @History >>= echo . show
  ListUnreached tagged -> do
    listed <- readingGraph do
      unlessM labelsAreNodes . throwText $
        "gc can't list the unreached nodes of a graph of node files"
          <> " (gc-on-node-files)"
      unreached <- getUnreached
      let headed =
            [ (heading <> state, chosen)
            | (ledToBy, heading) <-
                [ (NoSystemNode, "nothing leads to"),
                  (AnotherSystemNode, "only types, import URLs and the like lead to")
                ]
                  <> [(ATag, "only tags, or tags and the like, lead to") | tagged == ListTagged],
              (isDeleted, state) <- [(False, ""), (True, ", deleted or merged but still in use")],
              let chosen = [u.node | u <- unreached, u.ledToBy == ledToBy, u.isDeleted == isDeleted],
              not (null chosen)
            ]
      nodes <- getNodesWith fetchPreview (setFromList (concatMap snd headed))
      pure [(heading, mapMaybe (`lookup` nodes) chosen) | (heading, chosen) <- headed]
    listing <- listingLine
    when (null listed) $ say "no nodes to list"
    for_ listed \(heading, chosen) -> do
      say $ tshow (length chosen) <> (if length chosen == 1 then " node" else " nodes") <> " that " <> heading <> ":"
      for_ chosen \n -> say . listing $ \tz now -> "  " <> docNodeListing ModificationTime tz now [] n
  CheckTypes -> do
    (tree, files) <- readingGraph . withoutDualizing $ do
      unlessM labelsAreNodes
        . throwText
        $ "check-types can't check a graph of node files, since nothing writes types there"
          <> " (check-types-on-node-files)"
      tree <- typeTree
      (tree,) <$> typedFiles tree
    checked <- for files \(n, types) -> do
      -- each in a transaction of its own, so that none is held for long
      read' <- tryError @UserError . readingGraph $ do
        standing <- getStanding n
        if standing.contents > 0 then pure Nothing else Just . toList <$> contentsHere n
      case read' of
        Right Nothing -> pure (Just InConflict)
        Right (Just [NotHere]) -> pure (Just DataAbsent)
        Right (Just [Here content]) -> do
          misfit <-
            (>>= misfitTypes tree n types) . join . headMay
              <$> examineContents [([], (.path) <$> content)]
          traverse_ (traverse_ (echo . unpack) . describeMisfit tree) misfit
          pure (misfit $> Misfit)
        -- these don't stop the check of the others
        Right (Just [Damaged e]) -> warn e $> Nothing
        Right (Just [NotReadable e]) -> warn e $> Nothing
        Left (_, e) -> warn e $> Nothing
        Right _ -> pure Nothing
    let count result singular plural =
          let k = length (filter (== Just result) checked)
           in echo . unpack $ tshow k <> " " <> if k == 1 then singular else plural
    count Misfit "file has a type that its data contradicts" "files have types that their data contradicts"
    count DataAbsent "file couldn't be checked: its data isn't on this device" "files couldn't be checked: their data isn't on this device"
    count InConflict "file couldn't be checked: its data is in conflict" "files couldn't be checked: their data is in conflict"
  Check -> byStore fsck \g -> do
    checked <- withRunInIO \run ->
      try (checkSQLiteGraph (run . echo . unpack) g.databaseFile g.directory)
    either (throwError @UserError) pure checked
  Fix mode scope -> flip byStore (const (echo nothingToFix)) do
    result <- tryError @UserError (fix mode scope)
    -- Neither the node files that a command which fix is part of read
    -- before it nor the damage that it read past are as it read them: what
    -- fix didn't repair is found again by a later step that reads its files.
    startDecisionAfresh
    open OpenAgain
    either (throwError . snd) pure result
  Move p0 q0 -> do
    p <- expandDirectives p0
    q <- expandForOne q0
    nid <- currentLocation
    editing do
      target <- targetOf "the last argument of mv" nid q
      selected <- Paths.moveSelectedEdges nid target p
      when (null selected) $ noticeNoMatch "the first argument of mv" p0 nid
  Rename parents p q -> relabel True parents p q
  Copy p0 q0 -> do
    p <- expandDirectives p0
    q <- expandForOne q0
    nid <- currentLocation
    editing do
      target <- targetOf "the last argument of cp" nid q
      selected <- Paths.copySelectedEdges nid target p
      when (null selected) $ noticeNoMatch "the first argument of cp" p0 nid
  Alias parents p q -> relabel False parents p q
  Edit version -> do
    n <- subsumeUserError @Missing currentLocation
    -- The editor writes the data file itself, but this is a change of the
    -- node's data like any other: it is refused, before the editor starts,
    -- if the graph is damaged where the node is read, and if the node has no
    -- file (it was deleted while it was the current node): the data would
    -- belong to no node.
    editing do
      _ <- subsumeUserError @Missing (getNodeSem @LabelRef n)
      editingDataOutside n
      traverse_ (contentOf n) version
    getGraphStore >>= \case
      NodeFiles -> do
        path <- getGraphFilePath
        writes <- getGraphWrites
        -- counted as a change when the editor has changed the file, which
        -- an interrupted line then says, as for any other change
        let file = legacyNodeDataFile path n
        failure <- changingGraphFileOutside writes file (invokeEditor [file])
        -- another program can have removed the node meanwhile, and what fsck
        -- reads are the nodes: it doesn't see data without one
        whenM (liftIO (doesFileExist file) <&&> (not <$> doesNodeExist path n)) do
          kept <- liftIO do
            folder <- newUnsavedFolder
            let kept = folder </> takeFileName file
            copyFile file kept
            removeFile file
            pure kept
          throwText $
            tshow n
              <> " was deleted or merged into another node while you edited it, so what"
              <> " the editor saved is not its data; it is kept in "
              <> pack kept
              <> " (vi-edit-kept)"
        traverse_ (throwError . failedAfterSaving) failure
      SQLiteStore g -> editingCopyOfData g n version
  SetData source -> do
    nid <- currentLocation
    -- before the contents are read
    checkingWritable
    old <- contentsToCompare nid
    let knowing new = maybe (pure mempty) (examined . mapMaybe ifHere . toList . (<> new)) old
    case source of
      VersionOfData version -> do
        known <- knowing mempty
        editing . correctingTypes known [(nid, Nothing)] . tellingReplaced nid $ do
          _ <- subsumeUserError @Missing (getNodeSem @LabelRef nid)
          case version of
            DeletedVersion -> deleteRawData nid
            VersionPrefix _ -> do
              content <- contentOf nid version
              copyVersion nid content nid
      DataOfNode p0 -> do
        known <- knowing =<< contentsAtPath p0
        inOneOperation (urlsIn p0) do
          p <- expandForOne p0
          editing do
            _ <- subsumeUserError @Missing (getNodeSem @LabelRef nid)
            other <- targetOf "set-data" nid p
            -- the size, not the data, which may not be on this device
            size <- getRawDataSize other
            when (isNothing size) . throwError . OtherError $
              "set-data: "
                ++ tshow other
                -- the path too, unless it is that id
                ++ (if tshow p0 == tshow other then "" else " (" ++ tshow p0 ++ ")")
                ++ " has no data to copy\n"
                ++ "to remove the data of "
                ++ tshow nid
                ++ ", write "
                ++ commandAt nid "set-data ^deleted"
            when (other /= nid) $
              correctingTypes known [(nid, Just other)] (tellingReplaced nid (copyData other nid))
  SwapData p0 -> do
    nid <- currentLocation
    checkingWritable
    own <- readingGraph (readableContents nid)
    others <- contentsAtPath p0
    known <- examined (mapMaybe ifHere (toList (own <> others)))
    inOneOperation (urlsIn p0) do
      p <- expandForOne p0
      editing do
        _ <- subsumeUserError @Missing (getNodeSem @LabelRef nid)
        other <- targetOf "swap-data" nid p
        when (other /= nid) $
          correctingTypes known [(nid, Just other), (other, Just nid)] (swapData nid other)
  Split version -> do
    nid <- currentLocation
    editing do
      _ <- subsumeUserError @Missing (getNodeSem @LabelRef nid)
      splitNode nid version
  Back n -> do
    history <- get @History
    let (_, history') = backInTime n history
    -- technically this could lead to being on an invalid node that is already
    -- deleted. we don't make an effort to change the past when things are
    -- deleted in the future right now
    -- we don't need to use changeLocation here because setting the history
    -- already modifies the location and if we set the location we would end up
    -- adding duplicates to the history
    goInHistory history'
      >>= traverse_ (throwText . (<> "; back ends its line there (merged-away)"))
  Seq ps -> do
    -- fsck and fix fail when they find or leave damage, which is for the
    -- exit code: it doesn't stop the line (fsck ; fix must reach fix), and
    -- is kept for the end of it
    reports <- newIORef []
    let alreadyRan before =
          "Note: the "
            ++ (if before == 1 then "command" else tshow before ++ " commands")
            ++ " before this one in the line had already run; what "
            ++ (if before == 1 then "it" else "they")
            ++ " did stays."
    -- how many commands of the line have run, and how many files of the
    -- graph had been changed when the one that is running began
    start <- graphFilesChanged
    running <- newIORef (0 :: Int, start)
    let -- An interrupt is no error. It gets a note when files were changed:
        -- by the command that it stopped, which can have written already
        -- (unless that command has said so itself), and by the commands
        -- before it.
        changedWhenInterrupted = do
          (before, since) <- readIORef running
          byThisOne <- untoldGraphChanges since
          byEarlier <- untoldGraphChanges start
          pure $
            [interruptedAfterChanging | byThisOne > 0]
              <> [alreadyRan before | byEarlier > 0]
    notingWhatInterruptLeaves changedWhenInterrupted $
      forM_ (zip [0 :: Int ..] (toList ps)) $ \(before, command) -> do
        since <- graphFilesChanged
        writeIORef running (before, since)
        -- each command is a change of its own: what the commands before it
        -- did stays, and what failed was not written, unless its error says
        -- what of it was (a change that could be written only in part, data
        -- that could not be changed)
        runCommand open command `catchError` \_ e ->
          if isDamageReport e
            then modifyIORef reports (e :)
            else do
              earlier <- reverse <$> readIORef reports
              throwError . sconcat . NonEmpty.prependList earlier . singleton $
                if before == 0
                  then e
                  else e <> OtherError (alreadyRan before)
    readIORef reports
      >>= traverse_ (throwError . sconcat) . NonEmpty.nonEmpty . reverse
  Resolve mode p -> do
    nid <- currentLocation
    description <- inOneOperationWithUrls (urlsIn p) do
      p' <- expandDirectives p
      let q = compilePath case mode of
            -- as every query is, with its outputs joined
            ResolveAsQuery -> p' Simple.:/ One
            ResolveRaw -> p'
      readingGraph (describeResolvedPath q <$> resolveQuery nid q)
    say description
  Preview listed p -> do
    nid <- currentLocation
    -- read in a transaction (with the import of the URLs in the path, as
    -- one operation: 'inOneOperationWithUrls'), and listed once it has ended, so
    -- that a slow reader of the listing doesn't hold up the graph's other
    -- writers
    Listing {..} <- inOneOperationWithUrls (urlsIn p) do
      p' <- expandDirectives p
      readingGraph (listingOf (waitsThroughout p) nid p')
    unless (null nonexistent) $
      say
        ( "nonexistent nodes: "
            ++ intercalate ", " (map tshow (toList nonexistent))
        )
    when (null targets) do
      say "no targets"
    listing <- listingLine
    for_ targets $ \case
      ([], lnid, Nothing) ->
        say ("current node " ++ tshow lnid ++ " did not exist")
      (ts, lnid, Nothing) ->
        say $
          listing \_ _ ->
            docTransitions ts
              <> PP.softline
              <> "led to nonexistent node "
              <> PP.pretty (tshow lnid)
      (ts, _, Just n) -> say . listing $ \tz now -> docNodeListing listed tz now ts n
    let textOfLabels n = "the text of " <> tshow n <> if n == 1 then " label" else " labels"
        toFetch = filter (not . null) (map textsToFetch (toList withoutText))
    unless (null toFetch) do
      engineRuns <- wantingTexts (setFromList (concat toFetch))
      warnText $
        textOfLabels (length toFetch)
          <> " is not on this device (label-text-missing)"
          <> case engineRuns of
            Just True -> "; it is being fetched"
            Just False -> "; no sync service is running"
            Nothing -> ""
    traverse_ warnText $ faultNote ((<> " can't be read") . textOfLabels) withoutText
    unless (null nameConflicts) do
      now <- currentLocalTime
      for_ nameConflicts \(label, n, contents) ->
        warnText (nameConflictNote now label n contents)
