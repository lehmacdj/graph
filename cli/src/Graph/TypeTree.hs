-- | The types of files that a graph has, as a value, and how the type of a new
-- file is found in them and in the programs' table
-- (docs/storage-sync/imports-types-and-migration.md, "Media types and file
-- extensions"). A type is one node, and its MIME type and its extensions are
-- names that lead to it:
--
-- > @mime-types -image-> K -jpeg-> T -.-> file
-- > @file-extensions -jpg-> T
-- > T -kind-of-> a more general type
module Graph.TypeTree
  ( TypeTree (..),
    emptyTree,
    treeOf,
    allTypes,
    isType,
    mimeTypesOf,
    describeType,
    hasKind,
    usualExtension,
    extensionToEdit,

    -- * Finding a type
    FoundType,
    findType,
    typeNamed,
    hasFoundType,
    Candidate (..),
    withExtension,
    usableTypes,
    typeForExtension,
    contradicts,

    -- * Making one
    TypeLabel (..),
    ensureType,

    -- * Tests
    spec_typeTree,
    test_typeVectors,
  )
where

import Data.Aeson
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.Char (isAlphaNum, isAscii)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Effectful.State.Dynamic (State, modify, runStateLocal, state)
import Graph.SystemNodes
import Models.ContentType
import Models.Edge
import Models.FileTypes
import Models.MimeType
import Models.NID
import MyPrelude
import Utils.Testing

data TypeTree = TypeTree
  { -- | the nodes that stand for a top-level type such as @image@
    tops :: Map Text (Set NID),
    -- | the types with a MIME type: several on one name are twins that two
    -- devices made, or a type and a variant that is a kind of it
    byMimeType :: Map MimeType (Set NID),
    byExtension :: Map Text (Set NID),
    -- | the types that each is directly a kind of
    above :: Map NID (Set NID)
  }
  deriving stock (Eq, Show, Generic)

emptyTree :: TypeTree
emptyTree = TypeTree mempty mempty mempty mempty

-- | How an edge of the tree is labelled
data TypeLabel
  = Named Text
  | KindOf
  deriving stock (Eq, Ord, Show, Generic)

-- | The tree of these edges, of which those that aren't part of it are left out
treeOf :: [Edge TypeLabel] -> TypeTree
treeOf edges = foldl' withEdge (foldl' withEdge emptyTree fromRoot) edges
  where
    fromRoot = filter ((== mimeTypesNID) . (.source)) edges

-- | The tree with this edge. One from a top-level type must come after the edge
-- that makes it one, which can be a root itself. An edge without a text names
-- nothing.
withEdge :: TypeTree -> Edge TypeLabel -> TypeTree
withEdge tree e = case e.transition of
  KindOf -> tree {above = add e.source tree.above}
  Named "" -> tree
  Named text ->
    let tops
          | e.source == mimeTypesNID = add text tree.tops
          | otherwise = tree.tops
        byExtension
          | e.source == fileExtensionsNID = add text tree.byExtension
          | otherwise = tree.byExtension
        byMimeType = foldr (add . (`MimeType` text)) tree.byMimeType (namesIn tops e.source)
     in tree {tops, byExtension, byMimeType}
  where
    add :: (Ord k) => k -> Map k (Set NID) -> Map k (Set NID)
    add k = Map.insertWith (<>) k (singletonSet e.sink)

namesIn :: Map k (Set NID) -> NID -> [k]
namesIn names t = [name | (name, ts) <- Map.toAscList names, t `member` ts]

mimeTypesOf :: TypeTree -> NID -> [MimeType]
mimeTypesOf tree = namesIn tree.byMimeType

extensionsOf :: TypeTree -> NID -> [Text]
extensionsOf tree = namesIn tree.byExtension

allTypes :: TypeTree -> Set NID
allTypes tree = fold tree.byMimeType <> fold tree.byExtension

isType :: TypeTree -> NID -> Bool
isType tree t = not (null (mimeTypesOf tree t) && null (extensionsOf tree t))

-- | How messages name a type: by its MIME types, or else its extensions
describeType :: TypeTree -> NID -> Text
describeType tree t = case (mimeTypesOf tree t, extensionsOf tree t) of
  ([], es) -> "a type without a MIME type (" <> intercalate ", " es <> ")"
  (ms, _) -> intercalate ", " (map tshow ms)

-- | The extension for the name of a file of this type, if it has one that can
-- be in a name
usualExtension :: TypeTree -> NID -> Maybe Text
usualExtension tree t = find (`elem` own) usual <|> headMay own
  where
    own = filter canBeInName (extensionsOf tree t)
    usual = concat [k.extensions | m <- mimeTypesOf tree t, k <- toList (knownType m)]
    canBeInName e = length e `elem` [1 .. 20] && all (\c -> isAscii c && isAlphaNum c) e

-- | The nodes of the type itself and of all that it is a kind of
nodesAbove :: TypeTree -> NID -> Set NID
nodesAbove tree = reachable \t -> maybe [] toList (lookup t tree.above)

-- | The MIME types of the type itself and of all that it is a kind of
kindsOf :: TypeTree -> NID -> Set MimeType
kindsOf tree = foldMap (setFromList . mimeTypesOf tree) . nodesAbove tree

-- | Whether the type is this one, or a kind of it
hasKind :: TypeTree -> MimeType -> NID -> Bool
hasKind tree m t = m `member` kindsOf tree t

-- | 'kindsOf' for a name. While no node has it, the table says what it is
-- directly a kind of, as it does when 'ensureType' makes the node.
kindsNamed :: TypeTree -> MimeType -> Set MimeType
kindsNamed tree m = case lookup m tree.byMimeType of
  Just ts -> foldMap (kindsOf tree) ts
  Nothing -> insertSet m (foldMap (kindsOfFound tree . typeNamed tree) (foldMap (.kindOf) (knownType m)))

kindsOfFound :: TypeTree -> FoundType -> Set MimeType
kindsOfFound tree = either (kindsNamed tree) (kindsOf tree)

-- * Finding a type

-- | A type that is found, or its name if the graph has no node for it yet
type FoundType = Either MimeType NID

-- | The type that a writer uses for this name: not a variant, which is a kind
-- of another type with the name, and the first by id of several
typeNamed :: TypeTree -> MimeType -> FoundType
typeNamed tree m = maybe (Left m) Right do
  ts <- lookup m tree.byMimeType
  let isVariant t = any (\o -> o /= t && isKindOf tree t o) ts
  Set.lookupMin (Set.filter (not . isVariant) ts) <|> Set.lookupMin ts

isKindOf :: TypeTree -> NID -> NID -> Bool
isKindOf tree t other = other `member` nodesAbove tree t

-- | A type with some extension
data Candidate = Candidate
  { found :: FoundType,
    own :: Set MimeType,
    kinds :: Set MimeType
  }

-- | The types with this extension
withExtension :: TypeTree -> Text -> [Candidate]
withExtension tree e =
  [ Candidate {found = Right t, own = setFromList (mimeTypesOf tree t), kinds = kindsOf tree t}
  | t <- maybe [] toList (lookup e tree.byExtension)
  ]
    <> [ Candidate {found = Left k.name, own = singletonSet k.name, kinds = kindsNamed tree k.name}
       | k <- knownWithExtension e,
         isNothing (lookup k.name tree.byMimeType)
       ]

-- | Of the types with an extension, those that an import with the extension can
-- give the content, the one that it uses first
usableTypes :: TypeTree -> Evidence -> Bool -> [Candidate] -> [Candidate]
usableTypes tree e isPage candidates = sortOn preference usable
  where
    usable = filter isUsable candidates
    isUsable c =
      (not isPage || MimeType "text" "html" `member` c.kinds) && case e.shown of
        Bookmark -> True
        OtherText -> isText c.kinds && not (isForBookmarks c.own)
        Kind m -> m `member` c.kinds
        Unrecognized -> not (isText c.kinds)
        Empty -> True
    preference c = (tablePosition c, not (isVariant c), c.found)
    -- a node that the user made for this extension alone
    isVariant c =
      or
        [ t /= o && not (null (c.own `intersection` other.own)) && isKindOf tree t o
        | Right t <- [c.found],
          other <- usable,
          Right o <- [other.found]
        ]

-- | Those that aren't in the table come last
tablePosition :: Candidate -> Int
tablePosition c = fromMaybe maxBound (minimumMay (mapMaybe (`lookup` positions) (toList c.own)))

positions :: Map MimeType Int
positions = mapFromList (zip (map (.name) knownTypes) [0 ..])

isText :: Set MimeType -> Bool
isText = any \m -> m.type' == "text"

-- | Whether the type is only that of bookmarks, which no other text has
isForBookmarks :: Set MimeType -> Bool
isForBookmarks = (== singletonSet bookmarks)

bookmarks, plainText :: MimeType
bookmarks = MimeType "text" "uri-list"
plainText = MimeType "text" "plain"

-- | The extension of a file to edit data with one of these types: an editor
-- shows text, so a type of text goes first
extensionToEdit :: TypeTree -> [FoundType] -> Maybe Text
extensionToEdit tree = headMay . mapMaybe extension . sortOn (not . isText . kindsOfFound tree)
  where
    extension = either (knownType >=> headMay . (.extensions)) (usualExtension tree)

-- | The type that a command uses for files which it puts under the extension,
-- the one that an import would use, or none if nobody knows the extension.
-- Given is what each file shows, if that is known. If the extension has several
-- types and that doesn't settle which one, this is why.
typeForExtension :: TypeTree -> Text -> [Maybe Evidence] -> Either Text (Maybe FoundType)
typeForExtension tree e files = case ordNub (map (.own) candidates) of
  [] -> Right Nothing
  -- all of them are one type to the user
  [_] -> Right (headMay (map (.found) (usableTypes tree nothing False candidates)))
  _ -> case sequence files of
    Just shown | not (null shown) -> case traverse chosen shown of
      Just found -> case ordNub found of
        [t] -> Right (Just t)
        _ -> refuse "the files differ in which one fits them"
      Nothing -> refuse "none of them fits the data"
    Just _ -> refuse "no file tells which one is meant"
    Nothing -> refuse "the data, which would tell which one is meant, is not on this device or is in conflict"
  where
    candidates = sortOn tablePosition (withExtension tree e)
    chosen shown = (.found) <$> headMay (usableTypes tree shown (any (isWebPage shown) shown.names) candidates)
    nothing = examine plainText [] ""
    refuse why =
      Left $
        "the extension "
          <> e
          <> " has several types, and "
          <> why
          <> "; name one by its MIME type (several-types): "
          <> intercalate ", " (ordNub (map (describeFound tree . (.found)) candidates))

-- | The type of new data, and what to tell the user if its extension has
-- several types that it can have
findType :: TypeTree -> Evidence -> (FoundType, Maybe Text)
findType tree e
  | e.shown == Bookmark = (typeNamed tree bookmarks, Nothing)
  | otherwise =
      fromMaybe (typeNamed tree fromContent, Nothing) . headMay $
        [ (c.found, noteOf name extension (c : others))
        | name <- e.names,
          Just extension <- [extensionOf name],
          c : others <- [usableTypes tree e (isWebPage e name) (withExtension tree extension)]
        ]
  where
    fromContent = case e.shown of
      Kind m -> m
      Unrecognized -> e.answer
      OtherText
        | e.answer `notElem` weakGuesses && isText (kindsNamed tree e.answer) -> e.answer
        | e.looksLikeMarkdown -> MimeType "text" "markdown"
      _ -> plainText
    -- file(1) takes notes with commas for CSV, and with a date for mail
    weakGuesses = [plainText, MimeType "text" "csv", MimeType "message" "rfc822"]
    -- several nodes with the same names are one type to the user
    noteOf name extension cs = do
      let described = ordNub (map (describeFound tree . (.found)) cs)
      guard (length described > 1)
      pure $
        "the type of "
          <> name
          <> " can be "
          <> intercalate " or " described
          <> ", which have the extension "
          <> extension
          <> "; the first was used (several-types)"

describeFound :: TypeTree -> FoundType -> Text
describeFound tree = either tshow (describeType tree)

-- | Whether one of these types is the one that was found, or a twin of it, which
-- another device made
hasFoundType :: TypeTree -> FoundType -> [NID] -> Bool
hasFoundType tree found types = case found of
  Left _ -> False
  Right t -> t `elem` types || any (isTwin t) types
  where
    isTwin a b =
      any (`elem` mimeTypesOf tree a) (mimeTypesOf tree b)
        && not (isKindOf tree a b || isKindOf tree b a)

-- | Whether a content can't be of the type. Nothing is known of a type that has
-- no MIME type, nor has what it is a kind of.
contradicts :: TypeTree -> Evidence -> NID -> Bool
contradicts tree e t = not $ case e.shown of
  _ | null kinds -> True
  Unrecognized -> True
  Empty -> True
  shown | isForBookmarks own -> shown == Bookmark
  Kind m -> m `member` kinds || any (`member` kindsNamed tree m) own
  _ -> isText kinds
  where
    own = setFromList (mimeTypesOf tree t) :: Set MimeType
    kinds = kindsOf tree t

-- * Making one

-- | The node of a type, which is made if there is none, with all the names that
-- the table has for it and what it is a kind of. Given are how to make a node
-- and how to write an edge.
ensureType ::
  (Monad m) => m NID -> (Edge TypeLabel -> m ()) -> TypeTree -> MimeType -> m (TypeTree, NID)
ensureType newNode write tree0 m = case typeNamed tree0 m of
  Right t -> pure (tree0, t)
  Left _ -> do
    (tree1, top) <- case lookup m.type' tree0.tops >>= Set.lookupMin of
      Just top -> pure (tree0, top)
      Nothing -> do
        top <- newNode
        (,top) <$> writing tree0 (Edge mimeTypesNID (Named m.type') top)
    t <- newNode
    tree2 <- writing tree1 (Edge top (Named m.subtype) t)
    let known = knownType m
    tree3 <- foldM (\tree e -> writing tree (Edge fileExtensionsNID (Named e) t)) tree2 (foldMap (.extensions) known)
    (,t) <$> foldM (isKind t) tree3 (foldMap (.kindOf) known)
  where
    writing tree e = write e $> withEdge tree e
    isKind t tree general = do
      (tree', g) <- ensureType newNode write tree general
      writing tree' (Edge t KindOf g)

spec_typeTree :: Spec
spec_typeTree = do
  it "takes only the shape of the trees for types" do
    mimeTypesOf jpeg (n 2) `shouldBe` [MimeType "image" "jpeg"]
    map (isType jpeg) [n 1, n 2, n 9] `shouldBe` [False, True, False]
  it "takes an edge without a text for no name" do
    allTypes (treeOf [Edge fileExtensionsNID (Named "") (n 1), Edge mimeTypesNID (Named "") (n 2), Edge (n 2) (Named "x") (n 3)])
      `shouldBe` mempty
    allTypes (treeOf [Edge mimeTypesNID (Named "text") (n 1), Edge (n 1) (Named "") (n 2)]) `shouldBe` mempty
  it "takes the roots for top-level types too, if an edge says so" do
    let tree =
          treeOf
            [ Edge mimeTypesNID (Named "plain") (n 1),
              Edge mimeTypesNID (Named "text") mimeTypesNID,
              Edge fileExtensionsNID (Named "css") (n 2),
              Edge mimeTypesNID (Named "text") fileExtensionsNID
            ]
    mimeTypesOf tree (n 1) `shouldBe` [MimeType "text" "plain"]
    mimeTypesOf tree (n 2) `shouldBe` [MimeType "text" "css"]
  it "finds the only type of an extension, in the graph or in the table" do
    found jpeg (Kind (MimeType "image" "jpeg")) ["a.JPG"] `shouldBe` (Right (n 2), Nothing)
    found emptyTree OtherText ["a.hs"] `shouldBe` (Left (MimeType "text" "x-haskell"), Nothing)
  it "says so if the extension has several types that fit" do
    let (type', note) = found emptyTree Empty ["a.ts"]
    type' `shouldBe` Left (MimeType "text" "x-typescript")
    note `shouldSatisfy` maybe False ("several-types" `isInfixOf`)
    snd (found emptyTree OtherText ["a.ts"]) `shouldBe` Nothing
  it "lists the types of an extension in the table's order, whichever have nodes" do
    let listed tree = either (snd . T.breakOnEnd "(several-types): ") tshow (typeForExtension tree "ts" [])
        type' (top, sub) t = [Edge mimeTypesNID (Named top) (n (t + 1)), Edge (n (t + 1)) (Named sub) (n t), Edge fileExtensionsNID (Named "ts") (n t)]
        typescript = type' ("text", "x-typescript") 5
        video = type' ("video", "mp2t") 3
    for_ [[], typescript, video, typescript <> video] \edges ->
      listed (treeOf edges) `shouldBe` "text/x-typescript, video/mp2t"
  it "uses a variant for its extension, and the general type for the name" do
    let withVariant =
          treeOf
            [ Edge mimeTypesNID (Named "image") (n 1),
              Edge (n 1) (Named "jpeg") (n 3),
              Edge (n 1) (Named "jpeg") (n 2),
              Edge fileExtensionsNID (Named "jpeg") (n 2),
              Edge (n 2) KindOf (n 3)
            ]
    fst (found withVariant (Kind (MimeType "image" "jpeg")) ["a.jpeg"]) `shouldBe` Right (n 2)
    typeNamed withVariant (MimeType "image" "jpeg") `shouldBe` Right (n 3)
    hasFoundType withVariant (Right (n 3)) [n 2] `shouldBe` False
  it "counts twins as one type" do
    let twins = treeOf (edgesOfJpeg <> [Edge (n 1) (Named "jpeg") (n 4)])
    hasFoundType twins (Right (n 2)) [n 4] `shouldBe` True
    typeNamed twins (MimeType "image" "jpeg") `shouldBe` Right (n 2)
  it "follows what a type is a kind of as far as it goes, also in a circle" do
    let kinds = [Edge (n 2) KindOf (n 3), Edge (n 3) KindOf (n 4), Edge (n 4) KindOf (n 5)]
        names = Edge mimeTypesNID (Named "text") (n 1) : [Edge (n 1) (Named (tshow k)) (n k) | k <- [2 .. 5]]
        kindsIn edges = [k | k <- [2 .. 5], hasKind (treeOf (names <> edges)) (MimeType "text" (tshow k)) (n 2)] :: [Int]
    kindsIn (drop 1 kinds) `shouldBe` [2]
    kindsIn kinds `shouldBe` [2 .. 5]
    kindsIn (Edge (n 5) KindOf (n 3) : kinds) `shouldBe` [2 .. 5]
  it "knows what contradicts a type" do
    let tree = snd (made emptyTree (MimeType "application" "vnd.openxmlformats-officedocument.wordprocessingml.document"))
        named m = either (const (n 0)) id (typeNamed tree m)
        zip' = MimeType "application" "zip"
    contradicts tree (evidence (Kind zip') []) (named zip') `shouldBe` False
    contradicts tree (evidence (Kind (MimeType "image" "png")) []) (named zip') `shouldBe` True
    contradicts tree (evidence OtherText []) (named zip') `shouldBe` True
    contradicts tree (evidence Unrecognized []) (named zip') `shouldBe` False
  it "takes a Word file for a ZIP and a ZIP for a Word file, and a text for every kind of text but bookmarks" do
    let word = MimeType "application" "vnd.openxmlformats-officedocument.wordprocessingml.document"
        (zip', json) = (MimeType "application" "zip", MimeType "application" "json")
        mine = [Edge mimeTypesNID (Named "text") (n 1), Edge (n 1) (Named "x-mine") (n 2)]
        tree = foldl' (\t (k, m) -> snd (madeFrom k t m)) (treeOf mine) (zip [100, 200, 300] [word, json, bookmarks])
        fits shown m = not (contradicts tree (evidence shown []) (either (const (n 0)) id (typeNamed tree m)))
    [fits (Kind a) b | (a, b) <- [(zip', word), (word, zip')]] `shouldBe` [True, True]
    -- JSON is text only by what it is a kind of, and x-mine is a kind of nothing
    map (fits OtherText) [json, MimeType "text" "x-mine", plainText, bookmarks] `shouldBe` [True, True, True, False]
  it "makes a type with its names and all that it is a kind of" do
    let (edges, tree) = made emptyTree (MimeType "text" "x-haskell")
    mimeTypesOf tree
      <$> toList (foldMap (nodesAbove tree) (typeNamed tree (MimeType "text" "x-haskell")))
        `shouldMatchList` [[MimeType "text" "x-haskell"], [MimeType "text" "plain"]]
    treeOf edges `shouldBe` tree
    -- one node for text, and nothing more the next time
    length (tree.tops) `shouldBe` 1
    fst (made tree (MimeType "text" "plain")) `shouldBe` []
  it "finds the same type before and after its node is made" do
    -- a JSON type that the graph doesn't take for a kind of text
    let before =
          treeOf
            [ Edge mimeTypesNID (Named "application") (n 1),
              Edge (n 1) (Named "json") (n 2)
            ]
        (_, after) = made before (MimeType "application" "geo+json")
    for_ [before, after] \tree -> do
      fst (found tree OtherText ["a.geojson"]) `shouldBe` Left (MimeType "text" "plain")
      kindsNamed tree (MimeType "application" "geo+json")
        `shouldBe` setFromList [MimeType "application" "geo+json", MimeType "application" "json"]
  it "names files by the usual extension that the graph still has" do
    usualExtension (snd (made emptyTree (MimeType "image" "jpeg"))) (n 101) `shouldBe` Just "jpg"
    usualExtension (treeOf [Edge fileExtensionsNID (Named e) (n 1) | e <- ["zz", "b c", "a/b", "yy"]]) (n 1)
      `shouldBe` Just "yy"
    let withLength k = usualExtension (treeOf [Edge fileExtensionsNID (Named (replicate k 'a')) (n 1)]) (n 1)
    map (isJust . withLength) [20, 21] `shouldBe` [True, False]
  where
    n = smallNID
    edgesOfJpeg =
      [ Edge mimeTypesNID (Named "image") (n 1),
        Edge (n 1) (Named "jpeg") (n 2),
        Edge fileExtensionsNID (Named "jpg") (n 2),
        -- not the shape of a type
        Edge (n 2) (Named "x") (n 9)
      ]
    jpeg = treeOf edgesOfJpeg
    evidence shown names =
      Evidence {shown, answer = MimeType "application" "octet-stream", looksLikeMarkdown = False, names}
    found tree shown names = findType tree (evidence shown names)
    -- the nodes that are made are @100 and so on
    made = madeFrom 100
    madeFrom first' tree m =
      let ((tree', _), (_, edges)) =
            runPureEff . runStateLocal (first', []) $ ensureType newNode write tree m
       in (reverse edges, tree')
    newNode :: Eff '[State (Int, [Edge TypeLabel])] NID
    newNode = state @(Int, [Edge TypeLabel]) \(next, edges) -> (n next, (next + 1, edges))
    write :: Edge TypeLabel -> Eff '[State (Int, [Edge TypeLabel])] ()
    write e = modify @(Int, [Edge TypeLabel]) (second (e :))

data Case = Case
  { note :: Text,
    hex :: Text,
    file :: Text,
    name :: Maybe Text,
    type' :: Text
  }

instance FromJSON Case where
  parseJSON = withObject "case" \o ->
    Case <$> o .: "note" <*> o .: "hex" <*> o .: "file" <*> o .:? "name" <*> o .: "type"

newtype Cases = Cases [Case]

instance FromJSON Cases where
  parseJSON = withObject "vectors" \o -> Cases <$> o .: "cases"

-- | The shared vectors, docs/storage-sync-vectors/types.json, for a graph
-- without types
test_typeVectors :: IO TestTree
test_typeVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/types.json"
  Cases cases <- readFile vectorsFile >>= either fail pure . eitherDecodeStrict
  pure $
    testGroup
      "type vectors"
      [ testCase (unpack c.note) do
          content <- either fail pure (convertFromBase Base16 (encodeUtf8 c.hex))
          answer <- maybe (fail "no type") pure (parseMimeType c.file)
          let (type', _) = findType emptyTree (examine answer (toList c.name) (fromStrict content))
          either tshow tshow type' @?= c.type'
      | c <- cases
      ]
