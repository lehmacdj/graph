-- | Operations of the design to build (docs/storage-sync-next/operations.md,
-- format version 1): the encoding of one change, and the id that names it
module DAL.Log.Operation
  ( -- * Operations
    Operation (..),
    Action (..),
    LogTag (..),
    Content (..),
    inlineContent,
    contentHash,

    -- * Writing
    encodeOperation,
    encodeAction,
    encodeAroundActions,
    ActionsHash,
    noActionsHash,
    hashAction,
    changeId,
    LimitError (..),
    maximumWrittenSize,
    divideAction,

    -- * Reading
    Verdict (..),
    Header (..),
    UnknownPart (..),
    checkOperation,
    operationActions,
    foldOperation,
    decodeOperation,
    verdictId,

    -- * Tests
    spec_logOperation,
  )
where

import Crypto.Hash
  ( Context,
    SHA256 (..),
    hashFinalize,
    hashInit,
    hashUpdate,
    hashWith,
  )
import DAL.Log.Items
import DAL.SQLite.CBOR
import DAL.SQLite.Operation
  ( Hlc (..),
    bytesOf,
    int63,
    maxCounter,
    nid,
    wallTime,
  )
import Data.ByteArray qualified as ByteArray
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as L
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Models.Edge
import Models.NID
import MyPrelude hiding (unsnoc)
import Utils.Testing.External

data Operation = Operation
  { device :: ByteString,
    -- | the id of the change that the same database wrote before
    previous :: Maybe ByteString,
    hlc :: Hlc,
    -- | whether this is an import of node files, whose timestamp counts for no
    -- node's times
    isImport :: Bool,
    actions :: [Action LogTag],
    -- | 8 bytes that keep equal edits apart
    random :: ByteString,
    -- | the program that wrote it and its version, to find a faulty one's
    -- changes
    program :: Text,
    -- | how far the writer's local time was ahead of UTC, in minutes, only to
    -- show the change's time
    zone :: Int
  }
  deriving stock (Eq, Show, Generic)

-- | What names what an action created, in the lists of an operation. These are
-- ordered as their encodings are, which is the order of a list.
data LogTag
  = -- | the action of the same change with this index, an earlier one
    OwnTag Int64
  | -- | the change with this id, and the action's index in it
    TagOf ByteString Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | One entry of an operation, with its tags as the log ('LogTag') or the
-- tables ("DAL.SQLite.Operation") have them. Lists of tags are encoded in
-- order, each tag once, whatever their order here.
data Action tag
  = -- | the label is a node too
    AddEdge (Edge NID)
  | -- | with the tags of the edge that it removes
    RemoveEdge (Edge NID) [tag]
  | -- | with the node's creation time, if it is older than the operation, and
    -- the wall time at which the file or folder that it is imported from was
    -- modified, which counts for nothing
    AddNode NID (Maybe Hlc) (Maybe Int64)
  | -- | with the node's tags that it removes
    RemoveNode NID [tag]
  | -- | with the tags of the data versions that it replaces
    SetData NID Content [tag]
  deriving stock (Eq, Show, Generic, Functor, Foldable, Traversable)

-- | What a data version holds
data Content
  = Deleted
  | -- | the SHA-256 hash and the size of the content, and the content itself
    -- if it travels in the operation
    Content ByteString Int64 (Maybe ByteString)
  deriving stock (Eq, Show, Generic)

-- | Content that travels in the operation
inlineContent :: ByteString -> Content
inlineContent bytes =
  Content (contentHash bytes) (fromIntegral (length bytes)) (Just bytes)

-- | The SHA-256 hash that names a content
contentHash :: ByteString -> ByteString
contentHash = ByteArray.convert . hashWith SHA256

-- * Writing

-- | Why a writer refuses to write an operation
data LimitError
  = -- | an action that can't be divided is over the item cap: its size
    ActionTooLarge Int
  | -- | the operation is over 'maximumWrittenSize': its size
    ChangeTooLarge Int64
  deriving stock (Eq, Show, Generic)

-- | Longer bytes are no operation (permanent): 4 GiB minus 60 bytes. A segment
-- of at most 4 GiB adds at most 60 bytes around one, so one that fits at some
-- position fits at every other.
maximumSize :: Int64
maximumSize = 4 * 1024 * 1024 * 1024 - 60

-- | The largest operation that a writer writes: 512 MiB. Readers accept
-- larger ones.
maximumWrittenSize :: Int64
maximumWrittenSize = 512 * 1024 * 1024

-- | The id and the deterministic encoding
encodeOperation :: Operation -> Either LimitError (ByteString, LByteString)
encodeOperation op = do
  actions <- traverse encodeAction op.actions
  let header = Header {actionCount = length op.actions, ..}
      (before, after) = encodeAroundActions header
      encoded = L.fromChunks ([before] <> map fst actions <> [after])
      size = L.length encoded
  when (size > maximumWrittenSize) $ Left (ChangeTooLarge size)
  pure (changeId header (foldl' hashAction noActionsHash (map snd actions)), encoded)
  where
    Operation {device, previous, hlc, isImport, random, program, zone} = op

-- | The encoding of an action, which must fit within the item cap, and the
-- bytes that 'hashAction' takes for it
encodeAction :: Action LogTag -> Either LimitError (ByteString, ByteString)
encodeAction action
  | length encoded > itemCap = Left (ActionTooLarge (length encoded))
  | otherwise = Right (encoded, hashedBytes item encoded)
  where
    item = actionCBOR action
    encoded = encodeCBOR item

-- | What an encoded operation has before and after its actions
encodeAroundActions :: Header -> (ByteString, ByteString)
encodeAroundActions h =
  (built (before <> encodeHead 4 (fromIntegral h.actionCount)), built after)
  where
    (before, after) = aroundActions h

-- | The fields before the actions with the actions' key, and those after them
aroundActions :: Header -> (Builder.Builder, Builder.Builder)
aroundActions h =
  ( encodeHead 5 (8 + count (isJust h.previous) + count h.isImport)
      <> field 0 (CUInt 1)
      <> field 1 (CBytes h.device)
      <> foldMap (field 2 . CBytes) h.previous
      <> field 3 (int wall)
      <> field 4 (int counter)
      <> cbor (CUInt 5),
    (if h.isImport then field 6 cborTrue else mempty)
      <> field 7 (CBytes h.random)
      <> field 8 (CText h.program)
      <> field 9 (int (fromIntegral h.zone))
  )
  where
    Hlc wall counter = h.hlc
    count isThere = if isThere then 1 else 0
    cbor = Builder.byteString . encodeCBOR
    field key value = cbor (CUInt key) <> cbor value

built :: Builder.Builder -> ByteString
built = toStrict . Builder.toLazyByteString

-- * Ids

-- | The hash of the actions so far. It is a value like any other, so one that
-- was kept goes on from where it was.
newtype ActionsHash = ActionsHash (Context SHA256)

noActionsHash :: ActionsHash
noActionsHash = ActionsHash hashInit

-- | The hash with one more action, given the bytes that count for it
hashAction :: ActionsHash -> ByteString -> ActionsHash
hashAction (ActionsHash context) = ActionsHash . hashUpdate context

-- | The bytes that count for an action in the id, given the action and its
-- encoding: the encoding, but with the hash of the content that a set-data
-- carries in place of the content. This is so in every format version, for
-- whatever has the kind 5 and bytes under key 4.
hashedBytes :: CBOR -> ByteString -> ByteString
hashedBytes item encoded = case item of
  CMap fields
    | lookup (CUInt 0) fields == Just (CUInt 5),
      Just (CBytes content) <- lookup (CUInt 4) fields ->
        encodeCBOR . CMap $ insertMap (CUInt 4) (CBytes (contentHash content)) fields
  _ -> encoded

-- | What stands for the actions in the map that the id is the hash of
encodedActionsHash :: ActionsHash -> ByteString
encodedActionsHash (ActionsHash context) =
  encodeCBOR (CBytes (ByteArray.convert (hashFinalize context)))

-- | The id of the operation with these actions
changeId :: Header -> ActionsHash -> ByteString
changeId h actionsHash =
  idOfHash . hashUpdate hashInit . built $
    before <> Builder.byteString (encodedActionsHash actionsHash) <> after
  where
    (before, after) = aroundActions h

idOfHash :: Context SHA256 -> ByteString
idOfHash = take 16 . ByteArray.convert . hashFinalize

actionCBOR :: Action LogTag -> CBOR
actionCBOR =
  CMap . mapFromList . map (first CUInt) . \case
    AddEdge e -> (0, CUInt 1) : edge e
    RemoveEdge e removed -> (0, CUInt 2) : edge e <> [(4, list removed)]
    AddNode n created fileModified ->
      [(0, CUInt 3), (1, node n)]
        <> [(5, CArray [int wall, int counter]) | Just (Hlc wall counter) <- [created]]
        <> [(6, int wall) | Just wall <- [fileModified]]
    RemoveNode n removed -> [(0, CUInt 4), (1, node n), (4, list removed)]
    SetData n content replaces ->
      [(0, CUInt 5), (1, node n), (5, list replaces)] <> case content of
        Deleted -> [(2, CNull)]
        Content digest size inline ->
          [(2, CBytes digest), (3, int size)] <> [(4, CBytes b) | Just b <- [inline]]
  where
    edge e = [(1, node e.source), (2, node e.transition), (3, node e.sink)]
    node = CText . nidRepresentation
    list = CArray . map tagCBOR . inOrder id

tagCBOR :: LogTag -> CBOR
tagCBOR = \case
  OwnTag i -> int i
  TagOf change i -> CArray [CBytes change, int i]

-- | The tags in the order of a list, each once, given what each is in the log
inOrder :: forall tag. (tag -> LogTag) -> [tag] -> [tag]
inOrder inLog tags = toList (mapFromList [(inLog t, t) | t <- tags] :: Map LogTag tag)

int :: Int64 -> CBOR
int n
  | n < 0 = CNegative (fromIntegral (-1 - n))
  | otherwise = CUInt (fromIntegral n)

cborTrue :: CBOR
cborTrue = CSimple 21

-- | The same change as actions that fit within the item cap: a removal whose
-- list is too long becomes several removals of disjoint runs of its tags.
-- Divide actions before counting on their indexes in the operation. The first
-- argument gives what a tag is in the log.
divideAction :: (tag -> LogTag) -> Action tag -> [Action tag]
divideAction = divideActionWithin itemCap

divideActionWithin :: forall tag. Int -> (tag -> LogTag) -> Action tag -> [Action tag]
divideActionWithin cap inLog = \case
  RemoveEdge e removed -> RemoveEdge e <$> runs (RemoveEdge e []) removed
  RemoveNode n removed -> RemoveNode n <$> runs (RemoveNode n []) removed
  action -> [action]
  where
    runs :: Action LogTag -> [tag] -> [[tag]]
    runs empty tags = go [] 0 (inOrder inLog tags)
      where
        -- an empty list has a head of 1 byte, and no list's is over 5
        room = cap - (length (encodeCBOR (actionCBOR empty)) + 4)
        go run _ [] = [reverse run]
        go run size (t : ts)
          | size + tagSize > room, not (null run) = reverse run : go [t] tagSize ts
          | otherwise = go (t : run) (size + tagSize) ts
          where
            tagSize = length (encodeCBOR (tagCBOR (inLog t)))

-- * Reading

-- | What a reader makes of the bytes of an operation
-- (docs/storage-sync-next/unknown-and-invalid-operations.md)
data Verdict
  = -- | the operation with this id
    Valid ByteString Header
  | -- | a newer program wrote the operation with this id: it waits whole for an
    -- upgrade
    Waits ByteString UnknownPart
  | -- | the operation with this id applies as nothing, and why
    Invalid ByteString Text
  | -- | nothing names it, so a reader skips it, and why
    NoId Text
  deriving stock (Eq, Show, Generic)

-- | What a valid operation says besides its actions
data Header = Header
  { device :: ByteString,
    previous :: Maybe ByteString,
    hlc :: Hlc,
    isImport :: Bool,
    random :: ByteString,
    program :: Text,
    zone :: Int,
    actionCount :: Int
  }
  deriving stock (Eq, Show, Generic)

-- | The first part of an operation that this version doesn't know
data UnknownPart
  = UnknownVersion Int64
  | UnknownKind Int64
  | -- | a key of the operation, or of the action with this index
    UnknownKey CBOR (Maybe Int)
  deriving stock (Eq, Show, Generic)

-- | The id of the operation, if it has one
verdictId :: Verdict -> Maybe ByteString
verdictId = \case
  Valid name _ -> Just name
  Waits name _ -> Just name
  Invalid name _ -> Just name
  NoId _ -> Nothing

-- | What the bytes are. Large operations are read one item at a time.
checkOperation :: LByteString -> Verdict
checkOperation = scanVerdict . scan itemCap maximumSize

-- | The actions of an operation that 'checkOperation' found valid, read one
-- after another as they are needed
operationActions :: LByteString -> [Action LogTag]
operationActions = scanActions . scan itemCap maximumSize

-- | Both in one pass: a fold of the actions, and the verdict, without which the
-- actions don't count
foldOperation :: (a -> Action LogTag -> a) -> a -> LByteString -> (a, Verdict)
foldOperation f start = go start . scan itemCap maximumSize
  where
    go !a = \case
      Scanned action later -> go (f a action) later
      Finished verdict -> (a, verdict)

-- | What the bytes are, with the operation if it is valid. For operations
-- that are small enough to hold in memory.
decodeOperation :: LByteString -> (Verdict, Maybe Operation)
decodeOperation bytes = case checkOperation bytes of
  verdict@(Valid _ Header {..}) ->
    (verdict, Just Operation {actions = operationActions bytes, ..})
  verdict -> (verdict, Nothing)

-- | The actions that are valid by themselves, and then the verdict on the
-- whole, produced as the bytes are read
data Scan
  = Scanned (Action LogTag) ~Scan
  | Finished Verdict

scanVerdict :: Scan -> Verdict
scanVerdict = \case
  Scanned _ later -> scanVerdict later
  Finished verdict -> verdict

scanActions :: Scan -> [Action LogTag]
scanActions = \case
  Scanned action later -> action : scanActions later
  Finished _ -> []

-- | What decides the verdict, as far as it has been read
data Found = Found
  { -- | the values of the known keys, without the actions
    values :: Map Word64 CBOR,
    actionCount :: Maybe Int,
    -- | of what the id hashes, up to where it has been read
    hashed :: Context SHA256,
    unknown :: Maybe UnknownPart,
    problem :: Maybe Text
  }

-- | With the item cap and the size limit (only tests choose others)
scan :: Int -> Int64 -> LByteString -> Scan
scan cap limit bytes =
  orMalformed (takeHead 5 (input cap bytes)) \case
    Nothing -> Finished (NoId "it is not a map")
    Just (count, afterHead) ->
      let nothing = Found mempty Nothing hashInit Nothing Nothing
       in entries count Nothing (hashingHead 5 count nothing) afterHead
  where
    orMalformed :: Either Text a -> (a -> Scan) -> Scan
    orMalformed result continue = either (Finished . NoId) continue result

    hashing :: ByteString -> Found -> Found
    hashing encoding found = found {hashed = hashUpdate found.hashed encoding}
    hashingHead :: Word8 -> Word64 -> Found -> Found
    hashingHead major count = hashing (built (encodeHead major count))

    entries :: Word64 -> Maybe ByteString -> Found -> Input -> Scan
    entries 0 _ found i
      | bytesTaken i > limit = Finished (NoId "it is larger than 4 GiB minus 60 bytes")
      | atEnd i = Finished (verdictOf found)
      | otherwise = Finished (NoId "there are bytes after its end")
    entries count previous found i =
      orMalformed (takeItemWithEncoding 1 i) \((key, encoding), afterKey) ->
        if maybe False (>= encoding) previous
          then Finished (NoId "its keys are not in order, each once")
          else value key (hashing encoding found) afterKey (entries (count - 1) (Just encoding))

    -- the head of an array isn't part of an item, and its elements are
    value :: CBOR -> Found -> Input -> (Found -> Input -> Scan) -> Scan
    value key found i continue =
      orMalformed (takeHead 4 i) \case
        Just (count, afterHead)
          | key == CUInt 5 -> actions count 0 noActionsHash found afterHead
          | otherwise -> elements count (hashingHead 4 count found') afterHead
        Nothing ->
          orMalformed (takeItemWithEncoding 1 i) \((v, encoding), after) ->
            continue (withValue v (hashing encoding found')) after
      where
        found'
          | known = found
          | otherwise = found {unknown = found.unknown <|> Just (UnknownKey key Nothing)}
        known = case key of
          CUInt k -> k <= 9
          _ -> False
        withValue v f = case key of
          CUInt k | known -> f {values = insertMap k v f.values}
          _ -> f
        -- (no known field but the actions is an array, so what is in it
        -- doesn't matter)
        elements :: Word64 -> Found -> Input -> Scan
        elements 0 f after = continue (withValue (CArray []) f) after
        elements count !f after =
          orMalformed (takeItemWithEncoding 2 after) \((_, encoding), after') ->
            elements (count - 1) (hashing encoding f) after'
        -- (the hash is taken as the actions are read, so that it doesn't hold
        -- on to them)
        actions :: Word64 -> Int -> ActionsHash -> Found -> Input -> Scan
        actions 0 position actionsHash f after =
          continue
            (hashing (encodedActionsHash actionsHash) f {actionCount = Just position})
            after
        actions count position !actionsHash !f after =
          orMalformed (takeItemWithEncoding 2 after) \((element, encoding), after') ->
            let hash' = hashAction actionsHash (hashedBytes element encoding)
                next f' = actions (count - 1) (position + 1) hash' f' after'
             in case readAction position element of
                  Right action -> Scanned action (next f)
                  Left (Unknown part) ->
                    next f {unknown = f.unknown <|> Just (part (Just position))}
                  Left (Malformed e) ->
                    next f {problem = f.problem <|> Just ("action " <> tshow position <> " " <> e)}

-- | (in the order of the table in unknown-and-invalid-operations.md)
verdictOf :: Found -> Verdict
verdictOf found = either NoId id do
  -- what an operation of every version has
  version <- field 0 "format version" int63
  actionCount <-
    found.actionCount `onNothing` Left "its actions are missing or not an array"
  random <- field 7 "random bytes" (bytesOf 8)
  let name = idOfHash found.hashed
      newer
        | version /= 1 = Just (UnknownVersion version)
        | otherwise = found.unknown
  pure case newer of
    Just part -> Waits name part
    Nothing -> either (Invalid name) (Valid name) do
      device <- field 1 "device" (bytesOf 16)
      previous <-
        if 2 `member` found.values
          then Just <$> field 2 "previous change" (bytesOf 16)
          else pure Nothing
      hlc <- Hlc <$> field 3 "wall time" wallTime <*> field 4 "counter" counter32
      isImport <- case lookup 6 found.values of
        Nothing -> Right False
        Just v
          | v == cborTrue -> Right True
          | otherwise -> Left "its import flag is not true"
      program <- field 8 "program" \case
        CText t -> Right t
        _ -> Left "it is not text"
      zone <- field 9 "time zone" minutes
      traverse_ Left found.problem
      pure Header {..}
  where
    field :: Word64 -> Text -> (CBOR -> Either Text a) -> Either Text a
    field key name decode = case lookup key found.values of
      Nothing -> Left ("it has no " <> name)
      Just v -> first (("its " <> name <> " is invalid: ") <>) (decode v)

counter32 :: CBOR -> Either Text Int64
counter32 v = do
  c <- int63 v
  when (c > maxCounter) $ Left "it is above 2^32 - 1"
  pure c

data ActionProblem
  = -- | (given the action's index)
    Unknown (Maybe Int -> UnknownPart)
  | Malformed Text

-- | The action with this index in its operation
readAction :: Int -> CBOR -> Either ActionProblem (Action LogTag)
readAction position = \case
  CMap fields -> do
    let field :: Word64 -> (CBOR -> Either Text a) -> Either ActionProblem a
        field key decode = case lookup (CUInt key) fields of
          Nothing -> Left (Malformed ("has no key " <> tshow key))
          Just v ->
            first
              (Malformed . (("has an invalid key " <> tshow key <> ": ") <>))
              (decode v)
        optional :: Word64 -> (CBOR -> Either Text a) -> Either ActionProblem (Maybe a)
        optional key decode
          | CUInt key `member` fields = Just <$> field key decode
          | otherwise = pure Nothing
        onlyKeys :: [Word64] -> Either ActionProblem ()
        onlyKeys known =
          for_ (Map.lookupMin (foldr (Map.delete . CUInt) fields known)) \(key, _) ->
            Left (Unknown (UnknownKey key))
        edge = Edge <$> field 1 nid <*> field 2 nid <*> field 3 nid
    -- no later version can give a kind to an action without one, but an
    -- unknown key still makes the operation wait; only keys that no action
    -- has count
    kind <- case field 0 int63 of
      Left e -> onlyKeys [0 .. 6] >> Left e
      Right kind -> Right kind
    case kind of
      1 -> onlyKeys [0 .. 3] >> AddEdge <$> edge
      2 -> onlyKeys [0 .. 4] >> RemoveEdge <$> edge <*> field 4 (tagList position)
      3 ->
        onlyKeys [0, 1, 5, 6]
          >> AddNode
            <$> field 1 nid
            <*> optional 5 time
            <*> optional 6 wallTime
      4 -> onlyKeys [0, 1, 4] >> RemoveNode <$> field 1 nid <*> field 4 (tagList position)
      5 -> do
        onlyKeys [0 .. 5]
        content <-
          field 2 hashOrNull >>= \case
            Nothing -> do
              when (any (`member` fields) [CUInt 3, CUInt 4]) . Left $
                Malformed "deletes data and has a size or content"
              pure Deleted
            Just digest -> do
              size <- field 3 int63
              inline <- optional 4 (contentOf digest size)
              pure (Content digest size inline)
        SetData <$> field 1 nid <*> pure content <*> field 5 (tagList position)
      _ -> Left (Unknown (const (UnknownKind kind)))
  _ -> Left (Malformed "is not a map")
  where
    hashOrNull = \case
      CNull -> Right Nothing
      CBytes digest | length digest == 32 -> Right (Just digest)
      _ -> Left "it is neither 32 bytes nor null"
    contentOf digest size = \case
      CBytes b
        | fromIntegral (length b) == size && contentHash b == digest -> Right b
        | otherwise -> Left "the content doesn't match its hash and size"
      _ -> Left "it is not bytes"
    time = \case
      CArray [wall, counter] -> Hlc <$> wallTime wall <*> counter32 counter
      _ -> Left "it is not a wall time and a counter"

-- | How far a local time is ahead of UTC, in minutes: less than a day
minutes :: CBOR -> Either Text Int
minutes v =
  wallTime v >>= \n ->
    if n > -1440 && n < 1440 then Right (fromIntegral n) else Left "it is a day or more"

-- | A list of tags, which must be in order, each once, in the action with this
-- index
tagList :: Int -> CBOR -> Either Text [LogTag]
tagList position = \case
  CArray values -> do
    tags <- for values \case
      CArray [change, i] -> TagOf <$> bytesOf 16 change <*> int63 i
      own@(CUInt _) -> do
        i <- int63 own
        when (i >= fromIntegral position) $
          Left "a tag of the same change is not that of an earlier action"
        pure (OwnTag i)
      _ -> Left "a tag is neither a change and an index nor an index"
    unless (and (zipWith (<) tags (drop 1 tags))) $
      Left "the tags are not in order, each once"
    pure tags
  _ -> Left "it is not an array"

spec_logOperation :: Spec
spec_logOperation = do
  let device = replicate 16 0xab
      n1 = smallNID 1
      n2 = smallNID 2
      tags count = [TagOf device (40 * i) | i <- [0 .. count - 1]]
      operation actions =
        Operation
          { device,
            previous = Just (replicate 16 0xcd),
            hlc = Hlc (-1000) 2,
            isImport = False,
            actions,
            random = replicate 8 0xef,
            program = "ge test",
            zone = -210
          }
      encoded op = either (error . show) id (encodeOperation op)
      everyKind =
        [ AddNode n1 (Just (Hlc (-5) 6)) (Just (-7)),
          SetData n1 (inlineContent "hello") (tags 3),
          AddEdge (Edge nilNID n1 n2),
          RemoveEdge (Edge nilNID n1 n2) (OwnTag 0 : OwnTag 2 : tags 1),
          SetData n2 Deleted [],
          RemoveNode n2 (tags 2)
        ]
  it "gives the same result wherever a window ends" do
    let op = operation everyKind
        (name, bytes) = encoded op
        largest = maximumEx (map (length . encodeCBOR . actionCBOR) everyKind)
        header = Header device op.previous op.hlc False op.random op.program op.zone 6
    for_ [largest .. fromIntegral (L.length bytes) + 1] \cap -> do
      let scanned = scan cap maximumSize bytes
      scanVerdict scanned `shouldBe` Valid name header
      scanActions scanned `shouldBe` everyKind
      -- also where the bytes come in chunks
      let chunked = scan cap maximumSize (L.fromChunks (map (toStrict . L.singleton) (L.unpack bytes)))
      scanVerdict chunked `shouldBe` Valid name header
      scanActions chunked `shouldBe` everyKind
    scanVerdict (scan (largest - 1) maximumSize bytes)
      `shouldSatisfy` \case NoId _ -> True; _ -> False
  it "names no operation that is larger than 4 GiB minus 60 bytes" do
    maximumSize `shouldBe` 4294967236
    let (name, bytes) = encoded (operation everyKind)
        idWithin limit = verdictId (scanVerdict (scan itemCap limit bytes))
    idWithin (L.length bytes) `shouldBe` Just name
    idWithin (L.length bytes - 1) `shouldBe` Nothing
  it "gives every cut a verdict" do
    let (_, bytes) = encoded (operation everyKind)
    for_ [0 .. L.length bytes - 1] \size ->
      verdictId (checkOperation (L.take size bytes)) `shouldBe` Nothing
  it "writes lists of tags in order, each tag once" do
    let own = [OwnTag 2, OwnTag 24, OwnTag 300]
        actions = replicate 301 (AddNode n1 Nothing Nothing)
        removing listed = operation (actions <> [RemoveNode n1 listed])
    lastMay (operationActions (snd (encoded (removing (reverse (own <> tags 5) <> tags 3)))))
      `shouldBe` Just (RemoveNode n1 (own <> tags 5))
  it "takes a tag of the same change only of an earlier action" $
    for_ [(0, True), (1, False), (2, False)] \(i, isValid) -> do
      let op = operation [AddNode n1 Nothing Nothing, RemoveNode n1 [OwnTag i]]
      (i, checkOperation (snd (encoded op))) `shouldSatisfy` \case
        (_, Valid _ _) -> isValid
        (_, Invalid _ _) -> not isValid
        _ -> False
  it "divides a removal whose list is too long" do
    let cap = 500
        parts = divideActionWithin cap id (RemoveNode n1 (reverse (tags 100)))
        removed = [ts | RemoveNode _ ts <- parts]
    length parts `shouldSatisfy` (> 1)
    parts `shouldSatisfy` all ((<= cap) . length . encodeCBOR . actionCBOR)
    removed `shouldSatisfy` all (isJust . unsnoc)
    concat removed `shouldBe` tags 100
    divideAction id (RemoveNode n1 (tags 100)) `shouldBe` [RemoveNode n1 (tags 100)]
    divideAction id (RemoveNode n1 []) `shouldBe` [RemoveNode n1 []]
  it "refuses an action over the item cap" $
    encodeOperation (operation [SetData n1 (inlineContent (replicate itemCap 0)) []])
      `shouldSatisfy` \case Left (ActionTooLarge _) -> True; _ -> False
