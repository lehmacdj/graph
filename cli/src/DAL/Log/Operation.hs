-- | Operations of the design to build (docs/storage-sync-next/operations.md,
-- format version 1): one change of a device
module DAL.Log.Operation
  ( -- * Operations
    Operation (..),
    Action (..),
    Content (..),
    inlineContent,
    contentHash,

    -- * Writing
    encodeOperation,
    encodeAction,
    encodeAroundActions,
    LimitError (..),
    maximumWrittenSize,
    divideAction,

    -- * Reading
    Verdict (..),
    Header (..),
    UnknownPart (..),
    checkOperation,
    operationActions,
    decodeOperation,
    verdictId,

    -- * Tests
    spec_logOperation,
  )
where

import Crypto.Hash (SHA256 (..), hashWith)
import DAL.Log.Items
import DAL.SQLite.CBOR
import DAL.SQLite.Operation
  ( Hlc (..),
    Tag (..),
    deviceId,
    int63,
    maxCounter,
    nid,
    sequenceNumber,
    uint,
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
    seqNumber :: Int64,
    hlc :: Hlc,
    -- | whether this is an import of node files, whose timestamp counts for no
    -- node's times
    isImport :: Bool,
    actions :: [Action]
  }
  deriving stock (Eq, Show, Generic)

-- | One entry of an operation. Lists of tags are encoded in order, each tag
-- once, whatever their order here.
data Action
  = -- | the label is a node too
    AddEdge (Edge NID)
  | -- | with the tags of the edge that it removes
    RemoveEdge (Edge NID) [Tag]
  | -- | with the node's creation time, if it is older than the operation, and
    -- the wall time at which the file or folder that it is imported from was
    -- modified, which counts for nothing
    AddNode NID (Maybe Hlc) (Maybe Int64)
  | -- | with the node's tags that it removes
    RemoveNode NID [Tag]
  | -- | with the tags of the data versions that it replaces
    SetData NID Content [Tag]
  deriving stock (Eq, Show, Generic)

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

-- | The largest operation that a writer writes: 512 MiB. Readers accept
-- larger ones.
maximumWrittenSize :: Int64
maximumWrittenSize = 512 * 1024 * 1024

-- | The deterministic encoding
encodeOperation :: Operation -> Either LimitError LByteString
encodeOperation op = do
  actions <- traverse encodeAction op.actions
  let (before, after) = encodeAroundActions Header {actionCount = length op.actions, ..}
      encoded = L.fromChunks ([before] <> actions <> [after])
      size = L.length encoded
  when (size > maximumWrittenSize) $ Left (ChangeTooLarge size)
  pure encoded
  where
    Operation {device, seqNumber, hlc, isImport} = op

-- | The encoding of an action, which must fit within the item cap
encodeAction :: Action -> Either LimitError ByteString
encodeAction action
  | length encoded > itemCap = Left (ActionTooLarge (length encoded))
  | otherwise = Right encoded
  where
    encoded = encodeCBOR (actionCBOR action)

-- | What an encoded operation has before and after its actions
encodeAroundActions :: Header -> (ByteString, ByteString)
encodeAroundActions h =
  ( build $
      encodeHead 5 (if h.isImport then 7 else 6)
        <> field 0 (CUInt 1)
        <> field 1 (CBytes h.device)
        <> field 2 (int h.seqNumber)
        <> field 3 (int wall)
        <> field 4 (int counter)
        <> cbor (CUInt 5)
        <> encodeHead 4 (fromIntegral h.actionCount),
    build (if h.isImport then field 6 cborTrue else mempty)
  )
  where
    Hlc wall counter = h.hlc
    build = toStrict . Builder.toLazyByteString
    cbor = Builder.byteString . encodeCBOR
    field key value = cbor (CUInt key) <> cbor value

actionCBOR :: Action -> CBOR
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
    list = CArray . map tagCBOR . inOrder

tagCBOR :: Tag -> CBOR
tagCBOR (Tag d s i) = CArray [CBytes d, int s, int i]

inOrder :: [Tag] -> [Tag]
inOrder tags = toList (setFromList tags :: Set Tag)

int :: Int64 -> CBOR
int n
  | n < 0 = CNegative (fromIntegral (-1 - n))
  | otherwise = CUInt (fromIntegral n)

-- | A wall time, the only kind of integer that can be negative
wallTime :: CBOR -> Either Text Int64
wallTime = \case
  CNegative n
    | n <= fromIntegral (maxBound :: Int64) -> Right (-1 - fromIntegral n)
    | otherwise -> Left "it is below -2^63"
  v -> int63 v

cborTrue :: CBOR
cborTrue = CSimple 21

-- | The same change as actions that fit within the item cap: a removal whose
-- list is too long becomes several removals of disjoint runs of its tags.
-- Divide actions before counting on their indexes in the operation.
divideAction :: Action -> [Action]
divideAction = divideActionWithin itemCap

divideActionWithin :: Int -> Action -> [Action]
divideActionWithin cap = \case
  RemoveEdge e removed -> RemoveEdge e <$> runs (RemoveEdge e []) removed
  RemoveNode n removed -> RemoveNode n <$> runs (RemoveNode n []) removed
  action -> [action]
  where
    runs empty tags = go [] 0 (inOrder tags)
      where
        -- an empty list has a head of 1 byte, and no list's is over 5
        room = cap - (length (encodeCBOR (actionCBOR empty)) + 4)
        go run _ [] = [reverse run]
        go run size (t : ts)
          | size + tagSize > room, not (null run) = reverse run : go [t] tagSize ts
          | otherwise = go (t : run) (size + tagSize) ts
          where
            tagSize = length (encodeCBOR (tagCBOR t))

-- * Reading

-- | What a reader makes of the bytes of an operation
-- (docs/storage-sync-next/unknown-and-invalid-operations.md)
data Verdict
  = Valid Header
  | -- | a newer program wrote the operation of this device and seq: it waits
    -- whole for an upgrade, and so do the later ones of its device
    Waits ByteString Int64 UnknownPart
  | -- | the operation of this device and seq applies as nothing, and why
    Invalid ByteString Int64 Text
  | -- | the segment that holds it is invalid, and why
    NoIdentity Text
  deriving stock (Eq, Show, Generic)

-- | What a valid operation says besides its actions
data Header = Header
  { device :: ByteString,
    seqNumber :: Int64,
    hlc :: Hlc,
    isImport :: Bool,
    actionCount :: Int
  }
  deriving stock (Eq, Show, Generic)

-- | The first part of an operation that this version doesn't know
data UnknownPart
  = UnknownVersion Word64
  | UnknownKind Int64
  | -- | a key of the operation, or of the action with this index
    UnknownKey CBOR (Maybe Int)
  deriving stock (Eq, Show, Generic)

-- | The device and seq of the operation, if they can be read
verdictId :: Verdict -> Maybe (ByteString, Int64)
verdictId = \case
  Valid h -> Just (h.device, h.seqNumber)
  Waits device seqNumber _ -> Just (device, seqNumber)
  Invalid device seqNumber _ -> Just (device, seqNumber)
  NoIdentity _ -> Nothing

-- | What the bytes are. Large operations are read one item at a time.
checkOperation :: LByteString -> Verdict
checkOperation = scanVerdict . scan itemCap

-- | The actions of an operation that 'checkOperation' found valid, read one
-- after another as they are needed
operationActions :: LByteString -> [Action]
operationActions = scanActions . scan itemCap

-- | What the bytes are, with the operation if it is valid. For operations
-- that are small enough to hold in memory.
decodeOperation :: LByteString -> (Verdict, Maybe Operation)
decodeOperation bytes = case checkOperation bytes of
  verdict@(Valid Header {..}) ->
    (verdict, Just Operation {actions = operationActions bytes, ..})
  verdict -> (verdict, Nothing)

-- | The actions that are valid by themselves, and then the verdict on the
-- whole, produced as the bytes are read
data Scan
  = Scanned Action ~Scan
  | Finished Verdict

scanVerdict :: Scan -> Verdict
scanVerdict = \case
  Scanned _ later -> scanVerdict later
  Finished verdict -> verdict

scanActions :: Scan -> [Action]
scanActions = \case
  Scanned action later -> action : scanActions later
  Finished _ -> []

-- | What decides the verdict, as far as it has been read
data Found = Found
  { -- | the values of the known keys, without the actions
    values :: Map Word64 CBOR,
    actionCount :: Maybe Int,
    unknown :: Maybe UnknownPart,
    problem :: Maybe Text
  }

scan :: Int -> LByteString -> Scan
scan cap bytes =
  orMalformed (takeHead 5 (input cap bytes)) \case
    Nothing -> Finished (NoIdentity "it is not a map")
    Just (count, afterHead) ->
      entries count Nothing (Found mempty Nothing Nothing Nothing) afterHead
  where
    orMalformed :: Either Text a -> (a -> Scan) -> Scan
    orMalformed result continue = either (Finished . NoIdentity) continue result

    entries :: Word64 -> Maybe ByteString -> Found -> Input -> Scan
    entries 0 _ found i
      | atEnd i = Finished (verdictOf found)
      | otherwise = Finished (NoIdentity "there are bytes after its end")
    entries count previous found i =
      orMalformed (takeItemWithEncoding 1 i) \((key, encoding), afterKey) ->
        if maybe False (>= encoding) previous
          then Finished (NoIdentity "its keys are not in order, each once")
          else value key found afterKey (entries (count - 1) (Just encoding))

    -- the head of an array isn't part of an item, and its elements are
    value :: CBOR -> Found -> Input -> (Found -> Input -> Scan) -> Scan
    value key found i continue =
      orMalformed (takeHead 4 i) \case
        Just (count, afterHead)
          | key == CUInt 5 -> actions count 0 found' afterHead
          | otherwise -> elements count afterHead
        Nothing ->
          orMalformed (takeItem 1 i) \(v, after) -> continue (withValue v) after
      where
        found'
          | known = found
          | otherwise = found {unknown = found.unknown <|> Just (UnknownKey key Nothing)}
        known = case key of
          CUInt k -> k <= 6
          _ -> False
        withValue v = case key of
          CUInt k | known -> found' {values = insertMap k v found'.values}
          _ -> found'
        -- (no known field but the actions is an array, so what is in it
        -- doesn't matter)
        elements :: Word64 -> Input -> Scan
        elements 0 after = continue (withValue (CArray [])) after
        elements count after =
          orMalformed (takeItem 2 after) \(_, after') -> elements (count - 1) after'
        actions :: Word64 -> Int -> Found -> Input -> Scan
        actions 0 position f after = continue f {actionCount = Just position} after
        actions count position f after =
          orMalformed (takeItem 2 after) \(element, after') ->
            let next f' = actions (count - 1) (position + 1) f' after'
             in case readAction element of
                  Right action -> Scanned action (next f)
                  Left (Unknown part) ->
                    next f {unknown = f.unknown <|> Just (part (Just position))}
                  Left (Malformed e) ->
                    next f {problem = f.problem <|> Just ("action " <> tshow position <> " " <> e)}

-- | (in the order of the table in unknown-and-invalid-operations.md)
verdictOf :: Found -> Verdict
verdictOf found = either NoIdentity id do
  version <- field 0 "format version" uint
  device <- field 1 "device" deviceId
  seqNumber <- field 2 "seq" sequenceNumber
  let newer
        | version /= 1 = Just (UnknownVersion version)
        | otherwise = found.unknown
  pure case newer of
    Just part -> Waits device seqNumber part
    Nothing -> either (Invalid device seqNumber) Valid do
      hlc <- Hlc <$> field 3 "wall time" wallTime <*> field 4 "counter" counter32
      isImport <- case lookup 6 found.values of
        Nothing -> Right False
        Just v
          | v == cborTrue -> Right True
          | otherwise -> Left "its import flag is not true"
      actionCount <-
        found.actionCount `onNothing` Left "its actions are missing or not an array"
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

readAction :: CBOR -> Either ActionProblem Action
readAction = \case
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
      2 -> onlyKeys [0 .. 4] >> RemoveEdge <$> edge <*> field 4 tagList
      3 ->
        onlyKeys [0, 1, 5, 6]
          >> AddNode
            <$> field 1 nid
            <*> optional 5 time
            <*> optional 6 wallTime
      4 -> onlyKeys [0, 1, 4] >> RemoveNode <$> field 1 nid <*> field 4 tagList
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
        SetData <$> field 1 nid <*> pure content <*> field 5 tagList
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

-- | A list of tags, which must be in order, each once
tagList :: CBOR -> Either Text [Tag]
tagList = \case
  CArray values -> do
    tags <- for values \case
      CArray [d, s, i] -> Tag <$> deviceId d <*> int63 s <*> int63 i
      _ -> Left "a tag is not a device, a seq and an index"
    unless (and (zipWith (<) tags (drop 1 tags))) $
      Left "the tags are not in order, each once"
    pure tags
  _ -> Left "it is not an array"

spec_logOperation :: Spec
spec_logOperation = do
  let device = replicate 16 0xab
      n1 = smallNID 1
      n2 = smallNID 2
      tags count = [Tag device (40 * s) 0 | s <- [0 .. count - 1]]
      operation = Operation device 3 (Hlc (-1000) 2) False
      encoded op = either (error . show) id (encodeOperation op)
      everyKind =
        [ AddNode n1 (Just (Hlc (-5) 6)) (Just (-7)),
          SetData n1 (inlineContent "hello") (tags 3),
          AddEdge (Edge nilNID n1 n2),
          RemoveEdge (Edge nilNID n1 n2) (tags 1),
          SetData n2 Deleted [],
          RemoveNode n2 (tags 2)
        ]
  it "gives the same result wherever a window ends" do
    let bytes = encoded (operation everyKind)
        largest = maximumEx (map (length . encodeCBOR . actionCBOR) everyKind)
    for_ [largest .. fromIntegral (L.length bytes) + 1] \cap -> do
      let scanned = scan cap bytes
      scanVerdict scanned `shouldBe` Valid (Header device 3 (Hlc (-1000) 2) False 6)
      scanActions scanned `shouldBe` everyKind
      -- also where the bytes come in chunks
      let chunked = L.fromChunks (map (toStrict . L.singleton) (L.unpack bytes))
      scanActions (scan cap chunked) `shouldBe` everyKind
    scanVerdict (scan (largest - 1) bytes)
      `shouldSatisfy` \case NoIdentity _ -> True; _ -> False
  it "gives every cut a verdict" do
    let bytes = encoded (operation everyKind)
    for_ [0 .. L.length bytes - 1] \size ->
      verdictId (checkOperation (L.take size bytes)) `shouldBe` Nothing
  it "writes lists of tags in order, each tag once" $
    operationActions (encoded (operation [RemoveNode n1 (reverse (tags 5) <> tags 3)]))
      `shouldBe` [RemoveNode n1 (tags 5)]
  it "divides a removal whose list is too long" do
    let cap = 500
        parts = divideActionWithin cap (RemoveNode n1 (reverse (tags 100)))
        removed = [ts | RemoveNode _ ts <- parts]
    length parts `shouldSatisfy` (> 1)
    parts `shouldSatisfy` all ((<= cap) . length . encodeCBOR . actionCBOR)
    removed `shouldSatisfy` all (isJust . unsnoc)
    concat removed `shouldBe` tags 100
    divideAction (RemoveNode n1 (tags 100)) `shouldBe` [RemoveNode n1 (tags 100)]
    divideAction (RemoveNode n1 []) `shouldBe` [RemoveNode n1 []]
  it "refuses an action over the item cap" $
    encodeOperation (operation [SetData n1 (inlineContent (replicate itemCap 0)) []])
      `shouldSatisfy` \case Left (ActionTooLarge _) -> True; _ -> False
