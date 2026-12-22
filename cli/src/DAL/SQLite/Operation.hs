-- | Operations (docs/storage-sync.md, "Operations"): what one transaction
-- changed, as the actions that make it up, its tags and its timestamp; and
-- their encoding, the bytes that are synced.
--
-- Encoding is deterministic, so that every implementation writes the same
-- bytes for the same operation. Decoding has two phases: the bytes must be
-- one item of the CBOR that operations use ("DAL.SQLite.CBOR"), and that
-- item must be an operation of format version 1, or at least say which
-- device and seq it has ('OtherVersion').
module DAL.SQLite.Operation
  ( -- * Tags and clocks
    Tag (..),
    Hlc (..),
    nextHlc,

    -- * Operations
    Action (..),
    Operation (..),
    OperationAction (..),
    formatVersion,
    fullyDecoded,
    maximumOperationSize,
    seedOperationSize,

    -- * Encoding
    encodeOperation,
    encodedActionSize,
    encodedSizeWith,
    Decoded (..),
    decodeOperation,

    -- * Fields, shared with "DAL.Log.Operation"
    maxCounter,
    uint,
    int63,
    sequenceNumber,
    deviceId,
    nid,

    -- * Tests
    spec_nextHlc,
    spec_operation,
  )
where

import Control.Monad (zipWithM)
import DAL.SQLite.CBOR
import Data.List (scanl)
import Data.Map.Strict qualified as Map
import Models.Edge
import Models.NID
import MyPrelude
import Utils.Base62 (isBase62Char)
import Utils.Testing.External

-- | What identifies an add action: the operation's device and sequence
-- number, and the action's index in it. Tags are ordered as removed tags
-- are listed: by the device's bytes, then the sequence number, then the
-- index.
data Tag = Tag ByteString Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | A timestamp of the hybrid logical clock: milliseconds since the epoch,
-- and a counter below 2^32
data Hlc = Hlc Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | The timestamp of a local event, given the physical clock, after the
-- given one
nextHlc :: Int64 -> Hlc -> Hlc
nextHlc now (Hlc wall counter)
  | now > wall = Hlc now 0
  | counter >= maxCounter = Hlc (wall + 1) 0
  | otherwise = Hlc wall (counter + 1)

maxCounter :: Int64
maxCounter = 0xffffffff

-- | A change, as an action of an operation
data Action
  = AddEdge (Edge Text)
  | -- | with the tags of the edge that it removes
    RemoveEdge (Edge Text) [Tag]
  | AddNode NID
  | -- | with the node's tags that it removes
    RemoveNode NID [Tag]
  | -- | the hash and the size of the node's new data, or none
    SetData NID (Maybe (ByteString, Int64))
  deriving stock (Eq, Show, Generic)

-- | An operation as its encoding has it: what a reader of format version 1
-- knows of it, and what it doesn't (map keys that it doesn't know, with
-- their values), which an encoding keeps
data Operation = Operation
  { device :: ByteString,
    seqNumber :: Int64,
    hlc :: Hlc,
    actions :: [OperationAction],
    -- | the keys of the operation that format version 1 doesn't have
    unknownKeys :: Map CBOR CBOR
  }
  deriving stock (Eq, Show, Generic)

data OperationAction
  = -- | with the keys of the action that format version 1 doesn't have
    KnownAction Action (Map CBOR CBOR)
  | -- | an action of a kind that format version 1 doesn't have: its kind,
    -- and its other keys
    UnknownAction Int64 (Map CBOR CBOR)
  deriving stock (Eq, Show, Generic)

-- | The format version that this program writes and reads
formatVersion :: Word64
formatVersion = 1

-- | Whether a reader of format version 1 knows all of the operation: it
-- has no action of an unknown kind and no unknown map key
fullyDecoded :: Operation -> Bool
fullyDecoded op = null op.unknownKeys && all known op.actions
  where
    known = \case
      KnownAction _ unknown -> null unknown
      UnknownAction _ _ -> False

-- | How large an operation's encoding may be: 64 MiB
maximumOperationSize :: Int
maximumOperationSize = 64 * 1024 * 1024

-- | How large a seed operation's encoding may be, unless one action alone
-- needs more (docs/storage-sync.md, "Seed operations"): 4 MiB
seedOperationSize :: Int
seedOperationSize = 4 * 1024 * 1024

-- | The deterministic encoding of the operation. A list of removed tags is
-- written in order, each tag once.
encodeOperation :: Operation -> ByteString
encodeOperation op =
  encodeCBOR . CMap $
    fields
      [ (0, CUInt formatVersion),
        (1, CBytes op.device),
        (2, int op.seqNumber),
        (3, int wall),
        (4, int counter),
        (5, CArray (map encodeAction op.actions))
      ]
      -- what the operation has stays what it is
      <> op.unknownKeys
  where
    Hlc wall counter = op.hlc

-- | The size of an action's encoding
encodedActionSize :: Action -> Int
encodedActionSize action =
  length (encodeCBOR (encodeAction (KnownAction action mempty)))

-- | The size of the operation's encoding if it had, instead of its actions,
-- this many actions whose encodings take this many bytes
encodedSizeWith :: Operation -> Int -> Int -> Int
encodedSizeWith op count actionBytes =
  length (encodeOperation op {actions = []}) - 1 + arrayHead + actionBytes
  where
    -- the head of the array of actions, which grows with their count
    arrayHead
      | count < 24 = 1
      | count < 0x100 = 2
      | count < 0x10000 = 3
      | count < 0x100000000 = 5
      | otherwise = 9

-- | The fields of a map with these unsigned-integer keys
fields :: [(Word64, CBOR)] -> Map CBOR CBOR
fields entries = mapFromList [(CUInt k, v) | (k, v) <- entries]

encodeAction :: OperationAction -> CBOR
encodeAction = \case
  KnownAction action unknown -> CMap (fields (actionFields action) <> unknown)
  UnknownAction k unknown -> CMap (fields [(0, int k)] <> unknown)
  where
    actionFields = \case
      AddEdge e -> kind 1 : edgeFields e
      RemoveEdge e tags -> kind 2 : edgeFields e <> [(4, encodeTags tags)]
      AddNode n -> [kind 3, (1, node n)]
      RemoveNode n tags -> [kind 4, (1, node n), (4, encodeTags tags)]
      SetData n Nothing -> [kind 5, (1, node n), (2, CNull)]
      SetData n (Just (digest, size)) ->
        [kind 5, (1, node n), (2, CBytes digest), (3, int size)]
    kind k = (0, CUInt k)
    edgeFields e = [(1, node e.source), (2, CText e.transition), (3, node e.sink)]
    node = CText . nidRepresentation
    encodeTags tags =
      CArray
        [ CArray [CBytes d, int s, int i]
        | Tag d s i <- toList (setFromList tags :: Set Tag)
        ]

int :: Int64 -> CBOR
int = CUInt . fromIntegral

-- | What the bytes of an operation are
data Decoded
  = -- | an operation of format version 1
    Version1 Operation
  | -- | an operation of another format version: its version, its device
    -- and its seq, which is all that a reader of version 1 reads of it
    OtherVersion Word64 ByteString Int64
  | -- | not an operation, and why
    Invalid Text
  deriving stock (Eq, Show, Generic)

-- | Decode the bytes of an operation, in two phases: they must be one item
-- of the CBOR that operations use, and that item must be an operation.
decodeOperation :: ByteString -> Decoded
decodeOperation bytes
  | length bytes > maximumOperationSize =
      Invalid "the operation is larger than 64 MiB"
  | otherwise = either Invalid id do
      value <- first ("its bytes are not CBOR as operations have it: " <>) (decodeCBOR bytes)
      entries <- case value of
        CMap entries -> Right entries
        _ -> Left "it is not a map"
      let field :: Word64 -> Text -> (CBOR -> Either Text a) -> Either Text a
          field = requiredField "the operation" entries
      version <- field 0 "format version" uint
      device <- field 1 "device" deviceId
      seqNumber <- field 2 "seq" sequenceNumber
      if version /= formatVersion
        then Right (OtherVersion version device seqNumber)
        else do
          wall <- field 3 "HLC wall" int63
          counter <- field 4 "HLC counter" \v -> do
            c <- int63 v
            when (c > maxCounter) . Left $ "it is above 2^32 - 1"
            pure c
          actions <- field 5 "actions" \case
            CArray actions -> zipWithM decodeAction [0 :: Int ..] actions
            _ -> Left "it is not an array"
          pure . Version1 $
            Operation
              { device,
                seqNumber,
                hlc = Hlc wall counter,
                actions,
                unknownKeys = withoutKeys [0 .. 5] entries
              }

decodeAction :: Int -> CBOR -> Either Text OperationAction
decodeAction position = \case
  CMap entries -> do
    let field :: Word64 -> Text -> (CBOR -> Either Text a) -> Either Text a
        field = requiredField ("action " <> tshow position) entries
        known fieldKeys action =
          KnownAction action (withoutKeys (0 : fieldKeys) entries)
        edge = Edge <$> field 1 "source" nid <*> field 2 "label" label <*> field 3 "sink" nid
    field 0 "kind" int63 >>= \case
      1 -> known [1, 2, 3] . AddEdge <$> edge
      2 -> known [1, 2, 3, 4] <$> (RemoveEdge <$> edge <*> field 4 "removed tags" tags)
      3 -> known [1] . AddNode <$> field 1 "node" nid
      4 -> known [1, 4] <$> (RemoveNode <$> field 1 "node" nid <*> field 4 "removed tags" tags)
      5 -> do
        n <- field 1 "node" nid
        value <-
          field 2 "blob hash" \case
            CNull -> Right Nothing
            CBytes digest
              | length digest == 32 -> Right (Just digest)
            _ -> Left "it is neither 32 bytes nor null"
        known [1, 2, 3] . SetData n <$> case value of
          Nothing -> do
            when (CUInt 3 `member` entries) . Left $
              "action " <> tshow position <> " has a size but no blob hash"
            pure Nothing
          Just digest -> Just . (digest,) <$> field 3 "size" int63
      kind -> Right (UnknownAction kind (withoutKeys [0] entries))
  _ -> Left $ "action " <> tshow position <> " is not a map"
  where
    tags = \case
      CArray values -> do
        decoded <- traverse tag values
        unless (and (zipWith (<) decoded (drop 1 decoded))) $
          Left "they are not in order, each once"
        pure decoded
      _ -> Left "it is not an array"
    tag = \case
      CArray [d, CUInt s, CUInt i] ->
        Tag <$> deviceId d <*> int63 (CUInt s) <*> int63 (CUInt i)
      _ -> Left "one of them is not an array of a device, a seq and an index"

-- | The value of a field of a map that must have it, decoded
requiredField ::
  -- | what the map is
  Text ->
  Map CBOR CBOR ->
  Word64 ->
  -- | what the field is
  Text ->
  (CBOR -> Either Text a) ->
  Either Text a
requiredField what entries key name decode =
  case lookup (CUInt key) entries of
    Nothing -> Left $ what <> " has no " <> name <> " (key " <> tshow key <> ")"
    Just value ->
      first (\e -> "the " <> name <> " of " <> what <> " is invalid: " <> e) (decode value)

withoutKeys :: [Word64] -> Map CBOR CBOR -> Map CBOR CBOR
withoutKeys known entries = foldr (Map.delete . CUInt) entries known

uint :: CBOR -> Either Text Word64
uint = \case
  CUInt n -> Right n
  _ -> Left "it is not an unsigned integer"

-- | An unsigned integer below 2^63, which SQLite's integers hold
int63 :: CBOR -> Either Text Int64
int63 v = do
  n <- uint v
  when (n > fromIntegral (maxBound :: Int64)) $ Left "it is not below 2^63"
  pure (fromIntegral n)

sequenceNumber :: CBOR -> Either Text Int64
sequenceNumber v = do
  n <- int63 v
  when (n == 0) $ Left "it is 0, and seqs start at 1"
  pure n

deviceId :: CBOR -> Either Text ByteString
deviceId = \case
  CBytes d | length d == 16 -> Right d
  _ -> Left "it is not 16 bytes"

nid :: CBOR -> Either Text NID
nid = \case
  CText t
    | length t == nidDigits && all isBase62Char t -> Right (unsafeNID t)
  _ -> Left "it is not a node id (12 base 62 digits)"

label :: CBOR -> Either Text Text
label = \case
  CText t
    | '\0' `elem` t -> Left "it has the character U+0000 in it"
    | otherwise -> Right t
  _ -> Left "it is not text"

spec_nextHlc :: Spec
spec_nextHlc = do
  it "takes the physical clock when it is ahead" $
    nextHlc 10 (Hlc 5 3) `shouldBe` Hlc 10 0
  it "counts on when the physical clock is behind or the same" do
    nextHlc 5 (Hlc 5 3) `shouldBe` Hlc 5 4
    nextHlc 4 (Hlc 5 3) `shouldBe` Hlc 5 4
  it "moves the wall clock on when the counter would overflow" $
    nextHlc 4 (Hlc 5 0xffffffff) `shouldBe` Hlc 6 0
  let clocks = do
        now <- choose (0, 2000)
        wall <- choose (0, 2000)
        counter <- oneof [choose (0, 5), choose (maxCounter - 2, maxCounter)]
        pure (now, Hlc wall counter)
  it "always moves the clock on, and never behind the physical clock" $
    forAll clocks \(now, clock@(Hlc _ _)) ->
      let next@(Hlc wall counter) = nextHlc now clock
       in next > clock && wall >= now && counter <= maxCounter && counter >= 0
  it "gives a later timestamp to every later event" $
    forAll (listOf (choose (0, 50))) \nows ->
      let stamps = drop 1 (scanl (flip nextHlc) (Hlc 0 0) nows)
       in and (zipWith (<) stamps (drop 1 stamps))

spec_operation :: Spec
spec_operation = do
  let device = replicate 16 0xab
      n1 = smallNID 1
      n2 = smallNID 2
      operation actions = Operation device 3 (Hlc 1000 2) actions mempty
      roundTrips op =
        decodeOperation (encodeOperation op) `shouldBe` Version1 op
  it "decodes what it encodes" $
    roundTrips . operation $
      map
        (`KnownAction` mempty)
        [ AddNode n1,
          AddEdge (Edge n1 "a b" n2),
          RemoveEdge (Edge n1 "x" n2) [Tag device 1 0, Tag device 2 1],
          RemoveNode n2 [Tag device 1 1],
          SetData n1 (Just (replicate 32 1, 5)),
          SetData n2 Nothing
        ]
  it "writes removed tags in order, each once" do
    let other = replicate 16 0x01
        written =
          operation [KnownAction (RemoveNode n1 [Tag device 2 0, Tag other 9 9, Tag device 1 5, Tag device 2 0]) mempty]
    decodeOperation (encodeOperation written)
      `shouldBe` Version1
        (operation [KnownAction (RemoveNode n1 [Tag other 9 9, Tag device 1 5, Tag device 2 0]) mempty])
  it "keeps what it doesn't know" do
    let op =
          ( operation
              [ UnknownAction 99 (singletonMap (CUInt 1) (CText "x")),
                KnownAction (AddNode n1) (singletonMap (CText "note") (CFloat16 0x3c00))
              ]
          )
            { unknownKeys = singletonMap (CUInt 6) (CNegative 0)
            }
    roundTrips op
    fullyDecoded op `shouldBe` False
    fullyDecoded (operation []) `shouldBe` True
  it "refuses a label with U+0000 in it" $
    decodeOperation (encodeOperation (operation [KnownAction (AddEdge (Edge n1 "a\0" n2)) mempty]))
      `shouldSatisfy` \case Invalid _ -> True; _ -> False
  it "knows the size of an encoding from those of its actions" $
    for_ [0, 1, 23, 24, 255, 256, 300] \count -> do
      let actions =
            [ if even i then AddNode n1 else AddEdge (Edge n1 (tshow i) n2)
            | i <- [1 .. count :: Int]
            ]
          op = operation (map (`KnownAction` mempty) actions)
      encodedSizeWith (operation []) count (sum (map encodedActionSize actions))
        `shouldBe` length (encodeOperation op)
