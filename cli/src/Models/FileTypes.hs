{-# LANGUAGE TemplateHaskell #-}

-- | The types of files that the programs know, from @shared/file-types.json@,
-- which every implementation uses
-- (docs/storage-sync-next/imports-types-and-migration.md, "Where the types come
-- from"). They count for a type that has no node in the graph yet.
module Models.FileTypes
  ( KnownType (..),
    knownTypes,
    knownType,
    knownWithExtension,
    knownAbove,
    reachable,
    spec_knownTypes,
  )
where

import Data.Aeson
import Data.Char (isAsciiLower, isDigit)
import Data.Text qualified as T
import Models.MimeType
import MyPrelude
import Utils.SharedFile
import Utils.Testing.External

data KnownType = KnownType
  { name :: MimeType,
    -- | the usual one first
    extensions :: [Text],
    -- | the more general types that lead directly to it
    kindOf :: [MimeType]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON KnownType where
  parseJSON = withObject "KnownType" \o -> do
    let mimeType t = maybe (fail (unpack t <> " is no MIME type")) pure (parseMimeType t)
    name <- o .: "mime" >>= mimeType
    extensions <- o .:? "extensions" .!= []
    kindOf <- o .:? "kindOf" .!= [] >>= traverse mimeType
    pure KnownType {..}

newtype Definitions = Definitions {types :: [KnownType]}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | In the order in which types with the same extension are preferred
knownTypes :: [KnownType]
knownTypes =
  either (error . ("shared/file-types.json: " <>)) definitionsTypes . eitherDecodeStrict $
    encodeUtf8 @Text $(sharedFile "file-types.json")

  where
    definitionsTypes (Definitions types) = types

knownType :: MimeType -> Maybe KnownType
knownType = (`lookup` byName)

byName :: Map MimeType KnownType
byName = mapFromList [(t.name, t) | t <- knownTypes]

knownWithExtension :: Text -> [KnownType]
knownWithExtension e = filter ((e `elem`) . (.extensions)) knownTypes

-- | The type and all that it is a kind of
knownAbove :: MimeType -> Set MimeType
knownAbove = reachable \m -> maybe [] (.kindOf) (knownType m)

-- | What can be reached from here, and this itself, also if there is a cycle
reachable :: (Ord a) => (a -> [a]) -> a -> Set a
reachable next = go mempty . pure
  where
    go seen = \case
      [] -> seen
      a : as
        | a `member` seen -> go seen as
        | otherwise -> go (insertSet a seen) (next a <> as)

spec_knownTypes :: Spec
spec_knownTypes = do
  it "has every type once" $ repeated (map (.name) knownTypes) `shouldBe` []
  it "has names in lowercase without parameters" $
    filter (not . isName) (map (.name) knownTypes) `shouldBe` []
  it "has extensions that a file name can have, each once in a type" do
    [(t.name, e) | t <- knownTypes, e <- t.extensions, not (isExtension e)] `shouldBe` []
    concatMap (repeated . (.extensions)) knownTypes `shouldBe` []
  it "has every type that another is a kind of" $
    [(t.name, k) | t <- knownTypes, k <- t.kindOf, isNothing (knownType k)] `shouldBe` []
  it "has no type that is a kind of itself" $
    [t.name | t <- knownTypes, any ((t.name `member`) . knownAbove) t.kindOf] `shouldBe` []
  it "has every type under text as a kind of plain text" $
    [t.name | t <- knownTypes, t.name.type' == "text", plain `notMember` knownAbove t.name] `shouldBe` []
  it "has several types for one extension only where the content decides" $
    repeated (concatMap (.extensions) knownTypes) `shouldBe` ["ts"]
  it "has the types that the rules name, and none for data that nothing is known of" $
    [ isJust (knownType (MimeType a b))
    | (a, b) <-
        [("text", "plain"), ("text", "noeol"), ("text", "markdown"), ("text", "uri-list"), ("application", "octet-stream")]
    ]
      `shouldBe` [True, True, True, True, False]
  where
    plain = MimeType "text" "plain"
    repeated :: (Ord a) => [a] -> [a]
    repeated as = [a | a : _ : _ <- group (sort as)]
    isName m =
      m.type' `elem` ["application", "audio", "font", "image", "message", "model", "text", "video"]
        && not (null m.subtype)
        && T.all (\c -> isAsciiLower c || isDigit c || c `elem` ['.', '+', '-']) m.subtype
    isExtension e = length e `elem` [1 .. 20] && T.all (\c -> isAsciiLower c || isDigit c) e
