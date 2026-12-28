-- | Paths that begin with a name of a type, its MIME type or an extension
-- (docs/storage-sync-next/imports-types-and-migration.md, "Media types and file
-- extensions")
module Graph.TypeNames
  ( TypeName (..),
    onTypeNames,
    typeNamesIn,
    spec_typeNames,
  )
where

import Data.Functor.Const (Const (..))
import Graph.SystemNodes
import Models.MimeType
import Models.NID
import Models.Path.ParsedPath
import MyPrelude hiding (member)
import Utils.Testing

data TypeName = ByMimeType MimeType | ByExtension Text
  deriving stock (Eq, Show)

-- | Change every name of a type that the path begins with, if it starts from the
-- node. Given is what follows the name. A type that is chosen for it is named
-- after it, by its id.
onTypeNames ::
  (Applicative m) =>
  NID ->
  (TypeName -> [ParsedPath] -> m (Maybe NID)) ->
  ParsedPath ->
  m ParsedPath
onTypeNames here choice = go (At here) []
  where
    go place after p = case (steps p, place) of
      (root@(Absolute n) : rest, _)
        | n `elem` [mimeTypesNID, fileExtensionsNID] -> under root (At n) rest
      (l@(Literal (ByText type')) : rest, At n)
        | n == mimeTypesNID -> under l (Under type') rest
        | n == fileExtensionsNID -> named l (ByExtension type') rest
      (l@(Literal (ByText subtype)) : rest, Under type') ->
        named l (ByMimeType MimeType {type', subtype}) rest
      (first' : rest, _) -> joined . (: rest) <$> within place (rest <> after) first'
      ([], _) -> pure p
      where
        under step place' = \case
          [] -> pure p
          rest -> joined . (step :) . steps <$> go place' after (joined rest)
        named step name rest =
          choice name (rest <> after) <&> \t -> joined (step : map Absolute (toList t) <> rest)
    within place after = \case
      Union k l r -> Union k <$> go place after l <*> go place after r
      DefaultUnion () l r -> DefaultUnion () <$> go place after l <*> go place after r
      l :& r -> (:&) <$> go place after l <*> go place after r
      Directive at' (Override settings p) -> Directive at' . Override settings <$> go place after p
      p -> pure p
    steps = \case
      l :/ r -> steps l <> steps r
      p -> [p]
    joined = \case
      [] -> One
      p : ps -> foldl' (:/) p ps

-- | Where a path has come to: a node, or a top-level type
data Place = At NID | Under Text

-- | The names of types that the path begins with, each with what follows it
typeNamesIn :: NID -> ParsedPath -> [(TypeName, [ParsedPath])]
typeNamesIn here = getConst . onTypeNames here \name after -> Const [(name, after)]

spec_typeNames :: Spec
spec_typeNames = do
  let ts = Absolute fileExtensionsNID :/ Literal "ts"
      png = Absolute mimeTypesNID :/ Literal "image" :/ Literal "png"
      n = smallNID
      member = Literal memberLabel
      changed = runIdentity . onTypeNames (n 1) \_ _ -> pure (Just (n 9))
  it "names the type that was chosen" do
    changed ts `shouldBe` (ts :/ Absolute (n 9))
    changed (png :/ member :/ Absolute (n 2)) `shouldBe` (png :/ Absolute (n 9) :/ member :/ Absolute (n 2))
    changed ((ts :|| png) :/ member) `shouldBe` ((ts :/ Absolute (n 9) :|| png :/ Absolute (n 9)) :/ member)
  it "finds the names in a group" do
    let types = Absolute mimeTypesNID :/ Literal "text"
    changed (types :/ (Literal "a" :& Literal "b") :/ member)
      `shouldBe` (types :/ (Literal "a" :/ Absolute (n 9) :& Literal "b" :/ Absolute (n 9)) :/ member)
    typeNamesIn (n 1) (Absolute fileExtensionsNID :/ (Literal "md" :& Literal "ts"))
      `shouldBe` [(ByExtension "md", []), (ByExtension "ts", [])]
  it "leaves other paths" do
    for_ [Literal "ts", Absolute mimeTypesNID :/ Literal "image", Absolute (n 3) :/ Literal "a" :/ Literal "b"] \p ->
      changed p `shouldBe` p
  it "finds names from the node where the path starts, and what follows them" do
    typeNamesIn fileExtensionsNID (Literal "ts" :/ member) `shouldBe` [(ByExtension "ts", [member])]
    typeNamesIn (n 1) ((ts :& One) :/ member) `shouldBe` [(ByExtension "ts", [member])]
    typeNamesIn (n 1) (Literal "ts") `shouldBe` []
