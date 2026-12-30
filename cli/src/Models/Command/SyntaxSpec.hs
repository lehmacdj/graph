{-# LANGUAGE TemplateHaskell #-}

module Models.Command.SyntaxSpec where

import Data.Aeson (Value (..), object)
import Data.Aeson.Key qualified as Key
import Models.Command
import Models.Command.Parse
import Models.NID
import Models.Path.ParsedPath
import MyPrelude
import System.Environment (lookupEnv)
import Utils.SharedFile (sharedFile)
import Utils.Testing

data Case = Case {line :: Text, tree :: Maybe Value}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | formalization/language has a grammar of the syntax, which gives the trees.
-- Its random lines are checked too if SYNTAX_CASES names a file of them.
spec_syntax :: Spec
spec_syntax = do
  let shared = eitherDecodeStrict $ encodeUtf8 @Text $(sharedFile "syntax.json")
      parsed t = either (const Nothing) (Just . commandTree) (parseCommandLine t)
  it "has the shared cases" $
    map length (shared :: Either String [Case]) `shouldSatisfy` either (const False) (> 100)
  for_ shared $ traverse_ \c ->
    it ("reads as the grammar does: " <> show c.line) $
      parsed c.line `shouldBe` c.tree
  it "reads the random lines as the grammar does" $
    lookupEnv "SYNTAX_CASES" >>= traverse_ \path -> do
      cases <- either error (pure @_ @[Case]) . eitherDecodeStrict =<< readFile path
      [(c.line, c.tree, parsed c.line) | c <- cases, parsed c.line /= c.tree]
        `shouldBe` []

commandTree :: Command -> Value
commandTree = \case
  ChangeNode p -> list ["cd", pathTree p]
  Preview times p -> list ["ls", timesTree times, pathTree p]
  Resolve ResolveAsQuery p -> list ["resolve", "query", pathTree p]
  Resolve ResolveRaw p -> list ["resolve", "raw", pathTree p]
  Dualize -> list ["d"]
  Make repairs p -> list ["mk", repairsTree repairs, pathTree p]
  Merge large ps ->
    list $ "mg" : Bool (large == DontAsk) : map argumentTree (toList ps)
  Tag repairs p q ->
    list ["tag", repairsTree repairs, pathTree p, pathTree q]
  Text l t -> list ["text", list (labelTree l), String t]
  Describe t -> list ["describe", String t]
  Remove mode p -> list ["rm", Bool (mode == ListDeletions), pathTree p]
  RemoveNode mode p -> list ["rmnf", Bool (mode == ListDeletions), pathTree p]
  At p c -> list ["at", pathTree p, commandTree c]
  Dedup t -> list ["dedup", String t]
  NodeId -> list ["nid"]
  Debug -> list ["debug"]
  Cat v -> list ["cat", maybe Null versionTree v]
  ShowImage v -> list ["show-image", maybe Null versionTree v]
  Import file -> list ["import", String (pack file)]
  ListUnreached tagged -> list ["gc", Bool (tagged == ListTagged)]
  CheckTypes -> list ["check-types"]
  Check -> list ["fsck"]
  Fix mode scope ->
    list $
      "fix" : Bool (mode == ListRepairs) : case scope of
        AllDamage -> []
        DamageOf nids -> map idTree (toList nids)
  Move p q -> list ["mv", pathTree p, pathTree q]
  Rename parents p q ->
    list ["rn", Bool (parents == AllParents), pathTree p, pathTree q]
  Copy p q -> list ["cp", pathTree p, pathTree q]
  Alias parents p q ->
    list ["alias", Bool (parents == AllParents), pathTree p, pathTree q]
  Edit v -> list ["vi", maybe Null versionTree v]
  Split v -> list ["split", maybe Null versionTree v]
  SetData (DataOfNode p) -> list ["set-data", pathTree p]
  SetData (VersionOfData v) -> list ["set-data", versionTree v]
  SwapData p -> list ["swap-data", pathTree p]
  Back n -> list ["back", numberTree n]
  Seq cs -> list $ "then" : map commandTree (toList cs)
  where
    timesTree = \case
      ModificationTime -> list ["modified"]
      CreationTime -> list ["created"]
      BothTimes -> list ["created", "modified"]
    repairsTree = \case
      Nothing -> Null
      Just UnlimitedRepairs -> "unlimited"
      Just (AtMostRepairs n) -> numberTree n
    argumentTree = \case
      Merged p -> list ["merged", pathTree p]
      Kept p -> list ["kept", pathTree p]
    versionTree v = list $ ("version" :) case v of
      DeletedVersion -> ["deleted"]
      VersionPrefix digits -> [String digits]

pathTree :: ParsedPath -> Value
pathTree = \case
  One -> list ["stay"]
  Zero -> list ["never"]
  Wild -> list ["any"]
  -- A regex shows itself as regex:"...".
  RegexMatch r -> list ["regex", String (initEx (drop 7 (tshow r)))]
  Literal l -> list $ "label" : labelTree l
  Absolute n -> list ["node", idTree n]
  ExcludingNIDs ns -> list $ "not" : map idTree (toList ns)
  Backwards p -> list ["~", pathTree p]
  p :/ q -> list ["/", pathTree p, pathTree q]
  p :& q -> list ["&", pathTree p, pathTree q]
  p :|| q -> list ["|", pathTree p, pathTree q]
  p :++ q -> list ["++", pathTree p, pathTree q]
  DefaultUnion _ p q -> list ["+", pathTree p, pathTree q]
  Directive _ d -> list case d of
    LocationFromHistory n -> ["history", numberTree n]
    Targets p -> ["targets", pathTree p]
    AllOf p -> ["all", pathTree p]
    Override settings p ->
      [ "override",
        object $
          [ (Key.fromText "plus", if plus == Shared then "shared" else "relational")
          | plus <- toList settings.plus
          ]
            <> [ (Key.fromText "label-texts", if texts == SkipLabels then "skip" else "wait")
               | texts <- toList settings.labelTexts
               ],
        pathTree p
      ]
    HttpResource url -> ["url", String (httpUrlText url)]
    Splice text -> ["splice", String (pack text)]

labelTree :: TypedLabel -> [Value]
labelTree = \case
  ByText t -> [String t]
  ById t n -> [maybe Null String t, idTree n]

list :: [Value] -> Value
list = Array . fromList

idTree :: NID -> Value
idTree = String . nidRepresentation

numberTree :: Int -> Value
numberTree = Number . fromIntegral
