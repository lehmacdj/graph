module Models.Augmentation.Preview where

import Models.Augmentation.Bundled
import Models.Augmentation.Standing
import Models.Augmentation.Tags
import Models.Augmentation.Timestamps
import Models.Command (TimesListed (..))
import Models.NID
import Models.Node
import Models.Path (TypedLabel, TypedLabel' (..))
import Models.Path.Parse (renderTypedLabel)
import MyPrelude hiding (group)
import Utils.Prettyprinter
import Utils.Testing hiding (node)

type PreviewAugmentation = Bundled [Tags, Timestamps, Standing] -- , FileType]

renderNodeListing :: Int -> Doc Style -> Text
renderNodeListing w =
  renderStrict
    . reAnnotateS renderStyle
    . layoutPretty (LayoutOptions (AvailablePerLine w 1.0))
  where
    renderStyle :: Style -> AnsiStyle
    renderStyle TagBackground = mempty
    renderStyle TagEmphasized = colorDull Magenta <> bold
    renderStyle Time = colorDull Yellow
    renderStyle Transition = mempty
    renderStyle TransitionEmphasized = bold
    renderStyle NIDStyle = colorDull Blue

data Style
  = -- | style of text for tags
    TagBackground
  | -- | style of text for tag content
    TagEmphasized
  | -- | style for times
    Time
  | TransitionEmphasized
  | Transition
  | -- | nid
    NIDStyle

docTransitionsToNid :: [TypedLabel] -> NID -> Doc Style
docTransitionsToNid [] nid = docNid nid
docTransitionsToNid transitions nid =
  docTransitions transitions <> " " <> docNid nid

docTransitions :: [TypedLabel] -> Doc Style
docTransitions = annotate Transition . go
  where
    go [] = mempty
    go [x] = annotate TransitionEmphasized (docTransition x)
    go (x : xs) =
      docTransition x <> "/" <> go xs

docTransition :: TypedLabel -> Doc a
docTransition = pretty . renderTypedLabel

docNid :: NID -> Doc Style
docNid nid = annotate NIDStyle $ "@" <> pretty (nidRepresentation nid)

docNodeListing ::
  (Monad m) =>
  TimesListed ->
  -- | what the local time was at a moment
  (UTCTime -> m LocalTime) ->
  UTCTime ->
  -- | transitions leading up to this node (route 0, see 'selectedRoutes')
  [TypedLabel] ->
  -- | Node metadata + augmentations to doc
  Node l PreviewAugmentation ->
  m (Doc Style)
docNodeListing listed localTimeAt currentTime transitions node = do
  times <- docTimes listed localTimeAt currentTime (lookupA @Timestamps node.augmentation)
  pure . group $
    sepNonEmpty
      ( [ transitionsToNid,
          sepNonEmpty [tags, times]
        ]
          <> map pretty (standingMarkers (lookupA @Standing node.augmentation))
      )
  where
    transitionsToNid = docTransitionsToNid transitions node.nid
    tags = docTags node.augmentation.tags

docTimes ::
  (Monad m) =>
  TimesListed ->
  (UTCTime -> m LocalTime) ->
  UTCTime ->
  Timestamps ->
  m (Doc Style)
docTimes listed localTimeAt currentTime times = case listed of
  ModificationTime -> maybe (pure mempty) modified times.modified
  CreationTime -> maybe (pure mempty) time times.created
  BothTimes
    | isNothing times.created && isNothing times.modified -> pure mempty
    | otherwise -> do
        whenCreated <- maybe (pure unknown) time times.created
        whenModified <- maybe (pure unknown) modified times.modified
        -- as wide as a date and time, the longest that a time gets, so that the
        -- second time is always as far from the first
        pure $ fill 16 whenCreated <> "  " <> whenModified
  where
    time = fmap (annotate Time) . text
    text = fmap pretty . formatMaybeRelativeTimestamp localTimeAt currentTime
    -- so that the other time isn't taken for this one
    unknown = annotate Time "-"
    modified t = annotate Time . (<> badge t) <$> text t
    -- Show edit count badge only for recent entries; older entries
    -- are already implicitly assumed to have been modified before.
    badge t
      | times.inTree > 1 && diffUTCTime currentTime t < 3600 =
          " [+" <> pretty (times.inTree - 1) <> "]"
      | otherwise = mempty

spec_docTimes :: Spec
spec_docTimes = do
  it "shows the modification time, without saying whether it is another" $
    [shown ModificationTime t | t <- [old, new, same, unknown]]
      `shouldBe` ["5 mins ago", "now", "now", ""]
  it "shows the creation time instead" $
    [shown CreationTime t | t <- [old, new, same, unknown]]
      `shouldBe` ["2024-01-24 20:00", "", "now", ""]
  it "shows both, the creation time first, at the same distance" $
    [shown BothTimes t | t <- [old, new, same, unknown]]
      `shouldBe` [ "2024-01-24 20:00  5 mins ago",
                   "-                 now",
                   "now               now",
                   ""
                 ]
  it "says how many more times the tree of dates has beside a recent change" $
    [shown l (Timestamps (ago 172800) (ago 300) 3) | l <- [ModificationTime, CreationTime, BothTimes]]
      `shouldBe` [ "5 mins ago [+2]",
                   "2024-01-24 20:00",
                   "2024-01-24 20:00  5 mins ago [+2]"
                 ]
  where
    old = Timestamps (ago 172800) (ago 300) 0
    new = Timestamps Nothing (ago 0) 0
    same = Timestamps (ago 0) (ago 0) 0
    unknown = Timestamps Nothing Nothing 0
    ago seconds = Just (addUTCTime (negate seconds) referenceDate)
    shown listed =
      tshow . runIdentity . docTimes listed (pure . utcToLocalTime utc) referenceDate

docTag :: Text -> Doc Style
docTag t = annotate TagEmphasized ("#" <> docTransition (ByText t))

docTags :: Set Text -> Doc Style
docTags tags =
  annotate TagBackground $
    fillSep
      ( punctuate
          comma
          (docTag <$> toList tags)
      )
