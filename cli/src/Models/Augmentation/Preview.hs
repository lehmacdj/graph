module Models.Augmentation.Preview where

import Models.Augmentation.Bundled
import Models.Augmentation.Standing
import Models.Augmentation.Tags
import Models.Augmentation.Timestamps
import Models.NID
import Models.Node
import Models.Path (TypedLabel, TypedLabel' (..))
import Models.Path.Parse (renderTypedLabel)
import MyPrelude hiding (group)
import Utils.Prettyprinter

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
  TimeZone ->
  UTCTime ->
  -- | transitions leading up to this node (route 0, see 'selectedRoutes')
  [TypedLabel] ->
  -- | Node metadata + augmentations to doc
  Node l PreviewAugmentation ->
  Doc Style
docNodeListing timeZone currentTime transitions node =
  group $
    sepNonEmpty
      ( [ transitionsToNid,
          sepNonEmpty [tags, timestamp]
        ]
          <> map pretty (standingMarkers (lookupA @Standing node.augmentation))
      )
  where
    transitionsToNid = docTransitionsToNid transitions node.nid
    timestamp = docTimestamp timeZone currentTime (lookupA @Timestamps node.augmentation)
    tags = docTags node.augmentation.tags

docTimestamp :: TimeZone -> UTCTime -> Timestamps -> Doc Style
docTimestamp timeZone currentTime (Timestamps timestamps areAll) =
  case maximum <$> fromNullable timestamps of
    Nothing -> mempty
    Just t ->
      annotate Time $
        pretty (formatMaybeRelativeTimestamp timeZone currentTime t)
          <> badge t
  where
    -- Show edit count badge only for recent entries; older entries
    -- are already implicitly assumed to have been modified before.
    badge t
      | not areAll = if length timestamps > 1 then "\8226" else mempty
      | length timestamps > 1 && diffUTCTime currentTime t < 3600 =
          " [+" <> pretty (length timestamps - 1) <> "]"
      | otherwise = mempty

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
