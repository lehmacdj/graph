module Utils.Prettyprinter
  ( module X,
    test_goldenRenders,
    vsepNonEmpty,
    sepNonEmpty,
  )
where

import MyPrelude hiding (group)
import Prettyprinter as X
import Prettyprinter.Render.Terminal as X
import Utils.Testing

-- | Concatenates documents with newlines in between like 'vsep', but doesn't
-- insert newlines/spaces if a doc is empty.
vsepNonEmpty :: [Doc ann] -> Doc ann
vsepNonEmpty =
  concatWith
    ( \d1 d2 -> width d1 \w1 ->
        if w1 == 0 then d2 else line <> d2
    )

-- | Concatenates documents with newlines in between like 'vsep', but doesn't
-- insert newlines/spaces if a doc is empty.
sepNonEmpty :: [Doc ann] -> Doc ann
sepNonEmpty = group . vsepNonEmpty

test_goldenRenders :: [TestTree]
test_goldenRenders =
  [ goldenRenders "quchen-prettyprinter-pull-261" [80] $
      -- see https://github.com/quchen/prettyprinter/pull/261 for details
      -- I want to make sure this bug actually gets fixed in case I ever
      -- decide to leave my fork
      annotate
        (color Red)
        ( pretty '1'
            <> annotate
              bold
              ( pretty '2'
                  <> annotate
                    (bgColor Magenta)
                    (pretty '3')
              )
        )
  ]
  where
    goldenRenders name widths doc =
      testGroup name . runIdentity $ for widths \w ->
        Identity . goldenTest (name ++ ".width-" ++ show w) . renderStrict $
          layoutPretty
            (LayoutOptions (AvailablePerLine w 1.0))
            -- trailing newline is easier for viewing/editing as golden files
            (doc <> hardline)
