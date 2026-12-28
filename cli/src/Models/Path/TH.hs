module Models.Path.TH where

import Language.Haskell.Meta.Parse (parseExpWithExts)
import Language.Haskell.TH
import Language.Haskell.TH.Quote
import Models.Path.Parse
import Models.Path.Simple
import MyPrelude
import Utils.Parsing.Common

path :: QuasiQuoter
path =
  QuasiQuoter
    { quoteExp = pathExp,
      quotePat = const $ fail "path quasi-quoter only supports expressions",
      quoteType = const $ fail "path quasi-quoter only supports expressions",
      quoteDec = const $ fail "path quasi-quoter only supports expressions"
    }

-- | A path is one line (a line break in a command line ends the command),
-- so the lines of a quasi-quoted path are joined, with a space for each
-- line break.
pathExp :: String -> Q Exp
pathExp s = case parsePath (pack (map unbreak s)) of
  Left err ->
    fail $ "Parse error in path quasi-quoter: " ++ errorBundlePretty err
  Right result -> handleDirectivesQ rejectPlus interpretSplice result
  where
    unbreak c = if c `elem` ['\n', '\r'] then ' ' else c
    -- which union @+@ means depends on the command, and a quasiquoted path
    -- has none, so it must say which one it means
    rejectPlus =
      fail
        "+ is not allowed in the path quasi-quoter, because its meaning \
        \depends on the command; write | (each copy chooses its own side) \
        \or ++ (one side for the whole path) instead"
    -- Interpret Splice directives as TH expressions
    interpretSplice :: SourceRange -> Directive 'WithDirectives -> Q Exp
    interpretSplice _ = \case
      HttpResource _ ->
        fail "HttpResource directive cannot be used in path quasi-quoter"
      LocationFromHistory _ ->
        fail "LocationFromHistory directive cannot be used in path quasi-quoter"
      Targets _ -> fail "Targets directive cannot be used in path quasi-quoter"
      AllOf _ -> fail "The %all directive cannot be used in path quasi-quoter"
      -- (not reached: 'handleDirectivesWith' lowers it itself)
      Override _ _ ->
        fail "Override directive cannot be used in path quasi-quoter"
      Splice expr -> do
        extensions <- extsEnabled
        case parseExpWithExts extensions expr of
          Left (line, col, err) ->
            fail $
              "Parse error in splice: "
                ++ (show line ++ ":" ++ show col ++ ":\n")
                ++ err
          Right e -> pure e
