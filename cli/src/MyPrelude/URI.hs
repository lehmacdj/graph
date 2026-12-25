-- | The http(s) URLs that a path can have
module MyPrelude.URI
  ( HttpUrl,
    httpUrlText,
    httpUrlParts,
    hasUserName,
    httpUrl,
    pHttpUrl,
    qurl,
    typedUrls,
  )
where

import ClassyPrelude hiding (try)
import Data.Char (isSpace)
import Data.Text qualified as T
import Data.Void (Void)
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax (Lift)
import Language.Haskell.TH.Syntax qualified as TH
import Prelude (fail)
import Text.Megaparsec
import Text.Megaparsec.Char (char)

-- | A URL exactly as it was typed. It is never rendered from its parts: that
-- would write `//` in the path as `/`, `%2F` as `/` and the host in lower
-- case, for example, and what a server has under the two can differ.
newtype HttpUrl = HttpUrl Text
  deriving stock (Eq, Ord, Generic, Lift)
  deriving anyclass (NFData)

instance Show HttpUrl where
  showsPrec _ (HttpUrl t) = (unpack t <>)

httpUrlText :: HttpUrl -> Text
httpUrlText (HttpUrl t) = t

-- | The domain in lowercase, with the port if there is one, and the rest of the
-- URL as it was typed, without the slash that follows the domain
-- (docs/storage-sync-next/imports-types-and-migration.md, "Where imported URLs
-- are stored")
httpUrlParts :: HttpUrl -> (Text, Text)
httpUrlParts url = (toLower domain, fromMaybe rest (stripPrefix "/" rest))
  where
    (domain, rest) = authority url

-- | Whether the URL has a user name or a password
hasUserName :: HttpUrl -> Bool
hasUserName = ('@' `elem`) . fst . authority

authority :: HttpUrl -> (Text, Text)
authority (HttpUrl t) = break (`elem` ['/', '?', '#']) (drop 3 (T.dropWhile (/= ':') t))

-- | A text that is an http or https URL by its shape alone: the scheme in any
-- case, @://@ and a domain that isn't empty (the same section)
httpUrl :: Text -> Maybe HttpUrl
httpUrl t
  | isHttp && not (null (fst (authority url))) = Just url
  | otherwise = Nothing
  where
    url = HttpUrl t
    isHttp = any (`isPrefixOf` toLower t) ["http://", "https://"]

-- | An 'httpUrl' in a path. It ends at a space or at one of the characters
-- @{}|"@, and its domain also at the others that a path has a use for.
pHttpUrl :: (MonadParsec e Text m) => m HttpUrl
pHttpUrl = HttpUrl . fst <$> match (scheme *> optional (try userName) *> domain *> rest)
  where
    scheme = inAnyCase "http://" <|> inAnyCase "https://"
    -- (string' would take a long s for an s)
    inAnyCase = tokens \expected found -> toLower found == expected
    userName = takeWhileP Nothing (\c -> isOfUrl c && c `notElem` asString "/?#@") *> char '@'
    domain = takeWhile1P (Just "domain") \c -> isOfUrl c && c `notElem` asString "/?#!$&'()*+,;="
    rest = optional (satisfy (`elem` asString "/?#") *> takeWhileP Nothing isOfUrl)
    isOfUrl c = not (isSpace c) && c `notElem` asString "{}|\""

-- | A URL in code, which is checked when that is compiled
qurl :: QuasiQuoter
qurl =
  QuasiQuoter
    { quoteExp = \s -> case parseMaybe @Void pHttpUrl (pack s) of
        Just url -> TH.lift url
        Nothing -> fail ("not an http(s) URL: " <> s),
      quotePat = none,
      quoteType = none,
      quoteDec = none
    }
  where
    none _ = fail "qurl is only for expressions"

-- | For tests: URLs that change when they are parsed and rendered again
typedUrls :: [Text]
typedUrls =
  [ "https://example.com/a//b",
    "https://example.com/a+b",
    "https://example.com/a%2Fb",
    "https://example.com/a?q=x%20y",
    "https://example.com/a?",
    "https://Example.COM/A",
    "https://example.com/%c3%a9",
    "https://example.com/a/?b=c&b=&d#Part",
    "HTTPS://b\252cher.de/caf\233/[x]/%zz#a#b"
  ]
