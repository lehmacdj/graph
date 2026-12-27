-- | The functions the WebAssembly reactor exports to JavaScript, through
-- GHC's JavaScript FFI. Each takes strings and returns JSON text, which
-- js/graph.mjs parses; "Wasm.Api" says what the JSON is.
--
-- The exports are synchronous: they compute pure functions, and a caller
-- completing as the user types should not wait for a promise. A
-- synchronous export cannot pass a Haskell exception on to JavaScript, so
-- one is returned as @{"error": message}@ instead.
module Main (main) where

import GHC.Wasm.Prim (JSString (..), fromJSString, toJSString)
import MyPrelude
import Wasm.Api (completeJson, parsePathJson)

foreign export javascript "parsePath sync"
  parsePath :: JSString -> IO JSString

foreign export javascript "complete sync"
  complete :: JSString -> JSString -> IO JSString

parsePath :: JSString -> IO JSString
parsePath = exported . parsePathJson . fromJS

complete :: JSString -> JSString -> IO JSString
complete before after = exported (completeJson (fromJS before) (fromJS after))

fromJS :: JSString -> Text
fromJS = pack . fromJSString

exported :: Text -> IO JSString
exported json = do
  result <- tryAny (evaluate (force json))
  pure . toJSString . unpack $ either errorJson id result
  where
    errorJson e =
      decodeUtf8 . toStrict . encodeJSON $
        mapFromList @(Map Text Text) [("error", pack (displayException e))]

-- | Not called: a reactor has no main, but cabal's executable needs one.
main :: IO ()
main = pure ()
