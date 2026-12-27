{-# LANGUAGE TemplateHaskell #-}

module Effect.IOWrapper.Web
  ( Web (..),
    tryGetHttp,
    getHttp,
    runWebIO,
    describeHttpException,
    test_describeHttpException,
  )
where

import Control.Exception qualified as E
import Data.Text (breakOnEnd)
import Error.UserError
import GHC.IO.Exception (IOErrorType (NoSuchThing), IOException (..))
import MyPrelude
import Network.HTTP.Conduit
  ( HttpException (..),
    HttpExceptionContent (..),
    defaultRequest,
    responseStatus,
  )
import Network.HTTP.Types.Status (statusCode)
import Network.Wreq (defaults, getWith, responseBody)
import Utils.Testing

data Web :: Effect where
  -- | A failed request is returned rather than thrown: an error thrown by
  -- the interpreter would go to the handler where 'runWebIO' was installed
  -- (ending @ge@) instead of the failing command's.
  TryGetHttp :: HttpUrl -> Web m (Either UserError ByteString)

makeEffect ''Web

-- | Download a URL, failing with a readable 'UserError'.
getHttp :: (Members [Web, Error UserError] effs) => HttpUrl -> Eff effs ByteString
getHttp = either throwError pure <=< tryGetHttp

runWebIO :: (IOE :> effs) => Eff (Web : effs) ~> Eff effs
runWebIO = interpret \_ -> \case
  TryGetHttp uri -> liftIO do
    let opts = defaults
    E.try (getWith opts (unpack (httpUrlText uri))) <&> \case
      Left e -> Left (describeHttpException uri e)
      Right response -> Right . toStrict $ response ^. responseBody

-- | A readable description of a failed download, with a code in parentheses.
describeHttpException :: HttpUrl -> HttpException -> UserError
describeHttpException uri e =
  OtherError $
    "Couldn't download "
      ++ httpUrlText uri
      ++ ": "
      ++ reason
      ++ ". ("
      ++ code
      ++ ")"
  where
    (reason, code) = case e of
      HttpExceptionRequest _ content -> (describeContent content, codeOf content)
      InvalidUrlException _ why ->
        ("the URL is invalid: " ++ pack why, "invalid-url")
    describeContent = \case
      StatusCodeException response _ ->
        "the server responded with HTTP status "
          ++ tshow (statusCode (responseStatus response))
      ConnectionFailure _ -> "couldn't connect to the server"
      InternalException inner
        -- https connections fail with crypton-connection's
        -- HostCannotConnect, which isn't a dependency of ours
        | "HostCannotConnect" `isPrefixOf` show inner ->
            "couldn't connect to the server"
        | isAboutCertificate inner -> "the server's certificate wasn't accepted"
        | otherwise -> "the connection failed"
      ConnectionTimeout -> "connecting to the server timed out"
      ResponseTimeout -> "the server took too long to respond"
      TooManyRedirects _ -> "there were too many redirects"
      _ -> "the request failed"
    codeOf = \case
      StatusCodeException response _ ->
        "http-status " ++ tshow (statusCode (responseStatus response))
      ConnectionFailure inner -> connectionCode inner
      InternalException inner -> connectionCode inner
      ConnectionTimeout -> "connection-timed-out"
      ResponseTimeout -> "response-timed-out"
      TooManyRedirects _ -> "too-many-redirects"
      _ -> "request-failed"
    isAboutCertificate inner = "ertificate" `isInfixOf` show inner
    -- The libraries below show the values of their types, but what the system
    -- said, such as that it knows no such host, is at the end in parentheses.
    connectionCode inner
      | isAboutCertificate inner = "certificate-rejected"
      | isJust (E.fromException inner :: Maybe IOException)
          || "HostCannotConnect" `isPrefixOf` show inner,
        (_, rest) <- breakOnEnd "(" (tshow inner),
        (said@(_ : _), ')' : _) <- break (== ')') (unpack rest) =
          "connection-failed: " ++ pack said
      | otherwise = "connection-failed"

test_describeHttpException :: TestTree
test_describeHttpException =
  testGroup
    "describeHttpException"
    [ testCase "names the URL and reason, with a code" $
        tshow
          ( describeHttpException
              [qurl|https://example.com/x|]
              (HttpExceptionRequest defaultRequest ConnectionTimeout)
          )
          @?= "Couldn't download https://example.com/x: connecting to the "
          <> "server timed out. (connection-timed-out)",
      testCase "says what the system said, not the values of the libraries" $
        for_
          [ ConnectionFailure . E.toException $
              IOError Nothing NoSuchThing "Network.Socket.connect: <socket: 15>" "Connection refused" (Just 61) Nothing,
            InternalException . E.toException . E.ErrorCall $
              "HostCannotConnect \"h\" [Network.Socket.connect: <socket: 15>: does not exist (Connection refused)]"
          ]
          \content ->
            tshow (describeHttpException [qurl|https://h/x|] (HttpExceptionRequest defaultRequest content))
              @?= "Couldn't download https://h/x: couldn't connect to the server. (connection-failed: Connection refused)"
    ]
