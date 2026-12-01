{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-deriving-typeable #-}

{-# OPTIONS_HADDOCK not-home #-}
-- | Internal functions used to implement the functions exported by
-- "Test.WebDriver.Commands". These may be useful for implementing non-standard
-- webdriver commands.
module Test.WebDriver.Util.Commands (
  -- * Low-level webdriver functions
  doCommand
  -- ** Commands with :sessionId URL parameter
  , doSessCommand
  , SessionId(..)
  -- ** Commands with element :id URL parameters
  , doElemCommand
  , Element(..)
  -- ** Commands with :windowHandle URL parameters
  , WindowHandle(..)

  -- * Helpers
  , urlEncode
  ) where

import Control.Applicative
import Control.Monad.IO.Class
import Data.Aeson
import Data.Aeson.TH
import Data.Aeson.Types
import qualified Data.ByteString.Char8 as BS
import Data.ByteString.Lazy.Char8 (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding as TE
import GHC.Stack
import Network.HTTP.Client (Response(..), ResponseTimeout, responseTimeoutMicro)
import Network.HTTP.Types.Header
import Network.HTTP.Types.Status (Status(..))
import qualified Network.HTTP.Types.URI as HTTP
import Prelude -- hides some "unused import" warnings
import Test.WebDriver.Capabilities.Aeson
import Test.WebDriver.Exceptions
import Test.WebDriver.JSON
import Test.WebDriver.Types
import Test.WebDriver.Util.Aeson
import UnliftIO.Exception
import UnliftIO.STM


data SuccessResponse a = SuccessResponse {
  successValue :: a
  }
deriveFromJSON toCamel1 ''SuccessResponse

-- | An opaque identifier for a web page element
newtype Element = Element Text
  deriving (Eq, Ord, Show, Read)

instance FromJSON Element where
  parseJSON (Object o) = case fmap snd (aesonToList o) of
    (String id' : _) -> pure $ Element id'
    _ -> fail "No elements returned"
  parseJSON v = typeMismatch "Element" v

instance ToJSON Element where
  toJSON (Element e) = object ["element-6066-11e4-a52e-4f735466cecf" .= e]


-- | An opaque identifier for a browser window
newtype WindowHandle = WindowHandle Text
  deriving (Eq, Ord, Show, Read, FromJSON, ToJSON)

-- | This a convenient wrapper around 'doCommand' that automatically prepends
-- the session URL parameter to the wire command URL. For example, passing
-- a URL of \"/refresh\" will expand to \"/session/:sessionId/refresh\", where
-- :sessionId is a URL parameter as described in
-- <https://github.com/SeleniumHQ/selenium/wiki/JsonWireProtocol>
doSessCommand :: (
  HasCallStack, WebDriver wd, ToJSON a, FromJSON b
  ) => Method -> Text -> a -> wd b
doSessCommand method path args = do
  Session { sessionId = SessionId sId } <- getSession
  -- Catch BadJSON exceptions here, since most commands go through this function.
  -- Then, re-throw them with "error", which automatically appends a callstack
  -- to the message in modern GHCs.
  -- This callstack makes it easy to see which command caused the BadJSON exception,
  -- without exposing too many internals.
  catch
    (doCommand method (T.concat ["/session/", urlEncode sId, path]) args)
    (\(e :: BadJSON) -> error $ show e)

-- | A wrapper around 'doSessCommand' to create element URLs.
-- For example, passing a URL of "/active" will expand to
-- \"/session/:sessionId/element/:id/active\", where :sessionId and :id are URL
-- parameters as described in the wire protocol.
doElemCommand :: (
  HasCallStack, WebDriver wd, ToJSON a, FromJSON b
  ) => Method -> Element -> Text -> a -> wd b
doElemCommand m (Element e) path a =
  doSessCommand m (T.concat ["/element/", urlEncode e, path]) a

urlEncode :: Text -> Text
urlEncode = TE.decodeUtf8 . HTTP.urlEncode False . TE.encodeUtf8

-- | Parse a 'FailedCommand' object from a given HTTP response.
getJSONResult :: (MonadIO m, FromJSON a) => Response ByteString -> m (Either SomeException a)
getJSONResult r
  | code >= 400 && code < 600 =
      case lookup hContentType headers of
        Just ct
          | "application/json" `BS.isInfixOf` ct -> do
              SuccessResponse {..} :: SuccessResponse FailedCommand <- parseJSON' body
              throwIO successValue
          | otherwise ->
              return $ Left $ toException $ ServerError reason
        Nothing ->
          return $ Left $ toException $ ServerError ("HTTP response missing content type. Server reason was: " <> reason)
  | code >= 200 && code < 300 = do
      SuccessResponse {successValue} <- parseJSON' body
      return $ Right successValue
  | otherwise = return $ Left $ toException $ (HTTPStatusUnknown code) reason
  where
    code = statusCode status
    reason = BS.unpack $ statusMessage status
    status = responseStatus r
    body = responseBody r
    headers = responseHeaders r


doCommand :: (
  HasCallStack, WebDriver m, ToJSON a, FromJSON b
  )
  -- | HTTP request method
  => Method
  -- | URL of request
  -> Text
  -- | JSON parameters passed in the body of the request. Note that, as a
  -- special case, anything that converts to Data.Aeson.Null will result in an
  -- empty request body.
  -> a
  -- | The JSON result of the HTTP request.
  -> m b
doCommand method url params = do
  Session {sessionDriver, sessionTimeouts} <- getSession
  timeouts <- readTVarIO sessionTimeouts
  doCommandBase sessionDriver (responseTimeoutForCommand timeouts method url) method url params
    >>= getJSONResult
    >>= either throwIO return

-- | The HTTP response timeout to use for a command, derived from the WebDriver timeout that
-- governs it.
--
-- Each of the three session timeouts covers a disjoint set of commands, and everything else --
-- clicks, attribute reads, screenshots -- has no server-side bound at all. For
-- the bounded ones we want the server to hit its own timeout first and answer with a protocol
-- error, so we allow the HTTP request 'responseTimeoutMargin' longer than the server has. For the
-- rest we return 'Nothing' and leave the manager's default in place, since raising it would remove
-- the only limit those commands have.
responseTimeoutForCommand :: AppliedTimeouts -> Method -> Text -> Maybe ResponseTimeout
responseTimeoutForCommand (AppliedTimeouts {..}) method url
  | isScript = fromMs appliedScriptMs
  | isNavigation = fromMs appliedPageLoadMs
  | isElementLookup = fromMs appliedImplicitMs
  | otherwise = Nothing
  where
    isScript = "/execute/" `T.isInfixOf` url
    -- Both groups are POST-only, and the method matters: 'getCurrentURL' is a GET to the same
    -- path as 'navigateTo' and is not governed by the page load timeout, so matching on the path
    -- alone would hand a cheap read the navigation bound.
    isNavigation = isPost && any (`T.isSuffixOf` url) ["/url", "/back", "/forward", "/refresh"]
    isElementLookup = isPost && any (`T.isSuffixOf` url) ["/element", "/elements"]

    isPost = method == methodPost

    fromMs = fmap $ \ms -> responseTimeoutMicro $ fromIntegral (ms * 1000) + responseTimeoutMargin

-- | How much longer than the governing WebDriver timeout to let an HTTP request run, in
-- microseconds. Absolute rather than proportional, so a long 'timeoutsPageLoad' doesn't turn into
-- a much longer HTTP wait.
responseTimeoutMargin :: Int
responseTimeoutMargin = 30 * 1000 * 1000
