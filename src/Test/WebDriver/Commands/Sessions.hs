{-# LANGUAGE TemplateHaskell #-}

module Test.WebDriver.Commands.Sessions (
  -- * Server information
  serverStatus

  -- * Timeouts
  , getTimeouts
  , setTimeouts

  -- ** Set individual timeouts
  , setScriptTimeout
  , setPageLoadTimeout
  , setImplicitWait

  -- * Types
  , Timeouts(..)
  , emptyTimeouts

  -- , sessions
  -- , getActualCaps
  ) where

import Control.Applicative ((<|>))
import Data.Aeson as A
import Data.Aeson.TH as A
import GHC.Stack
import Network.HTTP.Client (HttpException)
import Test.WebDriver.Capabilities.Aeson
import Test.WebDriver.Types
import Test.WebDriver.Util.Commands
import UnliftIO.Exception (withException)
import UnliftIO.STM


-- | Get information from the server as a JSON 'Object'. For more information
-- about this object see
-- <https://github.com/SeleniumHQ/selenium/wiki/JsonWireProtocol#status>
serverStatus :: (HasCallStack, WebDriver wd) => wd Value   -- todo: make this a record type
serverStatus = doCommand methodGet "/status" Null

-- -- | Get the actual server-side 'Capabilities' of the current session.
-- -- TODO: remove, seems not to exist in the W3C spec
-- getActualCaps :: (HasCallStack, WebDriver wd) => wd Capabilities
-- getActualCaps = doSessCommand methodGet "" Null

data Timeouts = Timeouts {
  -- | Determines when to interrupt a script that is being evaluated.
  timeoutsScript :: Maybe Integer
  -- | Provides the timeout limit used to interrupt navigation of the browsing context.
  , timeoutsPageLoad :: Maybe Integer
  -- | Gives the timeout of when to abort locating an element.
  , timeoutsImplicit :: Maybe Integer
  } deriving (Show, Eq)
deriveJSON toCamel1 ''Timeouts
emptyTimeouts :: Timeouts
emptyTimeouts = Timeouts Nothing Nothing Nothing

-- | Get all the 'Timeouts' simultaneously.
getTimeouts :: (HasCallStack, WebDriver wd) => wd Timeouts
getTimeouts = do
  timeouts@(Timeouts {..}) <- doSessCommand methodGet "/timeouts" Null
  -- Resync in case the timeouts somehow changed out-of-band. The response is
  -- the server's full state, so a null value means unset.
  recordAppliedTimeouts $ const $ AppliedTimeouts {
    appliedScriptMs = timeoutsScript
    , appliedPageLoadMs = timeoutsPageLoad
    , appliedImplicitMs = timeoutsImplicit
    }
  return timeouts

-- | Set all the 'Timeouts' simultaneously.
setTimeouts :: (HasCallStack, WebDriver wd) => Timeouts -> wd ()
setTimeouts timeouts@(Timeouts {..}) =
  -- 'Nothing' fields are left out of the request, so the server keeps its value for them.
  postTimeouts (A.toJSON timeouts) $ \applied -> applied {
    appliedScriptMs = timeoutsScript <|> appliedScriptMs applied
    , appliedPageLoadMs = timeoutsPageLoad <|> appliedPageLoadMs applied
    , appliedImplicitMs = timeoutsImplicit <|> appliedImplicitMs applied
    }

-- | Set the "script" value of the 'Timeouts'.
-- Selenium 3 and 4 accept @null@ for this value, which unsets it. The spec doesn't mention this.
setScriptTimeout :: (HasCallStack, WebDriver wd) => Maybe Integer -> wd ()
setScriptTimeout x = postTimeouts (A.object [("script", maybe A.Null (A.Number . fromIntegral) x)]) $
  \applied -> applied { appliedScriptMs = x }

-- | Set the "pageLoad" value of the 'Timeouts'.
setPageLoadTimeout :: (HasCallStack, WebDriver wd) => Integer -> wd ()
setPageLoadTimeout x = postTimeouts (A.object [("pageLoad", A.Number $ fromIntegral x)]) $
  \applied -> applied { appliedPageLoadMs = Just x }

-- | Set the "implicit" value of the 'Timeouts'.
setImplicitWait :: (HasCallStack, WebDriver wd) => Integer -> wd ()
setImplicitWait x = postTimeouts (A.object [("implicit", A.Number $ fromIntegral x)]) $
  \applied -> applied { appliedImplicitMs = Just x }

-- | POST to @\/timeouts@ and track the change. If the request fails at the HTTP
-- level, we can't tell whether the server applied it, so we track the longer of
-- the old and new value for each timeout.
postTimeouts :: (HasCallStack, WebDriver wd) => A.Value -> (AppliedTimeouts -> AppliedTimeouts) -> wd ()
postTimeouts body update = do
  () <- doSessCommand methodPost "/timeouts" body `withException` \(_ :: HttpException) ->
    recordAppliedTimeouts (\applied -> longerTimeouts applied (update applied))
  recordAppliedTimeouts update
  where
    longerTimeouts a b = AppliedTimeouts {
      appliedScriptMs = longer (appliedScriptMs a) (appliedScriptMs b)
      , appliedPageLoadMs = longer (appliedPageLoadMs a) (appliedPageLoadMs b)
      , appliedImplicitMs = longer (appliedImplicitMs a) (appliedImplicitMs b)
      }

    -- Unset is longer than any value.
    longer x y = max <$> x <*> y

recordAppliedTimeouts :: (WebDriver wd) => (AppliedTimeouts -> AppliedTimeouts) -> wd ()
recordAppliedTimeouts f = do
  Session {sessionTimeouts} <- getSession
  atomically $ modifyTVar' sessionTimeouts f
