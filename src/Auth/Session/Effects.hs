{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Session management effect algebra using polysemy.
-- Hides token generation and cookie handling behind typed operations.
module Auth.Session.Effects
  ( Session(..)
  , generateToken
  , generatePassCode
  , computeExpiry
  , getCurrentUserId
  , setSessionToken
  , clearSession
  , getCookie
  , setCookie
  , clearCookie
  ) where

import Data.Text (Text)
import Polysemy

import Types.User (User)

-- | Session and cookie operations.
data Session m a where
  -- | Generate a random session token (hex-encoded).
  GenerateToken :: Session m Text

  -- | Generate a short pass code for guest passes.
  GeneratePassCode :: Session m Text

  -- | Compute session expiry timestamp (24 hours from now).
  ComputeExpiry :: Session m Text

  -- | Get the current user ID from the session cookie.
  GetCurrentUserId :: Session m (Maybe Int)

  -- | Set a session cookie with the given token.
  SetSessionToken :: Text -> Session m ()

  -- | Clear the session cookie.
  ClearSession :: Session m ()

  -- | Get a cookie value by name.
  GetCookie :: Text -> Session m (Maybe Text)

  -- | Set a cookie.
  SetCookie :: Text -> Text -> Session m ()

  -- | Clear a cookie.
  ClearCookie :: Text -> Session m ()

makeSem ''Session
