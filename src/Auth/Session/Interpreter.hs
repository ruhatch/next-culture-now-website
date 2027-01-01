{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Session interpretation using existing Auth.Session functions.
-- Handles token generation and expiry computation.
-- Cookie manipulation remains in route handlers (Scotty ActionM).
module Auth.Session.Interpreter
  ( runSession
  ) where

import Data.Text (Text)
import Polysemy
import Polysemy.Embed (Embed)

import Auth.Session (generateToken, generatePassCode, computeExpiry)
import Auth.Session.Effects (Session(..))

-- | Run Session effects for token generation and expiry.
-- Cookie operations are handled separately in route handlers.
runSession :: Member (Embed IO) r => Sem (Session ': r) a -> Sem r a
runSession = interpret $ \case
  GenerateToken ->
    embed generateToken

  GeneratePassCode ->
    embed generatePassCode

  ComputeExpiry ->
    embed computeExpiry

  -- Cookie and user lookup operations are not handled here.
  -- They require HTTP request context (Scotty ActionM).
  GetCurrentUserId -> return Nothing
  SetSessionToken _ -> return ()
  ClearSession -> return ()
  GetCookie _ -> return Nothing
  SetCookie _ _ -> return ()
  ClearCookie _ -> return ()
