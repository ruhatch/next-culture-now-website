{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Session interpretation using existing Auth.Session functions.
-- Handles token generation and expiry computation.
module Auth.Session.Interpreter
  ( runSession
  ) where

import Data.Text (Text)
import Polysemy
import Polysemy.Embed (Embed)

import Auth.Session (generateToken, computeExpiry)
import Auth.Session.Effects (Session(..))

-- | Run Session effects for token generation and expiry.
runSession :: Member (Embed IO) r => Sem (Session ': r) a -> Sem r a
runSession = interpret $ \case
  GenerateToken ->
    embed generateToken

  ComputeExpiry ->
    embed computeExpiry
