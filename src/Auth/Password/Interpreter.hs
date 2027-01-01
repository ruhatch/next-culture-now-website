{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- | SHA-256 password hashing interpretation of the PasswordHash effect.
module Auth.Password.Interpreter
  ( runPasswordHash
  ) where

import Data.Text (Text)
import Polysemy
import Polysemy.Embed (Embed)

import Auth.Password (hp, vp)
import Auth.Password.Effects (PasswordHash(..))

-- | Run PasswordHash effects using SHA-256 with random salt.
-- Requires 'Embed IO' in the effect row for random byte generation.
runPasswordHash :: Member (Embed IO) r => Sem (PasswordHash ': r) a -> Sem r a
runPasswordHash = interpret $ \case
  HashPassword password ->
    embed $ hp password

  VerifyPassword password storedHash ->
    embed $ vp password storedHash
