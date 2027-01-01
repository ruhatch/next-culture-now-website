{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Password hashing effect algebra using polysemy.
-- Hides SHA-256 hashing and random salt generation behind typed operations.
module Auth.Password.Effects
  ( PasswordHash(..)
  , hashPassword
  , verifyPassword
  ) where

import Data.Text (Text)
import Polysemy

-- | Password hashing operations.
data PasswordHash m a where
  -- | Hash a password with a random salt.
  HashPassword :: Text -> PasswordHash m Text

  -- | Verify a password against a stored hash.
  VerifyPassword :: Text -> Text -> PasswordHash m Bool

makeSem ''PasswordHash
