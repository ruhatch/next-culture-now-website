{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Session token generation effect algebra using polysemy.
-- Only handles pure token/expiry generation. Cookie operations stay in ActionM.
module Auth.Session.Effects
  ( Session(..)
  , generateToken
  , computeExpiry
  ) where

import Data.Text (Text)
import Polysemy

-- | Session token operations (pure IO, no HTTP context needed).
data Session m a where
  -- | Generate a random session token (hex-encoded).
  GenerateToken :: Session m Text

  -- | Compute session expiry timestamp (24 hours from now).
  ComputeExpiry :: Session m Text

makeSem ''Session
