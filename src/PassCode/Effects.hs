{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Pass code generation effect algebra using polysemy.
-- Hides random byte generation behind typed operations.
module PassCode.Effects
  ( PassCode(..)
  , generatePassCode
  ) where

import Data.Text (Text)
import Polysemy

-- | Pass code generation operations.
data PassCode m a where
  -- | Generate a short pass code for guest passes (format: PASS-xxxxxxxx).
  GeneratePassCode :: PassCode m Text

makeSem ''PassCode
