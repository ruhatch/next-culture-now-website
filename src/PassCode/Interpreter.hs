{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Pass code generation interpretation using random bytes.
module PassCode.Interpreter
  ( runPassCode
  , generatePassCode
  ) where

import Data.Text (Text)
import Polysemy
import Polysemy.Embed (Embed)

import Auth.Password (getRandomBytes, toHexText)
import PassCode.Effects (PassCode(..))

-- | Generate a pass code directly (for use in ActionM routes).
generatePassCode :: IO Text
generatePassCode = do
  bytes <- getRandomBytes 8
  return $ "PASS-" <> toHexText bytes

-- | Run PassCode effects using random byte generation.
-- Requires 'Embed IO' in the effect row for random byte generation.
runPassCode :: Member (Embed IO) r => Sem (PassCode ': r) a -> Sem r a
runPassCode = interpret $ \case
  GeneratePassCode -> do
    bytes <- embed $ getRandomBytes 8
    return $ "PASS-" <> toHexText bytes
