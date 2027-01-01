{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- | Email effect algebra using polysemy.
-- Defines the syntax for sending emails without committing to a concrete backend.
module Email.Effects
  ( EmailEffects(..)
  , sendEmail
  , EmailTemplate(..)
  ) where

import Data.Text (Text)
import Polysemy

-- | Email effects: sending transactional emails.
-- First-order effect: no continuations in the GADT.
data EmailEffects m a where
  -- | Send an email to a recipient with a subject and body.
  SendEmail :: Text -> Text -> Text -> EmailEffects m ()

makeSem ''EmailEffects

-- | Template types for common emails.
data EmailTemplate
  = VerificationEmail { veLink :: Text }
  | PasswordResetEmail { preLink :: Text }
  | OrderConfirmationEmail { oceOrderId :: Int, oceEventTitle :: Text }
  | PassPurchasedEmail { ppePassCode :: Maybe Text, ppePassType :: Text }
