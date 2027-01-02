{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Scaleway Transactional Email interpretation for the EmailEffects algebra.
-- Makes HTTP requests to the Scaleway Transactional Email API.
module Email.Scaleway
  ( runEmailEffectsToScaleway
  , ScalewayEmailConfig(..)
  , sendEmailViaScalewayAPI
  ) where

import Control.Monad.IO.Class (MonadIO(..))
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (newTlsManager)
import Polysemy
import Polysemy.Embed (Embed)

import Email.Effects (EmailEffects(..))

-- | Configuration for the Scaleway transactional email API.
data ScalewayEmailConfig = ScalewayEmailConfig
  { secApiToken    :: Text   -- Scaleway secret key (X-Auth-Token)
  , secFromEmail   :: Text   -- Sender email address
  , secFromName    :: Text   -- Sender display name
  , secApiEndpoint :: Text   -- API endpoint URL
  } deriving (Show)

-- | Send an email via the Scaleway Transactional Email API (IO action).
sendEmailViaScalewayAPI
  :: ScalewayEmailConfig
  -> Text  -- ^ Recipient email
  -> Text  -- ^ Subject
  -> Text  -- ^ HTML body
  -> IO ()
sendEmailViaScalewayAPI config to subject body = do
  manager <- newTlsManager
  let baseReq = parseRequest_ (T.unpack (secApiEndpoint config))
      req = baseReq
        { method = "POST"
        , requestHeaders =
            [ ("X-Auth-Token", encodeUtf8 (secApiToken config))
            , ("Content-Type", "application/json")
            ]
        , requestBody = RequestBodyLBS $
            Aeson.encode $ object
              [ "from" .= object
                  [ "email" .= secFromEmail config
                  , "name" .= secFromName config
                  ]
              , "to" .= [object ["email" .= to]]
              , "subject" .= subject
              , "html" .= body
              ]
        }
  _response <- httpLbs req manager
  return ()

-- | The interpretation function for EmailEffects.
-- The GADT's monad parameter is 'Sem rInitial' (the Sem monad), not IO.
-- IO actions are lifted using 'embed', adding 'Embed IO' to the effect row.
emailToScaleway
  :: ScalewayEmailConfig
  -> (forall (rInitial :: EffectRow) x. EmailEffects (Sem rInitial) x -> Sem '[Embed IO] x)
emailToScaleway config = \case
  SendEmail to subject body -> do
    embed $ sendEmailViaScalewayAPI config to subject body
    return ()

-- | Run EmailEffects by making real HTTP calls to Scaleway Transactional Email API.
-- The caller must include 'Embed IO' in the effect row (standard polysemy pattern
-- for IO effects). 'interpret' eliminates EmailEffects, leaving 'Sem '[Embed IO] a',
-- which 'runM' executes in IO.
runEmailEffectsToScaleway :: ScalewayEmailConfig -> Sem (EmailEffects ': '[Embed IO]) a -> IO a
runEmailEffectsToScaleway config =
  runM . interpret (emailToScaleway config)
