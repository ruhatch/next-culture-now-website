{-# LANGUAGE OverloadedStrings #-}

-- | Scaleway Transactional Email API client.
-- Provides a direct function to send emails via the Scaleway API.
-- Can be wired into the EmailEffects algebra via polysemy 'interpret'
-- once the type inference issues are resolved.
module Email.Scaleway
  ( ScalewayEmailConfig(..)
  , sendEmailViaScaleway
  ) where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (newTlsManager)

-- | Configuration for the Scaleway transactional email API.
data ScalewayEmailConfig = ScalewayEmailConfig
  { secApiToken    :: Text   -- Scaleway secret key (X-Auth-Token)
  , secFromEmail   :: Text   -- Sender email address
  , secFromName    :: Text   -- Sender display name
  , secApiEndpoint :: Text   -- API endpoint URL
  } deriving (Show)

-- | Send an email via the Scaleway Transactional Email API.
sendEmailViaScaleway
  :: ScalewayEmailConfig
  -> Text  -- ^ Recipient email
  -> Text  -- ^ Subject
  -> Text  -- ^ HTML body
  -> IO ()
sendEmailViaScaleway config to subject body = do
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
