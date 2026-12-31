module Auth.Session
  ( getCurrentUser
  , getCookie
  , setCookie
  , clearCookie
  , setSessionCookie
  , clearSessionCookie
  , generateToken
  , generatePassCode
  , computeExpiry
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Time.Clock (getCurrentTime, addUTCTime, secondsToNominalDiffTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Database
import Types.User (User (..), UserRow, toUser)
import Web.Scotty

import Auth.Password (getRandomBytes, toHexText)

-- Generate a random session token (hex-encoded).
generateToken :: IO Text
generateToken = do
  bytes <- getRandomBytes 32
  return $ toHexText bytes

-- Generate a short pass code for guest passes (hex-encoded).
generatePassCode :: IO Text
generatePassCode = do
  bytes <- getRandomBytes 8
  return $ "PASS-" <> toHexText bytes

-- Helper to compute session expiry timestamp (24 hours from now).
computeExpiry :: IO Text
computeExpiry = do
  now <- getCurrentTime
  let expiry = addUTCTime (secondsToNominalDiffTime 86400) now
  return $ T.pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" expiry

-- Get the current user from the session cookie.
getCurrentUser :: ActionM (Maybe User)
getCurrentUser = do
  mCookie <- header "cookie"
  case mCookie of
    Nothing -> return Nothing
    Just cookieHeader -> do
      let cookies = T.splitOn "; " (T.pack (TL.unpack cookieHeader))
          sessionCookie = filter ("session=" `T.isPrefixOf`) cookies
      case sessionCookie of
        [] -> return Nothing
        (c : _) -> do
          let token = T.drop 8 c
          mSession <- liftIO $ withDb $ \conn -> getSession conn token
          case mSession of
            Nothing -> return Nothing
            Just session -> do
              mUser <- liftIO $ withDb $ \conn -> getUserById conn (srUserId session)
              return $ fmap toUser mUser

-- Get a cookie value by name.
getCookie :: Text -> ActionM (Maybe Text)
getCookie name = do
  mCookie <- header "cookie"
  case mCookie of
    Nothing -> return Nothing
    Just cookieHeader -> do
      let cookies = T.splitOn "; " (T.pack (TL.unpack cookieHeader))
          prefix = name <> "="
          matching = filter (prefix `T.isPrefixOf`) cookies
      case matching of
        [] -> return Nothing
        (c : _) -> return $ Just (T.drop (T.length prefix) c)

setCookie :: Text -> Text -> ActionM ()
setCookie name value = do
  setHeader "Set-Cookie"
    (TL.fromStrict (name <> "=" <> value <> "; Path=/; Max-Age=3600; SameSite=Lax"))

clearCookie :: Text -> ActionM ()
clearCookie name = do
  setHeader "Set-Cookie" (TL.fromStrict (name <> "=; Path=/; Max-Age=0"))

setSessionCookie :: Text -> ActionM ()
setSessionCookie token = do
  setHeader "Set-Cookie"
    (TL.fromStrict ("session=" <> token <> "; HttpOnly; Path=/; Max-Age=86400; SameSite=Lax"))

clearSessionCookie :: ActionM ()
clearSessionCookie = do
  setHeader "Set-Cookie" "session=; HttpOnly; Path=/; Max-Age=0; SameSite=Lax"
