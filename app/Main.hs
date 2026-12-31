{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Crypto.Hash.SHA256 (hash)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.FileEmbed (embedFile)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.Lazy qualified as TL
import Data.Time.Clock (getCurrentTime, addUTCTime, secondsToNominalDiffTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Data.Word (Word8)
import Database
import Database.PostgreSQL.Simple (Only(..))
import Database.PostgreSQL.Simple qualified as PG
import Lucid (Html, renderText, div_, span_, class_)
import Network.HTTP.Types (status400, status401, status404)
import System.Environment (lookupEnv)
import System.IO (withBinaryFile, IOMode(..))
import System.IO qualified as IO
import Text.Read (readMaybe)
import Views
import Web.Scotty

-- Assets are embedded at compile time: one self-contained binary.
htmxJs, hyperscriptJs, appCss :: ByteString
htmxJs = $(embedFile "static/htmx.min.js")
hyperscriptJs = $(embedFile "static/hyperscript.min.js")
appCss = $(embedFile "static/app.css")

page :: Html () -> ActionM ()
page = html . renderText

asset :: TL.Text -> ByteString -> ActionM ()
asset contentType bytes = do
  setHeader "Content-Type" contentType
  setHeader "Cache-Control" "public, max-age=3600"
  raw (BL.fromStrict bytes)

-- Convert a database row to a view Event.
toEvent :: EventRow -> Event
toEvent row = Event
  { evId       = erId row
  , evTitle    = erTitle row
  , evDate     = erDate row
  , evPlace    = erPlace row
  , evCategory = erCategory row
  }

toUser :: UserRow -> User
toUser row = User
  { usrId    = urId row
  , usrEmail = urEmail row
  , usrRole  = case urRole row of
      Admin    -> Admin
      Attendee -> Attendee
  }

-- Generate random bytes from /dev/urandom.
getRandomBytes :: Int -> IO ByteString
getRandomBytes n = withBinaryFile "/dev/urandom" ReadMode $ \h ->
  BL.toStrict <$> BL.hGet h (fromIntegral n)

-- Generate a random session token.
generateToken :: IO Text
generateToken = do
  bytes <- getRandomBytes 32
  return $ decodeUtf8 bytes

-- Hex encode a ByteString to a Text (lowercase)
toHexText :: ByteString -> Text
toHexText bs = T.pack $ go (BL.unpack (BL.fromStrict bs))
  where
    go [] = []
    go (b:rest) =
      let high = b `div` 16
          low  = b `mod` 16
      in  hexChar high : hexChar low : go rest
    hexChar :: Word8 -> Char
    hexChar n
      | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral (n - 10))

-- Hex decode a Text to a ByteString
fromHexText :: Text -> Either String ByteString
fromHexText t = do
  let chars = T.unpack t
  if even (length chars)
    then Right $ BL.toStrict $ BL.pack $ go chars
    else Left "Odd-length hex string"
  where
    go [] = []
    go (a:b:rest) = (hexVal a * 16 + hexVal b) : go rest
    go _ = []
    hexVal :: Char -> Word8
    hexVal c
      | c >= '0' && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
      | c >= 'a' && c <= 'f' = fromIntegral (fromEnum c - fromEnum 'a' + 10)
      | c >= 'A' && c <= 'F' = fromIntegral (fromEnum c - fromEnum 'A' + 10)
      | otherwise = 0

-- Hash a password with a random salt using SHA-256.
-- Format: saltHex$hashHex
hp :: Text -> IO Text
hp password = do
  salt <- getRandomBytes 16
  let saltHex = toHexText salt
      combined = encodeUtf8 password <> salt
      hashBytes = hash combined
      hashHex = toHexText hashBytes
  return (saltHex <> "$" <> hashHex)

-- Verify a password against a stored hash.
vp :: Text -> Text -> IO Bool
vp password storedHash = do
  let parts = T.splitOn "$" storedHash
  case parts of
    [saltHex, hashHex] ->
      case fromHexText saltHex of
        Left _ -> return False
        Right saltBytes -> do
          let combined = encodeUtf8 password <> saltBytes
              computedHex = toHexText (hash combined)
          return (computedHex == hashHex)
    _ -> return False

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
          let token = T.drop 8 c  -- drop "session="
          mSession <- liftIO $ withDb $ \conn -> getSession conn token
          case mSession of
            Nothing -> return Nothing
            Just session -> do
              mUser <- liftIO $ withDb $ \conn -> getUserById conn (srUserId session)
              return $ fmap toUser mUser

setSessionCookie :: Text -> ActionM ()
setSessionCookie token = do
  setHeader "Set-Cookie"
    (TL.fromStrict ("session=" <> token <> "; HttpOnly; Path=/; Max-Age=86400; SameSite=Lax"))

clearSessionCookie :: ActionM ()
clearSessionCookie = do
  setHeader "Set-Cookie" "session=; HttpOnly; Path=/; Max-Age=0; SameSite=Lax"

-- Helper to compute session expiry timestamp (24 hours from now).
computeExpiry :: IO Text
computeExpiry = do
  now <- getCurrentTime
  let expiry = addUTCTime (secondsToNominalDiffTime 86400) now
  return $ T.pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" expiry

main :: IO ()
main = do
  -- Scaleway Serverless Containers pass the listening port via PORT.
  port <- maybe 8080 id . (>>= readMaybe) <$> lookupEnv "PORT"
  putStrLn ("listening on port " <> show port)
  -- Initialize the database and seed with sample data if empty.
  withDb $ \conn -> do
    initDb conn
    -- Seed admin user if ADMIN_EMAIL and ADMIN_PASSWORD are set
    adminEmail <- lookupEnv "ADMIN_EMAIL"
    adminPassword <- lookupEnv "ADMIN_PASSWORD"
    case (adminEmail, adminPassword) of
      (Just email, Just password) -> do
        let emailText = T.pack email
            passwordText = T.pack password
        existingAdmins <- PG.query_ conn ("SELECT id FROM users WHERE role = 'admin' LIMIT 1" :: PG.Query) :: IO [Only Int]
        if null existingAdmins
          then do
            hash <- hp passwordText
            _ <- PG.execute conn
              "INSERT INTO users (email, password_hash, role) VALUES (?, ?, ?)"
              (emailText, hash, Admin)
            putStrLn "Seeded admin user"
          else return ()
      _ -> return ()
    existing <- getEvents conn
    if null existing
      then do
        putStrLn "Seeding database with sample events..."
        let seedEvents :: [(Text, Text, Text, Text)]
            seedEvents =
              [ ("Yin Yoga", "Sat 14 Nov - 20:00 - 21:15", "Liphook Village Hall", "yoga")
              , ("Men's Vinyasa Yoga", "Thu 5 Dec - 20:00 - 21:14", "St. Michael's Hall, Hammer", "yoga")
              , ("Men's Rage Club", "Tue 3rd Jan - 19:30 - 21:30", "Online", "yoga")
              , ("Feel for our children, feel for the world", "Sun 10th Feb - 10:00 - 12:00", "Liphook Millenium Centre", "possibility-management")
              ]
        mapM_ (\(t, d, p, c) -> PG.execute conn "INSERT INTO events (title, date, place, category) VALUES (?, ?, ?, ?)" (t, d, p, c)) seedEvents
      else return ()
  scotty port $ do
    -- Public routes
    get "/" $ do
      mUser <- getCurrentUser
      evs <- liftIO $ withDb getEvents
      page (homePage mUser (map toEvent evs))
    get "/events" $ do
      mUser <- getCurrentUser
      evs <- liftIO $ withDb getEvents
      page (allEventsPage mUser (map toEvent evs))
    get "/events/:id" $ do
      mUser <- getCurrentUser
      eventId <- pathParam "id"
      case readMaybe eventId of
        Nothing -> do
          status status400
          text "Invalid event ID"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> do
              status status404
              text "Event not found"
            Just row -> page (eventDetailPage mUser (toEvent row))
    get "/about" $ do
      mUser <- getCurrentUser
      page (aboutPage mUser)
    get "/yoga" $ do
      mUser <- getCurrentUser
      evs <- liftIO $ withDb $ \conn -> getEventsByCategory conn "yoga"
      page (yogaPage mUser (map toEvent evs))
    get "/possibility-management" $ do
      mUser <- getCurrentUser
      evs <- liftIO $ withDb $ \conn -> getEventsByCategory conn "possibility-management"
      page (possibilityManagementPage mUser (map toEvent evs))
    get "/healthz" $ text "ok"
    -- Auth routes
    get "/login" $ do
      mUser <- getCurrentUser
      page (loginPage mUser)
    post "/login" $ do
      email <- formParam "email"
      password <- formParam "password"
      mUserRow <- liftIO $ withDb $ \conn -> getUserByEmail conn email
      case mUserRow of
        Nothing -> do
          status status401
          html $ renderText $ div_ [class_ "text-red-800"] "Invalid email or password"
        Just userRow -> do
          valid <- liftIO $ vp password (urPasswordHash userRow)
          if valid
            then do
              token <- liftIO generateToken
              expiresAt <- liftIO computeExpiry
              liftIO $ withDb $ \conn -> createSession conn token (urId userRow) expiresAt
              setSessionCookie token
              redirect "/"
            else do
              status status401
              html $ renderText $ div_ [class_ "text-red-800"] "Invalid email or password"
    post "/register" $ do
      email <- formParam "email"
      password <- formParam "password"
      mExisting <- liftIO $ withDb $ \conn -> getUserByEmail conn email
      case mExisting of
        Just _ -> do
          status status400
          html $ renderText $ div_ [class_ "text-red-800"] "Email already registered"
        Nothing -> do
          hash <- liftIO $ hp password
          userId <- liftIO $ withDb $ \conn -> createUser conn email hash Attendee
          token <- liftIO generateToken
          expiresAt <- liftIO computeExpiry
          liftIO $ withDb $ \conn -> createSession conn token userId expiresAt
          setSessionCookie token
          redirect "/"
    post "/logout" $ do
      mCookie <- header "cookie"
      case mCookie of
        Nothing -> redirect "/"
        Just cookieHeader -> do
          let cookies = T.splitOn "; " (T.pack (TL.unpack cookieHeader))
              sessionCookie = filter ("session=" `T.isPrefixOf`) cookies
          case sessionCookie of
            [] -> redirect "/"
            (c : _) -> do
              let token = T.drop 8 c
              liftIO $ withDb $ \conn -> deleteSession conn token
              clearSessionCookie
              redirect "/"
    -- Authenticated routes
    get "/my-events" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user -> do
          evs <- liftIO $ withDb $ \conn -> getUserSignups conn (usrId user)
          page (myEventsPage (Just user) (map toEvent evs))
    get "/passes" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user -> do
          evs <- liftIO $ withDb $ \conn -> getUserPasses conn (usrId user)
          page (passesPage (Just user) (map toEvent evs))
    post "/events/:id/signup" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user -> do
          eventId <- pathParam "id"
          case readMaybe eventId of
            Nothing -> do
              status status400
              text "Invalid event ID"
            Just evtId -> do
              liftIO $ withDb $ \conn -> signUpForEvent conn (usrId user) evtId
              redirect "/my-events"
    post "/events/:id/purchase-pass" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user -> do
          eventId <- pathParam "id"
          case readMaybe eventId of
            Nothing -> do
              status status400
              text "Invalid event ID"
            Just evtId -> do
              liftIO $ withDb $ \conn -> purchasePass conn (usrId user) evtId
              redirect "/passes"
    -- Admin routes (require admin role)
    get "/admin" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user ->
          if usrRole user /= Admin
            then do
              status status401
              text "Admin access required"
            else do
              evs <- liftIO $ withDb getEvents
              page (adminEventList (Just user) (map toEvent evs))
    get "/admin/events/:id" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user ->
          if usrRole user /= Admin
            then do
              status status401
              text "Admin access required"
            else do
              eventId <- pathParam "id"
              case readMaybe eventId of
                Nothing -> do
                  status status400
                  text "Invalid event ID"
                Just evtId -> do
                  mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
                  case mEvent of
                    Nothing -> do
                      status status404
                      text "Event not found"
                    Just row -> page (adminEditEvent (Just user) (toEvent row))
    post "/admin/events/:id" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> do
          status status401
          text "Please log in"
        Just user ->
          if usrRole user /= Admin
            then do
              status status401
              text "Admin access required"
            else do
              eventId <- pathParam "id"
              case readMaybe eventId of
                Nothing -> do
                  status status400
                  text "Invalid event ID"
                Just evtId -> do
                  title <- formParam "title"
                  date  <- formParam "date"
                  place <- formParam "place"
                  category <- formParam "category"
                  liftIO $ withDb $ \conn -> updateEvent conn evtId title date place category
                  html $ renderText $ div_
                    [ class_ "flex items-center gap-2"
                    ] $ do
                    span_ [class_ "text-emerald-600 font-bold"] "✓"
                    span_ [] "Event updated successfully!"
    -- Static assets
    get "/assets/htmx.js" $ asset "text/javascript; charset=utf-8" htmxJs
    get "/assets/hyperscript.js" $ asset "text/javascript; charset=utf-8" hyperscriptJs
    get "/assets/app.css" $ asset "text/css; charset=utf-8" appCss
