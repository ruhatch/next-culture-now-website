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
import Lucid (Html, renderText, div_, span_, a_, class_, href_, toHtml)
import Network.HTTP.Types (status400, status401, status403, status404)
import System.Environment (lookupEnv)
import System.IO (withBinaryFile, IOMode(..))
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

toPass :: PassRow -> Pass
toPass row = Pass
  { psId               = prId row
  , psPassType         = prPassType row
  , psTotalClasses     = prTotalClasses row
  , psRemainingClasses = prRemainingClasses row
  , psPassCode         = prPassCode row
  }

-- Generate random bytes from /dev/urandom.
getRandomBytes :: Int -> IO ByteString
getRandomBytes n = withBinaryFile "/dev/urandom" ReadMode $ \h ->
  BL.toStrict <$> BL.hGet h (fromIntegral n)

-- Generate a random session token (hex-encoded to avoid UTF-8 issues).
generateToken :: IO Text
generateToken = do
  bytes <- getRandomBytes 32
  return $ toHexText bytes

-- Generate a short pass code for guest passes (hex-encoded).
generatePassCode :: IO Text
generatePassCode = do
  bytes <- getRandomBytes 8
  return $ "PASS-" <> toHexText bytes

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

-- Helper to compute session expiry timestamp (24 hours from now).
computeExpiry :: IO Text
computeExpiry = do
  now <- getCurrentTime
  let expiry = addUTCTime (secondsToNominalDiffTime 86400) now
  return $ T.pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" expiry

-- Get the event being checked out from the cookie.
getCheckoutEvent :: ActionM (Maybe Int)
getCheckoutEvent = do
  mCookie <- getCookie "checkout_event"
  case mCookie of
    Nothing -> return Nothing
    Just c -> return $ readMaybe (T.unpack c)

-- Pass type helpers
passTypeFromText :: Text -> PassType
passTypeFromText "5"  = Pass5
passTypeFromText "10" = Pass10
passTypeFromText _    = Pass5

passTypeClasses :: PassType -> Int
passTypeClasses Pass5  = 5
passTypeClasses Pass10 = 10

passTypePrice :: PassType -> Text
passTypePrice Pass5  = "£50"
passTypePrice Pass10 = "£90"

passTypeName :: PassType -> Text
passTypeName Pass5  = "5-Class Pack"
passTypeName Pass10 = "10-Class Pack"

main :: IO ()
main = do
  port <- maybe 8080 id . (>>= readMaybe) <$> lookupEnv "PORT"
  putStrLn ("listening on port " <> show port)
  withDb $ \conn -> do
    -- Seed admin user (auto-verified)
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
              "INSERT INTO users (email, password_hash, role, verified) VALUES (?, ?, ?, TRUE)"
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
    -- ========== Public routes ==========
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
      case readMaybe eventId :: Maybe Int of
        Nothing -> status status400 >> text "Invalid event ID"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> status status404 >> text "Event not found"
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

    -- ========== Auth routes ==========
    get "/login" $ do
      mUser <- getCurrentUser
      page (loginPage mUser)
    post "/login" $ do
      email <- formParam "email"
      password <- formParam "password"
      mUserRow <- liftIO $ withDb $ \conn -> getUserByEmail conn email
      case mUserRow of
        Nothing -> do
          -- Return 200 so htmx swaps the error (htmx doesn't swap on 4xx)
          html $ renderText $ div_ [class_ "text-red-800"] "Invalid email or password"
        Just userRow -> do
          valid <- liftIO $ vp password (urPasswordHash userRow)
          if not valid
            then do
              html $ renderText $ div_ [class_ "text-red-800"] "Invalid email or password"
            else if not (urVerified userRow)
              then do
                -- Resend verification
                vToken <- liftIO generateToken
                liftIO $ withDb $ \conn -> createEmailVerification conn (urId userRow) vToken
                let verifyUrl = "/verify/" <> vToken
                html $ renderText $ div_ [class_ "text-amber-800"] $
                  "Please verify your email first. " <>
                  span_ [] "Click here to resend verification: " <>
                  a_ [href_ verifyUrl, class_ "underline font-mono text-xs"] (toHtml verifyUrl)
              else do
                token <- liftIO generateToken
                expiresAt <- liftIO computeExpiry
                liftIO $ withDb $ \conn -> createSession conn token (urId userRow) expiresAt
                setSessionCookie token
                -- Use HX-Redirect so htmx does a full page navigation
                setHeader "HX-Redirect" "/"
                html ""
    get "/register" $ do
      mUser <- getCurrentUser
      page (registerPage mUser)
    post "/register" $ do
      email <- formParam "email"
      password <- formParam "password"
      mExisting <- liftIO $ withDb $ \conn -> getUserByEmail conn email
      case mExisting of
        Just _ -> do
          -- Regular form submit: render a simple error page
          html $ renderText $ div_ [class_ "p-4"] $
            div_ [class_ "text-red-800"] "Email already registered. "
            >> a_ [href_ "/login", class_ "underline"] "Go to login"
        Nothing -> do
          hash <- liftIO $ hp password
          userId <- liftIO $ withDb $ \conn -> createUser conn email hash Attendee
          vToken <- liftIO generateToken
          liftIO $ withDb $ \conn -> createEmailVerification conn userId vToken
          let verifyUrl = "/verify/" <> vToken
          page (registerSuccessPage verifyUrl)
    get "/verify/:token" $ do
      vToken <- pathParam "token"
      result <- liftIO $ withDb $ \conn -> do
        mVerif <- getVerificationByToken conn (T.pack vToken)
        case mVerif of
          Nothing -> return False
          Just (_, userId) -> do
            markUserVerified conn userId
            return True
      page (verifyEmailPage result)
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

    -- ========== Checkout: start ==========
    post "/events/:id/start-checkout" $ do
      eventId <- pathParam "id"
      case readMaybe eventId :: Maybe Int of
        Nothing -> status status400 >> text "Invalid event ID"
        Just evtId -> do
          setCookie "checkout_event" (T.pack (show evtId))
          redirect "/checkout"

    get "/checkout" $ do
      mUser <- getCurrentUser
      mEventId <- getCheckoutEvent
      case mEventId of
        Nothing -> redirect "/events"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> redirect "/events"
            Just row -> do
              let event = toEvent row
              case mUser of
                Nothing -> page (checkoutGuestPage event)
                Just user -> do
                  userPasses <- liftIO $ withDb $ \conn -> getUserPasses conn (usrId user)
                  page (checkoutChoicePage (Just user) event (map toPass userPasses))

    -- ========== Checkout: logged-in user flows ==========
    get "/checkout/single/:eventId" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> redirect "/login"
        Just user -> do
          eventId <- pathParam "eventId"
          case readMaybe eventId :: Maybe Int of
            Nothing -> redirect "/events"
            Just evtId -> do
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> do
                  setCookie "checkout_action" "single"
                  setCookie "checkout_event" (T.pack (show evtId))
                  page (checkoutPaymentPage (Just user) (toEvent row) "Single event booking")

    get "/checkout/use-pass/:eventId" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> redirect "/login"
        Just user -> do
          eventId <- pathParam "eventId"
          case readMaybe eventId :: Maybe Int of
            Nothing -> redirect "/events"
            Just evtId -> do
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> do
                  userPasses <- liftIO $ withDb $ \conn -> getUserPasses conn (usrId user)
                  page (checkoutUsePassPage (Just user) (toEvent row) (map toPass userPasses))

    post "/checkout/use-pass/:eventId/confirm" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> redirect "/login"
        Just user -> do
          eventId <- pathParam "eventId"
          passIdStr <- formParam "pass_id"
          case (readMaybe eventId :: Maybe Int, readMaybe passIdStr :: Maybe Int) of
            (Just evtId, Just passId) -> do
              -- Use the pass (decrement remaining)
              liftIO $ withDb $ \conn -> usePass conn passId
              -- Create order
              _ <- liftIO $ withDb $ \conn -> createOrder conn (Just (usrId user)) (Just passId) evtId
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> do
                  -- Get updated pass info
                  userPasses <- liftIO $ withDb $ \conn -> getUserPasses conn (usrId user)
                  let mPass = case filter ((== passId) . prId) userPasses of
                        [] -> Nothing
                        (p : _) -> Just (toPass p)
                  clearCookie "checkout_event"
                  page (checkoutConfirmationPage (Just user) (toEvent row) mPass)
            _ -> redirect "/events"

    get "/checkout/buy-pass/:eventId" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> redirect "/login"
        Just user -> do
          eventId <- pathParam "eventId"
          case readMaybe eventId :: Maybe Int of
            Nothing -> redirect "/events"
            Just evtId -> do
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> page (checkoutBuyPassPage (Just user) (toEvent row))

    get "/checkout/buy-pass/:eventId/:ptype" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> redirect "/login"
        Just user -> do
          eventId <- pathParam "eventId"
          ptype <- pathParam "ptype"
          case readMaybe eventId :: Maybe Int of
            Nothing -> redirect "/events"
            Just evtId -> do
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> do
                  let passType = passTypeFromText (T.pack ptype)
                  setCookie "checkout_action" "buy_pass"
                  setCookie "checkout_event" (T.pack (show evtId))
                  setCookie "checkout_pass_type" (T.pack ptype)
                  page (checkoutPaymentPage (Just user) (toEvent row) (passTypeName passType <> " - " <> passTypePrice passType))

    -- ========== Checkout: guest flows ==========
    get "/checkout/guest/single/:eventId" $ do
      eventId <- pathParam "eventId"
      case readMaybe eventId :: Maybe Int of
        Nothing -> redirect "/events"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> redirect "/events"
            Just row -> do
              setCookie "checkout_action" "single"
              setCookie "checkout_event" (T.pack (show evtId))
              setCookie "checkout_guest" "true"
              page (checkoutPaymentPage Nothing (toEvent row) "Single event booking (guest)")

    get "/checkout/guest/use-pass/:eventId" $ do
      eventId <- pathParam "eventId"
      case readMaybe eventId :: Maybe Int of
        Nothing -> redirect "/events"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> redirect "/events"
            Just row -> page (checkoutGuestUsePassPage (toEvent row))

    post "/checkout/guest/use-pass/:eventId/confirm" $ do
      eventId <- pathParam "eventId"
      passCode <- formParam "pass_code"
      case readMaybe eventId :: Maybe Int of
        Nothing -> redirect "/events"
        Just evtId -> do
          mPass <- liftIO $ withDb $ \conn -> getPassByCode conn passCode
          case mPass of
            Nothing -> do
              -- Return 200 so htmx swaps the error message (htmx doesn't swap on 4xx/5xx by default)
              html $ renderText $ div_ [class_ "text-red-800"] "Invalid pass code. Please check and try again."
            Just passRow -> do
              if prRemainingClasses passRow <= 0
                then do
                  html $ renderText $ div_ [class_ "text-red-800"] "This pass has no classes remaining"
                else do
                  liftIO $ withDb $ \conn -> usePass conn (prId passRow)
                  _ <- liftIO $ withDb $ \conn -> createOrder conn Nothing (Just (prId passRow)) evtId
                  clearCookie "checkout_event"
                  clearCookie "checkout_guest"
                  -- Redirect to confirmation page showing pass details
                  setHeader "HX-Redirect" (TL.fromStrict ("/checkout/confirmation/" <> T.pack (show evtId) <> "/" <> T.pack (show (prId passRow))))
                  html ""

    get "/checkout/confirmation/:eventId/:passId" $ do
      mUser <- getCurrentUser
      eventId <- pathParam "eventId"
      passId <- pathParam "passId"
      case (readMaybe eventId :: Maybe Int, readMaybe passId :: Maybe Int) of
        (Just evtId, Just pId) -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          mPass <- liftIO $ withDb $ \conn -> do
            rows <- PG.query conn "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE id = ?" (Only pId) :: IO [PassRow]
            return $ case rows of
              [] -> Nothing
              (r : _) -> Just r
          case (mEvent, mPass) of
            (Just erow, Just prow) -> page (checkoutConfirmationPage mUser (toEvent erow) (Just (toPass prow)))
            _ -> redirect "/events"
        _ -> redirect "/events"

    get "/checkout/guest/buy-pass/:eventId" $ do
      eventId <- pathParam "eventId"
      case readMaybe eventId :: Maybe Int of
        Nothing -> redirect "/events"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> redirect "/events"
            Just row -> page (checkoutBuyPassPage Nothing (toEvent row))

    get "/checkout/guest/buy-pass/:eventId/:ptype" $ do
      eventId <- pathParam "eventId"
      ptype <- pathParam "ptype"
      case readMaybe eventId :: Maybe Int of
        Nothing -> redirect "/events"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> redirect "/events"
            Just row -> do
              let passType = passTypeFromText (T.pack ptype)
              setCookie "checkout_action" "buy_pass"
              setCookie "checkout_event" (T.pack (show evtId))
              setCookie "checkout_pass_type" (T.pack ptype)
              setCookie "checkout_guest" "true"
              page (checkoutPaymentPage Nothing (toEvent row) (passTypeName passType <> " - " <> passTypePrice passType <> " (guest)"))

    -- ========== Payment (fake/stripe placeholder) ==========
    post "/checkout/pay" $ do
      mUser <- getCurrentUser
      mGuest <- getCookie "checkout_guest"
      mAction <- getCookie "checkout_action"
      mEventId <- getCheckoutEvent
      mPassType <- getCookie "checkout_pass_type"
      let isGuest = mGuest == Just "true"
      case (mAction, mEventId) of
        (Just "single", Just evtId) -> do
          _ <- liftIO $ withDb $ \conn -> createOrder conn
            (if isGuest then Nothing else fmap usrId mUser) Nothing evtId
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> redirect "/events"
            Just row -> do
              clearCookie "checkout_event"
              clearCookie "checkout_action"
              clearCookie "checkout_guest"
              page (checkoutConfirmationPage mUser (toEvent row) Nothing)
        (Just "buy_pass", Just evtId) -> do
          let passType = maybe Pass5 passTypeFromText mPassType
              classes = passTypeClasses passType
          if isGuest
            then do
              code <- liftIO generatePassCode
              passId <- liftIO $ withDb $ \conn -> createPass conn Nothing (Just code) passType classes classes
              _ <- liftIO $ withDb $ \conn -> createOrder conn Nothing (Just passId) evtId
              -- Use one class from the new pass for this event booking
              liftIO $ withDb $ \conn -> usePass conn passId
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> do
                  passRow <- liftIO $ withDb $ \conn -> do
                    rows <- PG.query conn "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE id = ?" (Only passId) :: IO [PassRow]
                    return $ case rows of
                      [] -> Nothing
                      (r : _) -> Just r
                  clearCookie "checkout_event"
                  clearCookie "checkout_action"
                  clearCookie "checkout_pass_type"
                  clearCookie "checkout_guest"
                  page (checkoutConfirmationPage Nothing (toEvent row) (fmap toPass passRow))
            else do
              passId <- liftIO $ withDb $ \conn -> createPass conn (fmap usrId mUser) Nothing passType classes classes
              _ <- liftIO $ withDb $ \conn -> createOrder conn (fmap usrId mUser) (Just passId) evtId
              -- Use one class from the new pass for this event booking
              liftIO $ withDb $ \conn -> usePass conn passId
              mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
              case mEvent of
                Nothing -> redirect "/events"
                Just row -> do
                  passRow <- liftIO $ withDb $ \conn -> do
                    rows <- PG.query conn "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE id = ?" (Only passId) :: IO [PassRow]
                    return $ case rows of
                      [] -> Nothing
                      (r : _) -> Just r
                  clearCookie "checkout_event"
                  clearCookie "checkout_action"
                  clearCookie "checkout_pass_type"
                  page (checkoutConfirmationPage mUser (toEvent row) (fmap toPass passRow))
        _ -> redirect "/events"

    -- ========== Authenticated user pages ==========
    get "/my-events" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> status status401 >> text "Please log in"
        Just user -> do
          orders <- liftIO $ withDb $ \conn -> getUserOrders conn (usrId user)
          -- Get event details for each order
          eventRows <- liftIO $ withDb $ \conn -> do
            mapM (\o -> getEventById conn (orEventId o)) orders
          let events = [toEvent e | Just e <- eventRows]
          page (myEventsPage (Just user) events)
    get "/passes" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> status status401 >> text "Please log in"
        Just user -> do
          userPasses <- liftIO $ withDb $ \conn -> getUserPasses conn (usrId user)
          page (passesPage (Just user) (map toPass userPasses))

    -- ========== Admin routes ==========
    get "/admin" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> status status401 >> text "Please log in"
        Just user ->
          if usrRole user /= Admin
            then status status401 >> text "Admin access required"
            else do
              evs <- liftIO $ withDb getEvents
              page (adminEventList (Just user) (map toEvent evs))
    get "/admin/events/:id" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> status status401 >> text "Please log in"
        Just user ->
          if usrRole user /= Admin
            then status status401 >> text "Admin access required"
            else do
              eventId <- pathParam "id"
              case readMaybe eventId :: Maybe Int of
                Nothing -> status status400 >> text "Invalid event ID"
                Just evtId -> do
                  mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
                  case mEvent of
                    Nothing -> status status404 >> text "Event not found"
                    Just row -> page (adminEditEvent (Just user) (toEvent row))
    post "/admin/events/:id" $ do
      mUser <- getCurrentUser
      case mUser of
        Nothing -> status status401 >> text "Please log in"
        Just user ->
          if usrRole user /= Admin
            then status status401 >> text "Admin access required"
            else do
              eventId <- pathParam "id"
              case readMaybe eventId :: Maybe Int of
                Nothing -> status status400 >> text "Invalid event ID"
                Just evtId -> do
                  title <- formParam "title"
                  date  <- formParam "date"
                  place <- formParam "place"
                  category <- formParam "category"
                  liftIO $ withDb $ \conn -> updateEvent conn evtId title date place category
                  html $ renderText $ div_ [class_ "flex items-center gap-2"] $ do
                    span_ [class_ "text-emerald-600 font-bold"] "✓"
                    span_ [] "Event updated successfully!"

    -- ========== Static assets ==========
    get "/assets/htmx.js" $ asset "text/javascript; charset=utf-8" htmxJs
    get "/assets/hyperscript.js" $ asset "text/javascript; charset=utf-8" hyperscriptJs
    get "/assets/app.css" $ asset "text/css; charset=utf-8" appCss
