{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

module Routes (app, getEmailConfigIO) where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.FileEmbed (embedFile)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Database
import Database.PostgreSQL.Simple (Connection, Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Lucid (Html, renderText, div_, span_, a_, class_, href_, toHtml)
import Network.HTTP.Types (status400, status401, status404)
import Text.Read (readMaybe)
import Web.Scotty

import Auth.Password (hp, vp)
import Auth.Password.Effects (PasswordHash, hashPassword, verifyPassword)
import Auth.Password.Interpreter (runPasswordHash)
import Auth.Session (getCurrentUser, getCookie, setCookie, clearCookie, setSessionCookie, clearSessionCookie)
import Auth.Session qualified as SessionDirect (generateToken, computeExpiry)
import Auth.Session.Effects (Session, generateToken, computeExpiry)
import Auth.Session.Interpreter (runSession)
import Database
import Database.Effects (Database)
import Database.Effects qualified as DBE
import Database.Postgres (runDatabasePostgres)
import Database.PostgreSQL.Simple (Connection, Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Email.Effects (EmailEffects(..), sendEmail)
import Email.Scaleway (ScalewayEmailConfig(..), sendEmailViaScalewayAPI)
import Email.Templates
import Lucid (Html, renderText, div_, span_, a_, class_, href_, toHtml)
import Network.HTTP.Types (status400, status401, status404)
import PassCode.Effects (PassCode, generatePassCode)
import PassCode.Interpreter (runPassCode)
import PassCode.Interpreter qualified as PassCodeDirect (generatePassCode)
import Polysemy
import Polysemy.Embed (Embed)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Web.Scotty

import Types.Event (EventRow, toEvent)
import Types.Pass (PassRow, PassType (..), toPass, prId, prRemainingClasses)
import Types.User (User (..), UserRow, Role (..), toUser, urId, urPasswordHash, urVerified)
import Views.Admin (adminEventList, adminEditEvent)
import Views.Auth (loginPage, registerPage, registerSuccessPage, verifyEmailPage, myEventsPage, passesPage)
import Views.Checkout
import Views.Event (homePage, allEventsPage, eventDetailPage, aboutPage, yogaPage, possibilityManagementPage)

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

-- | The full effect stack for the application.
-- Interpretations are composed in 'runApp' below.
type AppEffects = '[Database, PasswordHash, PassCode, EmailEffects, Session, Embed IO]

-- | No-op email interpreter (used when email config is not available).
runEmailNoOp :: Sem (EmailEffects ': r) a -> Sem r a
runEmailNoOp = interpret $ \case
  SendEmail _ _ _ -> return ()

-- | Email interpreter using Scaleway (requires Embed IO).
interpretEmailToScaleway :: ScalewayEmailConfig -> Member (Embed IO) r => Sem (EmailEffects ': r) a -> Sem r a
interpretEmailToScaleway config = interpret $ \case
  SendEmail to subject body -> do
    embed $ sendEmailViaScalewayAPI config to subject body
    return ()

-- | Run an AppEffects computation in IO.
-- Composes all interpreters: each eliminates the head effect from the row.
-- Order: Database -> PasswordHash -> PassCode -> Email -> Session -> Embed IO -> IO
runApp :: Maybe ScalewayEmailConfig -> Sem AppEffects a -> IO a
runApp mEmailConfig =
  runM . runSession . runEmail . runPassCode . runPasswordHash . runDatabasePostgres
  where
    runEmail = case mEmailConfig of
      Just config -> interpretEmailToScaleway config
      Nothing     -> runEmailNoOp

-- | Get Scaleway email config from environment variables (for main).
getEmailConfigIO :: IO (Maybe ScalewayEmailConfig)
getEmailConfigIO = do
  apiToken <- lookupEnv "SCALEWAY_EMAIL_API_TOKEN"
  fromEmail <- lookupEnv "SCALEWAY_EMAIL_FROM"
  fromName <- lookupEnv "SCALEWAY_EMAIL_FROM_NAME"
  let endpoint = "https://api.scaleway.com/transactional-email/v1alpha1/emails"
  case (apiToken, fromEmail, fromName) of
    (Just token, Just email, Just name) ->
      return $ Just $ ScalewayEmailConfig
        { secApiToken = T.pack token
        , secFromEmail = T.pack email
        , secFromName = T.pack name
        , secApiEndpoint = T.pack endpoint
        }
    _ -> return Nothing

-- | Get Scaleway email config from environment variables.
getEmailConfig :: ActionM (Maybe ScalewayEmailConfig)
getEmailConfig = liftIO getEmailConfigIO

-- | Send an email directly (ActionM version, for routes not yet converted).
sendEmailDirect :: Text -> Text -> Html () -> ActionM ()
sendEmailDirect to subject bodyHtml = do
  mConfig <- getEmailConfig
  case mConfig of
    Nothing -> return ()
    Just config -> do
      let bodyText = TL.toStrict (renderText bodyHtml)
      liftIO $ sendEmailViaScalewayAPI config to subject bodyText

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

-- Fetch a PassRow by ID.
getPassById :: Connection -> Int -> IO (Maybe PassRow)
getPassById conn passId = do
  rows <- PG.query conn "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE id = ?" (Only passId) :: IO [PassRow]
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

app :: Maybe ScalewayEmailConfig -> ScottyM ()
app mEmailConfig = do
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
        html $ renderText $ div_ [class_ "text-red-800"] "Invalid email or password"
      Just userRow -> do
        valid <- liftIO $ vp password (urPasswordHash userRow)
        if not valid
          then do
            html $ renderText $ div_ [class_ "text-red-800"] "Invalid email or password"
          else if not (urVerified userRow)
            then do
              vToken <- liftIO SessionDirect.generateToken
              liftIO $ withDb $ \conn -> createEmailVerification conn (urId userRow) vToken
              let verifyUrl = "/verify/" <> vToken
              html $ renderText $ div_ [class_ "text-amber-800"] $
                "Please verify your email first. " <>
                span_ [] "Click here to resend verification: " <>
                a_ [href_ verifyUrl, class_ "underline font-mono text-xs"] (toHtml verifyUrl)
            else do
              token <- liftIO SessionDirect.generateToken
              expiresAt <- liftIO SessionDirect.computeExpiry
              liftIO $ withDb $ \conn -> createSession conn token (urId userRow) expiresAt
              setSessionCookie token
              setHeader "HX-Redirect" "/"
              html ""
  get "/register" $ do
    mUser <- getCurrentUser
    page (registerPage mUser)
  post "/register" $ do
    email <- formParam "email"
    password <- formParam "password"
    result <- liftIO $ runApp mEmailConfig $ do
      mExisting <- DBE.findUserByEmail email
      case mExisting of
        Just _ -> return $ Left ("Email already registered." :: Text)
        Nothing -> do
          hash <- hashPassword password
          userId <- DBE.createUser email hash Attendee
          vToken <- generateToken
          DBE.createEmailVerification userId vToken
          return $ Right (userId, vToken)
    case result of
      Left err -> html $ renderText $ div_ [class_ "p-4"] $
        div_ [class_ "text-red-800"] (toHtml (err :: Text))
        >> a_ [href_ "/login", class_ "underline"] "Go to login"
      Right (userId, vToken) -> do
        let verifyUrl = "/verify/" <> vToken
        -- Send verification email via Email effect
        _ <- liftIO $ runApp mEmailConfig $ sendEmail email "Verify your email"
          (TL.toStrict (renderText (renderVerificationEmail verifyUrl)))
        page (registerSuccessPage verifyUrl)
  get "/verify/:token" $ do
    vToken <- pathParam "token"
    result <- liftIO $ withDb $ \conn -> do
      mVerif <- getVerificationByToken conn (T.pack vToken)
      case mVerif of
        Nothing -> return Nothing
        Just (_, userId) -> do
          markUserVerified conn userId
          mUser <- getUserById conn userId
          return (fmap usrEmail (fmap toUser mUser))
    case result of
      Just userEmail -> do
        -- Send welcome email
        sendEmailDirect userEmail "Welcome to Next Culture Now!" (renderWelcomeEmail userEmail)
        page (verifyEmailPage True)
      Nothing -> page (verifyEmailPage False)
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
            liftIO $ withDb $ \conn -> usePass conn passId
            _ <- liftIO $ withDb $ \conn -> createOrder conn (Just (usrId user)) (Just passId) evtId
            mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just row -> do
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
                setHeader "HX-Redirect" (TL.fromStrict ("/checkout/confirmation/" <> T.pack (show evtId) <> "/" <> T.pack (show (prId passRow))))
                html ""

  get "/checkout/confirmation/:eventId/:passId" $ do
    mUser <- getCurrentUser
    eventId <- pathParam "eventId"
    passId <- pathParam "passId"
    case (readMaybe eventId :: Maybe Int, readMaybe passId :: Maybe Int) of
      (Just evtId, Just pId) -> do
        mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
        mPass <- liftIO $ withDb $ \conn -> getPassById conn pId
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
            let event = toEvent row
            -- Send order confirmation email if logged in
            case mUser of
              Just user ->
                sendEmailDirect (usrEmail user) "Order Confirmation"
                  (renderOrderConfirmationEmail event Nothing)
              Nothing -> return ()
            clearCookie "checkout_event"
            clearCookie "checkout_action"
            clearCookie "checkout_guest"
            page (checkoutConfirmationPage mUser event Nothing)
      (Just "buy_pass", Just evtId) -> do
        let passType = maybe Pass5 passTypeFromText mPassType
            classes = passTypeClasses passType
        if isGuest
          then do
            code <- liftIO PassCodeDirect.generatePassCode
            passId <- liftIO $ withDb $ \conn -> createPass conn Nothing (Just code) passType classes classes
            _ <- liftIO $ withDb $ \conn -> createOrder conn Nothing (Just passId) evtId
            liftIO $ withDb $ \conn -> usePass conn passId
            mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just row -> do
                passRow <- liftIO $ withDb $ \conn -> getPassById conn passId
                clearCookie "checkout_event"
                clearCookie "checkout_action"
                clearCookie "checkout_pass_type"
                clearCookie "checkout_guest"
                page (checkoutConfirmationPage Nothing (toEvent row) (fmap toPass passRow))
          else do
            passId <- liftIO $ withDb $ \conn -> createPass conn (fmap usrId mUser) Nothing passType classes classes
            _ <- liftIO $ withDb $ \conn -> createOrder conn (fmap usrId mUser) (Just passId) evtId
            liftIO $ withDb $ \conn -> usePass conn passId
            mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just row -> do
                passRow <- liftIO $ withDb $ \conn -> getPassById conn passId
                let event = toEvent row
                    mPass = fmap toPass passRow
                -- Send pass purchase and order confirmation emails
                case (mUser, mPass) of
                  (Just user, Just pass') -> do
                    sendEmailDirect (usrEmail user) "Your Class Pass"
                      (renderPassPurchasedEmail pass')
                    sendEmailDirect (usrEmail user) "Order Confirmation"
                      (renderOrderConfirmationEmail event (Just pass'))
                  _ -> return ()
                clearCookie "checkout_event"
                clearCookie "checkout_action"
                clearCookie "checkout_pass_type"
                page (checkoutConfirmationPage mUser event mPass)
      _ -> redirect "/events"

  -- ========== Authenticated user pages ==========
  get "/my-events" $ do
    mUser <- getCurrentUser
    case mUser of
      Nothing -> status status401 >> text "Please log in"
      Just user -> do
        orders <- liftIO $ withDb $ \conn -> getUserOrders conn (usrId user)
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
