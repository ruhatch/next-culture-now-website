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
import Database (SessionRow(..), OrderRow(..))
import Lucid (Html, renderText, div_, span_, a_, class_, href_, toHtml)
import Network.HTTP.Types (status400, status401, status404)
import Text.Read (readMaybe)
import Web.Scotty

import Auth.Password.Effects (PasswordHash, hashPassword, verifyPassword)
import Auth.Password.Interpreter (runPasswordHash)
import Auth.Session (getCookie, setCookie, clearCookie, setSessionCookie, clearSessionCookie)
import Auth.Session.Effects (Session, generateToken, computeExpiry)
import Auth.Session.Interpreter (runSession)
import Database.Effects (Database)
import Database.Effects qualified as DBE
import Database.Postgres (runDatabasePostgres)
import Email.Effects (EmailEffects(..), sendEmail)
import Email.Scaleway (ScalewayEmailConfig(..), sendEmailViaScalewayAPI)
import Email.Templates
import PassCode.Effects (PassCode, generatePassCode)
import PassCode.Interpreter (runPassCode)
import Polysemy
import Polysemy.Embed (Embed)
import System.Environment (lookupEnv)

import Types.Event (toEvent)
import Types.Pass (Pass(..), PassType (..), toPass)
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
type AppEffects = '[Database, PasswordHash, PassCode, EmailEffects, Session, Embed IO]

-- | No-op email interpreter.
runEmailNoOp :: Sem (EmailEffects ': r) a -> Sem r a
runEmailNoOp = interpret $ \case
  SendEmail _ _ _ -> return ()

-- | Email interpreter using Scaleway.
interpretEmailToScaleway :: ScalewayEmailConfig -> Member (Embed IO) r => Sem (EmailEffects ': r) a -> Sem r a
interpretEmailToScaleway config = interpret $ \case
  SendEmail to subject body -> do
    embed $ sendEmailViaScalewayAPI config to subject body
    return ()

-- | Run an AppEffects computation in IO.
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

app :: Maybe ScalewayEmailConfig -> ScottyM ()
app mEmailConfig = do
  let runEffects = liftIO . runApp mEmailConfig

  -- Get current user: read session cookie (ActionM) + lookup via Database effect
  let getCurrentUserEff = do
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
                runEffects $ do
                  mSession <- DBE.findSession token
                  case mSession of
                    Nothing -> return Nothing
                    Just session ->
                      DBE.findUserById (srUserId session)

  -- ========== Public routes ==========
  get "/" $ do
    mUser <- getCurrentUserEff
    evs <- runEffects DBE.getAllEvents
    page (homePage mUser evs)
  get "/events" $ do
    mUser <- getCurrentUserEff
    evs <- runEffects DBE.getAllEvents
    page (allEventsPage mUser evs)
  get "/events/:id" $ do
    mUser <- getCurrentUserEff
    eventId <- pathParam "id"
    case readMaybe eventId :: Maybe Int of
      Nothing -> status status400 >> text "Invalid event ID"
      Just evtId -> do
        mEvent <- runEffects $ DBE.getEventById evtId
        case mEvent of
          Nothing -> status status404 >> text "Event not found"
          Just event -> page (eventDetailPage mUser event)
  get "/about" $ do
    mUser <- getCurrentUserEff
    page (aboutPage mUser)
  get "/yoga" $ do
    mUser <- getCurrentUserEff
    evs <- runEffects $ DBE.getEventsByCategory "yoga"
    page (yogaPage mUser evs)
  get "/possibility-management" $ do
    mUser <- getCurrentUserEff
    evs <- runEffects $ DBE.getEventsByCategory "possibility-management"
    page (possibilityManagementPage mUser evs)
  get "/healthz" $ text "ok"

  -- ========== Auth routes ==========
  get "/login" $ do
    mUser <- getCurrentUserEff
    page (loginPage mUser)
  post "/login" $ do
    email <- formParam "email"
    password <- formParam "password"
    result <- runEffects $ do
      mUserRow <- DBE.findUserByEmailForAuth email
      case mUserRow of
        Nothing -> return $ Left ("Invalid email or password" :: Text)
        Just userRow -> do
          valid <- verifyPassword password (urPasswordHash userRow)
          if not valid
            then return $ Left ("Invalid email or password" :: Text)
            else if not (urVerified userRow)
              then do
                vToken <- generateToken
                DBE.createEmailVerification (urId userRow) vToken
                return $ Right (Left vToken)
              else do
                token <- generateToken
                expiresAt <- computeExpiry
                DBE.createSession token (urId userRow) expiresAt
                return $ Right (Right token)
    case result of
      Left err -> html $ renderText $ div_ [class_ "text-red-800"] (toHtml (err :: Text))
      Right (Left vToken) -> do
        let verifyUrl = "/verify/" <> vToken
        html $ renderText $ div_ [class_ "text-amber-800"] $
          "Please verify your email first. " <>
          span_ [] "Click here to resend verification: " <>
          a_ [href_ verifyUrl, class_ "underline font-mono text-xs"] (toHtml verifyUrl)
      Right (Right token) -> do
        setSessionCookie token
        setHeader "HX-Redirect" "/"
        html ""
  get "/register" $ do
    mUser <- getCurrentUserEff
    page (registerPage mUser)
  post "/register" $ do
    email <- formParam "email"
    password <- formParam "password"
    result <- runEffects $ do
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
        _ <- runEffects $ sendEmail email "Verify your email"
          (TL.toStrict (renderText (renderVerificationEmail verifyUrl)))
        page (registerSuccessPage verifyUrl)
  get "/verify/:token" $ do
    vToken <- pathParam "token"
    result <- runEffects $ do
      mVerif <- DBE.findVerificationByToken (T.pack vToken)
      case mVerif of
        Nothing -> return Nothing
        Just (_, userId) -> do
          DBE.markUserVerified userId
          mUser <- DBE.findUserById userId
          return (fmap usrEmail mUser)
    case result of
      Just userEmail -> do
        _ <- runEffects $ sendEmail userEmail "Welcome to Next Culture Now!"
          (TL.toStrict (renderText (renderWelcomeEmail userEmail)))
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
            _ <- runEffects $ DBE.deleteSession token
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
    mUser <- getCurrentUserEff
    mEventId <- getCheckoutEvent
    case mEventId of
      Nothing -> redirect "/events"
      Just evtId -> do
        mEvent <- runEffects $ DBE.getEventById evtId
        case mEvent of
          Nothing -> redirect "/events"
          Just event -> do
            case mUser of
              Nothing -> page (checkoutGuestPage event)
              Just user -> do
                userPasses <- runEffects $ DBE.getUserPasses (usrId user)
                page (checkoutChoicePage (Just user) event userPasses)

  -- ========== Checkout: logged-in user flows ==========
  get "/checkout/single/:eventId" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> redirect "/login"
      Just user -> do
        eventId <- pathParam "eventId"
        case readMaybe eventId :: Maybe Int of
          Nothing -> redirect "/events"
          Just evtId -> do
            mEvent <- runEffects $ DBE.getEventById evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just event -> do
                setCookie "checkout_action" "single"
                setCookie "checkout_event" (T.pack (show evtId))
                page (checkoutPaymentPage (Just user) event "Single event booking")

  get "/checkout/use-pass/:eventId" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> redirect "/login"
      Just user -> do
        eventId <- pathParam "eventId"
        case readMaybe eventId :: Maybe Int of
          Nothing -> redirect "/events"
          Just evtId -> do
            mEvent <- runEffects $ DBE.getEventById evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just event -> do
                userPasses <- runEffects $ DBE.getUserPasses (usrId user)
                page (checkoutUsePassPage (Just user) event userPasses)

  post "/checkout/use-pass/:eventId/confirm" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> redirect "/login"
      Just user -> do
        eventId <- pathParam "eventId"
        passIdStr <- formParam "pass_id"
        case (readMaybe eventId :: Maybe Int, readMaybe passIdStr :: Maybe Int) of
          (Just evtId, Just passId) -> do
            result <- runEffects $ do
              DBE.usePass passId
              _ <- DBE.createOrder (Just (usrId user)) (Just passId) evtId
              mEvent <- DBE.getEventById evtId
              case mEvent of
                Nothing -> return Nothing
                Just event -> do
                  userPasses <- DBE.getUserPasses (usrId user)
                  let mPass = case filter ((== passId) . psId) userPasses of
                        [] -> Nothing
                        (p : _) -> Just p
                  return (Just (event, mPass))
            case result of
              Nothing -> redirect "/events"
              Just (event, mPass) -> do
                clearCookie "checkout_event"
                page (checkoutConfirmationPage (Just user) event mPass)
          _ -> redirect "/events"

  get "/checkout/buy-pass/:eventId" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> redirect "/login"
      Just user -> do
        eventId <- pathParam "eventId"
        case readMaybe eventId :: Maybe Int of
          Nothing -> redirect "/events"
          Just evtId -> do
            mEvent <- runEffects $ DBE.getEventById evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just event -> page (checkoutBuyPassPage (Just user) event)

  get "/checkout/buy-pass/:eventId/:ptype" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> redirect "/login"
      Just user -> do
        eventId <- pathParam "eventId"
        ptype <- pathParam "ptype"
        case readMaybe eventId :: Maybe Int of
          Nothing -> redirect "/events"
          Just evtId -> do
            mEvent <- runEffects $ DBE.getEventById evtId
            case mEvent of
              Nothing -> redirect "/events"
              Just event -> do
                let passType = passTypeFromText (T.pack ptype)
                setCookie "checkout_action" "buy_pass"
                setCookie "checkout_event" (T.pack (show evtId))
                setCookie "checkout_pass_type" (T.pack ptype)
                page (checkoutPaymentPage (Just user) event (passTypeName passType <> " - " <> passTypePrice passType))

  -- ========== Checkout: guest flows ==========
  get "/checkout/guest/single/:eventId" $ do
    eventId <- pathParam "eventId"
    case readMaybe eventId :: Maybe Int of
      Nothing -> redirect "/events"
      Just evtId -> do
        mEvent <- runEffects $ DBE.getEventById evtId
        case mEvent of
          Nothing -> redirect "/events"
          Just event -> do
            setCookie "checkout_action" "single"
            setCookie "checkout_event" (T.pack (show evtId))
            setCookie "checkout_guest" "true"
            page (checkoutPaymentPage Nothing event "Single event booking (guest)")

  get "/checkout/guest/use-pass/:eventId" $ do
    eventId <- pathParam "eventId"
    case readMaybe eventId :: Maybe Int of
      Nothing -> redirect "/events"
      Just evtId -> do
        mEvent <- runEffects $ DBE.getEventById evtId
        case mEvent of
          Nothing -> redirect "/events"
          Just event -> page (checkoutGuestUsePassPage event)

  post "/checkout/guest/use-pass/:eventId/confirm" $ do
    eventId <- pathParam "eventId"
    passCode <- formParam "pass_code"
    case readMaybe eventId :: Maybe Int of
      Nothing -> redirect "/events"
      Just evtId -> do
        mPass <- runEffects $ DBE.findPassByCode passCode
        case mPass of
          Nothing -> do
            html $ renderText $ div_ [class_ "text-red-800"] "Invalid pass code. Please check and try again."
          Just pass' -> do
            if psRemainingClasses pass' <= 0
              then do
                html $ renderText $ div_ [class_ "text-red-800"] "This pass has no classes remaining"
              else do
                _ <- runEffects $ do
                  DBE.usePass (psId pass')
                  DBE.createOrder Nothing (Just (psId pass')) evtId
                clearCookie "checkout_event"
                clearCookie "checkout_guest"
                setHeader "HX-Redirect" (TL.fromStrict ("/checkout/confirmation/" <> T.pack (show evtId) <> "/" <> T.pack (show (psId pass'))))
                html ""

  get "/checkout/confirmation/:eventId/:passId" $ do
    mUser <- getCurrentUserEff
    eventId <- pathParam "eventId"
    passId <- pathParam "passId"
    case (readMaybe eventId :: Maybe Int, readMaybe passId :: Maybe Int) of
      (Just evtId, Just pId) -> do
        result <- runEffects $ do
          mEvent <- DBE.getEventById evtId
          mPass <- DBE.findPassById pId
          return (mEvent, mPass)
        case result of
          (Just event, Just pass') -> page (checkoutConfirmationPage mUser event (Just pass'))
          _ -> redirect "/events"
      _ -> redirect "/events"

  get "/checkout/guest/buy-pass/:eventId" $ do
    eventId <- pathParam "eventId"
    case readMaybe eventId :: Maybe Int of
      Nothing -> redirect "/events"
      Just evtId -> do
        mEvent <- runEffects $ DBE.getEventById evtId
        case mEvent of
          Nothing -> redirect "/events"
          Just event -> page (checkoutBuyPassPage Nothing event)

  get "/checkout/guest/buy-pass/:eventId/:ptype" $ do
    eventId <- pathParam "eventId"
    ptype <- pathParam "ptype"
    case readMaybe eventId :: Maybe Int of
      Nothing -> redirect "/events"
      Just evtId -> do
        mEvent <- runEffects $ DBE.getEventById evtId
        case mEvent of
          Nothing -> redirect "/events"
          Just event -> do
            let passType = passTypeFromText (T.pack ptype)
            setCookie "checkout_action" "buy_pass"
            setCookie "checkout_event" (T.pack (show evtId))
            setCookie "checkout_pass_type" (T.pack ptype)
            setCookie "checkout_guest" "true"
            page (checkoutPaymentPage Nothing event (passTypeName passType <> " - " <> passTypePrice passType <> " (guest)"))

  -- ========== Payment (fake/stripe placeholder) ==========
  post "/checkout/pay" $ do
    mUser <- getCurrentUserEff
    mGuest <- getCookie "checkout_guest"
    mAction <- getCookie "checkout_action"
    mEventId <- getCheckoutEvent
    mPassType <- getCookie "checkout_pass_type"
    let isGuest = mGuest == Just "true"
    case (mAction, mEventId) of
      (Just "single", Just evtId) -> do
        result <- runEffects $ do
          _ <- DBE.createOrder (if isGuest then Nothing else fmap usrId mUser) Nothing evtId
          DBE.getEventById evtId
        case result of
          Nothing -> redirect "/events"
          Just event -> do
            case mUser of
              Just user -> do
                _ <- runEffects $ sendEmail (usrEmail user) "Order Confirmation"
                  (TL.toStrict (renderText (renderOrderConfirmationEmail event Nothing)))
                return ()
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
            result <- runEffects $ do
              code <- generatePassCode
              passId <- DBE.createPass Nothing (Just code) passType classes classes
              _ <- DBE.createOrder Nothing (Just passId) evtId
              DBE.usePass passId
              mEvent <- DBE.getEventById evtId
              mPass <- DBE.findPassById passId
              return (mEvent, mPass)
            case result of
              (Nothing, _) -> redirect "/events"
              (Just event, mPass) -> do
                clearCookie "checkout_event"
                clearCookie "checkout_action"
                clearCookie "checkout_pass_type"
                clearCookie "checkout_guest"
                page (checkoutConfirmationPage Nothing event mPass)
          else do
            result <- runEffects $ do
              passId <- DBE.createPass (fmap usrId mUser) Nothing passType classes classes
              _ <- DBE.createOrder (fmap usrId mUser) (Just passId) evtId
              DBE.usePass passId
              mEvent <- DBE.getEventById evtId
              mPass <- DBE.findPassById passId
              return (mEvent, mPass)
            case result of
              (Nothing, _) -> redirect "/events"
              (Just event, mPass) -> do
                -- Send pass purchase and order confirmation emails
                case (mUser, mPass) of
                  (Just user, Just pass') -> do
                    _ <- runEffects $ sendEmail (usrEmail user) "Your Class Pass"
                      (TL.toStrict (renderText (renderPassPurchasedEmail pass')))
                    _ <- runEffects $ sendEmail (usrEmail user) "Order Confirmation"
                      (TL.toStrict (renderText (renderOrderConfirmationEmail event (Just pass'))))
                    return ()
                  _ -> return ()
                clearCookie "checkout_event"
                clearCookie "checkout_action"
                clearCookie "checkout_pass_type"
                page (checkoutConfirmationPage mUser event mPass)
      _ -> redirect "/events"

  -- ========== Authenticated user pages ==========
  get "/my-events" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> status status401 >> text "Please log in"
      Just user -> do
        result <- runEffects $ do
          orders <- DBE.getUserOrders (usrId user)
          eventRows <- mapM (\o -> DBE.getEventById (orEventId o)) orders
          return [e | Just e <- eventRows]
        page (myEventsPage (Just user) result)
  get "/passes" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> status status401 >> text "Please log in"
      Just user -> do
        userPasses <- runEffects $ DBE.getUserPasses (usrId user)
        page (passesPage (Just user) userPasses)

  -- ========== Admin routes ==========
  get "/admin" $ do
    mUser <- getCurrentUserEff
    case mUser of
      Nothing -> status status401 >> text "Please log in"
      Just user ->
        if usrRole user /= Admin
          then status status401 >> text "Admin access required"
          else do
            evs <- runEffects DBE.getAllEvents
            page (adminEventList (Just user) evs)
  get "/admin/events/:id" $ do
    mUser <- getCurrentUserEff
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
                mEvent <- runEffects $ DBE.getEventById evtId
                case mEvent of
                  Nothing -> status status404 >> text "Event not found"
                  Just event -> page (adminEditEvent (Just user) event)
  post "/admin/events/:id" $ do
    mUser <- getCurrentUserEff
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
                _ <- runEffects $ DBE.updateEvent evtId title date place category
                html $ renderText $ div_ [class_ "flex items-center gap-2"] $ do
                  span_ [class_ "text-emerald-600 font-bold"] "✓"
                  span_ [] "Event updated successfully!"

  -- ========== Static assets ==========
  get "/assets/htmx.js" $ asset "text/javascript; charset=utf-8" htmxJs
  get "/assets/hyperscript.js" $ asset "text/javascript; charset=utf-8" hyperscriptJs
  get "/assets/app.css" $ asset "text/css; charset=utf-8" appCss
