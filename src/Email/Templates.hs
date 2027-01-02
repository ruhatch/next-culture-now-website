{-# LANGUAGE OverloadedStrings #-}

-- | Email template rendering for transactional emails.
-- Renders HTML bodies for common email types.
module Email.Templates
  ( renderVerificationEmail
  , renderWelcomeEmail
  , renderOrderConfirmationEmail
  , renderPassPurchasedEmail
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lucid

import Types.Event (Event(..))
import Types.Pass (Pass(..), PassType(..))

-- | Render email verification email with verification link.
renderVerificationEmail :: Text -> Html ()
renderVerificationEmail verifyUrl = do
  h1_ [class_ "text-2xl font-semibold"] "Verify your email"
  p_ [class_ "mt-4"] "Thanks for registering! Please verify your email address by clicking the link below:"
  p_ [class_ "mt-4"] $
    a_ [href_ verifyUrl, class_ "text-emerald-700 underline"] (toHtml verifyUrl)
  p_ [class_ "mt-4 text-sm text-stone-600"] "If you didn't create an account, you can ignore this email."

-- | Render welcome email after successful registration.
renderWelcomeEmail :: Text -> Html ()
renderWelcomeEmail userEmail = do
  h1_ [class_ "text-2xl font-semibold"] "Welcome to Next Culture Now!"
  p_ [class_ "mt-4"] $
    "Your account for " <> toHtml userEmail <> " has been successfully created and verified."
  p_ [class_ "mt-4"] "You can now log in and start booking events."
  p_ [class_ "mt-4"] $
    a_ [href_ "/login", class_ "text-emerald-700 underline"] "Log in to your account"

-- | Render order confirmation email.
renderOrderConfirmationEmail :: Event -> Maybe Pass -> Html ()
renderOrderConfirmationEmail event mPass = do
  h1_ [class_ "text-2xl font-semibold"] "Order Confirmation"
  p_ [class_ "mt-4"] "Your booking has been confirmed!"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
    div_ [class_ "text-sm text-stone-600 mt-1"] $
      toHtml (evDate event <> " - " <> evPlace event)
  case mPass of
    Nothing ->
      p_ [class_ "mt-4 text-stone-600"] "Single event booking."
    Just pass' -> do
      p_ [class_ "mt-4 text-stone-600"] "You used a class pass for this booking."
      div_ [class_ "mt-2 p-3 rounded bg-emerald-50"] $ do
        div_ [class_ "font-medium text-emerald-900"] $
          toHtml (case psPassType pass' of
            Pass5  -> ("5-Class Pack" :: Text)
            Pass10 -> ("10-Class Pack" :: Text))
        div_ [class_ "text-sm text-emerald-700 mt-1"] $
          toHtml (T.pack (show (psRemainingClasses pass')) <> " classes remaining")
        case psPassCode pass' of
          Nothing -> return ()
          Just code ->
            div_ [class_ "mt-2"] $
              p_ [class_ "font-mono text-sm font-bold text-emerald-900"] (toHtml code)

-- | Render pass purchased email with pass code.
renderPassPurchasedEmail :: Pass -> Html ()
renderPassPurchasedEmail pass' = do
  h1_ [class_ "text-2xl font-semibold"] "Your Class Pass"
  p_ [class_ "mt-4"] "Your pass has been purchased successfully!"
  div_ [class_ "mt-4 p-4 rounded-lg bg-emerald-50 border border-emerald-200"] $ do
    div_ [class_ "font-medium text-emerald-900"] $
      toHtml (case psPassType pass' of
        Pass5  -> ("5-Class Pack" :: Text)
        Pass10 -> ("10-Class Pack" :: Text))
    div_ [class_ "text-sm text-emerald-700 mt-1"] $
      toHtml (T.pack (show (psRemainingClasses pass')) <> " of " <> T.pack (show (psTotalClasses pass')) <> " classes remaining")
    case psPassCode pass' of
      Nothing -> return ()
      Just code ->
        div_ [class_ "mt-3"] $ do
          p_ [class_ "text-sm font-medium text-emerald-900"] "Your pass code (save this for guest checkout):"
          p_ [class_ "mt-1 font-mono text-lg font-bold text-emerald-900 bg-white p-2 rounded inline-block"] (toHtml code)
