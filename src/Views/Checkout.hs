module Views.Checkout
  ( checkoutChoicePage
  , checkoutGuestPage
  , checkoutUsePassPage
  , checkoutGuestUsePassPage
  , checkoutBuyPassPage
  , checkoutPaymentPage
  , checkoutConfirmationPage
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Types.Event (Event (..))
import Types.Pass (Pass (..), PassType (..))
import Types.User (User)
import Views.Layout
import Lucid

-- Checkout: choice page for logged-in users
checkoutChoicePage :: Maybe User -> Event -> [Pass] -> Html ()
checkoutChoicePage mUser event userPasses = layout "Checkout" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Checkout"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
    div_ [class_ "text-sm text-stone-600"] $
      toHtml (evDate event <> " - " <> evPlace event)
  div_ [class_ "mt-6 space-y-4"] $ do
    a_
      [ href_ ("/checkout/single/" <> T.pack (show (evId event)))
      , class_ "block p-4 rounded-lg border border-stone-200 bg-white hover:bg-stone-50"
      ] $ do
      div_ [class_ "font-medium"] "Book single event"
      div_ [class_ "text-sm text-stone-600"] "Pay per class. No pass needed."
    if null userPasses
      then
        div_ [class_ "p-4 rounded-lg border border-stone-200 bg-stone-50 opacity-50"] $ do
          div_ [class_ "font-medium"] "Use a class pass"
          div_ [class_ "text-sm text-stone-600"] "You don't have any active passes."
      else
        a_
          [ href_ ("/checkout/use-pass/" <> T.pack (show (evId event)))
          , class_ "block p-4 rounded-lg border border-stone-200 bg-white hover:bg-stone-50"
          ] $ do
          div_ [class_ "font-medium"] "Use a class pass"
          div_ [class_ "text-sm text-stone-600"] $
            toHtml ("You have " <> T.pack (show (length userPasses)) <> " active pass(es).")
    a_
      [ href_ ("/checkout/buy-pass/" <> T.pack (show (evId event)))
      , class_ "block p-4 rounded-lg border border-stone-200 bg-white hover:bg-stone-50"
      ] $ do
      div_ [class_ "font-medium"] "Purchase a class pass"
      div_ [class_ "text-sm text-stone-600"] "Buy a 5-class or 10-class pack."

-- Checkout: guest options (not logged in)
checkoutGuestPage :: Event -> Html ()
checkoutGuestPage event = layout "Checkout" Nothing $ do
  h1_ [class_ "text-3xl font-semibold"] "Checkout"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
    div_ [class_ "text-sm text-stone-600"] $
      toHtml (evDate event <> " - " <> evPlace event)
  div_ [class_ "mt-6 space-y-4"] $ do
    div_ [class_ "p-4 rounded-lg border border-emerald-200 bg-emerald-50"] $ do
      div_ [class_ "font-medium text-emerald-900"] "Have an account?"
      div_ [class_ "text-sm text-emerald-700 mt-1"] "Log in to use your passes or book faster."
      div_ [class_ "mt-3 flex gap-2"] $ do
        a_ [href_ "/login", class_ "rounded bg-emerald-700 px-4 py-2 text-white text-sm hover:bg-emerald-800"] "Log In"
        a_ [href_ "/register", class_ "rounded border border-emerald-700 px-4 py-2 text-emerald-700 text-sm hover:bg-emerald-100"] "Register"
    div_ [class_ "p-4 rounded-lg border border-stone-200 bg-white"] $ do
      div_ [class_ "font-medium"] "Continue as guest"
      div_ [class_ "text-sm text-stone-600 mt-1"] "No account needed. You'll get a pass code for future bookings."
      div_ [class_ "mt-3 space-y-2"] $ do
        a_
          [ href_ ("/checkout/guest/single/" <> T.pack (show (evId event)))
          , class_ "block p-3 rounded border border-stone-200 hover:bg-stone-50 text-sm"
          ] "Book single event"
        a_
          [ href_ ("/checkout/guest/use-pass/" <> T.pack (show (evId event)))
          , class_ "block p-3 rounded border border-stone-200 hover:bg-stone-50 text-sm"
          ] "Use existing pass code"
        a_
          [ href_ ("/checkout/guest/buy-pass/" <> T.pack (show (evId event)))
          , class_ "block p-3 rounded border border-stone-200 hover:bg-stone-50 text-sm"
          ] "Buy a new class pass"

-- Checkout: use an existing pass (logged-in users select from their passes)
checkoutUsePassPage :: Maybe User -> Event -> [Pass] -> Html ()
checkoutUsePassPage mUser event userPasses = layout "Use Pass" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Use a Class Pass"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
  div_ [class_ "mt-6 space-y-3"] $ do
    if null userPasses
      then p_ [class_ "text-stone-600"] "You have no active passes."
      else mapM_ passOption userPasses
  where
    passOption :: Pass -> Html ()
    passOption p = form_
      [ method_ "post"
      , action_ ("/checkout/use-pass/" <> T.pack (show (evId event)) <> "/confirm")
      , class_ "p-4 rounded-lg border border-stone-200 bg-white"
      ] $ do
      input_ [type_ "hidden", name_ "pass_id", value_ (T.pack (show (psId p)))]
      div_ [class_ "flex items-center justify-between"] $ do
        div_ $ do
          div_ [class_ "font-medium"] $
            toHtml (case psPassType p of
              Pass5  -> ("5-Class Pack" :: Text)
              Pass10 -> ("10-Class Pack" :: Text))
          div_ [class_ "text-sm text-stone-600"] $
            toHtml (T.pack (show (psRemainingClasses p)) <> " of " <> T.pack (show (psTotalClasses p)) <> " classes remaining")
        button_ [type_ "submit", class_ "rounded bg-emerald-700 px-4 py-2 text-white text-sm hover:bg-emerald-800"] "Use This Pass"

-- Checkout: guest enters a pass code
checkoutGuestUsePassPage :: Event -> Html ()
checkoutGuestUsePassPage event = layout "Use Pass Code" Nothing $ do
  h1_ [class_ "text-3xl font-semibold"] "Use Pass Code"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
  errorDiv
  form_
    [ hxPost_ ("/checkout/guest/use-pass/" <> T.pack (show (evId event)) <> "/confirm")
    , hxTarget_ "#error-message"
    , hxSwap_ "innerHTML"
    , hxDisabledElt_ "find input, button"
    , class_ "mt-6 space-y-4"
    ] $ do
    div_ $ do
      label_ [for_ "pass_code", class_ "block text-sm font-medium"] "Pass Code"
      input_
        [ type_ "text"
        , id_ "pass_code"
        , name_ "pass_code"
        , required_ ""
        , placeholder_ "Enter your pass code"
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2 font-mono"
        ]
    div_ $
      button_ [type_ "submit", class_ "rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800 flex items-center gap-2"] $ do
        spinner
        span_ [] "Use Pass"

-- Checkout: buy a new pass (choose type)
checkoutBuyPassPage :: Maybe User -> Event -> Html ()
checkoutBuyPassPage mUser event = layout "Buy Pass" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Purchase a Class Pass"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
  div_ [class_ "mt-6 grid gap-4 sm:grid-cols-2"] $ do
    let basePath = case mUser of
          Nothing -> "/checkout/guest/buy-pass/"
          Just _  -> "/checkout/buy-pass/"
        eventIdStr = T.pack (show (evId event))
    passCard "5-Class Pack" "£50" (basePath <> eventIdStr <> "/5")
    passCard "10-Class Pack" "£90" (basePath <> eventIdStr <> "/10")
  where
    passCard :: Text -> Text -> Text -> Html ()
    passCard name price url = a_
      [ href_ url
      , class_ "block p-6 rounded-lg border-2 border-stone-200 bg-white hover:border-emerald-500 hover:bg-emerald-50 transition-colors"
      ] $ do
      div_ [class_ "text-xl font-semibold"] (toHtml name)
      div_ [class_ "mt-2 text-2xl font-bold text-emerald-700"] (toHtml price)
      div_ [class_ "mt-2 text-sm text-stone-600"] "per pack"

-- Checkout: payment placeholder page
checkoutPaymentPage :: Maybe User -> Event -> Text -> Html ()
checkoutPaymentPage mUser event description = layout "Payment" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Payment"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
    div_ [class_ "text-sm text-stone-600 mt-1"] (toHtml description)
  div_ [class_ "mt-6 p-6 rounded-lg border border-stone-200 bg-white text-center"] $ do
    p_ [class_ "text-stone-600"] "Stripe integration coming soon."
    p_ [class_ "text-sm text-stone-500 mt-2"] "This is a test payment — it always succeeds."
    form_ [method_ "post", action_ "/checkout/pay", class_ "mt-4"] $
      button_ [type_ "submit", class_ "rounded bg-emerald-700 px-6 py-3 text-white hover:bg-emerald-800 text-lg"] "Pay Now (Test)"

-- Checkout: confirmation page after successful payment
checkoutConfirmationPage :: Maybe User -> Event -> Maybe Pass -> Html ()
checkoutConfirmationPage mUser event mPass = layout "Confirmation" mUser $ do
  div_ [class_ "text-center"] $ do
    div_ [class_ "text-5xl mb-4"] "✓"
    h1_ [class_ "text-3xl font-semibold text-emerald-700"] "Payment Successful!"
    p_ [class_ "mt-2 text-stone-600"] $
      "You're booked for " <> toHtml (evTitle event)
  case mPass of
    Nothing ->
      div_ [class_ "mt-6 p-4 rounded-lg bg-stone-100 text-center"] $
        p_ [class_ "text-stone-600"] "Single event booking confirmed."
    Just pass' ->
      div_ [class_ "mt-6 p-6 rounded-lg border border-emerald-200 bg-emerald-50"] $ do
        h2_ [class_ "text-lg font-semibold text-emerald-900"] "Your Class Pass"
        div_ [class_ "mt-2 text-emerald-800"] $
          toHtml (case psPassType pass' of
            Pass5  -> ("5-Class Pack" :: Text)
            Pass10 -> ("10-Class Pack" :: Text))
        div_ [class_ "mt-2 text-sm text-emerald-700"] $
          toHtml (T.pack (show (psRemainingClasses pass')) <> " classes remaining")
        case psPassCode pass' of
          Nothing -> return ()
          Just code ->
            div_ [class_ "mt-4"] $ do
              p_ [class_ "text-sm font-medium text-emerald-900"] "Your pass code (save this for guest checkout):"
              p_ [class_ "mt-1 font-mono text-lg font-bold text-emerald-900 bg-white p-2 rounded inline-block"] (toHtml code)
  div_ [class_ "mt-6 text-center"] $
    a_ [href_ "/events", class_ "text-emerald-700 hover:underline"] "Back to events"
