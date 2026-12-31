module Views
  ( Event (..)
  , User (..)
  , Pass (..)
  , PassType (..)
  , homePage
  , eventsWidget
  , eventList
  , allEventsPage
  , eventDetailPage
  , aboutPage
  , yogaPage
  , possibilityManagementPage
  , loginPage
  , registerPage
  , registerSuccessPage
  , verifyEmailPage
  , myEventsPage
  , passesPage
  , adminEventList
  , adminEditEvent
  , checkoutChoicePage
  , checkoutGuestPage
  , checkoutUsePassPage
  , checkoutGuestUsePassPage
  , checkoutBuyPassPage
  , checkoutPaymentPage
  , checkoutConfirmationPage
  , spinner
  , errorDiv
  , successToast
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Database (Role(..), PassType(..))
import Lucid
import Lucid.Base (makeAttributes)

data User = User
  { usrId    :: Int
  , usrEmail :: Text
  , usrRole  :: Role
  }

data Pass = Pass
  { psId               :: Int
  , psPassType         :: PassType
  , psTotalClasses     :: Int
  , psRemainingClasses :: Int
  , psPassCode         :: Maybe Text
  }

data Event = Event
  { evId       :: Int
  , evTitle    :: Text
  , evDate     :: Text
  , evPlace    :: Text
  , evCategory :: Text
  }

-- htmx / hyperscript attributes written directly, so no extra dependency.
hxGet_, hxPost_, hxTrigger_, hxSwap_, hs_, hxDisabledElt_, hxTarget_, hxVals_ :: Text -> Attributes
hxGet_        = makeAttributes "hx-get"
hxPost_       = makeAttributes "hx-post"
hxTrigger_    = makeAttributes "hx-trigger"
hxSwap_       = makeAttributes "hx-swap"
hs_           = makeAttributes "_"
hxDisabledElt_ = makeAttributes "hx-disabled-elt"
hxTarget_     = makeAttributes "hx-target"
hxVals_       = makeAttributes "hx-vals"

-- Reusable spinner element (hidden by default, shown via htmx classes)
spinner :: Html ()
spinner = div_
  [ class_ "htmx-indicator inline-block animate-spin rounded-full h-4 w-4 border-2 border-white border-t-transparent"
  , id_ "spinner"
  ] ""

-- Error message container (empty by default, filled via htmx)
errorDiv :: Html ()
errorDiv = div_
  [ id_ "error-message"
  , class_ "mt-4 p-3 rounded bg-red-100 text-red-800 text-sm empty:hidden"
  ] ""

-- Success toast container for growl-style notifications
successToast :: Html ()
successToast = div_
  [ id_ "success-toast"
  , class_ "hidden fixed top-4 right-4 z-50 p-4 rounded-lg bg-emerald-100 text-emerald-800 shadow-lg max-w-sm"
  , hs_ "on load wait 3s then add .hidden to me"
  ] ""

navBar :: Maybe User -> Html ()
navBar mUser = nav_ [class_ "border-b border-stone-200 mb-6"] $
  div_ [class_ "mx-auto max-w-2xl p-4 flex items-center justify-between"] $ do
    a_ [href_ "/", class_ "text-lg font-semibold"] "Next Culture Now"
    ul_ [class_ "flex items-center gap-4 text-sm"] $ do
      li_ $ a_ [href_ "/about", class_ "text-stone-600 hover:text-stone-900"] "About"
      li_ $ a_ [href_ "/yoga", class_ "text-stone-600 hover:text-stone-900"] "Yoga"
      li_ $ a_ [href_ "/possibility-management", class_ "text-stone-600 hover:text-stone-900"] "Possibility Management"
      li_ $ a_ [href_ "/events", class_ "text-stone-600 hover:text-stone-900"] "All Events"
      case mUser of
        Nothing -> do
          li_ $ a_ [href_ "/login", class_ "text-emerald-700 hover:underline"] "Login"
          li_ $ a_ [href_ "/register", class_ "text-emerald-700 hover:underline"] "Register"
        Just user -> do
          li_ $ span_ [class_ "text-stone-500"] (toHtml (usrEmail user))
          li_ $ form_ [hxPost_ "/logout", hxSwap_ "none"] $
            button_ [type_ "submit", class_ "text-emerald-700 hover:underline"] "Logout"

layout :: Text -> Maybe User -> Html () -> Html ()
layout pageTitle mUser content = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    title_ (toHtml pageTitle)
    link_ [rel_ "stylesheet", href_ "/assets/app.css"]
    script_ [src_ "/assets/htmx.js", defer_ ""] ("" :: Text)
    script_ [src_ "/assets/hyperscript.js", defer_ ""] ("" :: Text)
  body_ [class_ "bg-stone-50 text-stone-900 antialiased"] $ do
    navBar mUser
    main_ [class_ "mx-auto max-w-2xl p-6"] content

-- Reusable events widget: clickable cards with hover effect.
-- Used on home, yoga, possibility-management, and all-events pages.
eventsWidget :: [Event] -> Html ()
eventsWidget evs = div_ [class_ "space-y-3"] $
  mapM_ eventCard evs
  where
    eventCard :: Event -> Html ()
    eventCard e = a_
      [ href_ ("/events/" <> T.pack (show (evId e)))
      , class_ "block p-4 rounded-lg border border-stone-200 bg-white hover:bg-stone-100 hover:border-stone-300 transition-colors cursor-pointer"
      ] $ do
      div_ [class_ "font-medium text-stone-900"] (toHtml (evTitle e))
      div_ [class_ "text-sm text-stone-600 mt-1"] $
        toHtml (evDate e <> " - " <> evPlace e)
      div_ [class_ "text-xs text-stone-400 mt-2"] $
        toHtml (evCategory e)

-- Legacy eventList for htmx-loaded fragments (kept for backwards compat)
eventList :: [Event] -> Html ()
eventList = eventsWidget

homePage :: Maybe User -> [Event] -> Html ()
homePage mUser evs = layout "Events" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Next Culture Now"
  p_ [class_ "mt-2 text-stone-600"] "Yoga and transformational spaces"
  button_
    [ class_ "mt-4 rounded bg-emerald-700 px-3 py-1 text-white"
    , hs_ "on click toggle .hidden on #about"
    ]
    "About"
  p_ [id_ "about", class_ "hidden mt-2 text-sm"] "Small, low-carbon, UK/EU hosted."
  div_ [class_ "mt-6"] $
    eventsWidget evs

allEventsPage :: Maybe User -> [Event] -> Html ()
allEventsPage mUser evs = layout "All Events" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "All Events"
  p_ [class_ "mt-2 text-stone-600"] "Browse all upcoming events"
  div_ [class_ "mt-6"] $
    eventsWidget evs

eventDetailPage :: Maybe User -> Event -> Html ()
eventDetailPage mUser e = layout (evTitle e) mUser $ do
  a_ [href_ "/events", class_ "text-sm text-emerald-700 hover:underline"] "← Back to all events"
  div_ [class_ "mt-6 p-6 rounded-lg border border-stone-200 bg-white"] $ do
    h1_ [class_ "text-3xl font-semibold"] (toHtml (evTitle e))
    div_ [class_ "mt-4 space-y-2"] $ do
      p_ [class_ "text-stone-600"] $ do
        span_ [class_ "font-medium"] "Date: "
        toHtml (evDate e)
      p_ [class_ "text-stone-600"] $ do
        span_ [class_ "font-medium"] "Place: "
        toHtml (evPlace e)
      p_ [class_ "text-stone-600"] $ do
        span_ [class_ "font-medium"] "Category: "
        toHtml (evCategory e)
    div_ [class_ "mt-6"] $
      form_ [method_ "post", action_ ("/events/" <> T.pack (show (evId e)) <> "/start-checkout")] $
        button_ [type_ "submit", class_ "rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800"] "Sign Up"

aboutPage :: Maybe User -> Html ()
aboutPage mUser = layout "About" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "About"
  p_ [class_ "mt-4 text-stone-600"] "Next Culture Now is a small, low-carbon community space for yoga and transformational practices."

yogaPage :: Maybe User -> [Event] -> Html ()
yogaPage mUser evs = layout "Yoga" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Yoga"
  p_ [class_ "mt-2 text-stone-600"] "Yoga classes and workshops"
  div_ [class_ "mt-6"] $
    eventsWidget evs

possibilityManagementPage :: Maybe User -> [Event] -> Html ()
possibilityManagementPage mUser evs = layout "Possibility Management" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Possibility Management"
  p_ [class_ "mt-2 text-stone-600"] "Workshops and events on possibility management"
  div_ [class_ "mt-6"] $
    eventsWidget evs

loginPage :: Maybe User -> Html ()
loginPage mUser = layout "Login" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Login"
  errorDiv
  form_
    [ class_ "mt-6 space-y-4"
    , hxPost_ "/login"
    , hxTarget_ "#error-message"
    , hxSwap_ "innerHTML"
    , hxDisabledElt_ "find input, button"
    ] $ do
    div_ $ do
      label_ [for_ "email", class_ "block text-sm font-medium"] "Email"
      input_
        [ type_ "email"
        , id_ "email"
        , name_ "email"
        , required_ ""
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      label_ [for_ "password", class_ "block text-sm font-medium"] "Password"
      input_
        [ type_ "password"
        , id_ "password"
        , name_ "password"
        , required_ ""
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      button_
        [ type_ "submit"
        , class_ "rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800 flex items-center gap-2"
        ] $ do
        spinner
        span_ [] "Login"
  p_ [class_ "mt-4 text-sm text-stone-600"] $
    "No account? " >> a_ [href_ "/register", class_ "text-emerald-700 hover:underline"] "Register"

registerPage :: Maybe User -> Html ()
registerPage mUser = layout "Register" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Register"
  errorDiv
  form_
    [ class_ "mt-6 space-y-4"
    , hxPost_ "/register"
    , hxTarget_ "#error-message"
    , hxSwap_ "innerHTML"
    , hxDisabledElt_ "find input, button"
    ] $ do
    div_ $ do
      label_ [for_ "email", class_ "block text-sm font-medium"] "Email"
      input_
        [ type_ "email"
        , id_ "email"
        , name_ "email"
        , required_ ""
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      label_ [for_ "password", class_ "block text-sm font-medium"] "Password"
      input_
        [ type_ "password"
        , id_ "password"
        , name_ "password"
        , required_ ""
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      button_
        [ type_ "submit"
        , class_ "rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800 flex items-center gap-2"
        ] $ do
        spinner
        span_ [] "Register"
  p_ [class_ "mt-4 text-sm text-stone-600"] $
    "Already have an account? " >> a_ [href_ "/login", class_ "text-emerald-700 hover:underline"] "Login"

myEventsPage :: Maybe User -> [Event] -> Html ()
myEventsPage mUser evs = layout "My Events" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "My Events"
  p_ [class_ "mt-2 text-stone-600"] "Events you've signed up for"
  div_ [class_ "mt-6"] $
    eventsWidget evs

passesPage :: Maybe User -> [Pass] -> Html ()
passesPage mUser userPasses = layout "My Passes" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "My Passes"
  p_ [class_ "mt-2 text-stone-600"] "Your class pass bundles"
  div_ [class_ "mt-6 space-y-3"] $
    if null userPasses
      then p_ [class_ "text-stone-500"] "You don't have any passes yet."
      else mapM_ passCard userPasses
  where
    passCard :: Pass -> Html ()
    passCard p = div_ [class_ "p-4 rounded-lg border border-stone-200 bg-white"] $ do
      div_ [class_ "flex items-center justify-between"] $ do
        div_ $ do
          div_ [class_ "font-medium"] $
            toHtml (case psPassType p of
              Pass5  -> ("5-Class Pack" :: Text)
              Pass10 -> ("10-Class Pack" :: Text))
          div_ [class_ "text-sm text-stone-600 mt-1"] $
            toHtml (T.pack (show (psRemainingClasses p)) <> " of " <> T.pack (show (psTotalClasses p)) <> " classes remaining")
        case psPassCode p of
          Nothing -> return ()
          Just code ->
            div_ [class_ "text-right"] $ do
              div_ [class_ "text-xs text-stone-500"] "Pass code"
              div_ [class_ "font-mono text-sm font-bold"] (toHtml code)

-- Checkout: choice page for logged-in users
checkoutChoicePage :: Maybe User -> Event -> [Pass] -> Html ()
checkoutChoicePage mUser event userPasses = layout "Checkout" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "Checkout"
  div_ [class_ "mt-4 p-4 rounded-lg bg-stone-100"] $ do
    div_ [class_ "font-medium"] (toHtml (evTitle event))
    div_ [class_ "text-sm text-stone-600"] $
      toHtml (evDate event <> " - " <> evPlace event)
  div_ [class_ "mt-6 space-y-4"] $ do
    -- Option 1: Single event purchase
    a_
      [ href_ ("/checkout/single/" <> T.pack (show (evId event)))
      , class_ "block p-4 rounded-lg border border-stone-200 bg-white hover:bg-stone-50"
      ] $ do
      div_ [class_ "font-medium"] "Book single event"
      div_ [class_ "text-sm text-stone-600"] "Pay per class. No pass needed."
    -- Option 2: Use existing pass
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
    -- Option 3: Buy a new pass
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
    -- Sign up / log in
    div_ [class_ "p-4 rounded-lg border border-emerald-200 bg-emerald-50"] $ do
      div_ [class_ "font-medium text-emerald-900"] "Have an account?"
      div_ [class_ "text-sm text-emerald-700 mt-1"] "Log in to use your passes or book faster."
      div_ [class_ "mt-3 flex gap-2"] $ do
        a_ [href_ "/login", class_ "rounded bg-emerald-700 px-4 py-2 text-white text-sm hover:bg-emerald-800"] "Log In"
        a_ [href_ "/register", class_ "rounded border border-emerald-700 px-4 py-2 text-emerald-700 text-sm hover:bg-emerald-100"] "Register"
    -- Guest options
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
    , hs_ "on htmx:afterRequest if event.detail.successful then wait 2s then set location to '/events'"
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
        , hs_ "on htmx:afterRequest if event.detail.successful then set my value to '' else add .hidden to #error-message"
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
    passCard Pass5 "5-Class Pack" "£50" (basePath <> eventIdStr <> "/5")
    passCard Pass10 "10-Class Pack" "£90" (basePath <> eventIdStr <> "/10")
  where
    passCard :: PassType -> Text -> Text -> Text -> Html ()
    passCard _ name price url = a_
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

-- Registration success: show verification link (mock email)
registerSuccessPage :: Text -> Html ()
registerSuccessPage verificationUrl = layout "Check your email" Nothing $ do
  h1_ [class_ "text-3xl font-semibold"] "Check your email"
  p_ [class_ "mt-4 text-stone-600"] "We've sent a verification link to your email address."
  div_ [class_ "mt-6 p-4 rounded-lg bg-amber-50 border border-amber-200"] $ do
    p_ [class_ "text-sm text-amber-800 font-medium"] "Test mode: click the link below to verify (in production this would be an email):"
    a_ [href_ verificationUrl, class_ "mt-2 inline-block text-amber-900 underline font-mono text-sm"] (toHtml verificationUrl)

-- Email verification result
verifyEmailPage :: Bool -> Html ()
verifyEmailPage success = layout "Email Verification" Nothing $ do
  if success
    then do
      div_ [class_ "text-center"] $ do
        div_ [class_ "text-5xl mb-4 text-emerald-600"] "✓"
        h1_ [class_ "text-3xl font-semibold"] "Email Verified!"
        p_ [class_ "mt-2 text-stone-600"] "You can now log in to your account."
        a_ [href_ "/login", class_ "mt-4 inline-block rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800"] "Go to Login"
    else do
      div_ [class_ "text-center"] $ do
        div_ [class_ "text-5xl mb-4 text-red-600"] "✗"
        h1_ [class_ "text-3xl font-semibold"] "Verification Failed"
        p_ [class_ "mt-2 text-stone-600"] "This verification link is invalid or has expired."
        a_ [href_ "/login", class_ "mt-4 inline-block text-emerald-700 hover:underline"] "Back to Login"

adminEventList :: Maybe User -> [Event] -> Html ()
adminEventList mUser evs = layout "Admin - Events" mUser $ do
  successToast
  h1_ [class_ "text-3xl font-semibold"] "Admin: Events"
  p_ [class_ "mt-2 text-stone-600"] "List and update event details"
  ul_ [class_ "mt-6 divide-y divide-stone-200"] $
    mapM_ row evs
  where
    row :: Event -> Html ()
    row e = li_ [class_ "py-3"] $ do
      div_ [class_ "flex items-center justify-between"] $ do
        div_ $ do
          div_ [class_ "font-medium"] (toHtml (evTitle e))
          div_ [class_ "text-sm text-stone-600"] $
            toHtml (evDate e <> " - " <> evPlace e <> " [" <> evCategory e <> "]")
        a_
          [ href_ ("/admin/events/" <> T.pack (show (evId e)))
          , class_ "rounded bg-emerald-700 px-3 py-1 text-sm text-white hover:bg-emerald-800"
          ]
          "Edit"

adminEditEvent :: Maybe User -> Event -> Html ()
adminEditEvent mUser e = layout "Admin - Edit Event" mUser $ do
  successToast
  errorDiv
  h1_ [class_ "text-3xl font-semibold"] "Edit Event"
  form_
    [ class_ "mt-6 space-y-4"
    , hxPost_ ("/admin/events/" <> T.pack (show (evId e)))
    , hxTarget_ "#success-toast"
    , hxSwap_ "innerHTML"
    , hxDisabledElt_ "find input, button"
    ] $ do
    div_ $ do
      label_ [for_ "title", class_ "block text-sm font-medium"] "Title"
      input_
        [ type_ "text"
        , id_ "title"
        , name_ "title"
        , value_ (evTitle e)
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      label_ [for_ "date", class_ "block text-sm font-medium"] "Date / Time"
      input_
        [ type_ "text"
        , id_ "date"
        , name_ "date"
        , value_ (evDate e)
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      label_ [for_ "place", class_ "block text-sm font-medium"] "Place"
      input_
        [ type_ "text"
        , id_ "place"
        , name_ "place"
        , value_ (evPlace e)
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      label_ [for_ "category", class_ "block text-sm font-medium"] "Category"
      input_
        [ type_ "text"
        , id_ "category"
        , name_ "category"
        , value_ (evCategory e)
        , class_ "mt-1 block w-full rounded border border-stone-300 px-3 py-2"
        ]
    div_ $ do
      button_
        [ type_ "submit"
        , class_ "rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800 flex items-center gap-2"
        ] $ do
        spinner
        span_ [] "Save Changes"
