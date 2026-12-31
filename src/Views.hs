module Views
  ( Event (..)
  , User (..)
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
  , myEventsPage
  , passesPage
  , adminEventList
  , adminEditEvent
  , spinner
  , errorDiv
  , successToast
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Database (Role(..))
import Lucid
import Lucid.Base (makeAttributes)

data User = User
  { usrId    :: Int
  , usrEmail :: Text
  , usrRole  :: Role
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

-- Error message container (hidden by default)
errorDiv :: Html ()
errorDiv = div_
  [ id_ "error-message"
  , class_ "hidden mt-4 p-3 rounded bg-red-100 text-red-800 text-sm"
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
      a_
        [ href_ ("/events/" <> T.pack (show (evId e)) <> "/signup")
        , class_ "inline-block rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800"
        ]
        "Sign Up"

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

passesPage :: Maybe User -> [Event] -> Html ()
passesPage mUser evs = layout "My Passes" mUser $ do
  h1_ [class_ "text-3xl font-semibold"] "My Passes"
  p_ [class_ "mt-2 text-stone-600"] "Yoga class passes you've purchased"
  div_ [class_ "mt-6"] $
    eventsWidget evs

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
