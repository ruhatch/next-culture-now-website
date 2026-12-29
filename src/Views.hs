module Views
  ( Event (..)
  , homePage
  , eventList
  , adminEventList
  , adminEditEvent
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lucid
import Lucid.Base (makeAttributes)

data Event = Event
  { evId    :: Int
  , evTitle :: Text
  , evDate  :: Text
  , evPlace :: Text
  }

-- htmx / hyperscript attributes written directly, so no extra dependency.
hxGet_, hxPost_, hxTrigger_, hxSwap_, hs_ :: Text -> Attributes
hxGet_     = makeAttributes "hx-get"
hxPost_    = makeAttributes "hx-post"
hxTrigger_ = makeAttributes "hx-trigger"
hxSwap_    = makeAttributes "hx-swap"
hs_        = makeAttributes "_"

layout :: Text -> Html () -> Html ()
layout pageTitle content = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    title_ (toHtml pageTitle)
    link_ [rel_ "stylesheet", href_ "/assets/app.css"]
    script_ [src_ "/assets/htmx.js", defer_ ""] ("" :: Text)
    script_ [src_ "/assets/hyperscript.js", defer_ ""] ("" :: Text)
  body_ [class_ "bg-stone-50 text-stone-900 antialiased"] $
    main_ [class_ "mx-auto max-w-2xl p-6"] content

homePage :: [Event] -> Html ()
homePage _ = layout "Events" $ do
  h1_ [class_ "text-3xl font-semibold"] "Next Culture Now"
  p_ [class_ "mt-2 text-stone-600"] "Yoga and transformational spaces"
  -- hyperscript: toggle a hidden element, no custom JS file needed.
  button_
    [ class_ "mt-4 rounded bg-emerald-700 px-3 py-1 text-white"
    , hs_ "on click toggle .hidden on #about"
    ]
    "About"
  p_ [id_ "about", class_ "hidden mt-2 text-sm"] "Small, low-carbon, UK/EU hosted."
  -- htmx: load the list as a fragment as soon as the page loads.
  div_
    [ id_ "events"
    , class_ "mt-6"
    , hxGet_ "/events"
    , hxTrigger_ "load"
    , hxSwap_ "innerHTML"
    ]
    (p_ [class_ "text-stone-500"] "Loading events...")
  p_ [class_ "mt-6 text-sm"] $
    a_ [href_ "/admin", class_ "text-emerald-700 hover:underline"] "Admin →"

eventList :: [Event] -> Html ()
eventList evs = ul_ [class_ "divide-y divide-stone-200"] $
  mapM_ row evs
  where
    row :: Event -> Html ()
    row e = li_ [class_ "py-3"] $ do
      div_ [class_ "font-medium"] (toHtml (evTitle e))
      div_ [class_ "text-sm text-stone-600"] $
        toHtml (evDate e <> " - " <> evPlace e)

adminEventList :: [Event] -> Html ()
adminEventList evs = layout "Admin - Events" $ do
  h1_ [class_ "text-3xl font-semibold"] "Admin: Events"
  p_ [class_ "mt-2 text-stone-600"] "List and update event details"
  div_ [class_ "mt-4"] $
    a_ [href_ "/", class_ "text-emerald-700 hover:underline"] "← Back to site"
  ul_ [class_ "mt-6 divide-y divide-stone-200"] $
    mapM_ row evs
  where
    row :: Event -> Html ()
    row e = li_ [class_ "py-3"] $ do
      div_ [class_ "flex items-center justify-between"] $ do
        div_ $ do
          div_ [class_ "font-medium"] (toHtml (evTitle e))
          div_ [class_ "text-sm text-stone-600"] $
            toHtml (evDate e <> " - " <> evPlace e)
        a_
          [ href_ ("/admin/events/" <> T.pack (show (evId e)))
          , class_ "rounded bg-emerald-700 px-3 py-1 text-sm text-white hover:bg-emerald-800"
          ]
          "Edit"

adminEditEvent :: Event -> Html ()
adminEditEvent e = layout "Admin - Edit Event" $ do
  h1_ [class_ "text-3xl font-semibold"] "Edit Event"
  div_ [class_ "mt-4"] $
    a_ [href_ "/admin", class_ "text-emerald-700 hover:underline"] "← Back to events"
  form_
    [ class_ "mt-6 space-y-4"
    , hxPost_ ("/admin/events/" <> T.pack (show (evId e)))
    , hxSwap_ "none"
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
      button_
        [ type_ "submit"
        , class_ "rounded bg-emerald-700 px-4 py-2 text-white hover:bg-emerald-800"
        ]
        "Save Changes"
