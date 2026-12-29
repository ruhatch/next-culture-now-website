module Views
  ( Event (..)
  , homePage
  , eventList
  ) where

import Data.Text (Text)
import Lucid
import Lucid.Base (makeAttributes)

data Event = Event
  { evTitle :: Text
  , evDate :: Text
  , evPlace :: Text
  }

-- htmx / hyperscript attributes written directly, so no extra dependency.
hxGet_, hxTrigger_, hxSwap_, hs_ :: Text -> Attributes
hxGet_ = makeAttributes "hx-get"
hxTrigger_ = makeAttributes "hx-trigger"
hxSwap_ = makeAttributes "hx-swap"
hs_ = makeAttributes "_"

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

eventList :: [Event] -> Html ()
eventList evs = ul_ [class_ "divide-y divide-stone-200"] $
  mapM_ row evs
  where
    row :: Event -> Html ()
    row e = li_ [class_ "py-3 hover:bg-stone-500"] $ do
      div_ [class_ "font-medium"] (toHtml (evTitle e))
      div_ [class_ "text-sm text-stone-600"] $
        toHtml (evDate e <> " - " <> evPlace e)
