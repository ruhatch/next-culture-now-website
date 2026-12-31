module Views.Event
  ( eventsWidget
  , eventList
  , allEventsPage
  , eventDetailPage
  , homePage
  , aboutPage
  , yogaPage
  , possibilityManagementPage
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Types.Event (Event (..))
import Types.User (User)
import Views.Layout
import Lucid

-- Reusable events widget: clickable cards with hover effect.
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

-- Legacy eventList (alias for eventsWidget)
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
