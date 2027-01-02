module Views.Admin
  ( adminEventList
  , adminEditEvent
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Types.Event (Event (..))
import Types.User (User)
import Views.Layout
import Lucid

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
