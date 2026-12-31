module Views.Layout
  ( layout
  , navBar
  , spinner
  , errorDiv
  , successToast
  , hxGet_
  , hxPost_
  , hxTrigger_
  , hxSwap_
  , hs_
  , hxDisabledElt_
  , hxTarget_
  , hxVals_
  ) where

import Data.Text (Text)
import Types.User (User (..), Role (..))
import Lucid
import Lucid.Base (makeAttributes)

hxGet_, hxPost_, hxTrigger_, hxSwap_, hs_, hxDisabledElt_, hxTarget_, hxVals_ :: Text -> Attributes
hxGet_         = makeAttributes "hx-get"
hxPost_        = makeAttributes "hx-post"
hxTrigger_     = makeAttributes "hx-trigger"
hxSwap_        = makeAttributes "hx-swap"
hs_            = makeAttributes "_"
hxDisabledElt_ = makeAttributes "hx-disabled-elt"
hxTarget_      = makeAttributes "hx-target"
hxVals_        = makeAttributes "hx-vals"

-- Reusable spinner element (hidden by default, shown via htmx classes)
spinner :: Html ()
spinner = div_
  [ class_ "htmx-indicator inline-block animate-spin rounded-full h-4 w-4 border-2 border-white border-t-transparent"
  , id_ "spinner"
  ] ""

-- Error message container (filled via htmx; empty div is invisible due to no content)
errorDiv :: Html ()
errorDiv = div_
  [ id_ "error-message"
  , class_ "mt-4 text-sm"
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
