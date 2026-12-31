module Views.Auth
  ( loginPage
  , registerPage
  , registerSuccessPage
  , verifyEmailPage
  , myEventsPage
  , passesPage
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Types.Event (Event (..))
import Types.Pass (Pass (..), PassType (..))
import Types.User (User)
import Views.Layout
import Views.Event (eventsWidget)
import Lucid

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
    , method_ "post"
    , action_ "/register"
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
