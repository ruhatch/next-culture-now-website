{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.FileEmbed (embedFile)
import Data.Text.Lazy qualified as TL
import Lucid (Html, renderText)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Views (Event (..), eventList, homePage)
import Web.Scotty

-- Assets are embedded at compile time: one self-contained binary.
htmxJs, hyperscriptJs, appCss :: ByteString
htmxJs = $(embedFile "static/htmx.min.js")
hyperscriptJs = $(embedFile "static/hyperscript.min.js")
appCss = $(embedFile "static/app.css")

-- Placeholder data. Replace with a Postgres query once events move to the DB.
events :: [Event]
events =
  [ Event "Yin Yoga" "Sat 14 Nov - 20:00 - 21:15" "Liphook Village Hall"
  , Event "Men's Vinyasa Yoga" "Thu 5 Dec - 20:00 - 21:14" "St. Michael's Hall, Hammer"
  , Event "Men's Rage Club" "Tue 3rd Jan - 19:30 - 21:30" "Online"
  , Event "Feel for our children, feel for the world" "Sun 10th Feb - 10:00 - 12:00" "Liphook Millenium Centre"
  ]

page :: Html () -> ActionM ()
page = html . renderText

asset :: TL.Text -> ByteString -> ActionM ()
asset contentType bytes = do
  setHeader "Content-Type" contentType
  setHeader "Cache-Control" "public, max-age=3600"
  raw (BL.fromStrict bytes)

main :: IO ()
main = do
  -- Scaleway Serverless Containers pass the listening port via PORT.
  port <- maybe 8080 id . (>>= readMaybe) <$> lookupEnv "PORT"
  putStrLn ("listening on port " <> show port)
  scotty port $ do
    get "/" $ page (homePage events)
    get "/events" $ page (eventList events) -- htmx fragment
    get "/healthz" $ text "ok"
    get "/assets/htmx.js" $ asset "text/javascript; charset=utf-8" htmxJs
    get "/assets/hyperscript.js" $ asset "text/javascript; charset=utf-8" hyperscriptJs
    get "/assets/app.css" $ asset "text/css; charset=utf-8" appCss
