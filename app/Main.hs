{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.FileEmbed (embedFile)
import Data.Text (Text)
import Data.Text.Lazy qualified as TL
import Database
import Database.PostgreSQL.Simple (execute)
import Lucid (Html, renderText)
import Network.HTTP.Types (status400, status404)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Views
import Web.Scotty

-- Assets are embedded at compile time: one self-contained binary.
htmxJs, hyperscriptJs, appCss :: ByteString
htmxJs = $(embedFile "static/htmx.min.js")
hyperscriptJs = $(embedFile "static/hyperscript.min.js")
appCss = $(embedFile "static/app.css")

page :: Html () -> ActionM ()
page = html . renderText

asset :: TL.Text -> ByteString -> ActionM ()
asset contentType bytes = do
  setHeader "Content-Type" contentType
  setHeader "Cache-Control" "public, max-age=3600"
  raw (BL.fromStrict bytes)

-- Convert a database row to a view Event.
toEvent :: EventRow -> Event
toEvent row = Event
  { evId    = erId row
  , evTitle = erTitle row
  , evDate  = erDate row
  , evPlace = erPlace row
  }

main :: IO ()
main = do
  -- Scaleway Serverless Containers pass the listening port via PORT.
  port <- maybe 8080 id . (>>= readMaybe) <$> lookupEnv "PORT"
  putStrLn ("listening on port " <> show port)
  -- Initialize the database and seed with sample data if empty.
  withDb $ \conn -> do
    initDb conn
    existing <- getEvents conn
    if null existing
      then do
        putStrLn "Seeding database with sample events..."
        let seedEvents :: [(Text, Text, Text)]
            seedEvents =
              [ ("Yin Yoga", "Sat 14 Nov - 20:00 - 21:15", "Liphook Village Hall")
              , ("Men's Vinyasa Yoga", "Thu 5 Dec - 20:00 - 21:14", "St. Michael's Hall, Hammer")
              , ("Men's Rage Club", "Tue 3rd Jan - 19:30 - 21:30", "Online")
              , ("Feel for our children, feel for the world", "Sun 10th Feb - 10:00 - 12:00", "Liphook Millenium Centre")
              ]
        mapM_ (\(t, d, p) -> execute conn "INSERT INTO events (title, date, place) VALUES (?, ?, ?)" (t, d, p)) seedEvents
      else return ()
  scotty port $ do
    get "/" $ do
      evs <- liftIO $ withDb getEvents
      page (homePage (map toEvent evs))
    get "/events" $ do
      evs <- liftIO $ withDb getEvents
      page (eventList (map toEvent evs))
    get "/admin" $ do
      evs <- liftIO $ withDb getEvents
      page (adminEventList (map toEvent evs))
    get "/admin/events/:id" $ do
      eventId <- pathParam "id"
      case readMaybe eventId of
        Nothing -> do
          status status400
          text "Invalid event ID"
        Just evtId -> do
          mEvent <- liftIO $ withDb $ \conn -> getEventById conn evtId
          case mEvent of
            Nothing -> do
              status status404
              text "Event not found"
            Just row -> page (adminEditEvent (toEvent row))
    post "/admin/events/:id" $ do
      eventId <- pathParam "id"
      case readMaybe eventId of
        Nothing -> do
          status status400
          text "Invalid event ID"
        Just evtId -> do
          title <- formParam "title"
          date  <- formParam "date"
          place <- formParam "place"
          _ <- liftIO $ withDb $ \conn -> updateEvent conn evtId title date place
          redirect "/admin"
    get "/healthz" $ text "ok"
    get "/assets/htmx.js" $ asset "text/javascript; charset=utf-8" htmxJs
    get "/assets/hyperscript.js" $ asset "text/javascript; charset=utf-8" hyperscriptJs
    get "/assets/app.css" $ asset "text/css; charset=utf-8" appCss
