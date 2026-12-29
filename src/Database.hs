module Database
  ( EventRow (..)
  , withDb
  , initDb
  , getEvents
  , getEventById
  , updateEvent
  ) where

import Control.Exception (bracket)
import Data.Text (Text)
import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

data EventRow = EventRow
  { erId    :: Int
  , erTitle :: Text
  , erDate  :: Text
  , erPlace :: Text
  }

instance FromRow EventRow where
  fromRow = EventRow
    <$> field
    <*> field
    <*> field
    <*> field

-- Read database connection settings from environment variables,
-- with sensible defaults for local development.
connectInfoFromEnv :: IO ConnectInfo
connectInfoFromEnv = do
  host     <- maybe "localhost" id <$> lookupEnv "DB_HOST"
  port     <- maybe 5432 id . (>>= readMaybe) <$> lookupEnv "DB_PORT"
  user     <- maybe "postgres" id <$> lookupEnv "DB_USER"
  password <- maybe "postgres" id <$> lookupEnv "DB_PASSWORD"
  database <- maybe "events" id <$> lookupEnv "DB_NAME"
  return defaultConnectInfo
    { connectHost     = host
    , connectPort     = port
    , connectUser     = user
    , connectPassword = password
    , connectDatabase = database
    }

withDb :: (Connection -> IO a) -> IO a
withDb f = do
  ci <- connectInfoFromEnv
  bracket (connect ci) close f

initDb :: Connection -> IO ()
initDb conn = do
  _ <-
    execute_ conn
      "CREATE TABLE IF NOT EXISTS events (\
      \  id SERIAL PRIMARY KEY,\
      \  title TEXT NOT NULL,\
      \  date TEXT NOT NULL,\
      \  place TEXT NOT NULL)"
  return ()

getEvents :: Connection -> IO [EventRow]
getEvents conn =
  query_ conn "SELECT id, title, date, place FROM events ORDER BY id"

getEventById :: Connection -> Int -> IO (Maybe EventRow)
getEventById conn eventId = do
  rows <- query conn "SELECT id, title, date, place FROM events WHERE id = ?" (Only eventId)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

updateEvent :: Connection -> Int -> Text -> Text -> Text -> IO ()
updateEvent conn eventId title date place = do
  _ <- execute conn
    "UPDATE events SET title = ?, date = ?, place = ? WHERE id = ?"
    (title, date, place, eventId)
  return ()
