module Database
  ( UserRow (..)
  , EventRow (..)
  , SessionRow (..)
  , Role (..)
  , withDb
  , initDb
  , getEvents
  , getEventsByCategory
  , getEventById
  , updateEvent
  , createUser
  , getUserByEmail
  , getUserById
  , createSession
  , getSession
  , deleteSession
  , signUpForEvent
  , getUserSignups
  , purchasePass
  , getUserPasses
  ) where

import Control.Exception (bracket)
import Data.Text (Text)
import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field, RowParser)
import Database.PostgreSQL.Simple.ToField (ToField (..))
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

data Role = Admin | Attendee
  deriving (Eq, Show, Read)

instance ToField Role where
  toField Admin    = toField ("admin" :: Text)
  toField Attendee = toField ("attendee" :: Text)

data UserRow = UserRow
  { urId           :: Int
  , urEmail        :: Text
  , urPasswordHash :: Text
  , urRole         :: Role
  }

instance FromRow UserRow where
  fromRow = do
    id'    <- field
    email  <- field
    pwHash <- field
    roleStr <- field :: RowParser Text
    let role = case roleStr of
          "admin"    -> Admin
          _          -> Attendee
    return (UserRow id' email pwHash role)

data EventRow = EventRow
  { erId       :: Int
  , erTitle    :: Text
  , erDate     :: Text
  , erPlace    :: Text
  , erCategory :: Text
  }

instance FromRow EventRow where
  fromRow = EventRow
    <$> field
    <*> field
    <*> field
    <*> field
    <*> field

data SessionRow = SessionRow
  { srToken   :: Text
  , srUserId  :: Int
  , srExpires :: Text
  }

instance FromRow SessionRow where
  fromRow = SessionRow
    <$> field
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
  -- Events table with category
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS events (\
    \  id SERIAL PRIMARY KEY,\
    \  title TEXT NOT NULL,\
    \  date TEXT NOT NULL,\
    \  place TEXT NOT NULL,\
    \  category TEXT NOT NULL DEFAULT 'general')"
  -- Ensure category column exists (for existing tables)
  _ <- execute_ conn "ALTER TABLE events ADD COLUMN IF NOT EXISTS category TEXT NOT NULL DEFAULT 'general'"
  -- Users table
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS users (\
    \  id SERIAL PRIMARY KEY,\
    \  email TEXT NOT NULL UNIQUE,\
    \  password_hash TEXT NOT NULL,\
    \  role TEXT NOT NULL DEFAULT 'attendee',\
    \  created_at TIMESTAMP DEFAULT NOW())"
  -- Sessions table
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS sessions (\
    \  token TEXT PRIMARY KEY,\
    \  user_id INT NOT NULL REFERENCES users(id),\
    \  expires_at TIMESTAMP NOT NULL)"
  -- Signups table
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS signups (\
    \  id SERIAL PRIMARY KEY,\
    \  user_id INT NOT NULL REFERENCES users(id),\
    \  event_id INT NOT NULL REFERENCES events(id),\
    \  created_at TIMESTAMP DEFAULT NOW(),\
    \  UNIQUE(user_id, event_id))"
  -- Passes table
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS passes (\
    \  id SERIAL PRIMARY KEY,\
    \  user_id INT NOT NULL REFERENCES users(id),\
    \  event_id INT NOT NULL REFERENCES events(id),\
    \  purchased_at TIMESTAMP DEFAULT NOW())"
  return ()

getEvents :: Connection -> IO [EventRow]
getEvents conn =
  query_ conn "SELECT id, title, date, place, category FROM events ORDER BY id"

getEventsByCategory :: Connection -> Text -> IO [EventRow]
getEventsByCategory conn category =
  query conn "SELECT id, title, date, place, category FROM events WHERE category = ? ORDER BY id" (Only category)

getEventById :: Connection -> Int -> IO (Maybe EventRow)
getEventById conn eventId = do
  rows <- query conn "SELECT id, title, date, place, category FROM events WHERE id = ?" (Only eventId)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

updateEvent :: Connection -> Int -> Text -> Text -> Text -> Text -> IO ()
updateEvent conn eventId title date place category = do
  _ <- execute conn
    "UPDATE events SET title = ?, date = ?, place = ?, category = ? WHERE id = ?"
    (title, date, place, category, eventId)
  return ()

createUser :: Connection -> Text -> Text -> Role -> IO Int
createUser conn email passwordHash role = do
  [Only id'] <- query conn
    "INSERT INTO users (email, password_hash, role) VALUES (?, ?, ?) RETURNING id"
    (email, passwordHash, role)
  return id'

getUserByEmail :: Connection -> Text -> IO (Maybe UserRow)
getUserByEmail conn email = do
  rows <- query conn "SELECT id, email, password_hash, role FROM users WHERE email = ?" (Only email)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

getUserById :: Connection -> Int -> IO (Maybe UserRow)
getUserById conn userId = do
  rows <- query conn "SELECT id, email, password_hash, role FROM users WHERE id = ?" (Only userId)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

createSession :: Connection -> Text -> Int -> Text -> IO ()
createSession conn token userId expiresAt = do
  _ <- execute conn
    "INSERT INTO sessions (token, user_id, expires_at) VALUES (?, ?, ?)"
    (token, userId, expiresAt)
  return ()

getSession :: Connection -> Text -> IO (Maybe SessionRow)
getSession conn token = do
  rows <- query conn "SELECT token, user_id, expires_at FROM sessions WHERE token = ?" (Only token)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

deleteSession :: Connection -> Text -> IO ()
deleteSession conn token =
  execute conn "DELETE FROM sessions WHERE token = ?" (Only token) >> return ()

signUpForEvent :: Connection -> Int -> Int -> IO ()
signUpForEvent conn userId eventId = do
  _ <- execute conn
    "INSERT INTO signups (user_id, event_id) VALUES (?, ?) ON CONFLICT DO NOTHING"
    (userId, eventId)
  return ()

getUserSignups :: Connection -> Int -> IO [EventRow]
getUserSignups conn userId =
  query conn
    "SELECT e.id, e.title, e.date, e.place, e.category FROM events e\
    \ JOIN signups s ON e.id = s.event_id WHERE s.user_id = ? ORDER BY e.id"
    (Only userId)

purchasePass :: Connection -> Int -> Int -> IO ()
purchasePass conn userId eventId = do
  _ <- execute conn
    "INSERT INTO passes (user_id, event_id) VALUES (?, ?)"
    (userId, eventId)
  return ()

getUserPasses :: Connection -> Int -> IO [EventRow]
getUserPasses conn userId =
  query conn
    "SELECT e.id, e.title, e.date, e.place, e.category FROM events e\
    \ JOIN passes p ON e.id = p.event_id WHERE p.user_id = ? ORDER BY e.id"
    (Only userId)
