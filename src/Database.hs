module Database
  ( UserRow (..)
  , EventRow (..)
  , SessionRow (..)
  , PassRow (..)
  , OrderRow (..)
  , Role (..)
  , PassType (..)
  , withDb
  , initDb
  , getEvents
  , getEventsByCategory
  , getEventById
  , updateEvent
  , createUser
  , getUserByEmail
  , getUserById
  , markUserVerified
  , isUserVerified
  , createSession
  , getSession
  , deleteSession
  , createPass
  , getPassByCode
  , getUserPasses
  , usePass
  , createOrder
  , getUserOrders
  , createEmailVerification
  , getVerificationByToken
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

data PassType = Pass5 | Pass10
  deriving (Eq, Show, Read)

instance ToField PassType where
  toField Pass5  = toField ("5-class" :: Text)
  toField Pass10 = toField ("10-class" :: Text)

data UserRow = UserRow
  { urId           :: Int
  , urEmail        :: Text
  , urPasswordHash :: Text
  , urRole         :: Role
  , urVerified     :: Bool
  }

instance FromRow UserRow where
  fromRow = do
    id'    <- field
    email  <- field
    pwHash <- field
    roleStr <- field :: RowParser Text
    verified <- field
    let role = case roleStr of
          "admin"    -> Admin
          _          -> Attendee
    return (UserRow id' email pwHash role verified)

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

data PassRow = PassRow
  { prId              :: Int
  , prUserId          :: Maybe Int
  , prPassCode        :: Maybe Text
  , prPassType        :: PassType
  , prTotalClasses    :: Int
  , prRemainingClasses :: Int
  , prCreatedAt       :: Text
  }

instance FromRow PassRow where
  fromRow = do
    id'          <- field
    mUserId      <- field
    mCode        <- field
    passTypeStr  <- field :: RowParser Text
    total        <- field
    remaining    <- field
    created      <- field
    let passType = case passTypeStr of
          "10-class" -> Pass10
          _          -> Pass5
    return (PassRow id' mUserId mCode passType total remaining created)

data OrderRow = OrderRow
  { orId      :: Int
  , orUserId  :: Maybe Int
  , orPassId  :: Maybe Int
  , orEventId :: Int
  , orCreatedAt :: Text
  }

instance FromRow OrderRow where
  fromRow = OrderRow
    <$> field
    <*> field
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
  -- Events table with category
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS events (\
    \  id SERIAL PRIMARY KEY,\
    \  title TEXT NOT NULL,\
    \  date TEXT NOT NULL,\
    \  place TEXT NOT NULL,\
    \  category TEXT NOT NULL DEFAULT 'general')"
  _ <- execute_ conn "ALTER TABLE events ADD COLUMN IF NOT EXISTS category TEXT NOT NULL DEFAULT 'general'"
  -- Users table with verified flag
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS users (\
    \  id SERIAL PRIMARY KEY,\
    \  email TEXT NOT NULL UNIQUE,\
    \  password_hash TEXT NOT NULL,\
    \  role TEXT NOT NULL DEFAULT 'attendee',\
    \  verified BOOLEAN NOT NULL DEFAULT FALSE,\
    \  created_at TIMESTAMP DEFAULT NOW())"
  _ <- execute_ conn "ALTER TABLE users ADD COLUMN IF NOT EXISTS verified BOOLEAN NOT NULL DEFAULT FALSE"
  -- Sessions table
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS sessions (\
    \  token TEXT PRIMARY KEY,\
    \  user_id INT NOT NULL REFERENCES users(id),\
    \  expires_at TIMESTAMP NOT NULL)"
  -- Email verifications table
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS email_verifications (\
    \  id SERIAL PRIMARY KEY,\
    \  user_id INT NOT NULL REFERENCES users(id),\
    \  token TEXT NOT NULL UNIQUE,\
    \  created_at TIMESTAMP DEFAULT NOW())"
  -- Passes table: pass bundles (5-class, 10-class packs)
  -- user_id is NULL for guest passes (identified by pass_code)
  -- First, check if the old schema exists (has event_id column) and drop it
  oldSchema <- do
    rows <- query_ conn
      "SELECT column_name FROM information_schema.columns\
      \ WHERE table_name = 'passes' AND column_name = 'event_id'" :: IO [Only Text]
    return (not (null rows) :: Bool)
  if oldSchema
    then do
      putStrLn "Detected old passes table schema, dropping and recreating..."
      _ <- execute_ conn "DROP TABLE passes CASCADE"
      return ()
    else return ()
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS passes (\
    \  id SERIAL PRIMARY KEY,\
    \  user_id INT REFERENCES users(id),\
    \  pass_code TEXT UNIQUE,\
    \  pass_type TEXT NOT NULL,\
    \  total_classes INT NOT NULL,\
    \  remaining_classes INT NOT NULL,\
    \  created_at TIMESTAMP DEFAULT NOW())"
  -- Ensure new columns exist (for tables created with partial schema)
  _ <- execute_ conn "ALTER TABLE passes ADD COLUMN IF NOT EXISTS pass_code TEXT UNIQUE"
  _ <- execute_ conn "ALTER TABLE passes ADD COLUMN IF NOT EXISTS pass_type TEXT NOT NULL DEFAULT '5-class'"
  _ <- execute_ conn "ALTER TABLE passes ADD COLUMN IF NOT EXISTS total_classes INT NOT NULL DEFAULT 5"
  _ <- execute_ conn "ALTER TABLE passes ADD COLUMN IF NOT EXISTS remaining_classes INT NOT NULL DEFAULT 5"
  -- Orders table: individual event bookings against a pass (or single event)
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS orders (\
    \  id SERIAL PRIMARY KEY,\
    \  user_id INT REFERENCES users(id),\
    \  pass_id INT REFERENCES passes(id),\
    \  event_id INT NOT NULL REFERENCES events(id),\
    \  created_at TIMESTAMP DEFAULT NOW())"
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
  rows <- query conn "SELECT id, email, password_hash, role, verified FROM users WHERE email = ?" (Only email)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

getUserById :: Connection -> Int -> IO (Maybe UserRow)
getUserById conn userId = do
  rows <- query conn "SELECT id, email, password_hash, role, verified FROM users WHERE id = ?" (Only userId)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

markUserVerified :: Connection -> Int -> IO ()
markUserVerified conn userId = do
  _ <- execute conn "UPDATE users SET verified = TRUE WHERE id = ?" (Only userId)
  return ()

isUserVerified :: Connection -> Int -> IO Bool
isUserVerified conn userId = do
  [Only verified] <- query conn "SELECT verified FROM users WHERE id = ?" (Only userId)
  return verified

createSession :: Connection -> Text -> Int -> Text -> IO ()
createSession conn token userId expiresAt = do
  _ <- execute conn
    "INSERT INTO sessions (token, user_id, expires_at) VALUES (?, ?, ?)"
    (token, userId, expiresAt)
  return ()

getSession :: Connection -> Text -> IO (Maybe SessionRow)
getSession conn token = do
  rows <- query conn "SELECT token, user_id, expires_at::text FROM sessions WHERE token = ?" (Only token)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

deleteSession :: Connection -> Text -> IO ()
deleteSession conn token =
  execute conn "DELETE FROM sessions WHERE token = ?" (Only token) >> return ()

createPass :: Connection -> Maybe Int -> Maybe Text -> PassType -> Int -> Int -> IO Int
createPass conn mUserId mCode passType total remaining = do
  [Only id'] <- query conn
    "INSERT INTO passes (user_id, pass_code, pass_type, total_classes, remaining_classes) VALUES (?, ?, ?, ?, ?) RETURNING id"
    (mUserId, mCode, passType, total, remaining)
  return id'

getPassByCode :: Connection -> Text -> IO (Maybe PassRow)
getPassByCode conn code = do
  rows <- query conn
    "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE pass_code = ?"
    (Only code)
  return $ case rows of
    []      -> Nothing
    (r : _) -> Just r

getUserPasses :: Connection -> Int -> IO [PassRow]
getUserPasses conn userId =
  query conn
    "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE user_id = ? AND remaining_classes > 0 ORDER BY id"
    (Only userId)

usePass :: Connection -> Int -> IO ()
usePass conn passId = do
  _ <- execute conn
    "UPDATE passes SET remaining_classes = remaining_classes - 1 WHERE id = ? AND remaining_classes > 0"
    (Only passId)
  return ()

createOrder :: Connection -> Maybe Int -> Maybe Int -> Int -> IO Int
createOrder conn mUserId mPassId eventId = do
  [Only id'] <- query conn
    "INSERT INTO orders (user_id, pass_id, event_id) VALUES (?, ?, ?) RETURNING id"
    (mUserId, mPassId, eventId)
  return id'

getUserOrders :: Connection -> Int -> IO [OrderRow]
getUserOrders conn userId =
  query conn
    "SELECT id, user_id, pass_id, event_id, created_at::text FROM orders WHERE user_id = ? ORDER BY id"
    (Only userId)

createEmailVerification :: Connection -> Int -> Text -> IO ()
createEmailVerification conn userId token = do
  _ <- execute conn
    "INSERT INTO email_verifications (user_id, token) VALUES (?, ?)"
    (userId, token)
  return ()

getVerificationByToken :: Connection -> Text -> IO (Maybe (Int, Int))
getVerificationByToken conn token = do
  rows <- query conn "SELECT id, user_id FROM email_verifications WHERE token = ?" (Only token)
  return $ case rows of
    []           -> Nothing
    ((vid, uid) : _) -> Just (vid, uid)
