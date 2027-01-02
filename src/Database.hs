module Database
  ( withDb
  , getEvents
  , getEventsByCategory
  , getEventById
  , updateEvent
  , createUser
  , getUserByEmail
  , getUserById
  , markUserVerified
  , createSession
  , getSession
  , deleteSession
  , createPass
  , getPassByCode
  , getPassById
  , getUserPasses
  , usePass
  , createOrder
  , getUserOrders
  , createEmailVerification
  , getVerificationByToken
  , SessionRow (..)
  , OrderRow (..)
  ) where

import Control.Exception (bracket)
import Data.Text (Text)
import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import Types.Event (EventRow)
import Types.User (UserRow, Role (..))
import Types.Pass (PassRow, PassType)

data SessionRow = SessionRow
  { srToken   :: Text
  , srUserId  :: Int
  , srExpires :: Text
  } deriving (Show)

instance FromRow SessionRow where
  fromRow = SessionRow
    <$> field
    <*> field
    <*> field

data OrderRow = OrderRow
  { orId        :: Int
  , orUserId    :: Maybe Int
  , orPassId    :: Maybe Int
  , orEventId   :: Int
  , orCreatedAt :: Text
  } deriving (Show)

instance FromRow OrderRow where
  fromRow = OrderRow
    <$> field
    <*> field
    <*> field
    <*> field
    <*> field

-- Read database connection settings from environment variables.
connectInfoFromEnv :: IO ConnectInfo
connectInfoFromEnv = do
  host     <- maybe "localhost" id <$> lookupEnv "DB_HOST"
  port     <- maybe 5432 id . (>>= readMaybe) <$> lookupEnv "DB_PORT"
  user     <- maybe "postgres" id <$> lookupEnv "DB_USER"
  password <- maybe "" id <$> lookupEnv "DB_PASSWORD"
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

getPassById :: Connection -> Int -> IO (Maybe PassRow)
getPassById conn pid = do
  rows <- query conn
    "SELECT id, user_id, pass_code, pass_type, total_classes, remaining_classes, created_at::text FROM passes WHERE id = ?"
    (Only pid)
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
    []               -> Nothing
    ((vid, uid) : _) -> Just (vid, uid)
