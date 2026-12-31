module Main (main) where

import Control.Exception (bracket)
import Data.List (isSuffixOf, sort)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.PostgreSQL.Simple
import System.Directory (listDirectory)
import System.Environment (getArgs, lookupEnv)
import System.FilePath ((</>), takeBaseName)
import Text.Read (readMaybe)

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

-- Ensure the schema_migrations tracking table exists.
ensureTrackingTable :: Connection -> IO ()
ensureTrackingTable conn = do
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS schema_migrations (\
    \  version TEXT PRIMARY KEY,\
    \  applied_at TIMESTAMP DEFAULT NOW())"
  return ()

-- Check if a migration version has been applied.
isApplied :: Connection -> Text -> IO Bool
isApplied conn version = do
  rows <- query conn "SELECT 1 FROM schema_migrations WHERE version = ?" (Only version) :: IO [Only Int]
  return (not (null rows))

-- Record a migration as applied.
recordMigration :: Connection -> Text -> IO ()
recordMigration conn version = do
  _ <- execute conn "INSERT INTO schema_migrations (version) VALUES (?)" (Only version)
  return ()

-- Apply a single SQL migration file.
applyMigration :: Connection -> FilePath -> Text -> IO ()
applyMigration conn filepath version = do
  putStrLn ("  -> Applying " <> T.unpack version <> "...")
  sql <- readFile filepath
  _ <- execute_ conn (fromString sql)
  recordMigration conn version
  putStrLn ("     ✓ " <> T.unpack version <> " applied")

-- Drop all tables (for --reset mode).
resetDatabase :: Connection -> IO ()
resetDatabase conn = do
  putStrLn "Resetting database (dropping all tables)..."
  _ <- execute_ conn "DROP TABLE IF EXISTS orders CASCADE"
  _ <- execute_ conn "DROP TABLE IF EXISTS passes CASCADE"
  _ <- execute_ conn "DROP TABLE IF EXISTS email_verifications CASCADE"
  _ <- execute_ conn "DROP TABLE IF EXISTS sessions CASCADE"
  _ <- execute_ conn "DROP TABLE IF EXISTS users CASCADE"
  _ <- execute_ conn "DROP TABLE IF EXISTS events CASCADE"
  _ <- execute_ conn "DROP TABLE IF EXISTS schema_migrations CASCADE"
  putStrLn "All tables dropped."

main :: IO ()
main = do
  args <- getArgs
  let resetMode = "--reset" `elem` args
  withDb $ \conn -> do
    if resetMode
      then resetDatabase conn
      else return ()
    ensureTrackingTable conn
    -- List and sort migration files
    let migrationsDir = "db/migrations"
    files <- listDirectory migrationsDir
    let sqlFiles = sort $ filter (\f -> ".sql" `isSuffixOf` f) files
    if null sqlFiles
      then putStrLn "No migration files found."
      else return ()
    mapM_ (applyIfNeeded conn migrationsDir) sqlFiles
    putStrLn "Migrations complete."
  where
    applyIfNeeded c dir filename = do
      let version = T.pack (takeBaseName filename)
          filepath = dir </> filename
      applied <- isApplied c version
      if applied
        then putStrLn ("  == " <> T.unpack version <> " (already applied)")
        else applyMigration c filepath version
