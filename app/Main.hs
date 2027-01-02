module Main (main) where

import Data.Text qualified as T
import Database
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Routes (app, getEmailConfigIO)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Web.Scotty (scotty)

import Auth.Password (hp)
import Types.User (Role (..))

main :: IO ()
main = do
  port <- maybe 8080 id . (>>= readMaybe) <$> lookupEnv "PORT"
  putStrLn ("listening on port " <> show port)
  mEmailConfig <- getEmailConfigIO
  withDb $ \conn -> do
    -- Seed admin user (auto-verified)
    adminEmail <- lookupEnv "ADMIN_EMAIL"
    adminPassword <- lookupEnv "ADMIN_PASSWORD"
    case (adminEmail, adminPassword) of
      (Just email, Just password) -> do
        let emailText = T.pack email
            passwordText = T.pack password
        existingAdmins <- PG.query_ conn ("SELECT id FROM users WHERE role = 'admin' LIMIT 1" :: PG.Query) :: IO [Only Int]
        if null existingAdmins
          then do
            hash <- hp passwordText
            _ <- PG.execute conn
              "INSERT INTO users (email, password_hash, role, verified) VALUES (?, ?, ?, TRUE)"
              (emailText, hash, Admin)
            putStrLn "Seeded admin user"
          else return ()
      _ -> return ()
    existing <- getEvents conn
    if null existing
      then do
        putStrLn "Seeding database with sample events..."
        let seedEvents :: [(T.Text, T.Text, T.Text, T.Text)]
            seedEvents =
              [ ("Yin Yoga", "Sat 14 Nov - 20:00 - 21:15", "Liphook Village Hall", "yoga")
              , ("Men's Vinyasa Yoga", "Thu 5 Dec - 20:00 - 21:14", "St. Michael's Hall, Hammer", "yoga")
              , ("Men's Rage Club", "Tue 3rd Jan - 19:30 - 21:30", "Online", "yoga")
              , ("Feel for our children, feel for the world", "Sun 10th Feb - 10:00 - 12:00", "Liphook Millenium Centre", "possibility-management")
              ]
        mapM_ (\(t, d, p, c) -> PG.execute conn "INSERT INTO events (title, date, place, category) VALUES (?, ?, ?, ?)" (t, d, p, c)) seedEvents
      else return ()
  scotty port (app mEmailConfig)
