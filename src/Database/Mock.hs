{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- | In-memory mock database for testing.
-- Implements the Database effect using State (Map ...) instead of PostgreSQL.
module Database.Mock
  ( MockDb(..)
  , emptyMockDb
  , runDatabaseMock
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Polysemy
import Polysemy.State

import Database (SessionRow(..), OrderRow(..))
import Database.Effects (Database(..))
import Types.Event (Event(..))
import Types.User (User(..), Role(..))
import Types.Pass (Pass(..), PassType(..))

-- | In-memory database state.
data MockDb = MockDb
  { mockUsers         :: Map Text User          -- keyed by email
  , mockEvents        :: Map Int Event          -- keyed by id
  , mockPasses        :: Map Int Pass           -- keyed by id
  , mockSessions      :: Map Text SessionRow    -- keyed by token
  , mockOrders        :: [OrderRow]
  , mockVerifications :: Map Text (Int, Int)    -- token -> (verifId, userId)
  , nextId            :: Int
  } deriving (Show)

emptyMockDb :: MockDb
emptyMockDb = MockDb M.empty M.empty M.empty M.empty [] M.empty 1

-- | Run Database effects against an in-memory mock.
-- Requires 'State MockDb' in the effect row.
runDatabaseMock :: Member (State MockDb) r => Sem (Database ': r) a -> Sem r a
runDatabaseMock = interpret $ \case
  -- User operations
  FindUserByEmail email -> do
    db <- get @MockDb
    return $ M.lookup email (mockUsers db)

  FindUserByEmailForAuth email -> do
    db <- get @MockDb
    -- Mock doesn't store password hashes, return Nothing
    return Nothing

  FindUserById uid -> do
    db <- get @MockDb
    return $ find (\u -> usrId u == uid) (M.elems (mockUsers db))
    where
      find _ [] = Nothing
      find p (x:xs) = if p x then Just x else find p xs

  CreateUser email _hash role -> do
    db <- get @MockDb
    let uid = nextId db
        user = User uid email role
    modify $ \d -> d
      { mockUsers = M.insert email user (mockUsers d)
      , nextId = uid + 1
      }
    return uid

  MarkUserVerified uid -> do
    modify $ \d -> d
      { mockUsers = M.map (\u -> if usrId u == uid then u else u) (mockUsers d)
      }

  -- Event operations
  GetAllEvents -> do
    db <- get @MockDb
    return $ M.elems (mockEvents db)

  GetEventById eid -> do
    db <- get @MockDb
    return $ M.lookup eid (mockEvents db)

  GetEventsByCategory cat -> do
    db <- get @MockDb
    return $ filter (\e -> evCategory e == cat) (M.elems (mockEvents db))

  UpdateEvent eid title date place category -> do
    modify $ \d -> d
      { mockEvents = M.adjust (\e -> e { evTitle = title, evDate = date, evPlace = place, evCategory = category }) eid (mockEvents d)
      }

  -- Pass operations
  CreatePass mUid mCode ptype total remaining -> do
    db <- get @MockDb
    let pid = nextId db
        pass = Pass pid ptype total remaining mCode
    modify $ \d -> d
      { mockPasses = M.insert pid pass (mockPasses d)
      , nextId = pid + 1
      }
    return pid

  FindPassByCode code -> do
    db <- get @MockDb
    return $ find (\p -> psPassCode p == Just code) (M.elems (mockPasses db))
    where
      find _ [] = Nothing
      find p (x:xs) = if p x then Just x else find p xs

  FindPassById pid -> do
    db <- get @MockDb
    return $ M.lookup pid (mockPasses db)

  GetUserPasses _uid -> do
    db <- get @MockDb
    return $ M.elems (mockPasses db)

  UsePass pid -> do
    modify $ \d -> d
      { mockPasses = M.adjust (\p -> p { psRemainingClasses = psRemainingClasses p - 1 }) pid (mockPasses d)
      }

  -- Order operations
  CreateOrder mUid mPid eid -> do
    db <- get @MockDb
    let oid = nextId db
        order = OrderRow oid mUid mPid eid "2024-01-01 00:00:00"
    modify $ \d -> d
      { mockOrders = order : mockOrders d
      , nextId = oid + 1
      }
    return oid

  GetUserOrders uid -> do
    db <- get @MockDb
    return $ filter (\o -> orUserId o == Just uid) (mockOrders db)

  -- Session operations
  CreateSession token uid expires -> do
    let session = SessionRow token uid expires
    modify $ \d -> d
      { mockSessions = M.insert token session (mockSessions d)
      }

  FindSession token -> do
    db <- get @MockDb
    return $ M.lookup token (mockSessions db)

  DeleteSession token -> do
    modify $ \d -> d
      { mockSessions = M.delete token (mockSessions d)
      }

  -- Email verification
  CreateEmailVerification uid token -> do
    db <- get @MockDb
    let vid = nextId db
    modify $ \d -> d
      { mockVerifications = M.insert token (vid, uid) (mockVerifications d)
      , nextId = vid + 1
      }

  FindVerificationByToken token -> do
    db <- get @MockDb
    return $ M.lookup token (mockVerifications db)
