{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Domain-level database effect algebra using polysemy.
-- Hides SQL and postgresql-simple behind typed domain operations.
module Database.Effects
  ( Database(..)
  , findUserByEmail
  , findUserByEmailForAuth
  , findUserById
  , createUser
  , markUserVerified
  , getAllEvents
  , getEventById
  , getEventsByCategory
  , updateEvent
  , createPass
  , findPassByCode
  , findPassById
  , getUserPasses
  , usePass
  , createOrder
  , getUserOrders
  , createSession
  , findSession
  , deleteSession
  , createEmailVerification
  , findVerificationByToken
  ) where

import Data.Text (Text)
import Polysemy

import Types.Event (Event)
import Types.User (User, UserRow, Role)
import Types.Pass (Pass, PassType)
import Database (SessionRow, OrderRow)

-- | Domain-level database operations.
-- Each constructor represents a use case, not a SQL query.
data Database m a where
  -- User operations
  FindUserByEmail  :: Text -> Database m (Maybe User)
  FindUserByEmailForAuth :: Text -> Database m (Maybe UserRow)
  FindUserById     :: Int -> Database m (Maybe User)
  CreateUser       :: Text -> Text -> Role -> Database m Int
  MarkUserVerified :: Int -> Database m ()

  -- Event operations
  GetAllEvents        :: Database m [Event]
  GetEventById        :: Int -> Database m (Maybe Event)
  GetEventsByCategory :: Text -> Database m [Event]
  UpdateEvent         :: Int -> Text -> Text -> Text -> Text -> Database m ()

  -- Pass operations
  CreatePass     :: Maybe Int -> Maybe Text -> PassType -> Int -> Int -> Database m Int
  FindPassByCode :: Text -> Database m (Maybe Pass)
  FindPassById   :: Int -> Database m (Maybe Pass)
  GetUserPasses  :: Int -> Database m [Pass]
  UsePass        :: Int -> Database m ()

  -- Order operations
  CreateOrder   :: Maybe Int -> Maybe Int -> Int -> Database m Int
  GetUserOrders :: Int -> Database m [OrderRow]

  -- Session operations
  CreateSession :: Text -> Int -> Text -> Database m ()
  FindSession   :: Text -> Database m (Maybe SessionRow)
  DeleteSession :: Text -> Database m ()

  -- Email verification
  CreateEmailVerification :: Int -> Text -> Database m ()
  FindVerificationByToken :: Text -> Database m (Maybe (Int, Int))

makeSem ''Database
