{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- | PostgreSQL interpretation of the Database effect.
-- Translates domain operations to postgresql-simple queries.
module Database.Postgres
  ( runDatabasePostgres
  ) where

import Data.Text (Text)
import Polysemy
import Polysemy.Embed (Embed)

import Database
import Database.Effects (Database(..))
import Types.Event (toEvent)
import Types.User (toUser)
import Types.Pass (toPass)

-- | Run Database effects against a PostgreSQL backend.
-- Requires 'Embed IO' in the effect row for IO actions.
runDatabasePostgres :: Member (Embed IO) r => Sem (Database ': r) a -> Sem r a
runDatabasePostgres = interpret $ \case
  -- User operations
  FindUserByEmail email -> do
    mRow <- embed $ withDb $ \conn -> getUserByEmail conn email
    return $ fmap toUser mRow

  FindUserByEmailForAuth email ->
    embed $ withDb $ \conn -> getUserByEmail conn email

  FindUserById uid -> do
    mRow <- embed $ withDb $ \conn -> getUserById conn uid
    return $ fmap toUser mRow

  CreateUser email hash role ->
    embed $ withDb $ \conn -> createUser conn email hash role

  MarkUserVerified uid ->
    embed $ withDb $ \conn -> markUserVerified conn uid

  -- Event operations
  GetAllEvents -> do
    rows <- embed $ withDb getEvents
    return $ map toEvent rows

  GetEventById eid -> do
    mRow <- embed $ withDb $ \conn -> getEventById conn eid
    return $ fmap toEvent mRow

  GetEventsByCategory cat -> do
    rows <- embed $ withDb $ \conn -> getEventsByCategory conn cat
    return $ map toEvent rows

  UpdateEvent eid title date place category ->
    embed $ withDb $ \conn -> updateEvent conn eid title date place category

  -- Pass operations
  CreatePass mUid mCode ptype total remaining ->
    embed $ withDb $ \conn -> createPass conn mUid mCode ptype total remaining

  FindPassByCode code -> do
    mRow <- embed $ withDb $ \conn -> getPassByCode conn code
    return $ fmap toPass mRow

  FindPassById pid -> do
    mRow <- embed $ withDb $ \conn -> getPassById conn pid
    return $ fmap toPass mRow

  GetUserPasses uid -> do
    rows <- embed $ withDb $ \conn -> getUserPasses conn uid
    return $ map toPass rows

  UsePass pid ->
    embed $ withDb $ \conn -> usePass conn pid

  -- Order operations
  CreateOrder mUid mPid eid ->
    embed $ withDb $ \conn -> createOrder conn mUid mPid eid

  GetUserOrders uid ->
    embed $ withDb $ \conn -> getUserOrders conn uid

  -- Session operations
  CreateSession token uid expires ->
    embed $ withDb $ \conn -> createSession conn token uid expires

  FindSession token ->
    embed $ withDb $ \conn -> getSession conn token

  DeleteSession token ->
    embed $ withDb $ \conn -> deleteSession conn token

  -- Email verification
  CreateEmailVerification uid token ->
    embed $ withDb $ \conn -> createEmailVerification conn uid token

  FindVerificationByToken token ->
    embed $ withDb $ \conn -> getVerificationByToken conn token
