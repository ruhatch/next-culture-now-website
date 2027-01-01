module Types.Event
  ( Event (..)
  , EventRow (..)
  , toEvent
  ) where

import Data.Text (Text)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)

data Event = Event
  { evId       :: Int
  , evTitle    :: Text
  , evDate     :: Text
  , evPlace    :: Text
  , evCategory :: Text
  } deriving (Show)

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

toEvent :: EventRow -> Event
toEvent row = Event
  { evId       = erId row
  , evTitle    = erTitle row
  , evDate     = erDate row
  , evPlace    = erPlace row
  , evCategory = erCategory row
  }
