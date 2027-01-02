module Types.Pass
  ( Pass (..)
  , PassRow (..)
  , PassType (..)
  , toPass
  ) where

import Data.Text (Text)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field, RowParser)
import Database.PostgreSQL.Simple.ToField (ToField (..))

data PassType = Pass5 | Pass10
  deriving (Eq, Show, Read)

instance ToField PassType where
  toField Pass5  = toField ("5-class" :: Text)
  toField Pass10 = toField ("10-class" :: Text)

data Pass = Pass
  { psId               :: Int
  , psPassType         :: PassType
  , psTotalClasses     :: Int
  , psRemainingClasses :: Int
  , psPassCode         :: Maybe Text
  } deriving (Show)

data PassRow = PassRow
  { prId               :: Int
  , prUserId           :: Maybe Int
  , prPassCode         :: Maybe Text
  , prPassType         :: PassType
  , prTotalClasses     :: Int
  , prRemainingClasses :: Int
  , prCreatedAt        :: Text
  }

instance FromRow PassRow where
  fromRow = do
    id'         <- field
    mUserId     <- field
    mCode       <- field
    passTypeStr <- field :: RowParser Text
    total       <- field
    remaining   <- field
    created     <- field
    let passType = case passTypeStr of
          "10-class" -> Pass10
          _          -> Pass5
    return (PassRow id' mUserId mCode passType total remaining created)

toPass :: PassRow -> Pass
toPass row = Pass
  { psId               = prId row
  , psPassType         = prPassType row
  , psTotalClasses     = prTotalClasses row
  , psRemainingClasses = prRemainingClasses row
  , psPassCode         = prPassCode row
  }
