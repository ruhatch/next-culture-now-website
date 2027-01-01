module Types.User
  ( User (..)
  , UserRow (..)
  , Role (..)
  , toUser
  ) where

import Data.Text (Text)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field, RowParser)
import Database.PostgreSQL.Simple.ToField (ToField (..))

data Role = Admin | Attendee
  deriving (Eq, Show, Read)

instance ToField Role where
  toField Admin    = toField ("admin" :: Text)
  toField Attendee = toField ("attendee" :: Text)

data User = User
  { usrId    :: Int
  , usrEmail :: Text
  , usrRole  :: Role
  } deriving (Show)

data UserRow = UserRow
  { urId           :: Int
  , urEmail        :: Text
  , urPasswordHash :: Text
  , urRole         :: Role
  , urVerified     :: Bool
  }

instance FromRow UserRow where
  fromRow = do
    id'     <- field
    email   <- field
    pwHash  <- field
    roleStr <- field :: RowParser Text
    verified <- field
    let role = case roleStr of
          "admin" -> Admin
          _       -> Attendee
    return (UserRow id' email pwHash role verified)

toUser :: UserRow -> User
toUser row = User
  { usrId    = urId row
  , usrEmail = urEmail row
  , usrRole  = urRole row
  }
