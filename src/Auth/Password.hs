module Auth.Password
  ( hp
  , vp
  , toHexText
  , fromHexText
  , getRandomBytes
  ) where

import Crypto.Hash.SHA256 (hash)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import System.IO (IOMode (..), withBinaryFile)
import System.IO qualified as IO

-- Generate random bytes from /dev/urandom.
getRandomBytes :: Int -> IO ByteString
getRandomBytes n = withBinaryFile "/dev/urandom" ReadMode $ \h ->
  BL.toStrict <$> BL.hGet h (fromIntegral n)

-- Hex encode a ByteString to a Text (lowercase)
toHexText :: ByteString -> Text
toHexText bs = T.pack $ go (BL.unpack (BL.fromStrict bs))
  where
    go [] = []
    go (b:rest) =
      let high = b `div` 16
          low  = b `mod` 16
      in  hexChar high : hexChar low : go rest
    hexChar :: Word8 -> Char
    hexChar n
      | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral (n - 10))

-- Hex decode a Text to a ByteString
fromHexText :: Text -> Either String ByteString
fromHexText t = do
  let chars = T.unpack t
  if even (length chars)
    then Right $ BL.toStrict $ BL.pack $ go chars
    else Left "Odd-length hex string"
  where
    go [] = []
    go (a:b:rest) = (hexVal a * 16 + hexVal b) : go rest
    go _ = []
    hexVal :: Char -> Word8
    hexVal c
      | c >= '0' && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
      | c >= 'a' && c <= 'f' = fromIntegral (fromEnum c - fromEnum 'a' + 10)
      | c >= 'A' && c <= 'F' = fromIntegral (fromEnum c - fromEnum 'A' + 10)
      | otherwise = 0

-- Hash a password with a random salt using SHA-256.
-- Format: saltHex$hashHex
hp :: Text -> IO Text
hp password = do
  salt <- getRandomBytes 16
  let saltHex = toHexText salt
      combined = encodeUtf8 password <> salt
      hashBytes = hash combined
      hashHex = toHexText hashBytes
  return (saltHex <> "$" <> hashHex)

-- Verify a password against a stored hash.
vp :: Text -> Text -> IO Bool
vp password storedHash = do
  let parts = T.splitOn "$" storedHash
  case parts of
    [saltHex, hashHex] ->
      case fromHexText saltHex of
        Left _ -> return False
        Right saltBytes -> do
          let combined = encodeUtf8 password <> saltBytes
              computedHex = toHexText (hash combined)
          return (computedHex == hashHex)
    _ -> return False
