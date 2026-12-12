module Gremlin.OpenSSH
  ( encodeOpenSshEd25519PublicBlob
  , encodeOpenSshEd25519PublicText
  , parseOpenSshEd25519PublicText
  , parseOpenSshEd25519PrivatePem
  , encodeBase64Url
  , decodeBase64Url
  , sshBytes
  ) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import qualified Data.Binary.Get as Get
import Data.Bits ((.&.), shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word32, Word8)

-- | Encode a raw 32-byte Ed25519 public key into the SSH wire blob format.
encodeOpenSshEd25519PublicBlob :: BS.ByteString -> BS.ByteString
encodeOpenSshEd25519PublicBlob keyBytes = sshString "ssh-ed25519" <> sshBytes keyBytes

-- | Encode a raw 32-byte Ed25519 public key into the @ssh-ed25519 <base64>@
-- authorized_keys text form.
encodeOpenSshEd25519PublicText :: BS.ByteString -> Text
encodeOpenSshEd25519PublicText keyBytes =
  "ssh-ed25519 " <> Text.decodeUtf8 (Base64.encode (encodeOpenSshEd25519PublicBlob keyBytes))

-- | Parse an OpenSSH @ssh-ed25519@ public key purely from text, returning the
-- raw 32-byte Ed25519 public key.
parseOpenSshEd25519PublicText :: Text -> Either String BS.ByteString
parseOpenSshEd25519PublicText input =
  case Text.words (Text.strip input) of
    keyType : encoded : _ | keyType == "ssh-ed25519" -> do
      blob <- decodeBase64Text encoded
      case Get.runGetOrFail getPublicBlob (LBS.fromStrict blob) of
        Left (_, _, message) -> Left message
        Right (rest, _, publicKeyBytes)
          | not (LBS.null rest) -> Left "trailing bytes in OpenSSH public key"
          | otherwise -> Right publicKeyBytes
    _ -> Left "expected an OpenSSH ssh-ed25519 public key"

-- | Parse an unencrypted OpenSSH PEM private key (@openssh-key-v1@), returning
-- @(publicKey32, secretKey64)@.
parseOpenSshEd25519PrivatePem :: BS.ByteString -> Either String (BS.ByteString, BS.ByteString)
parseOpenSshEd25519PrivatePem pemBytes = do
  raw <- decodePrivatePem pemBytes
  parseOpenSshPrivate raw

decodePrivatePem :: BS.ByteString -> Either String BS.ByteString
decodePrivatePem bytes = do
  let bodyLines = filter (not . BS8.isPrefixOf "-----") (BS8.lines (BS8.filter (/= '\r') bytes))
  whenEither (null bodyLines) "invalid OpenSSH private-key armor"
  first id (Base64.decode (BS.concat bodyLines))

parseOpenSshPrivate :: BS.ByteString -> Either String (BS.ByteString, BS.ByteString)
parseOpenSshPrivate bytes = case Get.runGetOrFail getOuter (LBS.fromStrict bytes) of
  Left (_, _, message) -> Left message
  Right (rest, _, result)
    | not (LBS.null rest) -> Left "trailing bytes in OpenSSH private key"
    | otherwise -> Right result
 where
  getOuter = do
    magic <- Get.getByteString 15
    unless (magic == "openssh-key-v1\NUL") (fail "not an OpenSSH private key")
    cipher <- getSshString
    kdf <- getSshString
    _kdfOptions <- getSshString
    unless (cipher == "none" && kdf == "none") (fail "passphrase-protected identities are not supported")
    keyCount <- Get.getWord32be
    unless (keyCount == 1) (fail "expected exactly one OpenSSH private key")
    outerPublicBlob <- getSshString
    privateBlock <- getSshString
    outerPublic <- case Get.runGetOrFail getPublicBlob (LBS.fromStrict outerPublicBlob) of
      Left (_, _, message) -> fail message
      Right (_, _, value) -> pure value
    case Get.runGetOrFail getPrivateBlock (LBS.fromStrict privateBlock) of
      Left (_, _, message) -> fail message
      Right (_, _, (innerPublic, secretKey)) -> do
        unless (outerPublic == innerPublic) (fail "OpenSSH public/private key mismatch")
        pure (innerPublic, secretKey)
  getPrivateBlock = do
    check1 <- Get.getWord32be
    check2 <- Get.getWord32be
    unless (check1 == check2) (fail "OpenSSH private-key checkints do not match")
    keyType <- getSshString
    unless (keyType == "ssh-ed25519") (fail "only Ed25519 identities are supported")
    publicKey <- getSshString
    secretKey <- getSshString
    unless (BS.length publicKey == 32) (fail "invalid Ed25519 public-key length")
    unless (BS.length secretKey == 64) (fail "invalid Ed25519 private-key length")
    _comment <- getSshString
    pure (publicKey, secretKey)

getPublicBlob :: Get.Get BS.ByteString
getPublicBlob = do
  keyType <- getSshString
  unless (keyType == "ssh-ed25519") (fail "only Ed25519 public keys are supported")
  publicKey <- getSshString
  unless (BS.length publicKey == 32) (fail "invalid Ed25519 public-key length")
  pure publicKey

getSshString :: Get.Get BS.ByteString
getSshString = do
  size <- Get.getWord32be
  Get.getByteString (fromIntegral size)

sshString :: BS.ByteString -> BS.ByteString
sshString = sshBytes

sshBytes :: BS.ByteString -> BS.ByteString
sshBytes value = word32be (fromIntegral (BS.length value)) <> value

word32be :: Word32 -> BS.ByteString
word32be value = BS.pack
  [ fromIntegral (value `shiftR` 24 .&. 0xff)
  , fromIntegral (value `shiftR` 16 .&. 0xff)
  , fromIntegral (value `shiftR` 8 .&. 0xff)
  , fromIntegral (value .&. 0xff)
  ]

-- | Unpadded RFC 4648 §5 base64url encoder.
encodeBase64Url :: BS.ByteString -> Text
encodeBase64Url = Text.decodeUtf8 . BS.takeWhile (/= equals) . BS.map toUrl . Base64.encode
 where
  equals = fromIntegral (fromEnum '=') :: Word8
  toUrl byte
    | byte == fromIntegral (fromEnum '+') = fromIntegral (fromEnum '-')
    | byte == fromIntegral (fromEnum '/') = fromIntegral (fromEnum '_')
    | otherwise = byte

-- | Strict unpadded canonical RFC 4648 §5 base64url decoder.
decodeBase64Url :: Text -> Either String BS.ByteString
decodeBase64Url value = do
  let raw = Text.encodeUtf8 value
  whenEither (BS.any (not . isBase64UrlByte) raw) "invalid base64url character"
  whenEither (BS.length raw `mod` 4 == 1) "invalid base64url length"
  decoded <- Base64.decode (padded (BS.map fromUrl raw))
  whenEither (encodeBase64Url decoded /= value) "non-canonical base64url encoding"
  Right decoded
 where
  isBase64UrlByte byte =
    (byte >= 65 && byte <= 90) ||    -- 'A'..'Z'
    (byte >= 97 && byte <= 122) ||   -- 'a'..'z'
    (byte >= 48 && byte <= 57) ||    -- '0'..'9'
    byte == 45 || byte == 95         -- '-', '_'
  fromUrl byte
    | byte == fromIntegral (fromEnum '-') = fromIntegral (fromEnum '+')
    | byte == fromIntegral (fromEnum '_') = fromIntegral (fromEnum '/')
    | otherwise = byte
  padded bytes = bytes <> BS.replicate ((4 - BS.length bytes `mod` 4) `mod` 4) (fromIntegral (fromEnum '='))

decodeBase64Text :: Text -> Either String BS.ByteString
decodeBase64Text = Base64.decode . Text.encodeUtf8

whenEither :: Bool -> String -> Either String ()
whenEither condition message = if condition then Left message else Right ()
