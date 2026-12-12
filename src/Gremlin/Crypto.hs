{-# LANGUAGE ForeignFunctionInterface #-}

module Gremlin.Crypto
  ( CryptoError (..)
  , Ed25519PublicKey
  , mkEd25519PublicKey
  , ed25519PublicKeyBytes
  , Ed25519SecretKey
  , mkEd25519SecretKey
  , Ed25519Signature
  , mkEd25519Signature
  , ed25519SignatureBytes
  , X25519PublicKey
  , X25519SecretKey
  , AeadKey
  , mkAeadKey
  , generateAeadKey
  , AeadNonce
  , mkAeadNonce
  , generateAeadNonce
  , aeadNonceBytes
  , AssociatedData (..)
  , randomBytes
  , sha256
  , hmacSha256
  , hkdfSha256
  , signDetached
  , verifyDetached
  , ed25519PublicToX25519
  , ed25519SecretToX25519
  , sealTo
  , openSeal
  , aeadEncrypt
  , aeadDecrypt
  ) where

import Control.Exception (Exception, evaluate, throwIO)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.Bits (xor)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..), CULLong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import System.IO.Unsafe (unsafePerformIO)

newtype CryptoError = CryptoError { cryptoErrorMessage :: Text }
  deriving stock (Eq, Show)

instance Exception CryptoError

foreign import ccall unsafe "sodium_init"
  c_sodium_init :: IO CInt

foreign import ccall unsafe "randombytes_buf"
  c_randombytes_buf :: Ptr Word8 -> CSize -> IO ()

foreign import ccall unsafe "crypto_hash_sha256"
  c_sha256 :: Ptr Word8 -> Ptr Word8 -> CULLong -> IO CInt

foreign import ccall unsafe "crypto_sign_ed25519_detached"
  c_signDetached :: Ptr Word8 -> Ptr CULLong -> Ptr Word8 -> CULLong -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_sign_ed25519_verify_detached"
  c_verifyDetached :: Ptr Word8 -> Ptr Word8 -> CULLong -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_sign_ed25519_pk_to_curve25519"
  c_pkToCurve :: Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_sign_ed25519_sk_to_curve25519"
  c_skToCurve :: Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_box_seal"
  c_boxSeal :: Ptr Word8 -> Ptr Word8 -> CULLong -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_box_seal_open"
  c_boxSealOpen :: Ptr Word8 -> Ptr Word8 -> CULLong -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_aead_xchacha20poly1305_ietf_encrypt"
  c_aeadEncrypt
    :: Ptr Word8 -> Ptr CULLong -> Ptr Word8 -> CULLong
    -> Ptr Word8 -> CULLong -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "crypto_aead_xchacha20poly1305_ietf_decrypt"
  c_aeadDecrypt
    :: Ptr Word8 -> Ptr CULLong -> Ptr Word8 -> Ptr Word8 -> CULLong
    -> Ptr Word8 -> CULLong -> Ptr Word8 -> Ptr Word8 -> IO CInt

sodiumReady :: ()
sodiumReady = unsafePerformIO $ do
  result <- c_sodium_init
  when (result < 0) (throwIO (CryptoError "libsodium initialization failed"))
  pure ()
{-# NOINLINE sodiumReady #-}

ensureSodium :: IO ()
ensureSodium = evaluate sodiumReady

randomBytes :: Int -> IO BS.ByteString
randomBytes size = do
  ensureSodium
  when (size < 0) (throwIO (CryptoError "negative random byte count"))
  BSI.create size $ \output -> c_randombytes_buf output (fromIntegral size)

sha256 :: BS.ByteString -> IO BS.ByteString
sha256 input = do
  ensureSodium
  withBytes input $ \inputPtr inputLength ->
    checkedCreate 32 $ \output ->
      c_sha256 output inputPtr (fromIntegral inputLength)

hkdfSha256 :: BS.ByteString -> BS.ByteString -> BS.ByteString -> IO BS.ByteString
hkdfSha256 salt info inputKeyMaterial = do
  -- RFC 5869 uses the salt directly as an HMAC key.  libsodium's
  -- crypto_auth_hmacsha256 convenience function accepts only 32-byte keys,
  -- so use the ordinary HMAC construction here rather than changing the salt.
  pseudoRandomKey <- hmacSha256 salt inputKeyMaterial
  hmacSha256 pseudoRandomKey (info <> BS.singleton 1)

hmacSha256 :: BS.ByteString -> BS.ByteString -> IO BS.ByteString
hmacSha256 key message = do
  shortened <- if BS.length key > blockSize then sha256 key else pure key
  let padded = shortened <> BS.replicate (blockSize - BS.length shortened) 0
      innerPad = BS.map (`xor` 0x36) padded
      outerPad = BS.map (`xor` 0x5c) padded
  inner <- sha256 (innerPad <> message)
  sha256 (outerPad <> inner)
 where
  blockSize = 64

newtype Ed25519PublicKey = Ed25519PublicKey {ed25519PublicKeyBytes :: BS.ByteString}
  deriving stock (Eq, Show)

mkEd25519PublicKey :: BS.ByteString -> Either String Ed25519PublicKey
mkEd25519PublicKey bytes
  | BS.length bytes == 32 = Right (Ed25519PublicKey bytes)
  | otherwise = Left "Ed25519 public key must be 32 bytes"

newtype Ed25519SecretKey = Ed25519SecretKey BS.ByteString
  deriving stock (Eq)

instance Show Ed25519SecretKey where
  show _ = "<Ed25519SecretKey>"

mkEd25519SecretKey :: BS.ByteString -> Either String Ed25519SecretKey
mkEd25519SecretKey bytes
  | BS.length bytes == 64 = Right (Ed25519SecretKey bytes)
  | otherwise = Left "Ed25519 secret key must be 64 bytes"

newtype Ed25519Signature = Ed25519Signature {ed25519SignatureBytes :: BS.ByteString}
  deriving stock (Eq, Show)

mkEd25519Signature :: BS.ByteString -> Either String Ed25519Signature
mkEd25519Signature bytes
  | BS.length bytes == 64 = Right (Ed25519Signature bytes)
  | otherwise = Left "Ed25519 signature must be 64 bytes"

newtype X25519PublicKey = X25519PublicKey BS.ByteString
  deriving stock (Eq, Show)

newtype X25519SecretKey = X25519SecretKey BS.ByteString
  deriving stock (Eq)

instance Show X25519SecretKey where
  show _ = "<X25519SecretKey>"

newtype AeadKey = AeadKey BS.ByteString
  deriving stock (Eq)

instance Show AeadKey where
  show _ = "<AeadKey>"

mkAeadKey :: BS.ByteString -> Either String AeadKey
mkAeadKey bytes
  | BS.length bytes == 32 = Right (AeadKey bytes)
  | otherwise = Left "XChaCha20-Poly1305 key must be 32 bytes"

generateAeadKey :: IO AeadKey
generateAeadKey = AeadKey <$> randomBytes 32

newtype AeadNonce = AeadNonce {aeadNonceBytes :: BS.ByteString}
  deriving stock (Eq, Show)

mkAeadNonce :: BS.ByteString -> Either String AeadNonce
mkAeadNonce bytes
  | BS.length bytes == 24 = Right (AeadNonce bytes)
  | otherwise = Left "XChaCha20-Poly1305 nonce must be 24 bytes"

generateAeadNonce :: IO AeadNonce
generateAeadNonce = AeadNonce <$> randomBytes 24

newtype AssociatedData = AssociatedData {associatedDataBytes :: BS.ByteString}
  deriving stock (Eq, Show)

signDetached :: Ed25519SecretKey -> BS.ByteString -> IO Ed25519Signature
signDetached (Ed25519SecretKey secretKey) message = do
  ensureLength "Ed25519 secret key" 64 secretKey
  withBytes secretKey $ \secretPtr _ ->
    withBytes message $ \messagePtr messageLength ->
      alloca $ \actualLength -> do
        signature <- checkedCreateWith 64 $ \output ->
          c_signDetached output actualLength messagePtr (fromIntegral messageLength) secretPtr
        lengthValue <- peek actualLength
        unless (lengthValue == 64) (throwIO (CryptoError "libsodium returned an invalid signature length"))
        pure (Ed25519Signature signature)

verifyDetached :: Ed25519PublicKey -> BS.ByteString -> Ed25519Signature -> IO Bool
verifyDetached (Ed25519PublicKey publicKey) message (Ed25519Signature signature) = do
  ensureSodium
  ensureLength "Ed25519 public key" 32 publicKey
  ensureLength "Ed25519 signature" 64 signature
  withBytes publicKey $ \publicPtr _ ->
    withBytes message $ \messagePtr messageLength ->
      withBytes signature $ \signaturePtr _ ->
        (== 0) <$> c_verifyDetached signaturePtr messagePtr (fromIntegral messageLength) publicPtr

ed25519PublicToX25519 :: Ed25519PublicKey -> IO X25519PublicKey
ed25519PublicToX25519 (Ed25519PublicKey publicKey) = do
  ensureLength "Ed25519 public key" 32 publicKey
  X25519PublicKey <$> withBytes publicKey (\input _ -> checkedCreate 32 (\output -> c_pkToCurve output input))

ed25519SecretToX25519 :: Ed25519SecretKey -> IO X25519SecretKey
ed25519SecretToX25519 (Ed25519SecretKey secretKey) = do
  ensureLength "Ed25519 secret key" 64 secretKey
  X25519SecretKey <$> withBytes secretKey (\input _ -> checkedCreate 32 (\output -> c_skToCurve output input))

sealTo :: X25519PublicKey -> BS.ByteString -> IO BS.ByteString
sealTo (X25519PublicKey recipientPublic) plaintext = do
  ensureLength "X25519 public key" 32 recipientPublic
  withBytes recipientPublic $ \publicPtr _ ->
    withBytes plaintext $ \messagePtr messageLength ->
      checkedCreate (messageLength + 48) $ \output ->
        c_boxSeal output messagePtr (fromIntegral messageLength) publicPtr

openSeal :: X25519PublicKey -> X25519SecretKey -> BS.ByteString -> IO (Maybe BS.ByteString)
openSeal (X25519PublicKey publicKey) (X25519SecretKey secretKey) ciphertext = do
  ensureSodium
  ensureLength "X25519 public key" 32 publicKey
  ensureLength "X25519 secret key" 32 secretKey
  if BS.length ciphertext < 48 then pure Nothing else
    withBytes publicKey $ \publicPtr _ ->
      withBytes secretKey $ \secretPtr _ ->
        withBytes ciphertext $ \cipherPtr cipherLength -> do
          succeeded <- newIORef False
          result <- BSI.createAndTrim (cipherLength - 48) $ \output -> do
            status <- c_boxSealOpen output cipherPtr (fromIntegral cipherLength) publicPtr secretPtr
            when (status == 0) (writeIORef succeeded True)
            pure (if status == 0 then cipherLength - 48 else 0)
          ok <- readIORef succeeded
          pure (if ok then Just result else Nothing)

aeadEncrypt
  :: AeadKey -> AeadNonce -> AssociatedData -> BS.ByteString
  -> IO BS.ByteString
aeadEncrypt (AeadKey key) (AeadNonce nonce) (AssociatedData associatedData) plaintext = do
  ensureLength "XChaCha20-Poly1305 key" 32 key
  ensureLength "XChaCha20-Poly1305 nonce" 24 nonce
  withBytes key $ \keyPtr _ -> withBytes nonce $ \noncePtr _ ->
    withBytes associatedData $ \adPtr adLength ->
      withBytes plaintext $ \messagePtr messageLength ->
        alloca $ \actualLength -> do
          ciphertext <- checkedCreateWith (messageLength + 16) $ \output ->
            c_aeadEncrypt output actualLength messagePtr (fromIntegral messageLength)
              adPtr (fromIntegral adLength) nullPtr noncePtr keyPtr
          lengthValue <- peek actualLength
          unless (fromIntegral lengthValue == messageLength + 16) $
            throwIO (CryptoError "libsodium returned an invalid ciphertext length")
          pure ciphertext

aeadDecrypt
  :: AeadKey -> AeadNonce -> AssociatedData -> BS.ByteString
  -> IO (Maybe BS.ByteString)
aeadDecrypt (AeadKey key) (AeadNonce nonce) (AssociatedData associatedData) ciphertext = do
  ensureSodium
  ensureLength "XChaCha20-Poly1305 key" 32 key
  ensureLength "XChaCha20-Poly1305 nonce" 24 nonce
  if BS.length ciphertext < 16 then pure Nothing else
    withBytes key $ \keyPtr _ -> withBytes nonce $ \noncePtr _ ->
      withBytes associatedData $ \adPtr adLength ->
        withBytes ciphertext $ \cipherPtr cipherLength ->
          alloca $ \actualLength -> do
            succeeded <- newIORef False
            result <- BSI.createAndTrim (cipherLength - 16) $ \output -> do
              status <- c_aeadDecrypt output actualLength nullPtr cipherPtr (fromIntegral cipherLength)
                adPtr (fromIntegral adLength) noncePtr keyPtr
              if status /= 0 then pure 0 else do
                writeIORef succeeded True
                fromIntegral <$> peek actualLength
            ok <- readIORef succeeded
            pure (if ok then Just result else Nothing)

withBytes :: BS.ByteString -> (Ptr Word8 -> Int -> IO a) -> IO a
withBytes bytes action = BS.useAsCStringLen bytes $ \(pointer, size) ->
  action (castPtr pointer) size

checkedCreate :: Int -> (Ptr Word8 -> IO CInt) -> IO BS.ByteString
checkedCreate size action = checkedCreateWith size action

checkedCreateWith :: Int -> (Ptr Word8 -> IO CInt) -> IO BS.ByteString
checkedCreateWith size action = do
  ensureSodium
  statusAndBytes <- BSI.createAndTrim size $ \output -> do
    status <- action output
    pure (if status == 0 then size else 0)
  when (BS.length statusAndBytes /= size) (throwIO (CryptoError "libsodium operation failed"))
  pure statusAndBytes

ensureLength :: String -> Int -> BS.ByteString -> IO ()
ensureLength label expected actual = unless (BS.length actual == expected) $
  throwIO (CryptoError (Text.pack (label <> " must be " <> show expected <> " bytes")))
