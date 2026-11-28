{-# LANGUAGE CPP #-}

module Gremlin.Identity
  ( Identity (..)
  , PublicIdentity (..)
  , gremlinHomeDirectory
  , defaultIdentityPath
  , ensureDefaultIdentity
  , loadIdentity
  , loadPublicIdentity
  , encodeBase64Url
  , decodeBase64Url
  ) where

import Control.Exception (onException)
import Control.Monad (unless, when)
import qualified Data.Binary.Get as Get
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Bifunctor (first)
import Data.Bits ((.&.), shiftR)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word32, Word8)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getHomeDirectory
  , removeFile
  , renameFile
  )
#ifdef mingw32_HOST_OS
import Data.Maybe (catMaybes)
import System.Directory (pathIsSymbolicLink)
import System.Environment (lookupEnv)
#endif
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory)
#ifndef mingw32_HOST_OS
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile, isSymbolicLink, setFileMode)
#endif
import System.Process (readProcessWithExitCode)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import Gremlin.Crypto (randomBytes, sha256)

data PublicIdentity = PublicIdentity
  { publicIdentityKey :: !BS.ByteString
  , publicIdentityBlob :: !BS.ByteString
  , publicIdentityText :: !Text
  , publicIdentityFingerprint :: !Text
  }
  deriving stock (Eq, Show)

data Identity = Identity
  { identityPath :: !FilePath
  , identityPublic :: !PublicIdentity
  , identitySecretKey :: !BS.ByteString
  }
  deriving stock (Eq, Show)

gremlinHomeDirectory :: IO FilePath
#ifdef mingw32_HOST_OS
gremlinHomeDirectory = do
  userProfile <- lookupEnv "USERPROFILE"
  homeEnv <- lookupEnv "HOME"
  case filter (not . null) (catMaybes [userProfile, homeEnv]) of
    override : _ -> pure override
    [] -> getHomeDirectory
#else
gremlinHomeDirectory = getHomeDirectory
#endif

defaultIdentityPath :: IO FilePath
defaultIdentityPath = do
  home <- gremlinHomeDirectory
  pure (home </> ".gremlin" </> "keys" </> "id_default")

ensureDefaultIdentity :: IO FilePath
ensureDefaultIdentity = do
  path <- defaultIdentityPath
  let root = takeDirectory (takeDirectory path)
      keys = takeDirectory path
  createDirectoryIfMissing True keys
  setPrivateDirectoryMode root
  setPrivateDirectoryMode keys
  withFileLock (keys </> ".identity.lock") Exclusive $ \_ -> ensureAt path
  pure path
 where
  ensureAt path = do
    privateExists <- doesFileExist path
    publicExists <- doesFileExist (path <> ".pub")
    when privateExists (validateRegular "private identity" path)
    when publicExists (validateRegular "public identity" (path <> ".pub"))
    unless privateExists $ do
      when publicExists $ ioError (userError ("refusing to replace orphaned public key: " <> path <> ".pub"))
      suffix <- Text.unpack . encodeBase64Url <$> randomBytes 12
      let temporary = path <> ".tmp-" <> suffix
          cleanup = do
            removeIfPresent temporary
            removeIfPresent (temporary <> ".pub")
      (status, _, errors) <- readProcessWithExitCode "ssh-keygen"
        ["-q", "-t", "ed25519", "-N", "", "-C", "gremlin default identity", "-f", temporary] ""
      case status of
        ExitSuccess -> (do
          raced <- doesFileExist path
          when raced (ioError (userError ("identity appeared during initialization: " <> path)))
          setPrivateFileMode temporary
          setPublicFileMode (temporary <> ".pub")
          renameFile temporary path
          renameFile (temporary <> ".pub") (path <> ".pub")) `onException` cleanup
        ExitFailure _ -> ioError (userError ("ssh-keygen failed: " <> errors))
    when (privateExists && not publicExists) $ do
      (status, publicText, errors) <- readProcessWithExitCode "ssh-keygen" ["-y", "-f", path] ""
      case status of
        ExitSuccess -> writeFile (path <> ".pub") (Text.unpack (Text.strip (Text.pack publicText)) <> " gremlin default identity\n")
        ExitFailure _ -> ioError (userError ("ssh-keygen could not reconstruct the public key: " <> errors))
    setPrivateFileMode path
    whenM (doesFileExist (path <> ".pub")) (setPublicFileMode (path <> ".pub"))
  whenM action consequence = action >>= (`when` consequence)
  validateRegular = validateRegularFile
  removeIfPresent file = doesFileExist file >>= \exists -> when exists (removeFile file)

loadIdentity :: FilePath -> IO Identity
loadIdentity path = do
  validateRegularFile "identity" path
  pem <- BS.readFile path
  decoded <- either (ioError . userError) pure (decodePrivatePem pem)
  (publicKey, secretKey) <- either (ioError . userError) pure (parseOpenSshPrivate decoded)
  public <- publicFromKey publicKey
  pure Identity
    { identityPath = path
    , identityPublic = public
    , identitySecretKey = secretKey
    }

validateRegularFile :: String -> FilePath -> IO ()
#ifdef mingw32_HOST_OS
validateRegularFile label path = do
  exists <- doesFileExist path
  symbolic <- if exists then pathIsSymbolicLink path else pure False
  unless (exists && not symbolic) $
    ioError (userError (label <> " is not a regular, non-symlink file: " <> path))

setPrivateDirectoryMode, setPrivateFileMode, setPublicFileMode :: FilePath -> IO ()
setPrivateDirectoryMode _ = pure ()
setPrivateFileMode _ = pure ()
setPublicFileMode _ = pure ()
#else
validateRegularFile label path = do
  status <- getSymbolicLinkStatus path
  unless (isRegularFile status && not (isSymbolicLink status)) $
    ioError (userError (label <> " is not a regular, non-symlink file: " <> path))

setPrivateDirectoryMode, setPrivateFileMode, setPublicFileMode :: FilePath -> IO ()
setPrivateDirectoryMode path = setFileMode path 0o700
setPrivateFileMode path = setFileMode path 0o600
setPublicFileMode path = setFileMode path 0o644
#endif

loadPublicIdentity :: FilePath -> IO PublicIdentity
loadPublicIdentity pathOrKey = do
  isFile <- doesFileExist pathOrKey
  input <- if isFile then Text.strip . Text.pack <$> readFile pathOrKey else pure (Text.pack pathOrKey)
  case Text.words input of
    keyType : encoded : _ | keyType == "ssh-ed25519" -> do
      blob <- either (ioError . userError) pure (decodeBase64Text encoded)
      case Get.runGetOrFail getPublicBlob (LBS.fromStrict blob) of
        Left (_, _, message) -> ioError (userError message)
        Right (rest, _, publicKey)
          | not (LBS.null rest) -> ioError (userError "trailing bytes in OpenSSH public key")
          | otherwise -> publicFromKey publicKey
    _ -> ioError (userError "expected an OpenSSH ssh-ed25519 public key or public-key file")

publicFromKey :: BS.ByteString -> IO PublicIdentity
publicFromKey publicKey = do
  unless (BS.length publicKey == 32) (ioError (userError "Ed25519 public key must be 32 bytes"))
  let blob = sshString "ssh-ed25519" <> sshBytes publicKey
      encoded = Text.decodeUtf8 (Base64.encode blob)
      publicText = "ssh-ed25519 " <> encoded
  digest <- sha256 blob
  pure PublicIdentity
    { publicIdentityKey = publicKey
    , publicIdentityBlob = blob
    , publicIdentityText = publicText
    , publicIdentityFingerprint = "SHA256:" <> encodeBase64Url digest
    }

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

encodeBase64Url :: BS.ByteString -> Text
encodeBase64Url = Text.decodeUtf8 . BS.takeWhile (/= equals) . BS.map toUrl . Base64.encode
 where
  equals = fromIntegral (fromEnum '=') :: Word8
  toUrl byte
    | byte == fromIntegral (fromEnum '+') = fromIntegral (fromEnum '-')
    | byte == fromIntegral (fromEnum '/') = fromIntegral (fromEnum '_')
    | otherwise = byte

decodeBase64Url :: Text -> Either String BS.ByteString
decodeBase64Url value = Base64.decode (padded (BS.map fromUrl (Text.encodeUtf8 value)))
 where
  fromUrl byte
    | byte == fromIntegral (fromEnum '-') = fromIntegral (fromEnum '+')
    | byte == fromIntegral (fromEnum '_') = fromIntegral (fromEnum '/')
    | otherwise = byte
  padded bytes = bytes <> BS.replicate ((4 - BS.length bytes `mod` 4) `mod` 4) (fromIntegral (fromEnum '='))

decodeBase64Text :: Text -> Either String BS.ByteString
decodeBase64Text = Base64.decode . Text.encodeUtf8

whenEither :: Bool -> String -> Either String ()
whenEither condition message = if condition then Left message else Right ()
