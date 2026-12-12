{-# LANGUAGE CPP #-}

module Gremlin.Identity
  ( Identity
  , identityPath
  , identityPublic
  , identitySecretKey
  , PublicIdentity
  , publicIdentityKey
  , publicIdentityBlob
  , publicIdentityText
  , publicIdentityFingerprint
  , gremlinHomeDirectory
  , defaultIdentityPath
  , defaultIdentityPathWithEnv
  , ensureDefaultIdentity
  , ensureDefaultIdentityWithEnv
  , loadIdentity
  , loadPublicIdentity
  , parsePublicIdentityText
  , encodeBase64Url
  , decodeBase64Url
  ) where

import Control.Exception (onException)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , removeFile
  , renameFile
  )
#ifdef mingw32_HOST_OS
import System.Directory (pathIsSymbolicLink)
#endif
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory)
#ifndef mingw32_HOST_OS
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile, isSymbolicLink, setFileMode)
#endif
import System.Process (readProcessWithExitCode)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import Gremlin.Crypto
  ( Ed25519PublicKey
  , Ed25519SecretKey
  , ed25519PublicKeyBytes
  , mkEd25519PublicKey
  , mkEd25519SecretKey
  , sha256
  )
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv, gremlinHomeDirectory)
import Gremlin.OpenSSH
  ( decodeBase64Url
  , encodeBase64Url
  , encodeOpenSshEd25519PublicBlob
  , encodeOpenSshEd25519PublicText
  , parseOpenSshEd25519PrivatePem
  , parseOpenSshEd25519PublicText
  )
import Gremlin.Types (ErrorCode (..), throwGremlinError)

data PublicIdentity = PublicIdentity
  { publicIdentityKey :: !Ed25519PublicKey
  , publicIdentityBlob :: !BS.ByteString
  , publicIdentityText :: !Text
  , publicIdentityFingerprint :: !Text
  }
  deriving stock (Eq, Show)

data Identity = Identity
  { identityPath :: !FilePath
  , identityPublic :: !PublicIdentity
  , identitySecretKey :: !Ed25519SecretKey
  }
  deriving stock (Eq, Show)

defaultIdentityPath :: IO FilePath
defaultIdentityPath = defaultIdentityPathWithEnv defaultHostEnv

defaultIdentityPathWithEnv :: HostEnv -> IO FilePath
defaultIdentityPathWithEnv env = do
  home <- hostHomeDir env
  pure (home </> ".gremlin" </> "keys" </> "id_default")

ensureDefaultIdentity :: IO FilePath
ensureDefaultIdentity = ensureDefaultIdentityWithEnv defaultHostEnv

ensureDefaultIdentityWithEnv :: HostEnv -> IO FilePath
ensureDefaultIdentityWithEnv env = do
  path <- defaultIdentityPathWithEnv env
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
      when publicExists $ throwGremlinError ErrConflict
        ("refusing to replace orphaned public key: " <> Text.pack path <> ".pub")
      suffix <- Text.unpack . encodeBase64Url <$> hostRandomBytes env 12
      let temporary = path <> ".tmp-" <> suffix
          cleanup = do
            removeIfPresent temporary
            removeIfPresent (temporary <> ".pub")
      (status, _, errors) <- readProcessWithExitCode "ssh-keygen"
        ["-q", "-t", "ed25519", "-N", "", "-C", "gremlin default identity", "-f", temporary] ""
      case status of
        ExitSuccess -> (do
          raced <- doesFileExist path
          when raced (throwGremlinError ErrConflict ("identity appeared during initialization: " <> Text.pack path))
          setPrivateFileMode temporary
          setPublicFileMode (temporary <> ".pub")
          renameFile temporary path
          renameFile (temporary <> ".pub") (path <> ".pub")) `onException` cleanup
        ExitFailure _ -> throwGremlinError ErrInternal ("ssh-keygen failed: " <> Text.pack errors)
    when (privateExists && not publicExists) $ do
      (status, publicText, errors) <- readProcessWithExitCode "ssh-keygen" ["-y", "-f", path] ""
      case status of
        ExitSuccess -> writeFile (path <> ".pub") (Text.unpack (Text.strip (Text.pack publicText)) <> " gremlin default identity\n")
        ExitFailure _ -> throwGremlinError ErrInternal ("ssh-keygen could not reconstruct the public key: " <> Text.pack errors)
    setPrivateFileMode path
    whenM (doesFileExist (path <> ".pub")) (setPublicFileMode (path <> ".pub"))
  whenM action consequence = action >>= (`when` consequence)
  validateRegular = validateRegularFile
  removeIfPresent file = doesFileExist file >>= \exists -> when exists (removeFile file)

loadIdentity :: FilePath -> IO Identity
loadIdentity path = do
  validateRegularFile "identity" path
  pem <- BS.readFile path
  (publicKeyBytes, secretKeyBytes) <- either (throwGremlinError ErrValidation . Text.pack) pure
    (parseOpenSshEd25519PrivatePem pem)
  publicKey <- either (throwGremlinError ErrValidation . Text.pack) pure (mkEd25519PublicKey publicKeyBytes)
  secretKey <- either (throwGremlinError ErrValidation . Text.pack) pure (mkEd25519SecretKey secretKeyBytes)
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
    throwGremlinError ErrValidation (Text.pack (label <> " is not a regular, non-symlink file: " <> path))

setPrivateDirectoryMode, setPrivateFileMode, setPublicFileMode :: FilePath -> IO ()
setPrivateDirectoryMode _ = pure ()
setPrivateFileMode _ = pure ()
setPublicFileMode _ = pure ()
#else
validateRegularFile label path = do
  status <- getSymbolicLinkStatus path
  unless (isRegularFile status && not (isSymbolicLink status)) $
    throwGremlinError ErrValidation (Text.pack (label <> " is not a regular, non-symlink file: " <> path))

setPrivateDirectoryMode, setPrivateFileMode, setPublicFileMode :: FilePath -> IO ()
setPrivateDirectoryMode path = setFileMode path 0o700
setPrivateFileMode path = setFileMode path 0o600
setPublicFileMode path = setFileMode path 0o644
#endif

-- | CLI-boundary loader for a public identity: accepts either an inline
-- OpenSSH @ssh-ed25519@ public key string or a path to a regular, non-symlink
-- UTF-8 public-key file. Verification code parsing untrusted repo data MUST
-- call 'parsePublicIdentityText' instead so no filesystem I/O can occur.
loadPublicIdentity :: FilePath -> IO PublicIdentity
loadPublicIdentity pathOrKey = do
  let rawText = Text.strip (Text.pack pathOrKey)
  input <- if "ssh-ed25519 " `Text.isPrefixOf` rawText
    then pure rawText
    else do
      validateRegularFile "public identity" pathOrKey
      bytes <- BS.readFile pathOrKey
      case Text.decodeUtf8' bytes of
        Left _ -> throwGremlinError ErrValidation ("public identity file is not valid UTF-8: " <> Text.pack pathOrKey)
        Right decoded -> pure (Text.strip decoded)
  parsePublicIdentityText input >>= either (throwGremlinError ErrValidation . Text.pack) pure

-- | Parse an OpenSSH @ssh-ed25519@ public key purely from text, performing
-- zero filesystem I/O.
parsePublicIdentityText :: Text -> IO (Either String PublicIdentity)
parsePublicIdentityText input =
  case parseOpenSshEd25519PublicText input >>= mkEd25519PublicKey of
    Left message -> pure (Left message)
    Right publicKey -> Right <$> publicFromKey publicKey

publicFromKey :: Ed25519PublicKey -> IO PublicIdentity
publicFromKey publicKey = do
  let keyBytes = ed25519PublicKeyBytes publicKey
      blob = encodeOpenSshEd25519PublicBlob keyBytes
      publicText = encodeOpenSshEd25519PublicText keyBytes
  digest <- sha256 blob
  pure PublicIdentity
    { publicIdentityKey = publicKey
    , publicIdentityBlob = blob
    , publicIdentityText = publicText
    , publicIdentityFingerprint = "SHA256:" <> encodeBase64Url digest
    }
