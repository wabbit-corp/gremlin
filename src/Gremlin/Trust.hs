module Gremlin.Trust
  ( TrustMember (..)
  , TrustState (..)
  , TrustContext (..)
  , initializeTrust
  , loadTrust
  , trustIdentity
  , revokeIdentity
  , rotateTrust
  , enableRoles
  , setMemberRole
  , deriveDatabaseKey
  , deriveEventKey
  , deriveSecretKey
  ) where

import Control.Monad (foldM, forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Gremlin.Crypto
  ( ed25519PublicToX25519
  , ed25519SecretToX25519
  , hkdfSha256
  , openSeal
  , randomBytes
  , sealTo
  )
import Gremlin.Event
  ( SignedDocument (..)
  , decodeSignedDocument
  , encodeSignedDocument
  , signDocument
  , signedDocumentId
  , verifyDocument
  )
import Gremlin.Identity
  ( Identity (..)
  , PublicIdentity (..)
  , decodeBase64Url
  , encodeBase64Url
  , loadPublicIdentity
  )
import Gremlin.Repository
  ( EventNamespace (TrustEvents)
  , Repository
  , readEvents
  , readRefDocuments
  , writeEventCommit
  )
import Gremlin.Types (Role (..), VisibilityMode (..))

data TrustMember = TrustMember
  { trustMemberFingerprint :: !Text
  , trustMemberPublicKey :: !Text
  , trustMemberRole :: !Role
  }
  deriving stock (Eq, Show)

instance ToJSON TrustMember where
  toJSON TrustMember {..} = object
    [ "fingerprint" .= trustMemberFingerprint
    , "public_key" .= trustMemberPublicKey
    , "role" .= roleText trustMemberRole
    ]

instance FromJSON TrustMember where
  parseJSON = withObject "trust member" $ \value -> TrustMember
    <$> value .: "fingerprint"
    <*> value .: "public_key"
    <*> (value .: "role" >>= parseRole)

data TrustState = TrustState
  { trustStateId :: !Text
  , trustStateRepository :: !Text
  , trustStateParents :: ![Text]
  , trustStateEpoch :: !Int
  , trustStateVisibility :: !VisibilityMode
  , trustStateRolesEnabled :: !Bool
  , trustStateMembers :: !(Map Text TrustMember)
  , trustStateEnvelopes :: !(Map Text Text)
  , trustStateDataFrontier :: ![Text]
  , trustStateSigner :: !Text
  }
  deriving stock (Eq, Show)

data TrustContext = TrustContext
  { trustContextState :: !TrustState
  , trustContextEpochSecrets :: !(Map Int BS.ByteString)
  , trustContextStates :: !(Map Text TrustState)
  }
  deriving stock (Eq, Show)

data TrustWire = TrustWire
  { wireRepository :: !Text
  , wireParents :: ![Text]
  , wireEpoch :: !Int
  , wireVisibility :: !VisibilityMode
  , wireRolesEnabled :: !Bool
  , wireMembers :: ![TrustMember]
  , wireEnvelopes :: !(Map Text Text)
  , wireDataFrontier :: ![Text]
  , wireSigner :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON TrustWire where
  toJSON TrustWire {..} = object
    [ "format" .= (1 :: Int)
    , "repository" .= wireRepository
    , "parents" .= wireParents
    , "epoch" .= wireEpoch
    , "visibility" .= visibilityText wireVisibility
    , "roles_enabled" .= wireRolesEnabled
    , "members" .= wireMembers
    , "envelopes" .= wireEnvelopes
    , "data_frontier" .= wireDataFrontier
    , "signer" .= wireSigner
    ]

instance FromJSON TrustWire where
  parseJSON = withObject "trust event" $ \value -> do
    format <- value .: "format"
    unless (format == (1 :: Int)) (fail "unsupported trust-event format")
    TrustWire
      <$> value .: "repository"
      <*> value .: "parents"
      <*> value .: "epoch"
      <*> (value .: "visibility" >>= parseVisibility)
      <*> value .: "roles_enabled"
      <*> value .: "members"
      <*> value .: "envelopes"
      <*> value .: "data_frontier"
      <*> value .: "signer"

initializeTrust :: Repository -> Identity -> VisibilityMode -> Bool -> IO TrustContext
initializeTrust repo identity visibility rolesEnabled = do
  repositoryId <- encodeBase64Url <$> randomBytes 16
  epochSecret <- randomBytes 32
  let public = identityPublic identity
      role = if rolesEnabled then RoleAdmin else RoleMember
      member = TrustMember
        { trustMemberFingerprint = publicIdentityFingerprint public
        , trustMemberPublicKey = publicIdentityText public
        , trustMemberRole = role
        }
      members = Map.singleton (trustMemberFingerprint member) member
      secrets = Map.singleton 0 epochSecret
  envelopes <- wrapBundle members secrets
  state <- writeTrust repo identity TrustWire
    { wireRepository = repositoryId
    , wireParents = []
    , wireEpoch = 0
    , wireVisibility = visibility
    , wireRolesEnabled = rolesEnabled
    , wireMembers = Map.elems members
    , wireEnvelopes = envelopes
    , wireDataFrontier = []
    , wireSigner = publicIdentityFingerprint public
    }
  pure TrustContext
    { trustContextState = state
    , trustContextEpochSecrets = secrets
    , trustContextStates = Map.singleton (trustStateId state) state
    }

loadTrust :: Repository -> Identity -> IO TrustContext
loadTrust repo identity = do
  stored <- readEvents repo TrustEvents
  when (null stored) (ioError (userError "Gremlin is not initialized; run `gremlin init` or `gremlin sync pull`"))
  (states, allParents) <- foldM validateOne (Map.empty, Set.empty) stored
  let heads = Map.keysSet states `Set.difference` allParents
  headId <- case Set.toList heads of
    [value] -> pure value
    [] -> ioError (userError "trust history has no head")
    values -> ioError (userError ("trust history is forked; run `gremlin admin reconcile`: " <> show values))
  state <- maybe (ioError (userError "missing trust head")) pure (Map.lookup headId states)
  secrets <- unwrapBundle identity state
  pure TrustContext
    { trustContextState = state
    , trustContextEpochSecrets = secrets
    , trustContextStates = states
    }
 where
  validateOne (known, parentIds) (_gitOid, bytes) = do
    document <- either (ioError . userError) pure (decodeSignedDocument bytes)
    wire <- either (ioError . userError) pure (AesonTypes.parseEither parseJSON (signedDocumentValue document))
    eventId <- signedDocumentId document
    let members = Map.fromList [(trustMemberFingerprint member, member) | member <- wireMembers wire]
        candidate = stateFromWire eventId wire members
    unless (Map.size members == length (wireMembers wire)) $
      ioError (userError "trust event contains duplicate member fingerprints")
    forM_ (Map.elems members) $ \member -> do
      memberPublic <- loadPublicIdentity (Text.unpack (trustMemberPublicKey member))
      unless (publicIdentityFingerprint memberPublic == trustMemberFingerprint member) $
        ioError (userError "trust member fingerprint does not match its public key")
    signerMember <- maybe (ioError (userError "trust signer is not present in resulting state")) pure
      (Map.lookup (wireSigner wire) members)
    signerPublic <- loadPublicIdentity (Text.unpack (trustMemberPublicKey signerMember))
    signatureValid <- verifyDocument signerPublic "gremlin/trust-event/v1\NUL" document
    unless signatureValid (ioError (userError "invalid trust-event signature"))
    case wireParents wire of
      [] -> do
        unless (Map.size members == 1 && wireSigner wire == trustMemberFingerprint signerMember &&
          wireEpoch wire == 0) $
          ioError (userError "invalid self-signed trust root")
      parents -> do
        parentStates <- traverse
          (\parent -> maybe (ioError (userError ("missing trust parent: " <> Text.unpack parent))) pure (Map.lookup parent known))
          parents
        unless (all ((== wireRepository wire) . trustStateRepository) parentStates) $
          ioError (userError "trust event changes repository identity")
        unless (all ((== wireVisibility wire) . trustStateVisibility) parentStates) $
          ioError (userError "trust event changes repository visibility")
        when (any trustStateRolesEnabled parentStates && not (wireRolesEnabled wire)) $
          ioError (userError "trust event attempts to disable role mode")
        let previousEpoch = maximum (map trustStateEpoch parentStates)
        unless (wireEpoch wire == previousEpoch || wireEpoch wire == previousEpoch + 1) $
          ioError (userError "trust epoch must stay constant or advance by exactly one")
        let removed = any (not . (`Map.member` members))
              (concatMap (Map.keys . trustStateMembers) parentStates)
        when (removed && wireEpoch wire /= previousEpoch + 1) $
          ioError (userError "removing a trust member requires an epoch rotation")
        let authorized parent = case Map.lookup (wireSigner wire) (trustStateMembers parent) of
              Nothing -> False
              Just oldMember -> not (trustStateRolesEnabled parent) || trustMemberRole oldMember == RoleAdmin
        unless (all authorized parentStates) (ioError (userError "trust transition signer is not authorized"))
    validateState candidate
    pure (Map.insert eventId candidate known, parentIds <> Set.fromList (wireParents wire))

trustIdentity :: Repository -> Identity -> TrustContext -> PublicIdentity -> Maybe Role -> IO TrustContext
trustIdentity repo signer context newPublic requestedRole = do
  authorizeAdmin context signer
  let oldState = trustContextState context
      role = if trustStateRolesEnabled oldState then fromMaybe RoleMember requestedRole else RoleMember
      member = TrustMember
        { trustMemberFingerprint = publicIdentityFingerprint newPublic
        , trustMemberPublicKey = publicIdentityText newPublic
        , trustMemberRole = role
        }
      members = Map.insert (trustMemberFingerprint member) member (trustStateMembers oldState)
  envelopes <- wrapBundle members (trustContextEpochSecrets context)
  transition repo signer context members envelopes (trustStateEpoch oldState)

rotateTrust :: Repository -> Identity -> TrustContext -> IO TrustContext
rotateTrust repo signer context = do
  authorizeAdmin context signer
  newSecret <- randomBytes 32
  let state = trustContextState context
      newEpoch = trustStateEpoch state + 1
      secrets = Map.insert newEpoch newSecret (trustContextEpochSecrets context)
  envelopes <- wrapBundle (trustStateMembers state) secrets
  transitionWithSecrets repo signer context (trustStateMembers state) envelopes newEpoch secrets

revokeIdentity :: Repository -> Identity -> TrustContext -> Text -> IO TrustContext
revokeIdentity repo signer context fingerprint = do
  authorizeAdmin context signer
  let state = trustContextState context
      members = Map.delete fingerprint (trustStateMembers state)
  when (Map.null members) (ioError (userError "cannot revoke the last trusted identity"))
  when (trustStateRolesEnabled state && not (any ((== RoleAdmin) . trustMemberRole) (Map.elems members))) $
    ioError (userError "cannot revoke the last administrator")
  newSecret <- randomBytes 32
  let newEpoch = trustStateEpoch state + 1
      secrets = Map.insert newEpoch newSecret (trustContextEpochSecrets context)
  envelopes <- wrapBundle members secrets
  transitionWithSecrets repo signer context members envelopes newEpoch secrets

enableRoles :: Repository -> Identity -> TrustContext -> IO TrustContext
enableRoles repo signer context = do
  authorizeAdmin context signer
  let state = trustContextState context
  when (trustStateRolesEnabled state) (ioError (userError "roles are already enabled"))
  let members = Map.map (\member -> member {trustMemberRole = RoleAdmin}) (trustStateMembers state)
  envelopes <- wrapBundle members (trustContextEpochSecrets context)
  writeTransition repo signer context members envelopes (trustStateEpoch state) True (trustContextEpochSecrets context)

setMemberRole :: Repository -> Identity -> TrustContext -> Text -> Role -> IO TrustContext
setMemberRole repo signer context fingerprint role = do
  authorizeAdmin context signer
  let state = trustContextState context
  unless (trustStateRolesEnabled state) (ioError (userError "role mode is not enabled"))
  member <- maybe (ioError (userError "unknown trusted identity")) pure (Map.lookup fingerprint (trustStateMembers state))
  let members = Map.insert fingerprint (member {trustMemberRole = role}) (trustStateMembers state)
  when (not (any ((== RoleAdmin) . trustMemberRole) (Map.elems members))) $
    ioError (userError "cannot demote the last administrator")
  envelopes <- wrapBundle members (trustContextEpochSecrets context)
  transition repo signer context members envelopes (trustStateEpoch state)

transition
  :: Repository -> Identity -> TrustContext -> Map Text TrustMember -> Map Text Text -> Int
  -> IO TrustContext
transition repo signer context members envelopes epoch =
  transitionWithSecrets repo signer context members envelopes epoch (trustContextEpochSecrets context)

transitionWithSecrets
  :: Repository -> Identity -> TrustContext -> Map Text TrustMember -> Map Text Text -> Int
  -> Map Int BS.ByteString -> IO TrustContext
transitionWithSecrets repo signer context members envelopes epoch secrets =
  writeTransition repo signer context members envelopes epoch
    (trustStateRolesEnabled (trustContextState context)) secrets

writeTransition
  :: Repository -> Identity -> TrustContext -> Map Text TrustMember -> Map Text Text -> Int -> Bool
  -> Map Int BS.ByteString -> IO TrustContext
writeTransition repo signer context members envelopes epoch rolesEnabled secrets = do
  let old = trustContextState context
  frontier <- currentDataFrontier repo
  state <- writeTrust repo signer TrustWire
    { wireRepository = trustStateRepository old
    , wireParents = [trustStateId old]
    , wireEpoch = epoch
    , wireVisibility = trustStateVisibility old
    , wireRolesEnabled = rolesEnabled
    , wireMembers = Map.elems members
    , wireEnvelopes = envelopes
    , wireDataFrontier = frontier
    , wireSigner = publicIdentityFingerprint (identityPublic signer)
    }
  pure TrustContext
    { trustContextState = state
    , trustContextEpochSecrets = secrets
    , trustContextStates = Map.insert (trustStateId state) state (trustContextStates context)
    }

writeTrust :: Repository -> Identity -> TrustWire -> IO TrustState
writeTrust repo identity wire = do
  document <- signDocument identity "gremlin/trust-event/v1\NUL" (toJSON wire)
  eventId <- signedDocumentId document
  _ <- writeEventCommit repo TrustEvents (encodeSignedDocument document)
  pure (stateFromWire eventId wire (Map.fromList
    [(trustMemberFingerprint member, member) | member <- wireMembers wire]))

stateFromWire :: Text -> TrustWire -> Map Text TrustMember -> TrustState
stateFromWire eventId TrustWire {..} members = TrustState
  { trustStateId = eventId
  , trustStateRepository = wireRepository
  , trustStateParents = wireParents
  , trustStateEpoch = wireEpoch
  , trustStateVisibility = wireVisibility
  , trustStateRolesEnabled = wireRolesEnabled
  , trustStateMembers = members
  , trustStateEnvelopes = wireEnvelopes
  , trustStateDataFrontier = wireDataFrontier
  , trustStateSigner = wireSigner
  }

currentDataFrontier :: Repository -> IO [Text]
currentDataFrontier repo = do
  documents <- readRefDocuments repo "refs/gremlin/data/"
  traverse (\(_, _, bytes) -> do
    document <- either (ioError . userError) pure (decodeSignedDocument bytes)
    signedDocumentId document) documents

validateState :: TrustState -> IO ()
validateState state = do
  when (Map.null (trustStateMembers state)) (ioError (userError "trust state has no members"))
  unless (Map.keysSet (trustStateMembers state) == Map.keysSet (trustStateEnvelopes state)) $
    ioError (userError "trust member and envelope sets differ")
  when (trustStateRolesEnabled state && not (any ((== RoleAdmin) . trustMemberRole) (Map.elems (trustStateMembers state)))) $
    ioError (userError "role-mode trust state has no administrator")

authorizeAdmin :: TrustContext -> Identity -> IO ()
authorizeAdmin context identity = do
  let state = trustContextState context
      fingerprint = publicIdentityFingerprint (identityPublic identity)
  member <- maybe (ioError (userError "current identity is not trusted")) pure
    (Map.lookup fingerprint (trustStateMembers state))
  when (trustStateRolesEnabled state && trustMemberRole member /= RoleAdmin) $
    ioError (userError "current identity is not an administrator")

wrapBundle :: Map Text TrustMember -> Map Int BS.ByteString -> IO (Map Text Text)
wrapBundle members secrets = Map.fromList <$> traverse wrap (Map.elems members)
 where
  encoded = LBS.toStrict (Aeson.encode
    [object ["epoch" .= epoch, "secret" .= encodeBase64Url secret] | (epoch, secret) <- Map.toAscList secrets])
  wrap member = do
    public <- loadPublicIdentity (Text.unpack (trustMemberPublicKey member))
    curvePublic <- ed25519PublicToX25519 (publicIdentityKey public)
    envelope <- sealTo curvePublic encoded
    pure (trustMemberFingerprint member, encodeBase64Url envelope)

unwrapBundle :: Identity -> TrustState -> IO (Map Int BS.ByteString)
unwrapBundle identity state = do
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
  encodedEnvelope <- maybe (ioError (userError "current identity is not trusted by this repository")) pure
    (Map.lookup fingerprint (trustStateEnvelopes state))
  envelope <- either (ioError . userError) pure (decodeBase64Url encodedEnvelope)
  curvePublic <- ed25519PublicToX25519 (publicIdentityKey (identityPublic identity))
  curveSecret <- ed25519SecretToX25519 (identitySecretKey identity)
  plaintext <- openSeal curvePublic curveSecret envelope >>= maybe
    (ioError (userError "unable to decrypt repository key bundle")) pure
  entries <- either (ioError . userError) pure (Aeson.eitherDecodeStrict' plaintext)
  Map.fromList <$> traverse decodeEntry entries
 where
  decodeEntry value = case AesonTypes.parseEither (withObject "epoch key" $ \entry -> (,)
      <$> entry .: "epoch"
      <*> entry .: "secret") value of
    Left message -> ioError (userError message)
    Right (epoch, encoded) -> do
      secret <- either (ioError . userError) pure (decodeBase64Url encoded)
      unless (BS.length secret == 32) (ioError (userError "invalid epoch-secret length"))
      pure (epoch, secret)

deriveDatabaseKey :: TrustContext -> IO BS.ByteString
deriveDatabaseKey = derivePurpose "gremlin/sqlcipher/v1"

deriveEventKey :: TrustContext -> Int -> IO BS.ByteString
deriveEventKey context epoch = derivePurposeAt context epoch "gremlin/events/v1"

deriveSecretKey :: TrustContext -> Int -> IO BS.ByteString
deriveSecretKey context epoch = derivePurposeAt context epoch "gremlin/secrets/default/v1"

derivePurpose :: BS.ByteString -> TrustContext -> IO BS.ByteString
derivePurpose purpose context = derivePurposeAt context (trustStateEpoch (trustContextState context)) purpose

derivePurposeAt :: TrustContext -> Int -> BS.ByteString -> IO BS.ByteString
derivePurposeAt context epoch purpose = do
  secret <- maybe (ioError (userError ("missing epoch secret: " <> show epoch))) pure
    (Map.lookup epoch (trustContextEpochSecrets context))
  let state = trustContextState context
      salt = Text.encodeUtf8 (trustStateRepository state)
      info = Text.encodeUtf8 (trustStateRepository state <> ":" <> Text.pack (show epoch) <> ":") <> purpose
  hkdfSha256 salt info secret

roleText :: Role -> Text
roleText RoleMember = "member"
roleText RoleAdmin = "admin"

parseRole :: Text -> AesonTypes.Parser Role
parseRole "member" = pure RoleMember
parseRole "admin" = pure RoleAdmin
parseRole _ = fail "role must be member or admin"

visibilityText :: VisibilityMode -> Text
visibilityText Private = "private"
visibilityText Public = "public"

parseVisibility :: Text -> AesonTypes.Parser VisibilityMode
parseVisibility "private" = pure Private
parseVisibility "public" = pure Public
parseVisibility _ = fail "visibility must be private or public"
