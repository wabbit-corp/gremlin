module Gremlin.Trust
  ( TrustMember
  , trustMemberFingerprint
  , trustMemberPublicKey
  , trustMemberRole
  , RepositoryProtocol
  , protocolGeneration
  , protocolMinimumReader
  , protocolMinimumWriter
  , protocolRequiredFeatures
  , TrustState
  , trustStateId
  , trustStateRepository
  , trustStateParents
  , trustStateEpoch
  , trustStateVisibility
  , trustStateRolesEnabled
  , trustStateMembers
  , trustStateEnvelopes
  , trustStateDataFrontier
  , trustStateProtocol
  , trustStateSigner
  , TrustContext
  , trustContextState
  , trustContextStates
  , trustContextEpochIds
  , TrustVerificationView
  , trustVerificationView
  , trustViewState
  , trustViewStates
  , ensureViewWriterCompatible
  , initializeTrust
  , loadTrust
  , trustIdentity
  , revokeIdentity
  , rotateTrust
  , enableRoles
  , setMemberRole
  , authorizeAdmin
  , ensureWriterCompatible
  , deriveDatabaseKey
  , deriveEventKey
  , deriveAllEventKeys
  , deriveSecretKey
  , openVerifiedDataEvent
  , simulateProtocolUpgradeForTest
  ) where

import Control.Monad (foldM, forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Gremlin.Crypto
  ( AeadKey
  , ed25519PublicToX25519
  , ed25519SecretToX25519
  , hkdfSha256
  , mkAeadKey
  , openSeal
  , randomBytes
  , sealTo
  )
import Gremlin.Event
  ( DataEvent
  , SigningDomain (DomainTrustEvent)
  , dataEventEpoch
  , dataEventId
  , dataEventRepository
  , decodeSignedDocument
  , decodeJsonStrict
  , encodeSignedDocument
  , openDataEvent
  , rejectUnknownFields
  , signDocument
  , signedDocumentId
  , unverifiedDocumentValue
  , verifyDocument
  )
import Gremlin.Identity
  ( Identity
  , PublicIdentity
  , decodeBase64Url
  , encodeBase64Url
  , identityPublic
  , identitySecretKey
  , parsePublicIdentityText
  , publicIdentityFingerprint
  , publicIdentityKey
  , publicIdentityText
  )
import Gremlin.Repository
  ( EventNamespace (TrustEvents)
  , Repository
  , WritableRepository
  , readEvents
  , readRefDocuments
  , writableRepository
  , writeEventCommit
  )
import Gremlin.Types (ErrorCode (..), Role (..), VisibilityMode (..), throwGremlinError)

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
  parseJSON = withObject "trust member" $ \value -> do
    rejectUnknownFields "trust member" ["fingerprint", "public_key", "role"] value
    TrustMember <$> value .: "fingerprint"
      <*> value .: "public_key"
      <*> (value .: "role" >>= parseRole)

data RepositoryProtocol = RepositoryProtocol
  { protocolGeneration :: !Int
  , protocolMinimumReader :: !Int
  , protocolMinimumWriter :: !Int
  , protocolRequiredFeatures :: ![Text]
  }
  deriving stock (Eq, Show)

instance ToJSON RepositoryProtocol where
  toJSON RepositoryProtocol {..} = object
    [ "generation" .= protocolGeneration
    , "minimum_reader" .= protocolMinimumReader
    , "minimum_writer" .= protocolMinimumWriter
    , "required_features" .= protocolRequiredFeatures
    ]

instance FromJSON RepositoryProtocol where
  parseJSON = withObject "repository protocol" $ \value -> do
    rejectUnknownFields "repository protocol"
      ["generation", "minimum_reader", "minimum_writer", "required_features"] value
    RepositoryProtocol <$> value .: "generation" <*> value .: "minimum_reader"
      <*> value .: "minimum_writer" <*> value .: "required_features"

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
  , trustStateProtocol :: !RepositoryProtocol
  , trustStateSigner :: !Text
  }
  deriving stock (Eq, Show)

data TrustContext = TrustContext
  { trustContextState :: !TrustState
  , trustContextEpochSecrets :: !(Map Int BS.ByteString)
  , trustContextStates :: !(Map Text TrustState)
  }
  deriving stock (Eq)

instance Show TrustContext where
  show ctx = "TrustContext {trustContextState = " <> show (trustContextState ctx) <>
    ", trustContextEpochIds = " <> show (trustContextEpochIds ctx) <> "}"

trustContextEpochIds :: TrustContext -> [Int]
trustContextEpochIds = Map.keys . trustContextEpochSecrets

-- | Read-only, key-free capability view over verified trust history. Passed to
-- subsystems (such as leases and health analysis) that verify signatures and
-- membership without needing access to symmetric epoch secrets.
data TrustVerificationView = TrustVerificationView
  { trustViewState :: !TrustState
  , trustViewStates :: !(Map Text TrustState)
  }
  deriving stock (Eq, Show)

trustVerificationView :: TrustContext -> TrustVerificationView
trustVerificationView ctx = TrustVerificationView
  { trustViewState = trustContextState ctx
  , trustViewStates = trustContextStates ctx
  }

ensureViewWriterCompatible :: TrustVerificationView -> IO ()
ensureViewWriterCompatible view = do
  ensureReaderCompatible (trustViewState view)
  when (protocolMinimumWriter (trustStateProtocol (trustViewState view)) > currentWriterLevel) $
    throwGremlinError ErrTrust "repository requires a newer Gremlin writer"

data TrustWire = TrustWire
  { wireRepository :: !Text
  , wireParents :: ![Text]
  , wireEpoch :: !Int
  , wireVisibility :: !VisibilityMode
  , wireRolesEnabled :: !Bool
  , wireMembers :: ![TrustMember]
  , wireEnvelopes :: !(Map Text Text)
  , wireDataFrontier :: ![Text]
  , wireProtocol :: !RepositoryProtocol
  , wireSigner :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON TrustWire where
  toJSON TrustWire {..} = object
    [ "format" .= (2 :: Int)
    , "repository" .= wireRepository
    , "parents" .= wireParents
    , "epoch" .= wireEpoch
    , "visibility" .= visibilityText wireVisibility
    , "roles_enabled" .= wireRolesEnabled
    , "members" .= wireMembers
    , "envelopes" .= wireEnvelopes
    , "data_frontier" .= wireDataFrontier
    , "protocol" .= wireProtocol
    , "signer" .= wireSigner
    , "crypto_suite" .= ("gremlin-crypto-v1" :: Text)
    , "key_envelope_suite" .= ("curve25519-sealedbox-v1" :: Text)
    ]

instance FromJSON TrustWire where
  parseJSON = withObject "trust event" $ \value -> do
    rejectUnknownFields "trust event"
      [ "format", "repository", "parents", "epoch", "visibility", "roles_enabled"
      , "members", "envelopes", "data_frontier", "protocol", "signer"
      , "crypto_suite", "key_envelope_suite"
      ] value
    format <- value .: "format"
    unless (format == (2 :: Int)) (fail "unsupported trust-event format")
    cryptoSuite <- value .: "crypto_suite"
    unless (cryptoSuite == ("gremlin-crypto-v1" :: Text)) (fail "unsupported trust crypto suite")
    envelopeSuite <- value .: "key_envelope_suite"
    unless (envelopeSuite == ("curve25519-sealedbox-v1" :: Text))
      (fail "unsupported key-envelope suite")
    TrustWire
      <$> value .: "repository"
      <*> value .: "parents"
      <*> value .: "epoch"
      <*> (value .: "visibility" >>= parseVisibility)
      <*> value .: "roles_enabled"
      <*> value .: "members"
      <*> value .: "envelopes"
      <*> value .: "data_frontier"
      <*> value .: "protocol"
      <*> value .: "signer"

initializeTrust :: WritableRepository -> Identity -> VisibilityMode -> Bool -> IO TrustContext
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
    , wireProtocol = currentProtocol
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
  when (null stored) $
    throwGremlinError ErrNotInitialized "Gremlin is not initialized; run `gremlin init` or `gremlin sync pull`"
  (states, allParents) <- foldM validateOne (Map.empty, Set.empty) stored
  let heads = Map.keysSet states `Set.difference` allParents
  headId <- case Set.toList heads of
    [value] -> pure value
    [] -> throwGremlinError ErrTrust "trust history has no head"
    values -> throwGremlinError ErrConflict
      ("trust history is forked and requires an explicit trusted merge: " <> Text.pack (show values))
  state <- maybe (throwGremlinError ErrTrust "missing trust head") pure (Map.lookup headId states)
  ensureReaderCompatible state
  secrets <- unwrapBundle identity state
  pure TrustContext
    { trustContextState = state
    , trustContextEpochSecrets = secrets
    , trustContextStates = states
    }
 where
  validateOne (known, parentIds) (_gitOid, bytes) = do
    document <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeSignedDocument bytes)
    wire <- either (throwGremlinError ErrTrust . Text.pack) pure (AesonTypes.parseEither parseJSON (unverifiedDocumentValue document))
    let members = Map.fromList [(trustMemberFingerprint member, member) | member <- wireMembers wire]
    unless (Map.size members == length (wireMembers wire)) $
      throwGremlinError ErrTrust "trust event contains duplicate member fingerprints"
    forM_ (Map.elems members) $ \member -> do
      memberPublic <- parsePublicIdentityText (trustMemberPublicKey member)
        >>= either (throwGremlinError ErrTrust . Text.pack) pure
      unless (publicIdentityFingerprint memberPublic == trustMemberFingerprint member) $
        throwGremlinError ErrTrust "trust member fingerprint does not match its public key"
    parentStates <- traverse
      (\parent -> maybe (throwGremlinError ErrTrust ("missing trust parent: " <> parent)) pure
        (Map.lookup parent known))
      (wireParents wire)
    signerMember <- case parentStates of
      [] -> maybe (throwGremlinError ErrTrust "trust root signer is not present in its state") pure
        (Map.lookup (wireSigner wire) members)
      firstParent : otherParents -> do
        signer <- maybe (throwGremlinError ErrTrust "trust transition signer is absent from its parent") pure
          (Map.lookup (wireSigner wire) (trustStateMembers firstParent))
        let sameSigner parent = Map.lookup (wireSigner wire) (trustStateMembers parent) == Just signer
        unless (all sameSigner otherParents) $
          throwGremlinError ErrTrust "trust transition parents disagree about the signer identity"
        pure signer
    signerPublic <- parsePublicIdentityText (trustMemberPublicKey signerMember)
      >>= either (throwGremlinError ErrTrust . Text.pack) pure
    verifiedDoc <- verifyDocument signerPublic DomainTrustEvent document >>= maybe
      (throwGremlinError ErrTrust "invalid trust-event signature") pure
    eventId <- signedDocumentId verifiedDoc
    let candidate = stateFromWire eventId wire members
    case wireParents wire of
      [] -> do
        unless (Map.size members == 1 && wireSigner wire == trustMemberFingerprint signerMember &&
          wireEpoch wire == 0) $
          throwGremlinError ErrTrust "invalid self-signed trust root"
      _parents -> do
        unless (all ((== wireRepository wire) . trustStateRepository) parentStates) $
          throwGremlinError ErrTrust "trust event changes repository identity"
        unless (all ((== wireVisibility wire) . trustStateVisibility) parentStates) $
          throwGremlinError ErrTrust "trust event changes repository visibility"
        when (any trustStateRolesEnabled parentStates && not (wireRolesEnabled wire)) $
          throwGremlinError ErrTrust "trust event attempts to disable role mode"
        forM_ parentStates $ \parent -> validateProtocolTransition
          (trustStateProtocol parent) (wireProtocol wire)
        let previousEpoch = maximum (map trustStateEpoch parentStates)
        unless (wireEpoch wire == previousEpoch || wireEpoch wire == previousEpoch + 1) $
          throwGremlinError ErrTrust "trust epoch must stay constant or advance by exactly one"
        let removed = any (not . (`Map.member` members))
              (concatMap (Map.keys . trustStateMembers) parentStates)
        when (removed && wireEpoch wire /= previousEpoch + 1) $
          throwGremlinError ErrTrust "removing a trust member requires an epoch rotation"
        let authorized parent = case Map.lookup (wireSigner wire) (trustStateMembers parent) of
              Nothing -> False
              Just oldMember -> not (trustStateRolesEnabled parent) || trustMemberRole oldMember == RoleAdmin
        unless (all authorized parentStates) (throwGremlinError ErrTrust "trust transition signer is not authorized")
    validateState candidate
    pure (Map.insert eventId candidate known, parentIds <> Set.fromList (wireParents wire))

trustIdentity :: WritableRepository -> Identity -> TrustContext -> PublicIdentity -> Maybe Role -> IO TrustContext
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

rotateTrust :: WritableRepository -> Identity -> TrustContext -> IO TrustContext
rotateTrust repo signer context = do
  authorizeAdmin context signer
  newSecret <- randomBytes 32
  let state = trustContextState context
      newEpoch = trustStateEpoch state + 1
      secrets = Map.insert newEpoch newSecret (trustContextEpochSecrets context)
  envelopes <- wrapBundle (trustStateMembers state) secrets
  transitionWithSecrets repo signer context (trustStateMembers state) envelopes newEpoch secrets

revokeIdentity :: WritableRepository -> Identity -> TrustContext -> Text -> IO TrustContext
revokeIdentity repo signer context fingerprint = do
  authorizeAdmin context signer
  let state = trustContextState context
      members = Map.delete fingerprint (trustStateMembers state)
  when (Map.null members) (throwGremlinError ErrTrust "cannot revoke the last trusted identity")
  when (trustStateRolesEnabled state && not (any ((== RoleAdmin) . trustMemberRole) (Map.elems members))) $
    throwGremlinError ErrTrust "cannot revoke the last administrator"
  newSecret <- randomBytes 32
  let newEpoch = trustStateEpoch state + 1
      secrets = Map.insert newEpoch newSecret (trustContextEpochSecrets context)
  envelopes <- wrapBundle members secrets
  transitionWithSecrets repo signer context members envelopes newEpoch secrets

enableRoles :: WritableRepository -> Identity -> TrustContext -> IO TrustContext
enableRoles repo signer context = do
  authorizeAdmin context signer
  let state = trustContextState context
  when (trustStateRolesEnabled state) (throwGremlinError ErrValidation "roles are already enabled")
  let members = Map.map (\member -> member {trustMemberRole = RoleAdmin}) (trustStateMembers state)
  envelopes <- wrapBundle members (trustContextEpochSecrets context)
  writeTransition repo signer context members envelopes (trustStateEpoch state) True (trustContextEpochSecrets context)

setMemberRole :: WritableRepository -> Identity -> TrustContext -> Text -> Role -> IO TrustContext
setMemberRole repo signer context fingerprint role = do
  authorizeAdmin context signer
  let state = trustContextState context
  unless (trustStateRolesEnabled state) (throwGremlinError ErrValidation "role mode is not enabled")
  member <- maybe (throwGremlinError ErrTrust "unknown trusted identity") pure (Map.lookup fingerprint (trustStateMembers state))
  let members = Map.insert fingerprint (member {trustMemberRole = role}) (trustStateMembers state)
  when (not (any ((== RoleAdmin) . trustMemberRole) (Map.elems members))) $
    throwGremlinError ErrTrust "cannot demote the last administrator"
  envelopes <- wrapBundle members (trustContextEpochSecrets context)
  transition repo signer context members envelopes (trustStateEpoch state)

transition
  :: WritableRepository -> Identity -> TrustContext -> Map Text TrustMember -> Map Text Text -> Int
  -> IO TrustContext
transition repo signer context members envelopes epoch =
  transitionWithSecrets repo signer context members envelopes epoch (trustContextEpochSecrets context)

transitionWithSecrets
  :: WritableRepository -> Identity -> TrustContext -> Map Text TrustMember -> Map Text Text -> Int
  -> Map Int BS.ByteString -> IO TrustContext
transitionWithSecrets repo signer context members envelopes epoch secrets =
  writeTransition repo signer context members envelopes epoch
    (trustStateRolesEnabled (trustContextState context)) secrets

writeTransition
  :: WritableRepository -> Identity -> TrustContext -> Map Text TrustMember -> Map Text Text -> Int -> Bool
  -> Map Int BS.ByteString -> IO TrustContext
writeTransition repo signer context members envelopes epoch rolesEnabled secrets = do
  let old = trustContextState context
  frontier <- currentDataFrontier (writableRepository repo) context
  state <- writeTrust repo signer TrustWire
    { wireRepository = trustStateRepository old
    , wireParents = [trustStateId old]
    , wireEpoch = epoch
    , wireVisibility = trustStateVisibility old
    , wireRolesEnabled = rolesEnabled
    , wireMembers = Map.elems members
    , wireEnvelopes = envelopes
    , wireDataFrontier = frontier
    , wireProtocol = trustStateProtocol old
    , wireSigner = publicIdentityFingerprint (identityPublic signer)
    }
  pure TrustContext
    { trustContextState = state
    , trustContextEpochSecrets = secrets
    , trustContextStates = Map.insert (trustStateId state) state (trustContextStates context)
    }

writeTrust :: WritableRepository -> Identity -> TrustWire -> IO TrustState
writeTrust repo identity wire = do
  document <- signDocument identity DomainTrustEvent (toJSON wire)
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
  , trustStateProtocol = wireProtocol
  , trustStateSigner = wireSigner
  }

-- | Read and cryptographically verify every current data-ref tip before
-- signing it into a trust transition's @data_frontier@.
currentDataFrontier :: Repository -> TrustContext -> IO [Text]
currentDataFrontier repo context = do
  documents <- readRefDocuments repo "refs/gremlin/data/"
  eventKeys <- deriveAllEventKeys context
  traverse (\(_, _, bytes) -> dataEventId <$> openVerifiedDataEvent context eventKeys bytes) documents

openVerifiedDataEvent :: TrustContext -> Map Int AeadKey -> BS.ByteString -> IO DataEvent
openVerifiedDataEvent context eventKeys bytes = do
  let state = trustContextState context
  document <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeSignedDocument bytes)
  (actor, trustId) <- either (throwGremlinError ErrValidation . Text.pack) pure
    (AesonTypes.parseEither (withObject "data event" (\value -> (,)
      <$> value .: "actor" <*> value .: "trust")) (unverifiedDocumentValue document))
  eventState <- maybe (throwGremlinError ErrTrust "data event refers to an unknown trust state") pure
    (Map.lookup trustId (trustContextStates context))
  member <- maybe (throwGremlinError ErrTrust ("unknown event actor: " <> actor)) pure
    (Map.lookup actor (trustStateMembers eventState))
  public <- parsePublicIdentityText (trustMemberPublicKey member)
    >>= either (throwGremlinError ErrTrust . Text.pack) pure
  result <- openDataEvent (trustStateVisibility state)
    (\fingerprint -> if fingerprint == actor then Just public else Nothing)
    (`Map.lookup` eventKeys)
    document
  event <- either (throwGremlinError ErrTrust . Text.pack) pure result
  unless (dataEventRepository event == trustStateRepository state) $
    throwGremlinError ErrTrust "data event belongs to another repository"
  unless (dataEventEpoch event <= trustStateEpoch eventState) $
    throwGremlinError ErrTrust "data event uses an epoch newer than its trust state"
  pure event

validateState :: TrustState -> IO ()
validateState state = do
  let repositoryId = trustStateRepository state
  unless (Text.length repositoryId == 22 && Text.all validRepositoryCharacter repositoryId) $
    throwGremlinError ErrTrust "repository identity must be a 22-character base64url value"
  when (Map.null (trustStateMembers state)) (throwGremlinError ErrTrust "trust state has no members")
  unless (Map.keysSet (trustStateMembers state) == Map.keysSet (trustStateEnvelopes state)) $
    throwGremlinError ErrTrust "trust member and envelope sets differ"
  when (trustStateRolesEnabled state && not (any ((== RoleAdmin) . trustMemberRole) (Map.elems (trustStateMembers state)))) $
    throwGremlinError ErrTrust "role-mode trust state has no administrator"
  validateProtocolShape (trustStateProtocol state)
 where
  validRepositoryCharacter character = isAlphaNum character || character == '-' || character == '_'

authorizeAdmin :: TrustContext -> Identity -> IO ()
authorizeAdmin context identity = do
  ensureWriterCompatible context
  let state = trustContextState context
      fingerprint = publicIdentityFingerprint (identityPublic identity)
  member <- maybe (throwGremlinError ErrTrust "current identity is not trusted") pure
    (Map.lookup fingerprint (trustStateMembers state))
  when (trustStateRolesEnabled state && trustMemberRole member /= RoleAdmin) $
    throwGremlinError ErrTrust "current identity is not an administrator"

wrapBundle :: Map Text TrustMember -> Map Int BS.ByteString -> IO (Map Text Text)
wrapBundle members secrets = Map.fromList <$> traverse wrap (Map.elems members)
 where
  encoded = LBS.toStrict (Aeson.encode (object
    [ "format" .= (1 :: Int)
    , "suite" .= ("gremlin-epoch-keys-v1" :: Text)
    , "keys" .= [object ["epoch" .= epoch, "secret" .= encodeBase64Url secret]
        | (epoch, secret) <- Map.toAscList secrets]
    ]))
  wrap member = do
    public <- parsePublicIdentityText (trustMemberPublicKey member)
      >>= either (throwGremlinError ErrTrust . Text.pack) pure
    curvePublic <- ed25519PublicToX25519 (publicIdentityKey public)
    envelope <- sealTo curvePublic encoded
    pure (trustMemberFingerprint member, encodeBase64Url envelope)

unwrapBundle :: Identity -> TrustState -> IO (Map Int BS.ByteString)
unwrapBundle identity state = do
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
  encodedEnvelope <- maybe (throwGremlinError ErrTrust "current identity is not trusted by this repository") pure
    (Map.lookup fingerprint (trustStateEnvelopes state))
  envelope <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeBase64Url encodedEnvelope)
  curvePublic <- ed25519PublicToX25519 (publicIdentityKey (identityPublic identity))
  curveSecret <- ed25519SecretToX25519 (identitySecretKey identity)
  plaintext <- openSeal curvePublic curveSecret envelope >>= maybe
    (throwGremlinError ErrTrust "unable to decrypt repository key bundle") pure
  bundle <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeJsonStrict plaintext :: Either String Aeson.Value)
  entries <- either (throwGremlinError ErrTrust . Text.pack) pure (AesonTypes.parseEither parseBundle bundle)
  decoded <- traverse decodeEntry entries
  let secrets = Map.fromList decoded
  unless (Map.size secrets == length decoded) (throwGremlinError ErrTrust "epoch-key bundle contains duplicate epochs")
  pure secrets
 where
  parseBundle = withObject "epoch-key bundle" $ \value -> do
    rejectUnknownFields "epoch-key bundle" ["format", "suite", "keys"] value
    format <- value .: "format"
    unless (format == (1 :: Int)) (fail "unsupported epoch-key bundle format")
    suite <- value .: "suite"
    unless (suite == ("gremlin-epoch-keys-v1" :: Text)) (fail "unsupported epoch-key bundle suite")
    value .: "keys"
  decodeEntry value = case AesonTypes.parseEither (withObject "epoch key" $ \entry -> (,)
      <$ rejectUnknownFields "epoch key" ["epoch", "secret"] entry
      <*> entry .: "epoch"
      <*> entry .: "secret") value of
    Left message -> throwGremlinError ErrTrust (Text.pack message)
    Right (epoch, encoded) -> do
      secret <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeBase64Url encoded)
      unless (BS.length secret == 32) (throwGremlinError ErrTrust "invalid epoch-secret length")
      pure (epoch, secret)

currentProtocol :: RepositoryProtocol
currentProtocol = RepositoryProtocol
  { protocolGeneration = 1
  , protocolMinimumReader = 1
  , protocolMinimumWriter = 1
  , protocolRequiredFeatures = []
  }

currentReaderLevel, currentWriterLevel :: Int
currentReaderLevel = 1
currentWriterLevel = 1

supportedFeatures :: Set.Set Text
supportedFeatures = Set.empty

ensureReaderCompatible :: TrustState -> IO ()
ensureReaderCompatible state = do
  let protocol = trustStateProtocol state
      unknown = Set.fromList (protocolRequiredFeatures protocol) `Set.difference` supportedFeatures
  when (protocolMinimumReader protocol > currentReaderLevel) $
    throwGremlinError ErrTrust "repository requires a newer Gremlin reader"
  unless (Set.null unknown) $
    throwGremlinError ErrTrust ("repository requires unsupported features: " <> Text.pack (show (Set.toList unknown)))

ensureWriterCompatible :: TrustContext -> IO ()
ensureWriterCompatible context = do
  ensureReaderCompatible (trustContextState context)
  when (protocolMinimumWriter (trustStateProtocol (trustContextState context)) > currentWriterLevel) $
    throwGremlinError ErrTrust "repository requires a newer Gremlin writer"

validateProtocolShape :: RepositoryProtocol -> IO ()
validateProtocolShape protocol = do
  unless (protocolGeneration protocol == 1) $
    throwGremlinError ErrTrust "unsupported repository protocol generation"
  unless (protocolMinimumReader protocol > 0 && protocolMinimumWriter protocol > 0) $
    throwGremlinError ErrTrust "repository protocol levels must be positive"
  let features = protocolRequiredFeatures protocol
  unless (length features == Set.size (Set.fromList features) && features == Set.toAscList (Set.fromList features)) $
    throwGremlinError ErrTrust "required protocol features must be unique and sorted"

validateProtocolTransition :: RepositoryProtocol -> RepositoryProtocol -> IO ()
validateProtocolTransition old new = do
  unless (protocolGeneration new >= protocolGeneration old &&
      protocolMinimumReader new >= protocolMinimumReader old &&
      protocolMinimumWriter new >= protocolMinimumWriter old) $
    throwGremlinError ErrTrust "trust transition attempts to lower repository protocol requirements"
  unless (Set.fromList (protocolRequiredFeatures old) `Set.isSubsetOf`
      Set.fromList (protocolRequiredFeatures new)) $
    throwGremlinError ErrTrust "trust transition attempts to remove a required protocol feature"

deriveDatabaseKey :: TrustContext -> IO BS.ByteString
deriveDatabaseKey = derivePurpose "gremlin/sqlcipher/v1"

deriveEventKey :: TrustContext -> Int -> IO AeadKey
deriveEventKey context epoch = do
  bytes <- derivePurposeAt context epoch "gremlin/events/v1"
  either (throwGremlinError ErrInternal . Text.pack) pure (mkAeadKey bytes)

deriveAllEventKeys :: TrustContext -> IO (Map Int AeadKey)
deriveAllEventKeys context =
  Map.traverseWithKey (\epoch _ -> deriveEventKey context epoch) (trustContextEpochSecrets context)

deriveSecretKey :: TrustContext -> Int -> IO AeadKey
deriveSecretKey context epoch = do
  bytes <- derivePurposeAt context epoch "gremlin/secrets/default/v1"
  either (throwGremlinError ErrInternal . Text.pack) pure (mkAeadKey bytes)

-- | Synthetic protocol-floor helper for unit testing protocol-evolution fences
-- without exposing 'TrustContext' constructors or epoch secrets.
simulateProtocolUpgradeForTest :: Int -> [Text] -> TrustContext -> TrustContext
simulateProtocolUpgradeForTest writerLevel frontier context =
  let base = trustContextState context
      upgraded = base
        { trustStateId = "synthetic-protocol-activation"
        , trustStateProtocol = (trustStateProtocol base) {protocolMinimumWriter = writerLevel}
        , trustStateDataFrontier = frontier
        }
  in context
       { trustContextState = upgraded
       , trustContextStates = Map.insert (trustStateId upgraded) upgraded (trustContextStates context)
       }

derivePurpose :: BS.ByteString -> TrustContext -> IO BS.ByteString
derivePurpose purpose context = derivePurposeAt context (trustStateEpoch (trustContextState context)) purpose

derivePurposeAt :: TrustContext -> Int -> BS.ByteString -> IO BS.ByteString
derivePurposeAt context epoch purpose = do
  secret <- maybe (throwGremlinError ErrTrust ("missing epoch secret: " <> Text.pack (show epoch))) pure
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
