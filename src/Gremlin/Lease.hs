module Gremlin.Lease
  ( Lease
  , LeaseStatus (..)
  , leaseId
  , leaseRepository
  , leaseIssue
  , leaseFingerprint
  , leaseAgentId
  , leaseIssuedAt
  , leaseStatus
  , leaseExpiresAt
  , leaseCounter
  , leaseReleased
  , leaseTrust
  , LiveLease
  , liveLease
  , liveLeaseId
  , liveLeaseIssue
  , liveLeaseFingerprint
  , liveLeaseAgentId
  , liveLeaseIssuedAt
  , liveLeaseExpiresAt
  , liveLeaseCounter
  , liveLeaseTrust
  , LeaseCache
  , newLeaseCache
  , activeLeasesCached
  , activeLeasesCachedWithEnv
  , activeLeases
  , activeLeasesWithEnv
  , activeLeasesWithCount
  , activeLeasesWithCountWithEnv
  , claimState
  , claimIssue
  , claimIssueWithEnv
  , releaseIssue
  , releaseIssueWithEnv
  , compareLeaseRefDocuments
  ) where

import Control.Concurrent (MVar, modifyMVar, newMVar)
import Control.Monad (forM, unless)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import Data.Char (isControl, isSpace)
import qualified Data.Map.Strict as Map
import Data.List (minimumBy)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time
  ( UTCTime
  , addUTCTime
  , defaultTimeLocale
  , formatTime
  , diffUTCTime
  , parseTimeM
  )
import Gremlin.Crypto (sha256)
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv)
import Gremlin.Event
  ( SignedDocument
  , SigningDomain (DomainLease)
  , Verified
  , decodeSignedDocument
  , encodeSignedDocument
  , rejectUnknownFields
  , signDocument
  , signedDocumentId
  , unverifiedDocumentValue
  , verifyDocument
  )
import Gremlin.Identity
  ( Identity
  , encodeBase64Url
  , identityPublic
  , parsePublicIdentityText
  , publicIdentityFingerprint
  )
import Gremlin.Repository
  ( RefMergeOrder (..)
  , Repository
  , listRefTips
  , readRefDocuments
  , readRefDocumentsAt
  , writeParentlessRefDocument
  )
import Gremlin.Trust
  ( TrustVerificationView
  , ensureViewWriterCompatible
  , trustMemberPublicKey
  , trustStateId
  , trustStateMembers
  , trustStateProtocol
  , trustStateRepository
  , trustViewState
  , trustViewStates
  )
import Gremlin.Types (ClaimState (..), ErrorCode (..), throwGremlinError)

data LeaseStatus
  = LeaseStatusActive !UTCTime
  | LeaseStatusReleased !UTCTime
  deriving stock (Eq, Show)

data Lease = Lease
  { leaseId :: !Text
  , leaseRepository :: !Text
  , leaseIssue :: !Text
  , leaseFingerprint :: !Text
  , leaseAgentId :: !Text
  , leaseIssuedAt :: !UTCTime
  , leaseStatus :: !LeaseStatus
  , leaseCounter :: !Int
  , leaseTrust :: !Text
  }
  deriving stock (Eq, Show)

leaseExpiresAt :: Lease -> UTCTime
leaseExpiresAt lease = case leaseStatus lease of
  LeaseStatusActive t -> t
  LeaseStatusReleased t -> t

leaseReleased :: Lease -> Bool
leaseReleased lease = case leaseStatus lease of
  LeaseStatusReleased _ -> True
  LeaseStatusActive _ -> False

-- | Phase-indexed witness proving that a 'Lease' was verified as non-released,
-- unexpired at the check clock, and signed by a currently trusted member.
data LiveLease = LiveLease
  { liveLease :: !Lease
  , liveLeaseExpiresAt :: !UTCTime
  }
  deriving stock (Eq, Show)

liveLeaseId :: LiveLease -> Text
liveLeaseId = leaseId . liveLease

liveLeaseIssue :: LiveLease -> Text
liveLeaseIssue = leaseIssue . liveLease

liveLeaseFingerprint :: LiveLease -> Text
liveLeaseFingerprint = leaseFingerprint . liveLease

liveLeaseAgentId :: LiveLease -> Text
liveLeaseAgentId = leaseAgentId . liveLease

liveLeaseIssuedAt :: LiveLease -> UTCTime
liveLeaseIssuedAt = leaseIssuedAt . liveLease

liveLeaseCounter :: LiveLease -> Int
liveLeaseCounter = leaseCounter . liveLease

liveLeaseTrust :: LiveLease -> Text
liveLeaseTrust = leaseTrust . liveLease

data LeaseWire = LeaseWire
  { wireRepository :: !Text
  , wireIssue :: !Text
  , wireFingerprint :: !Text
  , wireAgentId :: !Text
  , wireIssuedAt :: !Text
  , wireExpiresAt :: !Text
  , wireCounter :: !Int
  , wireReleased :: !Bool
  , wireTrust :: !Text
  }

instance ToJSON LeaseWire where
  toJSON LeaseWire {..} = object
    [ "format" .= (2 :: Int)
    , "repository" .= wireRepository
    , "issue" .= wireIssue
    , "fingerprint" .= wireFingerprint
    , "agent_id" .= wireAgentId
    , "issued_at" .= wireIssuedAt
    , "expires_at" .= wireExpiresAt
    , "counter" .= wireCounter
    , "released" .= wireReleased
    , "trust" .= wireTrust
    ]

instance FromJSON LeaseWire where
  parseJSON = withObject "lease" $ \value -> do
    rejectUnknownFields "lease"
      [ "format", "repository", "issue", "fingerprint", "agent_id", "issued_at"
      , "expires_at", "counter", "released", "trust"
      ] value
    format <- value .: "format"
    unless (format == (2 :: Int)) (fail "unsupported lease format")
    LeaseWire <$> value .: "repository" <*> value .: "issue"
      <*> value .: "fingerprint" <*> value .: "agent_id"
      <*> value .: "issued_at" <*> value .: "expires_at"
      <*> value .: "counter" <*> value .: "released" <*> value .: "trust"

activeLeases :: Repository -> TrustVerificationView -> IO [LiveLease]
activeLeases = activeLeasesWithEnv defaultHostEnv

activeLeasesWithEnv :: HostEnv -> Repository -> TrustVerificationView -> IO [LiveLease]
activeLeasesWithEnv env repo view = fst <$> activeLeasesWithCountWithEnv env repo view

activeLeasesWithCount :: Repository -> TrustVerificationView -> IO ([LiveLease], Int)
activeLeasesWithCount = activeLeasesWithCountWithEnv defaultHostEnv

activeLeasesWithCountWithEnv :: HostEnv -> Repository -> TrustVerificationView -> IO ([LiveLease], Int)
activeLeasesWithCountWithEnv env repo view = do
  documents <- readRefDocuments repo "refs/gremlin/leases/"
  leases <- forM documents $ \(refName, _oid, bytes) -> validateLease env view refName bytes
  live <- liveLeases env view leases
  pure (live, length documents)

-- Immutable object IDs are the cache keys. A trust-head change invalidates all
-- authorization results, and disappeared refs are dropped from the snapshot.
-- Released/expired leases are retained as validated objects, not live claims.
newtype LeaseCache = LeaseCache
  (MVar (Maybe (Text, Text), Map.Map Text (Text, Lease)))

newLeaseCache :: IO LeaseCache
newLeaseCache = LeaseCache <$> newMVar (Nothing, Map.empty)

activeLeasesCached :: LeaseCache -> Repository -> TrustVerificationView -> IO [LiveLease]
activeLeasesCached = activeLeasesCachedWithEnv defaultHostEnv

activeLeasesCachedWithEnv :: HostEnv -> LeaseCache -> Repository -> TrustVerificationView -> IO [LiveLease]
activeLeasesCachedWithEnv env (LeaseCache cache) repo view = do
  leases <- modifyMVar cache $ \(basis, previous) -> do
    let state = trustViewState view
        currentBasis = (trustStateRepository state, trustStateId state)
        known = if basis == Just currentBasis then previous else Map.empty
    tips <- listRefTips repo "refs/gremlin/leases/"
    let changed = [(refName, oid) | (refName, oid) <- tips,
          maybe True ((/= oid) . fst) (Map.lookup refName known)]
    documents <- readRefDocumentsAt repo changed
    validated <- forM documents $ \(refName, oid, bytes) -> do
      lease <- validateLease env view refName bytes
      pure (refName, (oid, lease))
    let available = Map.union (Map.fromList validated) known
        current = Map.fromList [(refName, entry) | (refName, _) <- tips,
          Just entry <- [Map.lookup refName available]]
    pure ((Just currentBasis, current), map (snd . snd) (Map.toAscList current))
  liveLeases env view leases

liveLeases :: HostEnv -> TrustVerificationView -> [Lease] -> IO [LiveLease]
liveLeases env view leases = do
  now <- hostNow env
  -- Keep the time-dependent validation live even for cached objects (for
  -- example, after the host clock is moved backwards).
  unless (all ((<= addUTCTime 300 now) . leaseIssuedAt) leases) $
    throwGremlinError ErrValidation "lease issue time is implausibly far in the future"
  let currentMembers = trustStateMembers (trustViewState view)
  pure
    [ LiveLease lease expiresAt
    | lease <- leases
    , LeaseStatusActive expiresAt <- [leaseStatus lease]
    , expiresAt > now
    , Map.member (leaseFingerprint lease) currentMembers
    ]

-- All live lease refs remain visible for diagnostics.  When disconnected
-- replicas create competing claims, every replica elects the same advisory
-- winner from the stable claimant identity rather than whichever ref it read
-- first.
claimState :: [LiveLease] -> LiveLease -> ClaimState
claimState leases lease
  | length contenders <= 1 = ClaimActive
  | claimant winner == claimant lease = ClaimContestedWinner
  | otherwise = ClaimContestedLoser
 where
  contenders = filter ((== liveLeaseIssue lease) . liveLeaseIssue) leases
  winner = minimumBy (comparing claimant) contenders
  claimant item = (liveLeaseFingerprint item, liveLeaseAgentId item)

claimIssue :: Repository -> TrustVerificationView -> Identity -> Text -> Text -> Int -> IO LiveLease
claimIssue = claimIssueWithEnv defaultHostEnv

claimIssueWithEnv :: HostEnv -> Repository -> TrustVerificationView -> Identity -> Text -> Text -> Int -> IO LiveLease
claimIssueWithEnv env repo view identity agentId issueId durationSeconds = do
  ensureViewWriterCompatible view
  validateClaimIdentity agentId issueId
  unless (durationSeconds > 0 && durationSeconds <= 86400) $
    throwGremlinError ErrValidation "claim duration must be between 1 second and 24 hours"
  now <- hostNow env
  leases <- activeLeasesWithEnv env repo view
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
      own = [lease | lease <- leases, liveLeaseIssue lease == issueId,
        (liveLeaseFingerprint lease, liveLeaseAgentId lease) == (fingerprint, agentId)]
      competing = [lease | lease <- leases, liveLeaseIssue lease == issueId,
        (liveLeaseFingerprint lease, liveLeaseAgentId lease) /= (fingerprint, agentId)]
  case competing of
    _ : _ | not (null own) -> do
      let winner = minimumBy (comparing (\lease -> (liveLeaseFingerprint lease, liveLeaseAgentId lease)))
            (own <> competing)
      unless ((liveLeaseFingerprint winner, liveLeaseAgentId winner) == (fingerprint, agentId)) $
        throwGremlinError ErrClaimContested
          ("claim is contested; the deterministic winner is " <> liveLeaseAgentId winner)
    competingLease : _ -> do
      let winner = minimumBy (comparing (\lease -> (liveLeaseFingerprint lease, liveLeaseAgentId lease)))
            (competingLease : drop 1 competing)
      throwGremlinError ErrClaimUnavailable
        ("issue is already claimed by " <> liveLeaseAgentId winner)
    [] -> pure ()
  refName <- leaseRef issueId fingerprint agentId
  previous <- currentLeaseAt env repo view refName
  let counter = maybe 0 ((+ 1) . leaseCounter) previous
      expiresAt = addUTCTime (fromIntegral durationSeconds) now
      wire = LeaseWire
        { wireRepository = trustStateRepository state
        , wireIssue = issueId
        , wireFingerprint = fingerprint
        , wireAgentId = agentId
        , wireIssuedAt = renderTime now
        , wireExpiresAt = renderTime expiresAt
        , wireCounter = counter
        , wireReleased = False
        , wireTrust = trustStateId state
        }
      state = trustViewState view
  written <- writeLease repo identity refName wire
  pure (LiveLease written (leaseExpiresAt written))

releaseIssue :: Repository -> TrustVerificationView -> Identity -> Text -> Text -> IO Lease
releaseIssue = releaseIssueWithEnv defaultHostEnv

releaseIssueWithEnv :: HostEnv -> Repository -> TrustVerificationView -> Identity -> Text -> Text -> IO Lease
releaseIssueWithEnv env repo view identity agentId issueId = do
  ensureViewWriterCompatible view
  validateClaimIdentity agentId issueId
  now <- hostNow env
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
      state = trustViewState view
  refName <- leaseRef issueId fingerprint agentId
  previous <- currentLeaseAt env repo view refName >>= maybe
    (throwGremlinError ErrValidation "this agent does not hold a claim on the issue") pure
  let wire = LeaseWire
        { wireRepository = trustStateRepository state
        , wireIssue = issueId
        , wireFingerprint = fingerprint
        , wireAgentId = agentId
        , wireIssuedAt = renderTime now
        , wireExpiresAt = renderTime now
        , wireCounter = leaseCounter previous + 1
        , wireReleased = True
        , wireTrust = trustStateId state
        }
  writeLease repo identity refName wire

-- | Compare two parentless lease snapshot blobs for the same ref during sync
-- pull using monotonic lease counters. Full cryptographic verification runs
-- immediately afterward via 'activeLeases'.
compareLeaseRefDocuments :: Text -> BS.ByteString -> BS.ByteString -> IO RefMergeOrder
compareLeaseRefDocuments refName localBytes remoteBytes = do
  localWire <- decodeWire localBytes
  remoteWire <- decodeWire remoteBytes
  expectedLocal <- leaseRef (wireIssue localWire) (wireFingerprint localWire) (wireAgentId localWire)
  expectedRemote <- leaseRef (wireIssue remoteWire) (wireFingerprint remoteWire) (wireAgentId remoteWire)
  unless (expectedLocal == refName && expectedRemote == refName) $
    throwGremlinError ErrTrust ("lease ref path does not match its claimant and issue: " <> refName)
  pure $ case compare (wireCounter remoteWire) (wireCounter localWire) of
    GT -> TakeRemote
    LT -> KeepLocal
    EQ -> DivergentRef
 where
  decodeWire bytes = do
    document <- either (throwGremlinError ErrValidation . Text.pack) pure (decodeSignedDocument bytes)
    either (throwGremlinError ErrValidation . Text.pack) pure
      (AesonTypes.parseEither parseJSON (unverifiedDocumentValue document))

validateClaimIdentity :: Text -> Text -> IO ()
validateClaimIdentity agentId issueId = do
  unless (not (Text.null (Text.strip agentId))) $
    throwGremlinError ErrValidation "lease agent ID must not be empty"
  validateLeaseIssueId issueId

validateLeaseIssueId :: Text -> IO ()
validateLeaseIssueId issueId = do
  let stripped = Text.strip issueId
  unless (not (Text.null stripped) && stripped == issueId &&
      not (".." `Text.isInfixOf` issueId) &&
      not (Text.any invalidChar issueId)) $
    throwGremlinError ErrValidation "lease issue ID is invalid"
 where
  invalidChar c = c == '/' || c == '\\' || c == ':' || isControl c || isSpace c

currentLeaseAt :: HostEnv -> Repository -> TrustVerificationView -> Text -> IO (Maybe Lease)
currentLeaseAt env repo view refName = do
  documents <- readRefDocuments repo refName
  case documents of
    [] -> pure Nothing
    [(actualRef, _, bytes)] -> Just <$> validateLease env view actualRef bytes
    _ -> throwGremlinError ErrConflict "multiple refs matched one lease"

writeLease :: Repository -> Identity -> Text -> LeaseWire -> IO Lease
writeLease repo identity refName wire = do
  document <- signDocument identity DomainLease (toJSON wire)
  _ <- writeParentlessRefDocument repo refName (encodeSignedDocument document)
  wireToLease document wire

validateLease :: HostEnv -> TrustVerificationView -> Text -> BS.ByteString -> IO Lease
validateLease env view refName bytes = do
  document <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeSignedDocument bytes)
  wire <- either (throwGremlinError ErrTrust . Text.pack) pure
    (AesonTypes.parseEither parseJSON (unverifiedDocumentValue document))
  unless (wireRepository wire == trustStateRepository (trustViewState view))
    (throwGremlinError ErrTrust "lease belongs to another repository")
  state <- maybe (throwGremlinError ErrTrust "lease refers to an unknown trust state") pure
    (Map.lookup (wireTrust wire) (trustViewStates view))
  unless (trustStateProtocol state == trustStateProtocol (trustViewState view)) $
    throwGremlinError ErrTrust "lease uses an obsolete repository protocol"
  member <- maybe (throwGremlinError ErrTrust "lease signer was not trusted at its trust state") pure
    (Map.lookup (wireFingerprint wire) (trustStateMembers state))
  public <- parsePublicIdentityText (trustMemberPublicKey member)
    >>= either (throwGremlinError ErrTrust . Text.pack) pure
  verifiedDoc <- verifyDocument public DomainLease document >>= maybe
    (throwGremlinError ErrTrust "invalid lease signature") pure
  lease <- wireToLease verifiedDoc wire
  validateLeaseIssueId (leaseIssue lease)
  expectedRef <- leaseRef (leaseIssue lease) (leaseFingerprint lease) (leaseAgentId lease)
  unless (refName == expectedRef) $
    throwGremlinError ErrTrust "lease ref path does not match its signed claimant and issue"
  now <- hostNow env
  unless (not (Text.null (Text.strip (leaseAgentId lease)))) $
    throwGremlinError ErrValidation "lease agent ID must not be empty"
  unless (leaseCounter lease >= 0) (throwGremlinError ErrValidation "lease counter must not be negative")
  let duration = diffUTCTime (leaseExpiresAt lease) (leaseIssuedAt lease)
  unless (duration >= 0 && duration <= 86400) $
    throwGremlinError ErrValidation "lease interval must be between zero and 24 hours"
  unless (leaseIssuedAt lease <= addUTCTime 300 now) $
    throwGremlinError ErrValidation "lease issue time is implausibly far in the future"
  pure lease

wireToLease :: SignedDocument Verified -> LeaseWire -> IO Lease
wireToLease document LeaseWire {..} = do
  issued <- parseTime wireIssuedAt
  expires <- parseTime wireExpiresAt
  identifier <- signedDocumentId document
  pure Lease
    { leaseId = identifier
    , leaseRepository = wireRepository
    , leaseIssue = wireIssue
    , leaseFingerprint = wireFingerprint
    , leaseAgentId = wireAgentId
    , leaseIssuedAt = issued
    , leaseStatus = if wireReleased then LeaseStatusReleased issued else LeaseStatusActive expires
    , leaseCounter = wireCounter
    , leaseTrust = wireTrust
    }

leaseRef :: Text -> Text -> Text -> IO Text
leaseRef issue fingerprint agentId = do
  claimant <- encodeBase64Url <$> sha256 (Text.encodeUtf8 (fingerprint <> "\NUL" <> agentId))
  pure ("refs/gremlin/leases/" <> issue <> "/" <> claimant)

renderTime :: UTCTime -> Text
renderTime = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

parseTime :: Text -> IO UTCTime
parseTime value = maybe (throwGremlinError ErrValidation "invalid lease timestamp") pure
  (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (Text.unpack value))
