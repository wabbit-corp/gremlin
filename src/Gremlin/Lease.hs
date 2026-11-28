module Gremlin.Lease
  ( Lease (..)
  , LeaseCache
  , newLeaseCache
  , activeLeasesCached
  , activeLeases
  , activeLeasesWithCount
  , claimState
  , claimIssue
  , releaseIssue
  ) where

import Control.Concurrent (MVar, modifyMVar, newMVar)
import Control.Monad (forM, unless)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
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
  , getCurrentTime
  , diffUTCTime
  , parseTimeM
  )
import Gremlin.Crypto (sha256)
import Gremlin.Event
  ( SignedDocument (..)
  , decodeSignedDocument
  , encodeSignedDocument
  , rejectUnknownFields
  , signDocument
  , signedDocumentId
  , verifyDocument
  )
import Gremlin.Identity (Identity (..), PublicIdentity (..), encodeBase64Url, loadPublicIdentity)
import Gremlin.Repository (Repository, listRefTips, readRefDocuments,
  readRefDocumentsAt, writeRefDocument)
import Gremlin.Trust
  ( TrustContext (..)
  , TrustMember (..)
  , TrustState (..)
  , ensureWriterCompatible
  )

data Lease = Lease
  { leaseId :: !Text
  , leaseRepository :: !Text
  , leaseIssue :: !Text
  , leaseFingerprint :: !Text
  , leaseAgentId :: !Text
  , leaseIssuedAt :: !UTCTime
  , leaseExpiresAt :: !UTCTime
  , leaseCounter :: !Int
  , leaseReleased :: !Bool
  , leaseTrust :: !Text
  }
  deriving stock (Eq, Show)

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

activeLeases :: Repository -> TrustContext -> IO [Lease]
activeLeases repo context = fst <$> activeLeasesWithCount repo context

activeLeasesWithCount :: Repository -> TrustContext -> IO ([Lease], Int)
activeLeasesWithCount repo context = do
  documents <- readRefDocuments repo "refs/gremlin/leases/"
  leases <- forM documents $ \(_refName, _oid, bytes) -> validateLease context bytes
  live <- liveLeases context leases
  pure (live, length documents)

-- Immutable object IDs are the cache keys. A trust-head change invalidates all
-- authorization results, and disappeared refs are dropped from the snapshot.
-- Released/expired leases are retained as validated objects, not live claims.
newtype LeaseCache = LeaseCache
  (MVar (Maybe (Text, Text), Map.Map Text (Text, Lease)))

newLeaseCache :: IO LeaseCache
newLeaseCache = LeaseCache <$> newMVar (Nothing, Map.empty)

activeLeasesCached :: LeaseCache -> Repository -> TrustContext -> IO [Lease]
activeLeasesCached (LeaseCache cache) repo context = do
  leases <- modifyMVar cache $ \(basis, previous) -> do
    let state = trustContextState context
        currentBasis = (trustStateRepository state, trustStateId state)
        known = if basis == Just currentBasis then previous else Map.empty
    tips <- listRefTips repo "refs/gremlin/leases/"
    let changed = [(refName, oid) | (refName, oid) <- tips,
          maybe True ((/= oid) . fst) (Map.lookup refName known)]
    documents <- readRefDocumentsAt repo changed
    validated <- forM documents $ \(refName, oid, bytes) -> do
      lease <- validateLease context bytes
      pure (refName, (oid, lease))
    let available = Map.union (Map.fromList validated) known
        current = Map.fromList [(refName, entry) | (refName, _) <- tips,
          Just entry <- [Map.lookup refName available]]
    pure ((Just currentBasis, current), map (snd . snd) (Map.toAscList current))
  liveLeases context leases

liveLeases :: TrustContext -> [Lease] -> IO [Lease]
liveLeases context leases = do
  now <- getCurrentTime
  -- Keep the time-dependent validation live even for cached objects (for
  -- example, after the host clock is moved backwards).
  unless (all ((<= addUTCTime 300 now) . leaseIssuedAt) leases) $
    ioError (userError "lease issue time is implausibly far in the future")
  let currentMembers = trustStateMembers (trustContextState context)
  pure [lease | lease <- leases, not (leaseReleased lease), leaseExpiresAt lease > now,
    Map.member (leaseFingerprint lease) currentMembers]

-- All live lease refs remain visible for diagnostics.  When disconnected
-- replicas create competing claims, every replica elects the same advisory
-- winner from the stable claimant identity rather than whichever ref it read
-- first.
claimState :: [Lease] -> Lease -> Text
claimState leases lease
  | length contenders <= 1 = "active"
  | claimant winner == claimant lease = "contested-winner"
  | otherwise = "contested-loser"
 where
  contenders = filter ((== leaseIssue lease) . leaseIssue) leases
  winner = minimumBy (comparing claimant) contenders
  claimant item = (leaseFingerprint item, leaseAgentId item)

claimIssue :: Repository -> TrustContext -> Identity -> Text -> Text -> Int -> IO Lease
claimIssue repo context identity agentId issueId durationSeconds = do
  ensureWriterCompatible context
  validateClaimIdentity agentId issueId
  unless (durationSeconds > 0 && durationSeconds <= 86400) $
    ioError (userError "claim duration must be between 1 second and 24 hours")
  now <- getCurrentTime
  leases <- activeLeases repo context
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
      own = [lease | lease <- leases, leaseIssue lease == issueId,
        (leaseFingerprint lease, leaseAgentId lease) == (fingerprint, agentId)]
      competing = [lease | lease <- leases, leaseIssue lease == issueId,
        (leaseFingerprint lease, leaseAgentId lease) /= (fingerprint, agentId)]
  case competing of
    _ : _ | not (null own) -> do
      let winner = minimumBy (comparing (\lease -> (leaseFingerprint lease, leaseAgentId lease)))
            (own <> competing)
      unless ((leaseFingerprint winner, leaseAgentId winner) == (fingerprint, agentId)) $
        ioError (userError ("claim is contested; the deterministic winner is " <>
          Text.unpack (leaseAgentId winner)))
    competingLease : _ -> do
      let winner = minimumBy (comparing (\lease -> (leaseFingerprint lease, leaseAgentId lease)))
            (competingLease : drop 1 competing)
      ioError (userError ("issue is already claimed by " <> Text.unpack (leaseAgentId winner)))
    [] -> pure ()
  refName <- leaseRef issueId fingerprint agentId
  previous <- currentLeaseAt repo context refName
  let counter = maybe 0 ((+ 1) . leaseCounter) previous
      wire = LeaseWire
        { wireRepository = trustStateRepository state
        , wireIssue = issueId
        , wireFingerprint = fingerprint
        , wireAgentId = agentId
        , wireIssuedAt = renderTime now
        , wireExpiresAt = renderTime (addUTCTime (fromIntegral durationSeconds) now)
        , wireCounter = counter
        , wireReleased = False
        , wireTrust = trustStateId state
        }
      state = trustContextState context
  writeLease repo identity refName wire

releaseIssue :: Repository -> TrustContext -> Identity -> Text -> Text -> IO Lease
releaseIssue repo context identity agentId issueId = do
  ensureWriterCompatible context
  validateClaimIdentity agentId issueId
  now <- getCurrentTime
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
      state = trustContextState context
  refName <- leaseRef issueId fingerprint agentId
  previous <- currentLeaseAt repo context refName >>= maybe
    (ioError (userError "this agent does not hold a claim on the issue")) pure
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

validateClaimIdentity :: Text -> Text -> IO ()
validateClaimIdentity agentId issueId = do
  unless (not (Text.null (Text.strip agentId))) $
    ioError (userError "lease agent ID must not be empty")
  unless (not (Text.null (Text.strip issueId))) $
    ioError (userError "lease issue ID must not be empty")

currentLeaseAt :: Repository -> TrustContext -> Text -> IO (Maybe Lease)
currentLeaseAt repo context refName = do
  documents <- readRefDocuments repo refName
  case documents of
    [] -> pure Nothing
    [(_, _, bytes)] -> Just <$> validateLease context bytes
    _ -> ioError (userError "multiple refs matched one lease")

writeLease :: Repository -> Identity -> Text -> LeaseWire -> IO Lease
writeLease repo identity refName wire = do
  document <- signDocument identity "gremlin/lease/v2\NUL" (toJSON wire)
  _ <- writeRefDocument repo refName (encodeSignedDocument document)
  wireToLease document wire

validateLease :: TrustContext -> BS.ByteString -> IO Lease
validateLease context bytes = do
  document <- either (ioError . userError) pure (decodeSignedDocument bytes)
  wire <- either (ioError . userError) pure
    (AesonTypes.parseEither parseJSON (signedDocumentValue document))
  unless (wireRepository wire == trustStateRepository (trustContextState context))
    (ioError (userError "lease belongs to another repository"))
  state <- maybe (ioError (userError "lease refers to an unknown trust state")) pure
    (Map.lookup (wireTrust wire) (trustContextStates context))
  unless (trustStateProtocol state == trustStateProtocol (trustContextState context)) $
    ioError (userError "lease uses an obsolete repository protocol")
  member <- maybe (ioError (userError "lease signer was not trusted at its trust state")) pure
    (Map.lookup (wireFingerprint wire) (trustStateMembers state))
  public <- loadPublicIdentity (Text.unpack (trustMemberPublicKey member))
  valid <- verifyDocument public "gremlin/lease/v2\NUL" document
  unless valid (ioError (userError "invalid lease signature"))
  lease <- wireToLease document wire
  now <- getCurrentTime
  unless (not (Text.null (Text.strip (leaseAgentId lease)))) $
    ioError (userError "lease agent ID must not be empty")
  unless (leaseCounter lease >= 0) (ioError (userError "lease counter must not be negative"))
  let duration = diffUTCTime (leaseExpiresAt lease) (leaseIssuedAt lease)
  unless (duration >= 0 && duration <= 86400) $
    ioError (userError "lease interval must be between zero and 24 hours")
  unless (leaseIssuedAt lease <= addUTCTime 300 now) $
    ioError (userError "lease issue time is implausibly far in the future")
  pure lease

wireToLease :: SignedDocument -> LeaseWire -> IO Lease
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
    , leaseExpiresAt = expires
    , leaseCounter = wireCounter
    , leaseReleased = wireReleased
    , leaseTrust = wireTrust
    }

leaseRef :: Text -> Text -> Text -> IO Text
leaseRef issue fingerprint agentId = do
  claimant <- encodeBase64Url <$> sha256 (Text.encodeUtf8 (fingerprint <> "\NUL" <> agentId))
  pure ("refs/gremlin/leases/" <> issue <> "/" <> claimant)

renderTime :: UTCTime -> Text
renderTime = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

parseTime :: Text -> IO UTCTime
parseTime value = maybe (ioError (userError "invalid lease timestamp")) pure
  (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (Text.unpack value))
