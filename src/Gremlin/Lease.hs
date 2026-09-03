module Gremlin.Lease
  ( Lease (..)
  , activeLeases
  , claimIssue
  , releaseIssue
  ) where

import Control.Monad (forM, unless)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time
  ( UTCTime
  , addUTCTime
  , defaultTimeLocale
  , formatTime
  , getCurrentTime
  , parseTimeM
  )
import Gremlin.Crypto (sha256)
import Gremlin.Event
  ( SignedDocument (..)
  , decodeSignedDocument
  , encodeSignedDocument
  , signDocument
  , signedDocumentId
  , verifyDocument
  )
import Gremlin.Identity (Identity (..), PublicIdentity (..), encodeBase64Url, loadPublicIdentity)
import Gremlin.Repository (Repository, readRefDocuments, writeRefDocument)
import Gremlin.Trust (TrustContext (..), TrustMember (..), TrustState (..))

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
    [ "format" .= (1 :: Int)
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
    format <- value .: "format"
    unless (format == (1 :: Int)) (fail "unsupported lease format")
    LeaseWire <$> value .: "repository" <*> value .: "issue"
      <*> value .: "fingerprint" <*> value .: "agent_id"
      <*> value .: "issued_at" <*> value .: "expires_at"
      <*> value .: "counter" <*> value .: "released" <*> value .: "trust"

activeLeases :: Repository -> TrustContext -> IO [Lease]
activeLeases repo context = do
  now <- getCurrentTime
  documents <- readRefDocuments repo "refs/gremlin/leases/"
  leases <- forM documents $ \(_refName, _oid, bytes) -> validateLease context bytes
  let currentMembers = trustStateMembers (trustContextState context)
  pure [lease | lease <- leases, not (leaseReleased lease), leaseExpiresAt lease > now,
    Map.member (leaseFingerprint lease) currentMembers]

claimIssue :: Repository -> TrustContext -> Identity -> Text -> Text -> Int -> IO Lease
claimIssue repo context identity agentId issueId durationSeconds = do
  unless (durationSeconds > 0 && durationSeconds <= 86400) $
    ioError (userError "claim duration must be between 1 second and 24 hours")
  now <- getCurrentTime
  leases <- activeLeases repo context
  let fingerprint = publicIdentityFingerprint (identityPublic identity)
      competing = [lease | lease <- leases, leaseIssue lease == issueId,
        (leaseFingerprint lease, leaseAgentId lease) /= (fingerprint, agentId)]
  case competing of
    competingLease : _ -> ioError (userError ("issue is already claimed by " <>
      Text.unpack (leaseAgentId competingLease)))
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

currentLeaseAt :: Repository -> TrustContext -> Text -> IO (Maybe Lease)
currentLeaseAt repo context refName = do
  documents <- readRefDocuments repo refName
  case documents of
    [] -> pure Nothing
    [(_, _, bytes)] -> Just <$> validateLease context bytes
    _ -> ioError (userError "multiple refs matched one lease")

writeLease :: Repository -> Identity -> Text -> LeaseWire -> IO Lease
writeLease repo identity refName wire = do
  document <- signDocument identity "gremlin/lease/v1\NUL" (toJSON wire)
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
  member <- maybe (ioError (userError "lease signer was not trusted at its trust state")) pure
    (Map.lookup (wireFingerprint wire) (trustStateMembers state))
  public <- loadPublicIdentity (Text.unpack (trustMemberPublicKey member))
  valid <- verifyDocument public "gremlin/lease/v1\NUL" document
  unless valid (ioError (userError "invalid lease signature"))
  wireToLease document wire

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
