module Gremlin.Event
  ( SignedDocument
  , signedDocumentValue
  , signedDocumentSignature
  , DataEvent
  , dataEventId
  , dataEventRepository
  , dataEventParents
  , dataEventTrust
  , dataEventActor
  , dataEventEpoch
  , dataEventPayload
  , EventPayload (..)
  , EventOp (..)
  , RepoStateSnapshot (..)
  , IssueAddPayload (..)
  , IssueEditPayload (..)
  , IssueCommentPayload (..)
  , IssueRejectPayload (..)
  , IssueResolvePayload (..)
  , IssueRemovePayload (..)
  , DocAddPayload (..)
  , ReviewOpenPayload (..)
  , ReviewReplyPayload (..)
  , SecretSetPayload (..)
  , ConfigSetPayload (..)
  , eventOpName
  , parseEventPayload
  , SigningDomain (..)
  , EventVisibility (..)
  , encodeSignedDocument
  , decodeSignedDocument
  , decodeJsonStrict
  , rejectUnknownFields
  , signDocument
  , verifyDocument
  , signedDocumentId
  , createDataEvent
  , openDataEvent
  , canonicalJson
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), object, withObject, (.:), (.:?), (.!=), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Double.Conversion.ByteString as DoubleConversion
import Gremlin.Anchors (SourceAnchor (..), parseAnchorPredicate)
import Gremlin.Crypto
  ( AeadKey
  , AssociatedData (..)
  , aeadDecrypt
  , aeadEncrypt
  , aeadNonceBytes
  , ed25519SignatureBytes
  , generateAeadNonce
  , mkAeadNonce
  , mkEd25519Signature
  , sha256
  , signDetached
  , verifyDetached
  )
import Gremlin.Identity
  ( Identity
  , PublicIdentity
  , decodeBase64Url
  , encodeBase64Url
  , identityPublic
  , identitySecretKey
  , publicIdentityFingerprint
  , publicIdentityKey
  )
import Gremlin.Types
  ( CommentOrigin (..)
  , ConfigKey
  , IssueStatus (..)
  , ReviewTargetKind
  , VisibilityMode (..)
  , configKeyText
  , currentKeyVersion
  , isEditableIssueStatus
  , parseCommentOrigin
  , parseConfigKey
  , parseIssueStatus
  , parseReviewTargetKind
  )

data SigningDomain
  = DomainTrustEvent
  | DomainDataEvent
  | DomainLease
  deriving stock (Eq, Ord, Show, Enum, Bounded)

signingDomainBytes :: SigningDomain -> BS.ByteString
signingDomainBytes = \case
  DomainTrustEvent -> "gremlin/trust-event/v2"
  DomainDataEvent -> "gremlin/data-event/v2"
  DomainLease -> "gremlin/lease/v2"

data EventVisibility
  = PublicEvent
  | PrivateEvent !AeadKey
  deriving stock (Eq, Show)

data SignedDocument = SignedDocument
  { signedDocumentValue :: !Value
  , signedDocumentSignature :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON SignedDocument where
  toJSON SignedDocument {..} = object
    [ "format" .= (1 :: Int)
    , "signed" .= signedDocumentValue
    , "signature" .= signedDocumentSignature
    , "canonicalization" .= ("rfc8785" :: Text)
    , "signature_suite" .= ("ed25519-v1" :: Text)
    ]

instance FromJSON SignedDocument where
  parseJSON = withObject "signed document" $ \objectValue -> do
    rejectUnknownFields "signed document"
      ["format", "signed", "signature", "canonicalization", "signature_suite"] objectValue
    format <- objectValue .: "format"
    unless (format == (1 :: Int)) (fail "unsupported signed-document format")
    scheme <- objectValue .: "canonicalization"
    unless (scheme == ("rfc8785" :: Text)) (fail "unsupported signed-document canonicalization")
    signatureSuite <- objectValue .: "signature_suite"
    unless (signatureSuite == ("ed25519-v1" :: Text)) (fail "unsupported signature suite")
    SignedDocument <$> objectValue .: "signed" <*> objectValue .: "signature"

data DataEvent = DataEvent
  { dataEventId :: !Text
  , dataEventRepository :: !Text
  , dataEventParents :: ![Text]
  , dataEventTrust :: !Text
  , dataEventActor :: !Text
  , dataEventEpoch :: !Int
  , dataEventPayload :: !EventPayload
  }
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------------
-- Typed event payloads (parsed and schema-validated once inside openDataEvent)
-- ---------------------------------------------------------------------------

data EventPayload = EventPayload
  { eventPayloadAgentId :: !(Maybe Text)
  , eventPayloadOp :: !EventOp
  }
  deriving stock (Eq, Show)

data RepoStateSnapshot = RepoStateSnapshot
  { repoStateBranch :: !(Maybe Text)
  , repoStateCommit :: !(Maybe Text)
  , repoStateDirty :: !Bool
  }
  deriving stock (Eq, Show)

data IssueAddPayload = IssueAddPayload
  { iaId :: !Text
  , iaTitle :: !Text
  , iaBody :: !Text
  , iaStatus :: !IssueStatus
  , iaTags :: ![Text]
  , iaAnchors :: ![SourceAnchor]
  , iaCreatedAt :: !Text
  , iaRepoState :: !(Maybe RepoStateSnapshot)
  }
  deriving stock (Eq, Show)

data IssueEditPayload = IssueEditPayload
  { ieId :: !Text
  , ieTitle :: !(Maybe Text)
  , ieBody :: !(Maybe Text)
  , ieStatus :: !(Maybe Text)
  , ieAnchors :: !(Maybe [SourceAnchor])
  , ieBaseRevision :: !Text
  , ieUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data IssueCommentPayload = IssueCommentPayload
  { icIssueId :: !Text
  , icCommentId :: !Text
  , icBody :: !Text
  , icOrigin :: !CommentOrigin
  , icAgentId :: !(Maybe Text)
  , icCreatedAt :: !Text
  }
  deriving stock (Eq, Show)

data IssueRejectPayload = IssueRejectPayload
  { irjIssueId :: !Text
  , irjCommentId :: !Text
  , irjBody :: !Text
  , irjBaseRevision :: !Text
  , irjUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data IssueResolvePayload = IssueResolvePayload
  { irsId :: !Text
  , irsBaseRevision :: !Text
  , irsUpdatedAt :: !Text
  , irsAgentId :: !(Maybe Text)
  , irsForce :: !Bool
  , irsReason :: !(Maybe Text)
  , irsFailedAnchors :: ![Text]
  }
  deriving stock (Eq, Show)

data IssueRemovePayload = IssueRemovePayload
  { irmId :: !Text
  , irmBaseRevision :: !Text
  , irmRemovedAt :: !Text
  , irmReason :: !Text
  , irmAgentId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data DocAddPayload = DocAddPayload
  { daId :: !Text
  , daPath :: !Text
  , daTitle :: !(Maybe Text)
  , daContent :: !Text
  , daTags :: ![Text]
  , daUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data ReviewOpenPayload = ReviewOpenPayload
  { roId :: !Text
  , roTargetKind :: !ReviewTargetKind
  , roTargetId :: !Text
  , roQuote :: !Text
  , roPrefix :: !Text
  , roSuffix :: !Text
  , roBody :: !Text
  , roCreatedAt :: !Text
  , roAgentId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ReviewReplyPayload = ReviewReplyPayload
  { rrId :: !Text
  , rrReviewId :: !Text
  , rrBody :: !Text
  , rrCreatedAt :: !Text
  , rrAgentId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data SecretSetPayload = SecretSetPayload
  { ssName :: !Text
  , ssDescription :: !(Maybe Text)
  , ssEpoch :: !Int
  , ssNonce :: !Text
  , ssCiphertext :: !Text
  }
  deriving stock (Eq, Show)

data ConfigSetPayload = ConfigSetPayload
  { csKey :: !ConfigKey
  , csKeyVersion :: !Int
  , csReset :: !Bool
  , csRawValue :: !Value
  , csBaseRevision :: !(Maybe Text)
  , csUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data EventOp
  = OpIssueAdd !IssueAddPayload
  | OpIssueBatch ![EventOp]
  | OpIssueLifecycleBatch ![EventOp]
  | OpIssueEdit !IssueEditPayload
  | OpIssueComment !IssueCommentPayload
  | OpIssueReject !IssueRejectPayload
  | OpIssueTag !Text !Bool ![Text] !(Maybe Text)
  | OpIssueLink !Text !Bool !Text !Text
  | OpIssueResolve !IssueResolvePayload
  | OpIssueReopen !Text !Text !Text
  | OpIssueArchive !Text !Text !Text
  | OpIssueUnarchive !Text !Text !Text
  | OpIssueRemove !IssueRemovePayload
  | OpDocAdd !DocAddPayload
  | OpDocEdit !Text !Text !Text !Text
  | OpDocMove !Text !Text !Text !Text
  | OpDocRemove !Text !Text
  | OpDocTag !Text !Bool ![Text] !Text
  | OpDocLink !Text !Bool !Text !Text !Text
  | OpReviewOpen !ReviewOpenPayload
  | OpReviewReply !ReviewReplyPayload
  | OpReviewResolve !Text !(Maybe Text) !Text
  | OpReviewReopen !Text !Text
  | OpSecretSet !SecretSetPayload
  | OpSecretRemove !Text
  | OpTagRename !Text !Text ![Text] ![Text]
  | OpTagRemove !Text ![Text] ![Text]
  | OpConfigSet !ConfigSetPayload
  deriving stock (Eq, Show)

eventOpName :: EventOp -> Text
eventOpName = \case
  OpIssueAdd _ -> "issue.add"
  OpIssueBatch _ -> "issue.batch"
  OpIssueLifecycleBatch _ -> "issue.lifecycle.batch"
  OpIssueEdit _ -> "issue.edit"
  OpIssueComment _ -> "issue.comment"
  OpIssueReject _ -> "issue.reject"
  OpIssueTag {} -> "issue.tag"
  OpIssueLink {} -> "issue.link"
  OpIssueResolve _ -> "issue.resolve"
  OpIssueReopen {} -> "issue.reopen"
  OpIssueArchive {} -> "issue.archive"
  OpIssueUnarchive {} -> "issue.unarchive"
  OpIssueRemove _ -> "issue.remove"
  OpDocAdd _ -> "doc.add"
  OpDocEdit {} -> "doc.edit"
  OpDocMove {} -> "doc.move"
  OpDocRemove {} -> "doc.remove"
  OpDocTag {} -> "doc.tag"
  OpDocLink {} -> "doc.link"
  OpReviewOpen _ -> "review.open"
  OpReviewReply _ -> "review.reply"
  OpReviewResolve {} -> "review.resolve"
  OpReviewReopen {} -> "review.reopen"
  OpSecretSet _ -> "secret.set"
  OpSecretRemove _ -> "secret.remove"
  OpTagRename {} -> "tag.rename"
  OpTagRemove {} -> "tag.remove"
  OpConfigSet _ -> "config.set"

parseEventPayload :: Value -> Either String EventPayload
parseEventPayload = AesonTypes.parseEither $ withObject "event" $ \fields -> do
  agentId <- fields .:? "agent_id"
  op <- parseOp (Object fields)
  pure EventPayload
    { eventPayloadAgentId = agentId
    , eventPayloadOp = op
    }

parseOp :: Value -> AesonTypes.Parser EventOp
parseOp = withObject "event operation" $ \fields -> do
  operation <- fields .: "operation"
  schema <- fields .: "schema"
  allowed <- maybe
    (fail ("unsupported schema " <> show (schema :: Int) <> " for " <> Text.unpack operation))
    pure
    (Map.lookup (operation, schema) operationFields)
  rejectUnknownFields ("event operation " <> Text.unpack operation) allowed fields
  case operation of
    "issue.add" -> do
      rawStatus <- fields .:? "status" .!= ("backlog" :: Text)
      status <- case parseIssueStatus rawStatus of
        Just parsed | isEditableIssueStatus parsed -> pure parsed
        _ -> fail ("invalid initial issue status: " <> Text.unpack rawStatus)
      rawAnchors <- fields .:? "anchors" .!= ([] :: [Value])
      anchors <- traverse parseSourceAnchor rawAnchors
      repoStateVal <- fields .:? "repository_state"
      repoState <- traverse parseRepoStateSnapshot repoStateVal
      OpIssueAdd <$> (IssueAddPayload
        <$> fields .: "id"
        <*> fields .: "title"
        <*> fields .: "body"
        <*> pure status
        <*> (fields .:? "tags" .!= [])
        <*> pure anchors
        <*> fields .: "created_at"
        <*> pure repoState)
    "issue.batch" -> do
      rawItems <- fields .: "items"
      ops <- traverse parseBatchItem rawItems
      pure (OpIssueBatch ops)
    "issue.lifecycle.batch" -> do
      rawItems <- fields .: "items"
      ops <- traverse parseLifecycleBatchItem rawItems
      pure (OpIssueLifecycleBatch ops)
    "issue.edit" -> do
      rawAnchors <- fields .:? "anchors"
      anchors <- traverse (traverse parseSourceAnchor) rawAnchors
      OpIssueEdit <$> (IssueEditPayload
        <$> fields .: "id"
        <*> fields .:? "title"
        <*> fields .:? "body"
        <*> fields .:? "status"
        <*> pure anchors
        <*> fields .: "base_revision"
        <*> fields .: "updated_at")
    "issue.comment" -> do
      rawOrigin <- fields .:? "origin" .!= ("agent" :: Text)
      origin <- maybe (fail "issue comment origin must be agent or user") pure
        (parseCommentOrigin rawOrigin)
      agentId <- fields .:? "agent_id"
      when (origin == OriginUser && agentId /= (Nothing :: Maybe Text)) $
        fail "user-originated issue comments cannot name an agent"
      OpIssueComment <$> (IssueCommentPayload
        <$> fields .: "id"
        <*> fields .: "comment_id"
        <*> fields .: "body"
        <*> pure origin
        <*> pure agentId
        <*> fields .: "created_at")
    "issue.reject" -> do
      rawOrigin <- fields .: "origin"
      unless (parseCommentOrigin rawOrigin == Just OriginUser) $
        fail "issue rejection origin must be user"
      OpIssueReject <$> (IssueRejectPayload
        <$> fields .: "id"
        <*> fields .: "comment_id"
        <*> fields .: "body"
        <*> fields .: "base_revision"
        <*> fields .: "updated_at")
    "issue.tag" ->
      OpIssueTag <$> fields .: "id" <*> fields .: "add" <*> fields .: "tags" <*> fields .:? "base_revision"
    "issue.link" -> do
      identifier <- fields .: "id"
      add <- fields .: "add"
      kind <- fields .: "kind"
      target <- fields .: "target"
      unless (kind `elem` ["blocks", "depends-on", "duplicate-of", "related-to", "references"]) $
        fail ("invalid projected relation kind: " <> Text.unpack kind)
      pure (OpIssueLink identifier add kind target)
    "issue.resolve" ->
      OpIssueResolve <$> (IssueResolvePayload
        <$> fields .: "id"
        <*> fields .: "base_revision"
        <*> fields .: "updated_at"
        <*> fields .:? "agent_id"
        <*> (fields .:? "force" .!= False)
        <*> fields .:? "reason"
        <*> (fields .:? "failed_anchors" .!= []))
    "issue.reopen" ->
      OpIssueReopen <$> fields .: "id" <*> fields .: "base_revision" <*> fields .: "updated_at"
    "issue.archive" ->
      OpIssueArchive <$> fields .: "id" <*> fields .: "base_revision" <*> fields .: "updated_at"
    "issue.unarchive" ->
      OpIssueUnarchive <$> fields .: "id" <*> fields .: "base_revision" <*> fields .: "updated_at"
    "issue.remove" ->
      OpIssueRemove <$> (IssueRemovePayload
        <$> fields .: "id"
        <*> fields .: "base_revision"
        <*> fields .: "removed_at"
        <*> fields .: "reason"
        <*> fields .:? "agent_id")
    "doc.add" ->
      OpDocAdd <$> (DocAddPayload
        <$> fields .: "id"
        <*> fields .: "path"
        <*> fields .:? "title"
        <*> fields .: "content"
        <*> (fields .:? "tags" .!= [])
        <*> fields .: "updated_at")
    "doc.edit" ->
      OpDocEdit <$> fields .: "id" <*> fields .: "content" <*> fields .: "base_revision" <*> fields .: "updated_at"
    "doc.move" ->
      OpDocMove <$> fields .: "id" <*> fields .: "path" <*> fields .: "base_revision" <*> fields .: "updated_at"
    "doc.remove" ->
      OpDocRemove <$> fields .: "id" <*> fields .: "base_revision"
    "doc.tag" ->
      OpDocTag <$> fields .: "id" <*> fields .: "add" <*> fields .: "tags" <*> fields .: "base_revision"
    "doc.link" -> do
      identifier <- fields .: "id"
      add <- fields .: "add"
      kind <- fields .: "kind"
      target <- fields .: "target"
      baseRevision <- fields .: "base_revision"
      unless (kind `elem` ["depends-on", "duplicate-of", "related-to", "references"]) $
        fail ("invalid projected relation kind: " <> Text.unpack kind)
      pure (OpDocLink identifier add kind target baseRevision)
    "review.open" -> do
      rawKind <- fields .: "target_kind"
      targetKind <- maybe (fail "review.open target_kind must be doc, issue, or file") pure
        (parseReviewTargetKind rawKind)
      OpReviewOpen <$> (ReviewOpenPayload
        <$> fields .: "id"
        <*> pure targetKind
        <*> fields .: "target_id"
        <*> fields .: "quote"
        <*> (fields .:? "prefix" .!= "")
        <*> (fields .:? "suffix" .!= "")
        <*> fields .: "body"
        <*> fields .: "created_at"
        <*> fields .:? "agent_id")
    "review.reply" ->
      OpReviewReply <$> (ReviewReplyPayload
        <$> fields .: "id"
        <*> fields .: "review_id"
        <*> fields .: "body"
        <*> fields .: "created_at"
        <*> fields .:? "agent_id")
    "review.resolve" ->
      OpReviewResolve <$> fields .: "id" <*> fields .:? "resolution_note" <*> fields .: "resolved_at"
    "review.reopen" ->
      OpReviewReopen <$> fields .: "id" <*> fields .: "reopened_at"
    "secret.set" -> do
      cipherSuite <- fields .: "cipher_suite"
      unless ((cipherSuite :: Text) == "xchacha20-poly1305-ietf-v1") $
        fail "unsupported secret-value cipher suite"
      OpSecretSet <$> (SecretSetPayload
        <$> fields .: "name"
        <*> fields .:? "description"
        <*> fields .: "epoch"
        <*> fields .: "nonce"
        <*> fields .: "ciphertext")
    "secret.remove" -> OpSecretRemove <$> fields .: "name"
    "tag.rename" ->
      OpTagRename <$> fields .: "tag" <*> fields .: "replacement"
        <*> fields .: "issue_ids" <*> fields .: "document_ids"
    "tag.remove" ->
      OpTagRemove <$> fields .: "tag" <*> fields .: "issue_ids" <*> fields .: "document_ids"
    "config.set" -> do
      rawKey <- fields .: "key"
      key <- either (fail . Text.unpack) pure (parseConfigKey rawKey)
      keyVersion <- fields .: "key_version"
      unless (keyVersion == currentKeyVersion key) $
        fail ("config key '" <> Text.unpack (configKeyText key) <> "' (version " <>
          show keyVersion <> ") requires a newer version of Gremlin")
      OpConfigSet <$> (ConfigSetPayload
        <$> pure key
        <*> pure keyVersion
        <*> fields .: "reset"
        <*> (fields .:? "value" .!= Null)
        <*> fields .:? "base_revision"
        <*> fields .: "updated_at")
    _ -> fail ("unsupported event operation: " <> Text.unpack operation)
 where
  parseBatchItem item = do
    op <- parseOp item
    case op of
      OpIssueAdd _ -> pure op
      OpIssueLink {} -> pure op
      _ -> fail "batch items must be issue.add or issue.link records"
  parseLifecycleBatchItem item = do
    op <- parseOp item
    case op of
      OpIssueArchive {} -> pure op
      OpIssueUnarchive {} -> pure op
      _ -> fail "issue lifecycle batch items must archive or unarchive issues"
  parseSourceAnchor = withObject "source anchor" $ \fields -> do
    rejectUnknownFields "source anchor" ["path", "snippet", "predicate"] fields
    rawPred <- fields .: "predicate"
    predicate <- maybe (fail "unsupported source-anchor predicate") pure (parseAnchorPredicate rawPred)
    SourceAnchor <$> fields .: "path" <*> fields .: "snippet" <*> pure predicate
  parseRepoStateSnapshot = withObject "repository state" $ \fields -> do
    rejectUnknownFields "repository state" ["format", "branch", "commit", "worktree_dirty"] fields
    format <- fields .: "format"
    unless (format == (1 :: Int)) (fail "unsupported repository-state format")
    RepoStateSnapshot <$> fields .:? "branch" <*> fields .:? "commit" <*> fields .: "worktree_dirty"

operationFields :: Map.Map (Text, Int) [Text]
operationFields = Map.fromList
  [ (("issue.add", 1), common ["id", "title", "body", "tags", "anchors", "created_at", "repository_state"])
  , (("issue.add", 2), common ["id", "title", "body", "status", "tags", "anchors", "created_at", "repository_state"])
  , (("issue.batch", 1), common ["items"])
  , (("issue.lifecycle.batch", 1), common ["items"])
  , (("issue.edit", 1), common ["id", "title", "body", "anchors", "status", "base_revision", "updated_at"])
  , (("issue.comment", 1), common ["id", "comment_id", "body", "origin", "created_at"])
  , (("issue.reject", 1), common ["id", "comment_id", "body", "origin", "base_revision", "updated_at"])
  , (("issue.tag", 1), common ["id", "add", "tags", "base_revision", "updated_at"])
  , (("issue.link", 1), common ["id", "add", "kind", "target", "updated_at"])
  , (("issue.resolve", 1), common ["id", "base_revision", "updated_at", "force", "reason", "failed_anchors"])
  , (("issue.reopen", 1), common ["id", "base_revision", "updated_at"])
  , (("issue.archive", 1), common ["id", "base_revision", "updated_at"])
  , (("issue.unarchive", 1), common ["id", "base_revision", "updated_at"])
  , (("issue.remove", 1), common ["id", "base_revision", "removed_at", "reason"])
  , (("doc.add", 1), common ["id", "path", "title", "content", "tags", "updated_at"])
  , (("doc.edit", 1), common ["id", "content", "base_revision", "updated_at"])
  , (("doc.move", 1), common ["id", "path", "base_revision", "updated_at"])
  , (("doc.remove", 1), common ["id", "base_revision", "updated_at"])
  , (("doc.tag", 1), common ["id", "add", "tags", "base_revision", "updated_at"])
  , (("doc.link", 1), common ["id", "add", "kind", "target", "base_revision", "updated_at"])
  , (("review.open", 1), common ["id", "target_kind", "target_id", "quote", "prefix", "suffix", "body", "created_at"])
  , (("review.reply", 1), common ["id", "review_id", "body", "created_at"])
  , (("review.resolve", 1), common ["id", "resolution_note", "resolved_at"])
  , (("review.reopen", 1), common ["id", "reopened_at"])
  , (("secret.set", 1), common ["name", "description", "epoch", "nonce", "ciphertext", "cipher_suite"])
  , (("secret.remove", 1), common ["name"])
  , (("tag.rename", 1), common ["tag", "replacement", "issue_ids", "document_ids", "updated_at"])
  , (("tag.remove", 1), common ["tag", "issue_ids", "document_ids", "updated_at"])
  , (("config.set", 1), common ["key", "key_version", "reset", "value", "base_revision", "updated_at"])
  ]
 where
  common fields = "schema" : "operation" : "agent_id" : fields

encodeSignedDocument :: SignedDocument -> BS.ByteString
encodeSignedDocument = LBS.toStrict . Aeson.encode

decodeSignedDocument :: BS.ByteString -> Either String SignedDocument
decodeSignedDocument = decodeJsonStrict

decodeJsonStrict :: FromJSON a => BS.ByteString -> Either String a
decodeJsonStrict bytes = do
  rejectDuplicateObjectKeys bytes
  value <- Aeson.eitherDecodeStrict' bytes
  normalized <- normalizeJcsValue value
  case Aeson.fromJSON normalized of
    Aeson.Error message -> Left message
    Aeson.Success result -> Right result

rejectUnknownFields :: String -> [Text] -> Object -> AesonTypes.Parser ()
rejectUnknownFields label allowed value = do
  let unknown = filter (`notElem` allowed) (map Key.toText (KeyMap.keys value))
  unless (null unknown) $ fail
    (label <> " contains unknown fields: " <> Text.unpack (Text.intercalate ", " unknown))

-- RFC 8785 interprets every JSON number as an IEEE-754 binary64 value.  Aeson
-- otherwise retains the exact decimal Scientific value, which would let two
-- different application integers share one canonical signing transcript.
normalizeJcsValue :: Value -> Either String Value
normalizeJcsValue value = case value of
  Number number ->
    let floating = toRealFloat number :: Double
    in if isNaN floating || isInfinite floating
      then Left "JSON number is outside the finite IEEE-754 range required by RFC 8785"
      else Right (Number (fromFloatDigits floating))
  Array values -> Array <$> traverse normalizeJcsValue values
  Object values -> Object <$> traverse normalizeJcsValue values
  _ -> Right value

signDocument :: Identity -> SigningDomain -> Value -> IO SignedDocument
signDocument identity domain signedValue = do
  signature <- signDetached (identitySecretKey identity) (signatureTranscript domain signedValue)
  pure SignedDocument
    { signedDocumentValue = signedValue
    , signedDocumentSignature = encodeBase64Url (ed25519SignatureBytes signature)
    }

verifyDocument :: PublicIdentity -> SigningDomain -> SignedDocument -> IO Bool
verifyDocument publicIdentity domain SignedDocument {..} =
  case decodeBase64Url signedDocumentSignature >>= mkEd25519Signature of
    Left _ -> pure False
    Right signature -> verifyDetached
      (publicIdentityKey publicIdentity)
      (signatureTranscript domain signedDocumentValue)
      signature

signedDocumentId :: SignedDocument -> IO Text
signedDocumentId document = do
  digest <- encodeBase64Url <$> sha256
    ("gremlin/signed-document-id/sha256/v1\NUL" <> documentCanonicalJson document)
  pure ("sha256:" <> digest)

createDataEvent
  :: Identity
  -> Text
  -> EventVisibility
  -> [Text]
  -> Text
  -> Int
  -> Value
  -> IO SignedDocument
createDataEvent identity repository visibility parents trustHead epoch payload = do
  payloadValue <- case visibility of
    PublicEvent -> pure (object ["mode" .= ("public" :: Text), "value" .= payload])
    PrivateEvent key -> do
      nonce <- generateAeadNonce
      let nonceText = encodeBase64Url (aeadNonceBytes nonce)
          associated = eventAssociatedData repository parents trustHead
            (publicIdentityFingerprint (identityPublic identity)) epoch nonceText
      ciphertext <- aeadEncrypt key nonce (AssociatedData associated) (LBS.toStrict (Aeson.encode payload))
      pure (object
        [ "mode" .= ("xchacha20-poly1305-ietf" :: Text)
        , "nonce" .= nonceText
        , "ciphertext" .= encodeBase64Url ciphertext
        ])
  signDocument identity DomainDataEvent (object
    [ "format" .= (2 :: Int)
    , "repository" .= repository
    , "parents" .= parents
    , "trust" .= trustHead
    , "actor" .= publicIdentityFingerprint (identityPublic identity)
    , "epoch" .= epoch
    , "payload" .= payloadValue
    ])

openDataEvent
  :: VisibilityMode
  -> (Text -> Maybe PublicIdentity)
  -> (Int -> Maybe AeadKey)
  -> SignedDocument
  -> IO (Either String DataEvent)
openDataEvent expectedVisibility findActor findEpoch document@SignedDocument {signedDocumentValue = value} =
  case AesonTypes.parseEither parseHeader value of
    Left message -> pure (Left message)
    Right (repository, parents, trustHead, actor, epoch, payloadWire) -> case findActor actor of
      Nothing -> pure (Left ("unknown event actor: " <> Text.unpack actor))
      Just publicIdentity -> do
        verified <- verifyDocument publicIdentity DomainDataEvent document
        if not verified then pure (Left "invalid data-event signature") else do
          opened <- case (expectedVisibility, payloadWire) of
            (Public, Left plaintext) -> pure (Right plaintext)
            (Public, Right _) ->
              pure (Left "encrypted data event is not allowed in a public repository")
            (Private, Left _) ->
              pure (Left "plaintext data event is not allowed in a private repository")
            (Private, Right (nonceText, cipherText)) ->
              case (decodeBase64Url nonceText >>= mkAeadNonce, decodeBase64Url cipherText) of
                (Right nonce, Right ciphertext) -> case findEpoch epoch of
                  Nothing -> pure (Left ("missing epoch key: " <> show epoch))
                  Just key -> do
                    let associated = eventAssociatedData repository parents trustHead actor epoch nonceText
                    plaintext <- aeadDecrypt key nonce (AssociatedData associated) ciphertext
                    pure $ maybe (Left "event payload authentication failed") decodeJsonStrict plaintext
                (Left message, _) -> pure (Left message)
                (_, Left message) -> pure (Left message)
          case opened >>= parseEventPayload of
            Left message -> pure (Left message)
            Right payload -> do
              eventId <- signedDocumentId document
              pure (Right DataEvent
                { dataEventId = eventId
                , dataEventRepository = repository
                , dataEventParents = parents
                , dataEventTrust = trustHead
                , dataEventActor = actor
                , dataEventEpoch = epoch
                , dataEventPayload = payload
                })
 where
  parseHeader = withObject "data event" $ \eventObject -> do
    rejectUnknownFields "data event"
      ["format", "repository", "parents", "trust", "actor", "epoch", "payload"] eventObject
    format <- eventObject .: "format"
    unless (format == (2 :: Int)) (fail "unsupported data-event format")
    (,,,,,) <$> eventObject .: "repository"
      <*> eventObject .: "parents"
      <*> eventObject .: "trust"
      <*> eventObject .: "actor"
      <*> eventObject .: "epoch"
      <*> (eventObject .: "payload" >>= withObject "event payload" (\payloadObject -> do
      mode <- payloadObject .: "mode"
      case (mode :: Text) of
        "public" -> do
          rejectUnknownFields "public event payload" ["mode", "value"] payloadObject
          Left <$> payloadObject .: "value"
        "xchacha20-poly1305-ietf" -> do
          rejectUnknownFields "encrypted event payload" ["mode", "nonce", "ciphertext"] payloadObject
          nonceText <- payloadObject .: "nonce"
          cipherText <- payloadObject .: "ciphertext"
          pure (Right (nonceText, cipherText))
        _ -> fail "unsupported data-event payload mode"))

eventAssociatedData :: Text -> [Text] -> Text -> Text -> Int -> Text -> BS.ByteString
eventAssociatedData repository parents trustHead actor epoch nonce = canonicalJson (object
  [ "format" .= (2 :: Int)
  , "repository" .= repository
  , "parents" .= parents
  , "trust" .= trustHead
  , "actor" .= actor
  , "epoch" .= epoch
  , "nonce" .= nonce
  ])

canonicalJson :: Value -> BS.ByteString
canonicalJson = LBS.toStrict . Builder.toLazyByteString . go
 where
  go Null = "null"
  go (Bool True) = "true"
  go (Bool False) = "false"
  go (String value) = Builder.lazyByteString (Aeson.encode value)
  go (Number value) = Builder.string8 (canonicalNumber value)
  go (Array values) = "[" <> comma (fmap go (toList values)) <> "]"
  go (Object values) = "{" <> comma
    [ go (String (Key.toText key)) <> ":" <> go item
    | (key, item) <- sortOn (TextEncoding.encodeUtf16BE . Key.toText . fst) (KeyMap.toList values)
    ] <> "}"
  comma [] = mempty
  comma (first : rest) = first <> foldMap ("," <>) rest
  toList = foldr (:) []

documentCanonicalJson :: SignedDocument -> BS.ByteString
documentCanonicalJson = canonicalJson . signedDocumentValue

signatureTranscript :: SigningDomain -> Value -> BS.ByteString
signatureTranscript domain value =
  "gremlin/signed-document/v1\NULrfc8785\NULed25519-v1\NUL"
    <> signingDomainBytes domain <> "\NUL" <> canonicalJson value

canonicalNumber :: Scientific -> String
canonicalNumber value
  | isNaN number || isInfinite number = error "non-finite JSON number"
  | otherwise = normalizePositiveExponent (BS8.unpack (DoubleConversion.toShortest number))
 where
  number = toRealFloat value :: Double
  normalizePositiveExponent rendered = case break (== 'e') rendered of
    (_, []) -> rendered
    (mantissa, _ : exponentValue) -> case exponentValue of
      sign : _ | sign `elem` ("+-" :: String) -> rendered
      _ -> mantissa <> "e+" <> exponentValue

-- Aeson intentionally accepts duplicate object keys.  Signed input must not:
-- different JSON implementations otherwise can verify one meaning and use
-- another.  This small structural pass decodes every key before comparing it.
rejectDuplicateObjectKeys :: BS.ByteString -> Either String ()
rejectDuplicateObjectKeys bytes = do
  end <- valueAt (spaceAt 0)
  unlessEither (spaceAt end == BS.length bytes) "trailing JSON input"
 where
  lengthBytes = BS.length bytes
  byteAt index = if index < lengthBytes then Just (BS.index bytes index) else Nothing
  spaceAt index = case byteAt index of
    Just byte | byte `elem` [9, 10, 13, 32] -> spaceAt (index + 1)
    _ -> index
  valueAt index = case byteAt index of
    Just 123 -> objectAt (index + 1) Set.empty
    Just 91 -> arrayAt (index + 1)
    Just 34 -> stringEnd index
    Just _ -> primitiveEnd index
    Nothing -> Left "unexpected end of JSON input"
  objectAt rawIndex seen = case byteAt (spaceAt rawIndex) of
    Just 125 -> Right (spaceAt rawIndex + 1)
    Just 34 -> do
      keyEnd <- stringEnd (spaceAt rawIndex)
      key <- Aeson.eitherDecodeStrict' (BS.take (keyEnd - spaceAt rawIndex)
        (BS.drop (spaceAt rawIndex) bytes))
      unlessEither (not (Set.member (key :: Text) seen)) ("duplicate JSON object key: " <> Text.unpack key)
      let colon = spaceAt keyEnd
      unlessEither (byteAt colon == Just 58) "expected ':' after JSON object key"
      next <- valueAt (spaceAt (colon + 1))
      case byteAt (spaceAt next) of
        Just 44 -> objectAt (spaceAt next + 1) (Set.insert key seen)
        Just 125 -> Right (spaceAt next + 1)
        _ -> Left "expected ',' or '}' in JSON object"
    _ -> Left "expected a JSON object key"
  arrayAt rawIndex = case byteAt (spaceAt rawIndex) of
    Just 93 -> Right (spaceAt rawIndex + 1)
    _ -> do
      next <- valueAt (spaceAt rawIndex)
      case byteAt (spaceAt next) of
        Just 44 -> arrayAt (spaceAt next + 1)
        Just 93 -> Right (spaceAt next + 1)
        _ -> Left "expected ',' or ']' in JSON array"
  stringEnd start = go (start + 1) False
   where
    go index escaped = case byteAt index of
      Nothing -> Left "unterminated JSON string"
      Just byte
        | escaped -> go (index + 1) False
        | byte == 92 -> go (index + 1) True
        | byte == 34 -> Right (index + 1)
        | byte < 32 -> Left "unescaped control character in JSON string"
        | otherwise -> go (index + 1) False
  primitiveEnd index = case byteAt index of
    Nothing -> Right index
    Just byte | byte `elem` [9, 10, 13, 32, 44, 93, 125] -> Right index
    _ -> primitiveEnd (index + 1)
  unlessEither True _ = Right ()
  unlessEither False message = Left message
