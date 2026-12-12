module Gremlin.Projection
  ( appendPayload
  , ensureProjection
  , loadVerifiedEvents
  , rebuildProjection
  , projectionRevision
  , newEntityId
  ) where

import qualified Control.Exception as Exception
import Control.Monad (forM_, unless, when)
import Data.Aeson (Value, withObject, (.:), (.:?), (.!=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Gremlin.Anchors (SourceAnchor (..), parseAnchorPredicate)
import Gremlin.Config
  ( ConfigKey
  , applyConfigSetting
  , configKeyDefaultJson
  , configKeyText
  , currentKeyVersion
  , loadRepoConfig
  , parseConfigKey
  , validateConfigCombination
  , validateConfigEventValue
  )
import Gremlin.Crypto (randomBytes, sha256)
import Gremlin.Database
import Gremlin.Event
import Gremlin.Identity (Identity, encodeBase64Url)
import Gremlin.Projection.Schema (clearProjection, projectionSchemaId)
import Gremlin.Repository
import Gremlin.Trust
import Gremlin.Types
  ( CommentOrigin (..)
  , ErrorCode (..)
  , IssueStatus (..)
  , ReviewTargetKind
  , Role (..)
  , VisibilityMode (..)
  , isEditableIssueStatus
  , issueStatusText
  , parseCommentOrigin
  , parseIssueStatus
  , parseReviewTargetKind
  , reviewTargetKindText
  , throwGremlinError
  )
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>))

-- ---------------------------------------------------------------------------
-- Typed event payloads (parsed and schema-validated exactly once per event)
-- ---------------------------------------------------------------------------

data ParsedEvent = ParsedEvent
  { parsedDataEvent :: !DataEvent
  , parsedAgentId :: !(Maybe Text)
  , parsedOp :: !EventOp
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

parseEvent :: DataEvent -> IO ParsedEvent
parseEvent event =
  case AesonTypes.parseEither parsePayload (dataEventPayload event) of
    Left err -> throwGremlinError ErrValidation (Text.pack err)
    Right (agentId, op) -> pure ParsedEvent
      { parsedDataEvent = event
      , parsedAgentId = agentId
      , parsedOp = op
      }
 where
  parsePayload = withObject "event" $ \fields -> do
    agentId <- fields .:? "agent_id"
    op <- parseOp (Aeson.Object fields)
    pure (agentId, op)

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
        <*> (fields .:? "value" .!= Aeson.Null)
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

-- ---------------------------------------------------------------------------
-- Public API
-- ---------------------------------------------------------------------------

appendPayload :: Repository -> Identity -> TrustContext -> Value -> IO Text
appendPayload repo identity context payload = do
  ensureWriterCompatible context
  let state = trustContextState context
      epoch = trustStateEpoch state
  tipDocuments <- readRefDocuments repo "refs/gremlin/data/"
  parents <- traverse (\(_, _, bytes) -> do
    document <- either (throwGremlinError ErrValidation . Text.pack) pure (decodeSignedDocument bytes)
    signedDocumentId document) tipDocuments
  visibility <- case trustStateVisibility state of
    Public -> pure PublicEvent
    Private -> PrivateEvent <$> deriveEventKey context epoch
  document <- createDataEvent identity (trustStateRepository state)
    visibility parents (trustStateId state) epoch (addSchema payload)
  eventId <- signedDocumentId document
  _ <- writeEventCommit repo DataEvents (encodeSignedDocument document)
  pure eventId

newEntityId :: IO Text
newEntityId = encodeHex <$> randomBytes 16
 where
  alphabet = "0123456789abcdef"
  encodeHex = Text.pack . concatMap (\byte ->
    [alphabet !! fromIntegral (byte `div` 16), alphabet !! fromIntegral (byte `mod` 16)]) . BS.unpack

projectionRevision :: Database -> IO (Maybe Text)
projectionRevision database = metadataValue database "projection_revision"

rebuildProjection :: Repository -> TrustContext -> Database -> IO Int
rebuildProjection repo context database = withFileLock
  (repositoryCommonGitDir repo </> "gremlin" </> "projection.lock") Exclusive $ \_ ->
  rebuildProjectionUnlocked repo context database

ensureProjection :: Repository -> TrustContext -> Database -> IO Int
ensureProjection repo context database = do
  schema <- metadataValue database "projection_schema"
  unless (schema == Just projectionSchemaId) $
    throwGremlinError ErrInternal "projection schema is incompatible; rebuild the disposable cache"
  currentTips <- listRefTips repo "refs/gremlin/data/"
  expected <- projectionFingerprintFor context currentTips
  projectionCountIfCurrent context database expected >>= \case
    Just count -> pure count
    Nothing -> withFileLock
      (repositoryCommonGitDir repo </> "gremlin" </> "projection.lock") Exclusive $ \_ -> do
        lockedTips <- listRefTips repo "refs/gremlin/data/"
        lockedExpected <- projectionFingerprintFor context lockedTips
        projectionCountIfCurrent context database lockedExpected >>= \case
          Just count -> pure count
          Nothing -> do
            incremental <- extendProjection repo context database lockedExpected lockedTips
            maybe (rebuildProjectionAt repo context database lockedExpected lockedTips) pure incremental

projectionCountIfCurrent :: TrustContext -> Database -> Text -> IO (Maybe Int)
projectionCountIfCurrent context database expected = do
  stored <- metadataValue database "projection_revision"
  repository <- metadataValue database "repository_id"
  epoch <- metadataValue database "active_epoch"
  count <- metadataCount database "projection_event_count"
  let state = trustContextState context
  pure $ case (stored, repository, epoch, count) of
    (Just actual, Just repositoryId, Just storedEpoch, Just eventCount)
      | actual == expected
      , repositoryId == trustStateRepository state
      , storedEpoch == Text.pack (show (trustStateEpoch state)) -> Just eventCount
    _ -> Nothing

rebuildProjectionUnlocked :: Repository -> TrustContext -> Database -> IO Int
rebuildProjectionUnlocked repo context database = do
  tips <- listRefTips repo "refs/gremlin/data/"
  refRevision <- projectionFingerprintFor context tips
  rebuildProjectionAt repo context database refRevision tips

loadVerifiedEvents :: Repository -> TrustContext -> IO [DataEvent]
loadVerifiedEvents repo context = do
  tips <- listRefTips repo "refs/gremlin/data/"
  if null tips
    then pure []
    else do
      stored <- readEventsBetween repo (map snd tips) []
      eventKeys <- deriveAllEventKeys context
      events <- traverse (\(_, bytes) -> openVerifiedDataEvent context eventKeys bytes) stored
      validateEventGraph context events
      topologicalEvents events

rebuildProjectionAt :: Repository -> TrustContext -> Database -> Text ->
  [(Text, Text)] -> IO Int
rebuildProjectionAt repo context database refRevision tips = do
  stored <- readEventsBetween repo (map snd tips) []
  eventKeys <- deriveAllEventKeys context
  events <- traverse (\(_, bytes) -> openVerifiedDataEvent context eventKeys bytes) stored
  validateEventGraph context events
  orderedEvents <- topologicalEvents events
  parsedEvents <- traverse parseEvent orderedEvents
  let oidToEventId = Map.fromList (zip (map fst stored) (map dataEventId events))
  frontier <- deriveFrontierFromVerified tips oidToEventId Map.empty
  let suppressedDocumentAdditives = concurrentDocumentAdditives parsedEvents
      suppressedIssueMutations = concurrentIssueMutations parsedEvents
  execute database "BEGIN IMMEDIATE" []
  (clearProjection database >> forM_ parsedEvents
      (applyEvent context database suppressedDocumentAdditives suppressedIssueMutations) >>
    writeProjectionMetadata database context refRevision tips frontier (length events) >>
    execute database "COMMIT" [])
    `catchProjection` execute database "ROLLBACK" []
  pure (length events)

projectionFingerprintFor :: TrustContext -> [(Text, Text)] -> IO Text
projectionFingerprintFor context tips =
  encodeBase64Url <$> sha256 (TextEncoding.encodeUtf8 (Text.intercalate "\NUL"
    (trustStateId (trustContextState context) :
      [refName <> "=" <> objectId | (refName, objectId) <- tips])))

extendProjection :: Repository -> TrustContext -> Database -> Text ->
  [(Text, Text)] -> IO (Maybe Int)
extendProjection repo context database refRevision currentTips = do
  storedTrust <- metadataValue database "projection_trust"
  storedTips <- metadataPairs database "projection_tips"
  storedFrontier <- metadataPairs database "projection_frontier"
  storedCount <- metadataCount database "projection_event_count"
  projectedRows <- query database "SELECT COUNT(*) FROM applied_events" []
  let state = trustContextState context
      projectedCount = case projectedRows of
        [[SqlInteger value]] -> Just (fromIntegral value)
        _ -> Nothing
  case (storedTrust, storedTips, storedFrontier, storedCount, projectedCount) of
    (Just trustId, Just oldTips, Just oldFrontier, Just oldCount, Just actualCount)
      | trustId == trustStateId state && oldCount == actualCount -> do
          fastForward <- tipsAdvanceSafely repo oldTips currentTips
          if not fastForward then pure Nothing else do
            stored <- readEventsBetween repo (map snd currentTips) (map snd oldTips)
            eventKeys <- deriveAllEventKeys context
            events <- traverse (\(_, bytes) -> openVerifiedDataEvent context eventKeys bytes) stored
            duplicates <- anyM (eventAlreadyApplied database . dataEventId) events
            unless (Set.size (Set.fromList (map dataEventId events)) == length events && not duplicates) $
              throwGremlinError ErrConflict "duplicate data-event identifier"
            let frontierIds = Set.fromList (map snd oldFrontier)
            if not (incrementalBoundarySafe frontierIds events)
              then pure Nothing
              else do
                validateIncrementalAuthorization context events
                ordered <- topologicalEventsFrom frontierIds events
                parsedEvents <- traverse parseEvent ordered
                let oidToEventId = Map.fromList (zip (map fst stored) (map dataEventId events))
                    oldFrontierMap = Map.fromList oldFrontier
                    oldOidToEventId = Map.fromList
                      [ (oid, eventId)
                      | (refName, oid) <- oldTips
                      , Just eventId <- [Map.lookup refName oldFrontierMap]
                      ]
                frontier <- deriveFrontierFromVerified currentTips oidToEventId oldOidToEventId
                let suppressed = concurrentDocumentAdditives parsedEvents
                    suppressedIssues = concurrentIssueMutations parsedEvents
                execute database "BEGIN IMMEDIATE" []
                (forM_ parsedEvents (applyEvent context database suppressed suppressedIssues) >>
                  writeProjectionMetadata database context refRevision currentTips frontier
                    (oldCount + length events) >>
                  execute database "COMMIT" [])
                  `catchProjection` execute database "ROLLBACK" []
                pure (Just (oldCount + length events))
    _ -> pure Nothing

-- | Derive the per-ref verified data frontier purely from the already-opened
-- verified event map (plus previously verified unchanged tips on incremental
-- extension) without re-reading or unverified-decoding Git objects.
deriveFrontierFromVerified
  :: [(Text, Text)]
  -> Map.Map Text Text
  -> Map.Map Text Text
  -> IO [(Text, Text)]
deriveFrontierFromVerified tips newOidMap priorOidMap = traverse resolve tips
 where
  resolve (refName, oid) = case Map.lookup oid newOidMap of
    Just eventId -> pure (refName, eventId)
    Nothing -> case Map.lookup oid priorOidMap of
      Just eventId -> pure (refName, eventId)
      Nothing -> throwGremlinError ErrInternal
        ("verified projection missing tip event for ref: " <> refName)

tipsAdvanceSafely :: Repository -> [(Text, Text)] -> [(Text, Text)] -> IO Bool
tipsAdvanceSafely repo oldTips currentTips = do
  let current = Map.fromList currentTips
      unique pairs = Map.size (Map.fromList pairs) == length pairs
  if not (unique oldTips && unique currentTips) ||
      any (`Map.notMember` current) (map fst oldTips)
    then pure False
    else and <$> traverse (\(refName, oldOid) -> case Map.lookup refName current of
      Nothing -> pure False
      Just newOid | newOid == oldOid -> pure True
      Just newOid -> commitDescendsFrom repo oldOid newOid) oldTips

incrementalBoundarySafe :: Set.Set Text -> [DataEvent] -> Bool
incrementalBoundarySafe oldFrontier events =
  all (all (`Set.member` known) . dataEventParents) events &&
  all ((== oldFrontier) . Set.fromList . dataEventParents) roots
 where
  eventIds = Set.fromList (map dataEventId events)
  known = oldFrontier <> eventIds
  roots = filter (all (`Set.notMember` eventIds) . dataEventParents) events

validateIncrementalAuthorization :: TrustContext -> [DataEvent] -> IO ()
validateIncrementalAuthorization context events = forM_ events $ \event -> do
  eventState <- maybe (throwGremlinError ErrTrust "data event refers to an unknown trust state") pure
    (Map.lookup (dataEventTrust event) (trustContextStates context))
  let currentState = trustContextState context
      stillTrusted = Map.member (dataEventActor event) (trustStateMembers currentState)
      obsoleteProtocol = trustStateProtocol eventState /= trustStateProtocol currentState
  unless (stillTrusted && not obsoleteProtocol) $
    throwGremlinError ErrTrust $ if obsoleteProtocol
      then "data event using an obsolete repository protocol is outside its activation frontier: " <>
        dataEventId event
      else "data event by a revoked identity is outside the revocation frontier: " <>
        dataEventId event

eventAlreadyApplied :: Database -> Text -> IO Bool
eventAlreadyApplied database identifier =
  not . null <$> query database "SELECT 1 FROM applied_events WHERE event_id=?" [SqlText identifier]

anyM :: (a -> IO Bool) -> [a] -> IO Bool
anyM _ [] = pure False
anyM predicate (value : rest) = predicate value >>= \case
  True -> pure True
  False -> anyM predicate rest

writeProjectionMetadata :: Database -> TrustContext -> Text -> [(Text, Text)] ->
  [(Text, Text)] -> Int -> IO ()
writeProjectionMetadata database context revision tips frontier count = do
  let state = trustContextState context
  writeMetadata database "projection_revision" revision
  writeMetadata database "projection_schema" projectionSchemaId
  writeMetadata database "projection_trust" (trustStateId state)
  writeMetadata database "projection_tips" (encodePairs tips)
  writeMetadata database "projection_frontier" (encodePairs frontier)
  writeMetadata database "repository_id" (trustStateRepository state)
  writeMetadata database "active_epoch" (Text.pack (show (trustStateEpoch state)))
  writeMetadata database "projection_event_count" (Text.pack (show count))

writeMetadata :: Database -> Text -> Text -> IO ()
writeMetadata database key value = execute database
  "INSERT INTO metadata(key,value) VALUES (?,?) ON CONFLICT(key) DO UPDATE SET value=excluded.value"
  [SqlText key, SqlText value]

metadataPairs :: Database -> Text -> IO (Maybe [(Text, Text)])
metadataPairs database key = metadataValue database key >>= \case
  Nothing -> pure Nothing
  Just value -> pure $ do
    pairs <- Aeson.decodeStrict' (TextEncoding.encodeUtf8 value)
    if Map.size (Map.fromList pairs) == length pairs then Just pairs else Nothing

metadataCount :: Database -> Text -> IO (Maybe Int)
metadataCount database key = metadataValue database key >>= \case
  Nothing -> pure Nothing
  Just value -> pure $ case reads (Text.unpack value) of
    [(count, "")] | count >= 0 -> Just count
    _ -> Nothing

encodePairs :: [(Text, Text)] -> Text
encodePairs = TextEncoding.decodeUtf8 . LBS.toStrict . Aeson.encode

validateEventGraph :: TrustContext -> [DataEvent] -> IO ()
validateEventGraph context events = do
  let byId = Map.fromList [(dataEventId event, event) | event <- events]
      currentState = trustContextState context
      currentMembers = trustStateMembers currentState
      observed = ancestorClosure byId (trustStateDataFrontier currentState)
  unless (Map.size byId == length events) (throwGremlinError ErrConflict "duplicate data-event identifier")
  forM_ (Map.elems (trustContextStates context)) $ \state ->
    forM_ (trustStateDataFrontier state) $ \frontierId ->
      unless (Map.member frontierId byId) $
        throwGremlinError ErrTrust ("trust frontier refers to a missing data event: " <> frontierId)
  forM_ events $ \event -> do
    forM_ (dataEventParents event) $ \parent -> unless (Map.member parent byId) $
      throwGremlinError ErrConflict ("data event has a missing parent: " <> parent)
    eventState <- maybe (throwGremlinError ErrTrust "data event refers to an unknown trust state") pure
      (Map.lookup (dataEventTrust event) (trustContextStates context))
    let stillTrusted = Map.member (dataEventActor event) currentMembers
        wasObserved = dataEventId event `Set.member` observed
        obsoleteProtocol = trustStateProtocol eventState /= trustStateProtocol currentState
    unless ((stillTrusted && not obsoleteProtocol) || wasObserved) $
      throwGremlinError ErrTrust $ if obsoleteProtocol
        then "data event using an obsolete repository protocol is outside its activation frontier: " <>
          dataEventId event
        else "data event by a revoked identity is outside the revocation frontier: " <>
          dataEventId event

-- Compute every event observed by the current trust frontier once.  Testing
-- each event with a separate ancestry walk makes cold recovery quadratic for a
-- long history; this work-list visits each event and parent edge at most once.
ancestorClosure :: Map.Map Text DataEvent -> [Text] -> Set.Set Text
ancestorClosure byId = go Set.empty
 where
  go seen [] = seen
  go seen (candidate : pending)
    | candidate `Set.member` seen = go seen pending
    | otherwise = case Map.lookup candidate byId of
        Nothing -> go seen pending
        Just event -> go (Set.insert candidate seen) (dataEventParents event <> pending)

topologicalEvents :: [DataEvent] -> IO [DataEvent]
topologicalEvents = topologicalEventsFrom Set.empty

topologicalEventsFrom :: Set.Set Text -> [DataEvent] -> IO [DataEvent]
topologicalEventsFrom initiallyApplied events
  | Map.size byId /= length events = throwGremlinError ErrConflict "duplicate data-event identifier"
  | otherwise = go initialReady indegrees [] 0
 where
  byId = Map.fromList [(dataEventId event, event) | event <- events]
  eventIds = Map.keysSet byId
  pendingParents event =
    [parent | parent <- dataEventParents event,
      parent `Set.member` eventIds, parent `Set.notMember` initiallyApplied]
  indegrees = Map.map (length . pendingParents) byId
  children = Map.fromListWith (<>)
    [(parent, [dataEventId event]) | event <- events, parent <- pendingParents event]
  initialReady = Map.keysSet (Map.filter (== 0) indegrees)
  go ready degrees ordered processed
    | Set.null ready =
        if processed == length events then pure (reverse ordered)
        else throwGremlinError ErrConflict "data-event graph contains a cycle"
    | otherwise =
        let levelIds = Set.toAscList ready
            levelEvents = [event | identifier <- levelIds, Just event <- [Map.lookup identifier byId]]
            (nextDegrees, nextReady) = foldl' releaseChildren (degrees, Set.empty) levelIds
        in go nextReady nextDegrees (reverse levelEvents <> ordered)
             (processed + length levelEvents)
  releaseChildren state identifier = foldl' releaseOne state
    (Map.findWithDefault [] identifier children)
  releaseOne (degrees, ready) child =
    let nextDegree = Map.findWithDefault 0 child degrees - 1
        updated = Map.insert child nextDegree degrees
    in (updated, if nextDegree == 0 then Set.insert child ready else ready)

-- Keep rollback local to this module without exposing a transaction primitive.
catchProjection :: IO a -> IO b -> IO a
catchProjection action rollback = Exception.onException action (rollback >> pure ())

-- ---------------------------------------------------------------------------
-- Projection application
-- ---------------------------------------------------------------------------

applyEvent
  :: TrustContext
  -> Database
  -> Set.Set Text
  -> Set.Set (Text, Text)
  -> ParsedEvent
  -> IO ()
applyEvent context database suppressedDocumentAdditives suppressedIssueMutations ParsedEvent {..} = do
  already <- query database "SELECT 1 FROM applied_events WHERE event_id = ?"
    [SqlText (dataEventId parsedDataEvent)]
  unless (not (null already)) $ do
    applyOperation context database suppressedDocumentAdditives suppressedIssueMutations parsedDataEvent parsedOp
    execute database
      "INSERT INTO applied_events(event_id, actor, agent_id, trust_id) VALUES (?, ?, ?, ?)"
      [ SqlText (dataEventId parsedDataEvent)
      , SqlText (dataEventActor parsedDataEvent)
      , maybe SqlNull SqlText parsedAgentId
      , SqlText (dataEventTrust parsedDataEvent)
      ]

applyOperation
  :: TrustContext
  -> Database
  -> Set.Set Text
  -> Set.Set (Text, Text)
  -> DataEvent
  -> EventOp
  -> IO ()
applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event op =
  case suppressedIssueOp op of
    Just (identifier, expectedRev)
      | (dataEventId event, identifier) `Set.member` suppressedIssueMutations ->
          recordConflict "issue" identifier (eventOpName op) expectedRev Nothing
            "concurrent issue removal supersedes this mutation"
    _ -> apply op
 where
  operation = eventOpName op

  apply = \case
    OpIssueAdd IssueAddPayload {..} -> do
      existing <- query database "SELECT revision FROM issues WHERE id=?" [SqlText iaId]
      if null existing then do
        execute database
          "INSERT INTO issues(id,title,body,status,priority,revision,created_at,updated_at,creation_branch,creation_commit,creation_dirty) VALUES (?,?,?,?,NULL,?,?,?,?,?,?)"
          [ SqlText iaId
          , SqlText iaTitle
          , SqlText iaBody
          , SqlText (issueStatusText iaStatus)
          , SqlText (dataEventId event)
          , SqlText iaCreatedAt
          , SqlText iaCreatedAt
          , maybe SqlNull (maybe SqlNull SqlText . repoStateBranch) iaRepoState
          , maybe SqlNull (maybe SqlNull SqlText . repoStateCommit) iaRepoState
          , maybe SqlNull (SqlInteger . fromIntegral . fromEnum . repoStateDirty) iaRepoState
          ]
        forM_ iaTags (insertIssueTag iaId)
        forM_ iaAnchors (insertAnchor iaId)
        index "issue" iaId iaTitle iaBody
      else recordConflict "issue" iaId operation Nothing (rowRevision existing) "issue identifier already exists"

    OpIssueBatch ops ->
      forM_ ops (applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event)

    OpIssueLifecycleBatch ops ->
      forM_ ops (applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event)

    OpIssueEdit IssueEditPayload {..} -> do
      current <- requireIssue ieId
      (oldTitle, oldBody) <- case current of
        [SqlText currentTitle, SqlText currentBody] -> pure (currentTitle, currentBody)
        _ -> throwGremlinError ErrInternal "invalid issue projection"
      let expected = Just ieBaseRevision
          statusValid = case ieStatus of
            Nothing -> True
            Just raw -> maybe False isEditableIssueStatus (parseIssueStatus raw)
      proceed <- if statusValid
        then checkRevision "issue" "issues" ieId operation expected
        else recordConflict "issue" ieId operation expected Nothing
          "event contains an invalid issue status" >> pure False
      when proceed $ do
        let newTitle = fromMaybe oldTitle ieTitle
            newBody = fromMaybe oldBody ieBody
        execute database "UPDATE issues SET title=?,body=?,status=COALESCE(?,status),revision=?,updated_at=? WHERE id=?"
          [ SqlText newTitle
          , SqlText newBody
          , maybe SqlNull SqlText ieStatus
          , SqlText (dataEventId event)
          , SqlText ieUpdatedAt
          , SqlText ieId
          ]
        forM_ ieAnchors $ \newAnchors -> do
          execute database "DELETE FROM issue_anchors WHERE issue_id=?" [SqlText ieId]
          forM_ newAnchors (insertAnchor ieId)
        reindex "issue" ieId newTitle newBody

    OpIssueComment IssueCommentPayload {..} -> do
      _ <- requireIssue icIssueId
      let actor = case icOrigin of
            OriginUser -> "user"
            OriginAgent -> dataEventActor event
          projectedAgent = case icOrigin of
            OriginUser -> SqlNull
            OriginAgent -> maybe SqlNull SqlText icAgentId
      existing <- query database
        "SELECT issue_id,body,actor,agent_id FROM issue_comments WHERE id=?" [SqlText icCommentId]
      case existing of
        [] -> execute database "INSERT INTO issue_comments(id,issue_id,body,actor,agent_id,created_at) VALUES (?,?,?,?,?,?)"
          [SqlText icCommentId, SqlText icIssueId, SqlText icBody, SqlText actor, projectedAgent, SqlText icCreatedAt]
        [[SqlText oldIssue, SqlText oldBody, SqlText oldActor, oldAgent]]
          | (oldIssue, oldBody, oldActor, oldAgent) ==
              (icIssueId, icBody, actor, projectedAgent) -> pure ()
        _ -> recordConflict "issue" icIssueId operation Nothing Nothing
          "comment ID was reused with different contents"

    OpIssueReject IssueRejectPayload {..} -> do
      let expected = Just irjBaseRevision
      _ <- requireIssue irjIssueId
      existing <- query database
        "SELECT issue_id,body,actor,agent_id FROM issue_comments WHERE id=?" [SqlText irjCommentId]
      case existing of
        [[SqlText oldIssue, SqlText oldBody, SqlText "user", SqlNull]]
          | (oldIssue, oldBody) == (irjIssueId, irjBody) -> pure ()
        [] -> do
          current <- query database "SELECT status,revision FROM issues WHERE id=?" [SqlText irjIssueId]
          proceed <- checkRevision "issue" "issues" irjIssueId operation expected
          when proceed $ case current of
            [[SqlText status, SqlText actual]]
              | status `elem` ["done", "cancelled"] ->
                  recordConflict "issue" irjIssueId operation expected (Just actual)
                    "terminal issue cannot be rejected"
              | otherwise -> do
                  execute database "UPDATE issues SET status='cancelled',revision=?,updated_at=? WHERE id=?"
                    [SqlText (dataEventId event), SqlText irjUpdatedAt, SqlText irjIssueId]
                  execute database "INSERT INTO issue_comments(id,issue_id,body,actor,agent_id,created_at) VALUES (?,?,?,?,?,?)"
                    [SqlText irjCommentId, SqlText irjIssueId, SqlText irjBody, SqlText "user", SqlNull, SqlText irjUpdatedAt]
            _ -> throwGremlinError ErrInternal "invalid issue projection"
        _ -> recordConflict "issue" irjIssueId operation Nothing Nothing
          "comment ID was reused with different contents"

    OpIssueTag identifier add tags _ -> do
      _ <- requireIssue identifier
      forM_ tags $ \tag -> if add then insertIssueTag identifier tag else
        execute database "DELETE FROM issue_tags WHERE issue_id=? AND tag=?" [SqlText identifier, SqlText tag]

    OpIssueLink identifier add kind target -> do
      let (sourceId, relationKind, targetId) = if kind == "blocks"
            then (target, "depends-on", identifier) else (identifier, kind, target)
      _ <- requireIssue sourceId
      _ <- if add then requireIssue targetId else requireAnyIssue targetId
      if add then do
        cyclic <- if relationKind == "depends-on" then dependencyCycle sourceId targetId else pure False
        if cyclic
          then recordConflict "issue" sourceId operation Nothing Nothing "dependency relation would create a cycle"
          else execute database
            "INSERT OR IGNORE INTO issue_relations(source_id,kind,target_id) VALUES (?,?,?)"
            [SqlText sourceId, SqlText relationKind, SqlText targetId]
      else execute database "DELETE FROM issue_relations WHERE source_id=? AND kind=? AND target_id=?"
        [SqlText sourceId, SqlText relationKind, SqlText targetId]
      reindexReference "issue" sourceId relationKind targetId add

    OpIssueResolve IssueResolvePayload {..} -> do
      changed <- setIssueStatus StatusDone irsId irsBaseRevision irsUpdatedAt
      when changed $ execute database
        "INSERT INTO issue_resolutions(event_id,issue_id,actor,agent_id,forced,reason,failed_anchors,created_at) VALUES (?,?,?,?,?,?,?,?)"
        [ SqlText (dataEventId event)
        , SqlText irsId
        , SqlText (dataEventActor event)
        , maybe SqlNull SqlText irsAgentId
        , SqlInteger (if irsForce then 1 else 0)
        , maybe SqlNull SqlText irsReason
        , SqlText (TextEncoding.decodeUtf8 (canonicalJson (Aeson.toJSON irsFailedAnchors)))
        , SqlText irsUpdatedAt
        ]

    OpIssueReopen identifier baseRev updatedAt -> do
      changed <- setIssueStatus StatusReady identifier baseRev updatedAt
      when changed $ execute database "UPDATE issues SET archived_at=NULL WHERE id=?" [SqlText identifier]

    OpIssueArchive identifier baseRev updatedAt ->
      setIssueArchived True identifier baseRev updatedAt

    OpIssueUnarchive identifier baseRev updatedAt ->
      setIssueArchived False identifier baseRev updatedAt

    OpIssueRemove IssueRemovePayload {..} -> do
      let expected = Just irmBaseRevision
      current <- query database
        "SELECT status,revision,removed_at FROM issues WHERE id=?" [SqlText irmId]
      proceed <- checkRevision "issue" "issues" irmId operation expected
      when proceed $ case current of
        [[SqlText status, SqlText actual, SqlNull]]
          | status `elem` ["done", "cancelled"] -> do
              execute database
                "UPDATE issues SET title='',body='',archived_at=NULL,removed_at=?,removal_reason=?,removal_actor=?,removal_agent_id=?,revision=?,updated_at=? WHERE id=?"
                [ SqlText irmRemovedAt
                , SqlText irmReason
                , SqlText (dataEventActor event)
                , maybe SqlNull SqlText irmAgentId
                , SqlText (dataEventId event)
                , SqlText irmRemovedAt
                , SqlText irmId
                ]
              deleteIssueChildren irmId
          | otherwise -> recordConflict "issue" irmId operation expected
              (Just actual) "only terminal issues can be removed"
        [[_, SqlText actual, SqlText _]] -> recordConflict "issue" irmId operation expected
          (Just actual) "issue is already removed"
        _ -> throwGremlinError ErrInternal "invalid issue projection"

    OpDocAdd DocAddPayload {..} -> do
      existing <- query database "SELECT id,revision FROM documents WHERE id=? OR path=?"
        [SqlText daId, SqlText daPath]
      if null existing then do
        execute database "INSERT INTO documents(id,path,title,content,revision,updated_at) VALUES (?,?,?,?,?,?)"
          [ SqlText daId
          , SqlText daPath
          , maybe SqlNull SqlText daTitle
          , SqlText daContent
          , SqlText (dataEventId event)
          , SqlText daUpdatedAt
          ]
        forM_ daTags (insertDocTag daId)
        index "doc" daId (fromMaybe daPath daTitle) daContent
      else recordConflict "doc" daId operation Nothing (rowRevision2 existing)
        "document identifier or path already exists"

    OpDocEdit identifier content baseRev updatedAt -> do
      let expected = Just baseRev
      proceed <- checkRevision "doc" "documents" identifier operation expected
      when proceed $ do
        execute database "UPDATE documents SET content=?,revision=?,updated_at=? WHERE id=?"
          [SqlText content, SqlText (dataEventId event), SqlText updatedAt, SqlText identifier]
        rows <- query database "SELECT COALESCE(title,path) FROM documents WHERE id=?" [SqlText identifier]
        case rows of
          [[SqlText title]] -> reindex "doc" identifier title content
          _ -> throwGremlinError ErrNotFound "unknown document"

    OpDocMove identifier path baseRev updatedAt -> do
      let expected = Just baseRev
      proceed <- checkRevision "doc" "documents" identifier operation expected
      when proceed $ do
        duplicate <- query database "SELECT id,revision FROM documents WHERE path=? AND id<>?"
          [SqlText path, SqlText identifier]
        if not (null duplicate)
          then recordConflict "doc" identifier operation expected (rowRevision2 duplicate)
            "document path already exists"
          else do
            execute database "UPDATE documents SET path=?,revision=?,updated_at=? WHERE id=?"
              [SqlText path, SqlText (dataEventId event), SqlText updatedAt, SqlText identifier]
            rows <- query database "SELECT COALESCE(title,path),content FROM documents WHERE id=?"
              [SqlText identifier]
            case rows of
              [[SqlText displayTitle, SqlText currentContent]] ->
                reindex "doc" identifier displayTitle currentContent
              _ -> throwGremlinError ErrNotFound "unknown document"

    OpDocRemove identifier baseRev -> do
      proceed <- checkRevision "doc" "documents" identifier operation (Just baseRev)
      when proceed (deleteDocument identifier)

    OpDocTag identifier add tags baseRev -> do
      let expected = Just baseRev
      proceed <- if dataEventId event `Set.member` suppressedDocumentAdditives
        then recordConflict "doc" identifier operation expected Nothing
          "concurrent document removal supersedes this mutation" >> pure False
        else checkRevision "doc" "documents" identifier operation expected
      when proceed $ forM_ tags $ \tag -> if add then insertDocTag identifier tag else
        execute database "DELETE FROM document_tags WHERE document_id=? AND tag=?" [SqlText identifier, SqlText tag]

    OpDocLink identifier add kind target baseRev -> do
      let expected = Just baseRev
      proceed <- if dataEventId event `Set.member` suppressedDocumentAdditives
        then recordConflict "doc" identifier operation expected Nothing
          "concurrent document removal supersedes this mutation" >> pure False
        else checkRevision "doc" "documents" identifier operation expected
      when proceed $ do
        if add then execute database
          "INSERT OR IGNORE INTO references_index(source_type,source_id,kind,target) VALUES ('doc',?,?,?)"
          [SqlText identifier, SqlText kind, SqlText target]
        else execute database "DELETE FROM references_index WHERE source_type='doc' AND source_id=? AND kind=? AND target=?"
          [SqlText identifier, SqlText kind, SqlText target]
        reindexReference "doc" identifier kind target add

    OpReviewOpen ReviewOpenPayload {..} ->
      execute database
        "INSERT OR REPLACE INTO margin_reviews(id,target_kind,target_id,quote,prefix,suffix,body,actor,agent_id,status,resolution_note,revision,created_at,updated_at,resolved_at,resolved_by) VALUES (?,?,?,?,?,?,?,?,?,'open',NULL,?,?,?,NULL,NULL)"
        [ SqlText roId
        , SqlText (reviewTargetKindText roTargetKind)
        , SqlText roTargetId
        , SqlText roQuote
        , SqlText roPrefix
        , SqlText roSuffix
        , SqlText roBody
        , SqlText (dataEventActor event)
        , maybe SqlNull SqlText roAgentId
        , SqlText (dataEventId event)
        , SqlText roCreatedAt
        , SqlText roCreatedAt
        ]

    OpReviewReply ReviewReplyPayload {..} -> do
      existing <- query database "SELECT 1 FROM margin_reviews WHERE id=?" [SqlText rrReviewId]
      if null existing
        then recordConflict "review" rrReviewId operation Nothing Nothing "review does not exist"
        else do
          execute database
            "INSERT OR REPLACE INTO margin_review_replies(id,review_id,body,actor,agent_id,created_at) VALUES (?,?,?,?,?,?)"
            [ SqlText rrId
            , SqlText rrReviewId
            , SqlText rrBody
            , SqlText (dataEventActor event)
            , maybe SqlNull SqlText rrAgentId
            , SqlText rrCreatedAt
            ]
          execute database
            "UPDATE margin_reviews SET updated_at=? WHERE id=?"
            [SqlText rrCreatedAt, SqlText rrReviewId]

    OpReviewResolve reviewId note resolvedAt -> do
      existing <- query database "SELECT 1 FROM margin_reviews WHERE id=?" [SqlText reviewId]
      if null existing
        then recordConflict "review" reviewId operation Nothing Nothing "review does not exist"
        else execute database
          "UPDATE margin_reviews SET status='resolved',resolution_note=?,revision=?,updated_at=?,resolved_at=?,resolved_by=? WHERE id=?"
          [ maybe SqlNull SqlText note
          , SqlText (dataEventId event)
          , SqlText resolvedAt
          , SqlText resolvedAt
          , SqlText (dataEventActor event)
          , SqlText reviewId
          ]

    OpReviewReopen reviewId reopenedAt -> do
      existing <- query database "SELECT 1 FROM margin_reviews WHERE id=?" [SqlText reviewId]
      if null existing
        then recordConflict "review" reviewId operation Nothing Nothing "review does not exist"
        else execute database
          "UPDATE margin_reviews SET status='open',resolution_note=NULL,revision=?,updated_at=?,resolved_at=NULL,resolved_by=NULL WHERE id=?"
          [SqlText (dataEventId event), SqlText reopenedAt, SqlText reviewId]

    OpSecretSet SecretSetPayload {..} -> do
      execute database
        "INSERT INTO secrets(name,description,epoch,nonce,ciphertext,revision) VALUES (?,?,?,?,?,?) ON CONFLICT(name) DO UPDATE SET description=excluded.description,epoch=excluded.epoch,nonce=excluded.nonce,ciphertext=excluded.ciphertext,revision=excluded.revision"
        [ SqlText ssName
        , maybe SqlNull SqlText ssDescription
        , SqlInteger (fromIntegral ssEpoch)
        , SqlText ssNonce
        , SqlText ssCiphertext
        , SqlText (dataEventId event)
        ]
      reindex "secret" ssName ssName (fromMaybe "" ssDescription)

    OpSecretRemove name -> do
      execute database "DELETE FROM secrets WHERE name=?" [SqlText name]
      execute database "DELETE FROM search_index WHERE entity_type='secret' AND entity_id=?" [SqlText name]

    OpTagRename oldTag replacement issueIds documentIds -> do
      forM_ issueIds $ \identifier -> do
        active <- query database "SELECT 1 FROM issues WHERE id=? AND removed_at IS NULL"
          [SqlText identifier]
        unless (null active) $ renameTag "issue_tags" "issue_id" identifier oldTag replacement
      forM_ documentIds $ \identifier ->
        renameTag "document_tags" "document_id" identifier oldTag replacement

    OpTagRemove tag issueIds documentIds -> do
      forM_ issueIds $ \identifier ->
        execute database "DELETE FROM issue_tags WHERE issue_id=? AND tag=?"
          [SqlText identifier, SqlText tag]
      forM_ documentIds $ \identifier ->
        execute database "DELETE FROM document_tags WHERE document_id=? AND tag=?"
          [SqlText identifier, SqlText tag]

    OpConfigSet ConfigSetPayload {..} -> do
      eventState <- maybe (throwGremlinError ErrTrust "config.set refers to an unknown trust state") pure
        (Map.lookup (dataEventTrust event) (trustContextStates context))
      member <- maybe (throwGremlinError ErrTrust ("unknown event actor: " <> dataEventActor event)) pure
        (Map.lookup (dataEventActor event) (trustStateMembers eventState))
      when (trustStateRolesEnabled eventState && trustMemberRole member /= RoleAdmin) $
        throwGremlinError ErrTrust "config.set requires an administrator when roles are enabled"
      let keyName = configKeyText csKey
      normalizedValue <- if csReset
        then pure Aeson.Null
        else either (throwGremlinError ErrValidation) pure
          (validateConfigEventValue csKey csKeyVersion csRawValue)
      existing <- query database "SELECT revision FROM settings WHERE key=?" [SqlText keyName]
      let actualRevision = rowRevision existing
      if actualRevision /= csBaseRevision
        then recordConflict "config" keyName operation csBaseRevision actualRevision
          "config setting changed since this mutation was created"
        else do
          currentCfg <- loadRepoConfig database
          let candidateCfg = if csReset
                then applyConfigSetting csKey csKeyVersion (configKeyDefaultJson csKey) currentCfg
                else applyConfigSetting csKey csKeyVersion normalizedValue currentCfg
          case candidateCfg >>= validateConfigCombination of
            Left message -> recordConflict "config" keyName operation csBaseRevision actualRevision message
            Right () ->
              if csReset
                then execute database "DELETE FROM settings WHERE key=?" [SqlText keyName]
                else execute database
                  "INSERT INTO settings(key,key_version,value,revision,updated_at) VALUES (?,?,?,?,?) ON CONFLICT(key) DO UPDATE SET key_version=excluded.key_version,value=excluded.value,revision=excluded.revision,updated_at=excluded.updated_at"
                  [ SqlText keyName
                  , SqlInteger (fromIntegral csKeyVersion)
                  , SqlText (TextEncoding.decodeUtf8 (canonicalJson normalizedValue))
                  , SqlText (dataEventId event)
                  , SqlText csUpdatedAt
                  ]

  suppressedIssueOp :: EventOp -> Maybe (Text, Maybe Text)
  suppressedIssueOp = \case
    OpIssueEdit IssueEditPayload {..} -> Just (ieId, Just ieBaseRevision)
    OpIssueComment IssueCommentPayload {..} -> Just (icIssueId, Nothing)
    OpIssueReject IssueRejectPayload {..} -> Just (irjIssueId, Just irjBaseRevision)
    OpIssueTag identifier _ _ baseRev -> Just (identifier, baseRev)
    OpIssueLink identifier _ _ _ -> Just (identifier, Nothing)
    OpIssueResolve IssueResolvePayload {..} -> Just (irsId, Just irsBaseRevision)
    OpIssueReopen identifier baseRev _ -> Just (identifier, Just baseRev)
    OpIssueArchive identifier baseRev _ -> Just (identifier, Just baseRev)
    OpIssueUnarchive identifier baseRev _ -> Just (identifier, Just baseRev)
    _ -> Nothing

  requireIssue identifier = do
    rows <- query database "SELECT title,body FROM issues WHERE id=? AND removed_at IS NULL"
      [SqlText identifier]
    case rows of
      [row] -> pure row
      _ -> throwGremlinError ErrNotFound ("unknown issue: " <> identifier)

  requireAnyIssue identifier = do
    rows <- query database "SELECT title,body FROM issues WHERE id=?" [SqlText identifier]
    case rows of
      [row] -> pure row
      _ -> throwGremlinError ErrNotFound ("unknown issue: " <> identifier)

  insertIssueTag identifier tag = execute database
    "INSERT OR IGNORE INTO issue_tags(issue_id,tag) VALUES (?,?)" [SqlText identifier, SqlText tag]

  insertAnchor identifier SourceAnchor {..} =
    execute database "INSERT OR IGNORE INTO issue_anchors(issue_id,path,snippet,predicate) VALUES (?,?,?,'absent')"
      [SqlText identifier, SqlText sourceAnchorPath, SqlText sourceAnchorSnippet]

  insertDocTag identifier tag = execute database
    "INSERT OR IGNORE INTO document_tags(document_id,tag) VALUES (?,?)" [SqlText identifier, SqlText tag]

  index entity identifier title body = execute database
    "INSERT INTO search_index(entity_type,entity_id,title,body) VALUES (?,?,?,?)"
    [SqlText entity, SqlText identifier, SqlText title, SqlText body]

  reindex entity identifier title body = do
    execute database "DELETE FROM search_index WHERE entity_type=? AND entity_id=?" [SqlText entity, SqlText identifier]
    index entity identifier title body

  referenceKey sourceType sourceId kind target =
    TextEncoding.decodeUtf8 (canonicalJson (Aeson.toJSON [sourceType, sourceId, kind, target]))

  reindexReference sourceType sourceId kind target add = do
    let key = referenceKey sourceType sourceId kind target
    execute database "DELETE FROM search_index WHERE entity_type='reference' AND entity_id=?"
      [SqlText key]
    when add (index "reference" key (kind <> " reference") (sourceId <> " " <> target))

  setIssueStatus status identifier baseRev updatedAt = do
    _ <- requireIssue identifier
    let expected = Just baseRev
    proceed <- checkRevision "issue" "issues" identifier operation expected
    when proceed $ execute database "UPDATE issues SET status=?,revision=?,updated_at=? WHERE id=?"
      [SqlText (issueStatusText status), SqlText (dataEventId event), SqlText updatedAt, SqlText identifier]
    pure proceed

  setIssueArchived archive identifier baseRev updatedAt = do
    let expected = Just baseRev
    current <- query database
      "SELECT status,archived_at,removed_at FROM issues WHERE id=?" [SqlText identifier]
    proceed <- checkRevision "issue" "issues" identifier operation expected
    when proceed $ case current of
      [[SqlText status, archivedAt, SqlNull]]
        | archive && status `notElem` ["done", "cancelled"] ->
            recordConflict "issue" identifier operation expected expected
              "only terminal issues can be archived"
        | archive && archivedAt /= SqlNull ->
            recordConflict "issue" identifier operation expected expected
              "issue is already archived"
        | not archive && archivedAt == SqlNull ->
            recordConflict "issue" identifier operation expected expected
              "issue is not archived"
        | otherwise -> execute database
            "UPDATE issues SET archived_at=?,revision=?,updated_at=? WHERE id=?"
            [ if archive then SqlText updatedAt else SqlNull
            , SqlText (dataEventId event)
            , SqlText updatedAt
            , SqlText identifier
            ]
      _ -> recordConflict "issue" identifier operation expected Nothing
        "issue does not exist or is removed"

  checkRevision entity table identifier operationName expected = do
    rows <- query database ("SELECT revision FROM " <> table <> " WHERE id=?") [SqlText identifier]
    case rows of
      [[SqlText actual]]
        | maybe True (== actual) expected -> pure True
        | otherwise -> recordConflict entity identifier operationName expected (Just actual)
            "entity changed since this mutation was created" >> pure False
      _ -> recordConflict entity identifier operationName expected Nothing "entity does not exist" >> pure False

  recordConflict entity identifier operationName expected actual detail = execute database
    "INSERT OR REPLACE INTO conflicts(event_id,entity_type,entity_id,operation,expected_revision,actual_revision,detail) VALUES (?,?,?,?,?,?,?)"
    [ SqlText (dataEventId event), SqlText entity, SqlText identifier, SqlText operationName
    , maybe SqlNull SqlText expected, maybe SqlNull SqlText actual, SqlText detail
    ]

  rowRevision [[SqlText revision]] = Just revision
  rowRevision _ = Nothing
  rowRevision2 ((_:SqlText revision:_):_) = Just revision
  rowRevision2 _ = Nothing

  dependencyCycle source target
    | source == target = pure True
    | otherwise = not . null <$> query database
        "WITH RECURSIVE reachable(id) AS (SELECT target_id FROM issue_relations WHERE source_id=? AND kind='depends-on' UNION SELECT r.target_id FROM issue_relations r JOIN reachable p ON r.source_id=p.id WHERE r.kind='depends-on') SELECT 1 FROM reachable WHERE id=? LIMIT 1"
        [SqlText target, SqlText source]

  deleteDocument identifier = do
    refRows <- query database
      "SELECT kind,target FROM references_index WHERE source_type='doc' AND source_id=?"
      [SqlText identifier]
    forM_ refRows $ \case
      [SqlText kind, SqlText target] -> execute database
        "DELETE FROM search_index WHERE entity_type='reference' AND entity_id=?"
        [SqlText (referenceKey "doc" identifier kind target)]
      _ -> pure ()
    execute database "DELETE FROM document_tags WHERE document_id=?" [SqlText identifier]
    execute database "DELETE FROM references_index WHERE source_type='doc' AND source_id=?" [SqlText identifier]
    execute database "DELETE FROM search_index WHERE entity_type='doc' AND entity_id=?" [SqlText identifier]
    execute database "DELETE FROM documents WHERE id=?" [SqlText identifier]

  deleteIssueChildren identifier = do
    relRows <- query database
      "SELECT source_id,kind,target_id FROM issue_relations WHERE source_id=? OR target_id=?"
      [SqlText identifier, SqlText identifier]
    forM_ relRows $ \case
      [SqlText src, SqlText kind, SqlText dst] -> execute database
        "DELETE FROM search_index WHERE entity_type='reference' AND entity_id=?"
        [SqlText (referenceKey "issue" src kind dst)]
      _ -> pure ()
    execute database "DELETE FROM issue_tags WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_anchors WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_comments WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_resolutions WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM search_index WHERE entity_type='issue' AND entity_id=?"
      [SqlText identifier]

  renameTag table ownerColumn identifier oldTag replacement = do
    existing <- query database
      ("SELECT 1 FROM " <> table <> " WHERE " <> ownerColumn <> "=? AND tag=?")
      [SqlText identifier, SqlText oldTag]
    unless (null existing) $ do
      execute database ("DELETE FROM " <> table <> " WHERE " <> ownerColumn <> "=? AND tag=?")
        [SqlText identifier, SqlText oldTag]
      execute database
        ("INSERT OR IGNORE INTO " <> table <> "(" <> ownerColumn <> ",tag) VALUES (?,?)")
        [SqlText identifier, SqlText replacement]

-- ---------------------------------------------------------------------------
-- Concurrency detection over typed EventOp (no JSON re-parsing)
-- ---------------------------------------------------------------------------

concurrentDocumentAdditives :: [ParsedEvent] -> Set.Set Text
concurrentDocumentAdditives events = Set.fromList
  [ dataEventId (parsedDataEvent additive)
  | additive <- events
  , Just (identifier, baseRevision) <- [docAdditive (parsedOp additive)]
  , removal <- events
  , OpDocRemove removalIdentifier removalBase <- [parsedOp removal]
  , identifier == removalIdentifier
  , baseRevision == removalBase
  , concurrent (parsedDataEvent additive) (parsedDataEvent removal)
  ]
 where
  byId = Map.fromList [(dataEventId (parsedDataEvent e), parsedDataEvent e) | e <- events]
  concurrent first second =
    not (eventAncestor byId (dataEventId first) (dataEventId second)) &&
    not (eventAncestor byId (dataEventId second) (dataEventId first))
  docAdditive = \case
    OpDocTag identifier _ _ baseRev -> Just (identifier, baseRev)
    OpDocLink identifier _ _ _ baseRev -> Just (identifier, baseRev)
    _ -> Nothing

concurrentIssueMutations :: [ParsedEvent] -> Set.Set (Text, Text)
concurrentIssueMutations events = Set.fromList
  [ (dataEventId (parsedDataEvent mutation), primaryIdentifier)
  | (mutation, primaryIdentifier, touchedIdentifiers) <- concatMap issueMutations events
  , (removal, removedIdentifier) <- removals
  , removedIdentifier `elem` touchedIdentifiers
  , concurrent (parsedDataEvent mutation) (parsedDataEvent removal)
  ]
 where
  removals =
    [ (e, irmId payload)
    | e <- events
    , OpIssueRemove payload <- [parsedOp e]
    ]
  byId = Map.fromList [(dataEventId (parsedDataEvent e), parsedDataEvent e) | e <- events]
  concurrent first second =
    not (eventAncestor byId (dataEventId first) (dataEventId second)) &&
    not (eventAncestor byId (dataEventId second) (dataEventId first))
  issueMutations event =
    map (\(primary, touched) -> (event, primary, touched)) (touchedByOp (parsedOp event))
  touchedByOp = \case
    OpIssueLifecycleBatch ops -> concatMap touchedByOp ops
    OpIssueLink identifier _ _ target -> [(identifier, [identifier, target])]
    OpIssueEdit IssueEditPayload {..} -> [(ieId, [ieId])]
    OpIssueComment IssueCommentPayload {..} -> [(icIssueId, [icIssueId])]
    OpIssueReject IssueRejectPayload {..} -> [(irjIssueId, [irjIssueId])]
    OpIssueTag identifier _ _ _ -> [(identifier, [identifier])]
    OpIssueResolve IssueResolvePayload {..} -> [(irsId, [irsId])]
    OpIssueReopen identifier _ _ -> [(identifier, [identifier])]
    OpIssueArchive identifier _ _ -> [(identifier, [identifier])]
    OpIssueUnarchive identifier _ _ -> [(identifier, [identifier])]
    _ -> []

eventAncestor :: Map.Map Text DataEvent -> Text -> Text -> Bool
eventAncestor byId ancestor descendant = go Set.empty descendant
 where
  go seen current
    | current == ancestor = True
    | current `Set.member` seen = False
    | otherwise = case Map.lookup current byId of
        Nothing -> False
        Just event -> any (go (Set.insert current seen)) (dataEventParents event)

addSchema :: Value -> Value
addSchema (Aeson.Object fields) = Aeson.Object
  (KeyMap.insertWith (\_ old -> old) "schema" (Aeson.toJSON (1 :: Int)) fields)
addSchema value = value

metadataValue :: Database -> Text -> IO (Maybe Text)
metadataValue database key = query database "SELECT value FROM metadata WHERE key=?" [SqlText key] >>= \case
  [] -> pure Nothing
  [[SqlText value]] -> pure (Just value)
  _ -> throwGremlinError ErrInternal ("invalid projection metadata: " <> key)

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
