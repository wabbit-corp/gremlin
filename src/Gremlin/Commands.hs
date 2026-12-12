module Gremlin.Commands
  ( HealthRefused (..)
  , SaveDocOutcome (..)
  , SaveIssueBodyOutcome (..)
  , IssueAction (..)
  , ReviewTargetInput (..)
  , BatchIssueWrite (..)
  , BatchRelationWrite (..)
  , DomainWrite (..)
  , encodeDomainWrite
  , executeDomainWrite
  , utcTimestamp
  , utcTimestampWithEnv
  , withLockedMutation
  , withLockedMutationWithEnv
  , appendAndRefresh
  , appendAndRefreshWithEnv
  , appendAndRefreshChecked
  , appendAndRefreshCheckedWithEnv
  , evaluatePendingHealth
  , normalizeIssueBody
  , normalizeDocPath
  , normalizeTags
  , looksCompound
  , validateEditableStatus
  , cmdCreateIssue
  , cmdSaveIssueBody
  , cmdCreateDoc
  , cmdSaveDoc
  , cmdLinkUnlinkedMention
  , cmdIssueAction
  , cmdOpenReview
  , cmdOpenReviewWithEnv
  , cmdReplyReview
  , cmdReplyReviewWithEnv
  , cmdResolveReview
  , cmdResolveReviewWithEnv
  , cmdReopenReview
  , cmdReopenReviewWithEnv
  , cmdSetSecret
  , cmdRemoveSecret
  ) where

import Control.Exception (Exception, onException, throwIO)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as AesonKeyMap
import qualified Data.ByteString as BS
import Data.Char (isControl, isDigit, isSpace)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (defaultTimeLocale, formatTime)
import Gremlin.Anchor
  ( ensureLocalReplica
  , restoreRefs
  , tryGremlinOrIO
  , validateAnchorWithEnv
  , validateGovernanceForWriteWithEnv
  , withRepositoryLockMode
  , withUsableCache
  , writeAnchorWithEnv
  )
import Gremlin.Anchors
  ( SourceAnchor (..)
  , extractIssueAnchors
  , failingAnchorPaths
  , issueAnchorsJson
  , validateSourceReference
  )
import Gremlin.Config
  ( RepoConfig
  , configOnMutation
  , loadRepoConfig
  , resolveRelationKind
  )
import Gremlin.Crypto
  ( AssociatedData (..)
  , aeadEncrypt
  , aeadNonceBytes
  , generateAeadNonce
  )
import Gremlin.Database (Database, SqlValue (..), query)
import Gremlin.Health
  ( HealthFinding (..)
  , HealthGraph
  , analyzeHealthFiltered
  , diffHealthFindings
  , loadHealthGraph
  , virtAddIssue
  , virtLink
  , virtSetStatus
  , virtTag
  )
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv)
import Gremlin.Identity (Identity, encodeBase64Url)
import Gremlin.Lease (activeLeases, liveLeaseIssue, releaseIssue)
import Gremlin.PathSafety (portableAbsolutePath)
import Gremlin.Projection (appendPayload, ensureProjection, newEntityId)
import Gremlin.Query
  ( repositoryGitState
  , requireReviewsEnabled
  , resolveIssueRef
  , resolveReviewRef
  , resolveReviewTarget
  , resolveTypedReviewTarget
  , validateDependencyAddition
  )
import Gremlin.Repository (Repository (..), WritableRepository, listRefTips, writableRepository)
import Gremlin.Trust
  ( TrustContext
  , deriveSecretKey
  , ensureWriterCompatible
  , loadTrust
  , trustContextState
  , trustStateEpoch
  , trustStateRepository
  , trustVerificationView
  )
import Gremlin.Types
  ( ConfigKey
  , ErrorCode (..)
  , HealthOnMutation (..)
  , HealthSeverity (..)
  , RelationKind (..)
  , ReviewTargetKind
  , configKeyText
  , isEditableIssueStatus
  , parseIssueStatus
  , parseReviewTargetKind
  , reviewTargetKindText
  , throwGremlinError
  )
import System.FileLock (SharedExclusive (Exclusive))
import System.FilePath (isAbsolute, makeRelative, normalise)

data HealthRefused = HealthRefused ![HealthFinding]
  deriving stock (Show)

instance Exception HealthRefused

data SaveDocOutcome
  = DocSaved !Text !Text
  | DocSaveConflict !Text !Text !Text
  deriving stock (Eq, Show)

data SaveIssueBodyOutcome
  = IssueBodySaved !Text !Text !Text
  | IssueBodyConflict !Text !Text !Text !Text
  deriving stock (Eq, Show)

data IssueAction
  = ActReleaseClaim !Text
  | ActUnarchive
  | ActComment !Text !Text
  | ActReject !Text !Text
  | ActAnswer !Text !Text
  | ActSetStatus !Text
  | ActEdit !Text !Text
  | ActResolve !Bool !(Maybe Text)
  | ActReopen
  | ActArchive
  | ActTagAdd ![Text]
  | ActTagRemove ![Text]
  | ActLinkAdd !Text !Text
  | ActLinkRemove !Text !Text !Text
  deriving stock (Eq, Show)

utcTimestamp :: IO Text
utcTimestamp = utcTimestampWithEnv defaultHostEnv

utcTimestampWithEnv :: HostEnv -> IO Text
utcTimestampWithEnv hostEnv =
  Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> hostNow hostEnv

-- | Execute a canonical mutation under Exclusive @writer.lock@ with full
-- trust, writer-compatibility, rollback-anchor, governance-checkpoint, and
-- disposable-cache validation.
withLockedMutation
  :: Int
  -> Repository
  -> Identity
  -> (WritableRepository -> Identity -> TrustContext -> Database -> IO a)
  -> IO a
withLockedMutation = withLockedMutationWithEnv defaultHostEnv

withLockedMutationWithEnv
  :: HostEnv
  -> Int
  -> Repository
  -> Identity
  -> (WritableRepository -> Identity -> TrustContext -> Database -> IO a)
  -> IO a
withLockedMutationWithEnv hostEnv timeoutSeconds repo identity action =
  withRepositoryLockMode timeoutSeconds Exclusive repo $ \lockedRepo -> do
    repoWithReplica <- ensureLocalReplica lockedRepo
    let plainRepo = writableRepository repoWithReplica
    context <- loadTrust plainRepo identity
    ensureWriterCompatible context
    validateAnchorWithEnv hostEnv plainRepo context
    validateGovernanceForWriteWithEnv hostEnv context
    withUsableCache plainRepo context $ \database ->
      action repoWithReplica identity context database

appendAndRefresh
  :: Maybe Text
  -> WritableRepository
  -> Identity
  -> TrustContext
  -> Database
  -> Value
  -> IO Text
appendAndRefresh = appendAndRefreshWithEnv defaultHostEnv

appendAndRefreshWithEnv
  :: HostEnv
  -> Maybe Text
  -> WritableRepository
  -> Identity
  -> TrustContext
  -> Database
  -> Value
  -> IO Text
appendAndRefreshWithEnv hostEnv agentId wrepo identity context database payload =
  appendAndRefreshCheckedWithEnv hostEnv wrepo identity context database
    (attachAgentId agentId payload) (const (pure ()))
 where
  attachAgentId Nothing value = value
  attachAgentId (Just agent) (Aeson.Object fields) =
    Aeson.Object (AesonKeyMap.insert "agent_id" (Aeson.toJSON agent) fields)
  attachAgentId _ value = value

appendAndRefreshChecked
  :: WritableRepository
  -> Identity
  -> TrustContext
  -> Database
  -> Value
  -> (Text -> IO ())
  -> IO Text
appendAndRefreshChecked = appendAndRefreshCheckedWithEnv defaultHostEnv

appendAndRefreshCheckedWithEnv
  :: HostEnv
  -> WritableRepository
  -> Identity
  -> TrustContext
  -> Database
  -> Value
  -> (Text -> IO ())
  -> IO Text
appendAndRefreshCheckedWithEnv hostEnv wrepo identity context database payload verify = do
  let repo = writableRepository wrepo
  originals <- listRefTips repo "refs/gremlin/"
  let rollback = do
        restoreRefs repo originals
        void (tryGremlinOrIO (void (ensureProjection repo context database)))
  eventId <- (do
    identifier <- appendPayload wrepo identity context payload
    void (ensureProjection repo context database)
    verify identifier
    pure identifier) `onException` rollback
  writeAnchorWithEnv hostEnv repo context
  pure eventId

appendNoConflict
  :: Maybe Text
  -> WritableRepository
  -> Identity
  -> TrustContext
  -> Database
  -> Value
  -> IO Text
appendNoConflict agentId wrepo identity context database payload =
  appendAndRefreshChecked wrepo identity context database (attachAgentId agentId payload) $ \eventId -> do
    conflicts <- query database "SELECT detail FROM conflicts WHERE event_id=?" [SqlText eventId]
    case conflicts of
      [] -> pure ()
      ([SqlText detail] : _) ->
        throwGremlinError ErrConflict detail
      _ ->
        throwGremlinError ErrConflict "entity changed while the action was being submitted; reload and retry"
 where
  attachAgentId Nothing value = value
  attachAgentId (Just agent) (Aeson.Object fields) =
    Aeson.Object (AesonKeyMap.insert "agent_id" (Aeson.toJSON agent) fields)
  attachAgentId _ value = value

evaluatePendingHealth
  :: RepoConfig
  -> Repository
  -> TrustContext
  -> Database
  -> Bool
  -> (HealthGraph -> HealthGraph)
  -> IO [HealthFinding]
evaluatePendingHealth cfg repo context database force transform = case configOnMutation cfg of
  HealthOff -> pure []
  mode -> do
    graphBefore <- loadHealthGraph repo (trustVerificationView context) database
    let graphAfter = transform graphBefore
        beforeRep = analyzeHealthFiltered cfg Nothing False False graphBefore
        afterRep = analyzeHealthFiltered cfg Nothing False False graphAfter
        newFindings = diffHealthFindings beforeRep afterRep
        newErrors = filter ((== SeverityError) . findingSeverity) newFindings
    when (mode == HealthRefuse && not force && not (null newErrors)) $
      throwIO (HealthRefused newErrors)
    pure newFindings

-- ---------------------------------------------------------------------------
-- Normalization & validation helpers (shared by CLI and Web)
-- ---------------------------------------------------------------------------

normalizeIssueBody :: Repository -> Text -> IO Text
normalizeIssueBody repo body = do
  let root = Text.pack (repositoryRoot repo)
      aliases = if "/private/" `Text.isPrefixOf` root then [root, Text.drop 8 root] else [root]
      replaceAlias current alias = Text.replace (Text.replace "/" "\\" alias <> "\\") ""
        (Text.replace (alias <> "/") "" current)
      normalized = foldl replaceAlias body aliases
      linkTargets = markdownTargets normalized
      absolutePaths = filter rawAbsolutePath (candidatePaths normalized) <>
        filter portableAbsolutePath linkTargets
      traversingLinks = filter traversesParent linkTargets
      unsafePaths = unique (absolutePaths <> traversingLinks)
  unless (null unsafePaths) $ throwGremlinError ErrValidation
    ("issue contains an absolute or traversing path outside this repository: " <>
      Text.intercalate ", " unsafePaths <>
      "; use normalized repository-relative paths, and use non-path identifiers for agents or other logical names")
  forM_ (extractIssueAnchors normalized) $ \anchor ->
    validateSourceReference repo (sourceAnchorPath anchor)
  pure normalized
 where
  traversesParent path = ".." `elem` Text.splitOn "/" (Text.replace "\\" "/" path)
  rawAbsolutePath path =
    let stripped = Text.strip path
    in Text.any (`notElem` ("/\\" :: String)) stripped &&
      not ("\\" `Text.isPrefixOf` stripped) && portableAbsolutePath stripped
  unique [] = []
  unique (value : rest) = value : unique (filter (/= value) rest)

normalizeDocPath :: Repository -> FilePath -> IO FilePath
normalizeDocPath repo path
  | "gremlin:/" `Text.isPrefixOf` portable = validateRelative (Text.drop 9 portable) >> pure (Text.unpack portable)
  | portableAbsolutePath portable && not (isAbsolute path) =
      throwGremlinError ErrValidation "document path uses an absolute path from another platform"
  | isAbsolute path = do
      let relative = Text.replace "\\" "/" (Text.pack (normalise (makeRelative (repositoryRoot repo) path)))
      validateRelative relative
      pure (Text.unpack relative)
  | otherwise = validateRelative portable >> pure (Text.unpack portable)
 where
  portable = Text.replace "\\" "/" (Text.pack path)
  validateRelative value = when (any (`elem` ["", ".", ".."]) (Text.splitOn "/" value))
    (throwGremlinError ErrValidation "document path must be a normalized repository-relative or gremlin:/ path")

looksCompound :: Text -> Bool
looksCompound body = length issueHeadings > 1 || length issueLines > 1
 where
  linesOfBody = Text.lines body
  issueHeadings = filter isIssueHeading linesOfBody
  issueLines = filter isIssueLine linesOfBody
  isIssueHeading line = case Text.stripPrefix "## " line of
    Nothing -> False
    Just heading -> any (`Text.isPrefixOf` Text.toCaseFold (Text.stripStart heading))
      ["issue ", "issue:", "bug ", "bug:", "finding ", "finding:",
       "problem ", "problem:", "task ", "task:"]
  isIssueLine line =
    let stripped = Text.stripStart line
        listItem = any (`Text.isPrefixOf` stripped) ["- ", "* ", "+ "] ||
          maybe False (isDigit . fst) (Text.uncons stripped)
    in stripped == line && not listItem && " — " `Text.isInfixOf` line &&
      Text.length line < 240

normalizeTags :: [Text] -> [Text]
normalizeTags = unique . filter (not . Text.null) . map (Text.toLower . Text.strip)
 where
  unique [] = []
  unique (value : rest) = value : unique (filter (/= value) rest)

validateEditableStatus :: Text -> IO ()
validateEditableStatus status = case parseIssueStatus status of
  Just parsed | isEditableIssueStatus parsed -> pure ()
  _ -> throwGremlinError ErrValidation
    "issue edit status must be backlog, ready, in_progress, blocked, or cancelled; use issue resolve to mark work done"

candidatePaths :: Text -> [Text]
candidatePaths body =
  [ path
  | (path, nearby) <- tokenContexts [] tokens
  , not (Text.null path)
  , not (numericSeparator path)
  , not (logicalPointer nearby path)
  ]
 where
  tokens = map clean (Text.words body)
  tokenContexts _ [] = []
  tokenContexts preceding remaining@(path : rest) =
    (path, Text.toCaseFold (Text.unwords (reverse preceding <> take 7 remaining))) :
      tokenContexts (take 6 (path : preceding)) rest
  numericSeparator path = case Text.stripPrefix "/" path of
    Just value -> Text.any isDigit value && Text.all (\c -> isDigit c || c `elem` (",._%+-" :: String)) value
    Nothing -> False
  logicalPointer nearby path = "/" `Text.isPrefixOf` path &&
    not ("//" `Text.isPrefixOf` path) &&
    not (Text.any (`elem` ("\\.:" :: String)) path) &&
    any (`Text.isInfixOf` nearby) ["json pointer", "json-pointer", "coordinate"]
  clean raw = Text.dropAround (`elem` ("`'\"()[]{}<>,;" :: String)) $
    case Text.breakOnEnd "](" raw of
      (prefix, rest) | not (Text.null prefix) && not (Text.null rest) -> rest
      _ -> raw

markdownTargets :: Text -> [Text]
markdownTargets = go
 where
  go input = case Text.breakOn "](" input of
    (_, found) | Text.null found -> []
    (_, found) ->
      let afterOpen = Text.drop 2 found
          (rawTarget, closing) = Text.breakOn ")" afterOpen
          target = cleanTarget rawTarget
          rest = if Text.null closing then "" else Text.drop 1 closing
      in if Text.null target then go rest else target : go rest
  cleanTarget raw =
    let stripped = Text.strip raw
    in if "<" `Text.isPrefixOf` stripped
      then Text.takeWhile (/= '>') (Text.drop 1 stripped)
      else Text.takeWhile (not . (`elem` [' ', '\t', '\n', '\r'])) stripped

-- ---------------------------------------------------------------------------
-- Single-authority typed commands (all execute under Exclusive writer.lock)
-- ---------------------------------------------------------------------------

cmdCreateIssue
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Text
  -> Text
  -> [Text]
  -> Maybe Text
  -> Bool
  -> IO (Text, [HealthFinding])
cmdCreateIssue timeoutSeconds repo identity agentId rawTitle rawBody rawStatus rawTags maybeDepRef force = do
  let issueTitle = Text.strip rawTitle
      cleanStatus = Text.strip rawStatus
      tags = normalizeTags rawTags
  when (Text.null issueTitle) $
    throwGremlinError ErrValidation "Enter a title for the issue."
  when (Text.length issueTitle > 300) $
    throwGremlinError ErrValidation "Issue titles must be 300 characters or fewer."
  when (cleanStatus `notElem` ["backlog", "ready", "in_progress", "blocked"]) $
    throwGremlinError ErrValidation "Status must be backlog, ready, in_progress, or blocked."
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    let lockedRepo = writableRepository lockedWRepo
    issueBody <- normalizeIssueBody lockedRepo (Text.strip rawBody)
    mDepId <- traverse (resolveIssueRef database) (filterNonEmpty maybeDepRef)
    identifier <- newEntityId
    cfg <- loadRepoConfig database
    let virt = maybe id (\depId -> virtLink True identifier depId) mDepId
             . virtAddIssue identifier issueTitle cleanStatus tags
    warnings <- evaluatePendingHealth cfg lockedRepo context database force virt
    now <- utcTimestamp
    state <- repositoryGitState lockedRepo
    let payloadFields =
          [ "operation" .= ("issue.add" :: Text)
          , "id" .= identifier
          , "title" .= issueTitle
          , "body" .= issueBody
          , "tags" .= tags
          , "anchors" .= issueAnchorsJson issueBody
          , "created_at" .= now
          , "repository_state" .= state
          ] <> if cleanStatus == "backlog"
                 then []
                 else ["schema" .= (2 :: Int), "status" .= cleanStatus]
    void (appendNoConflict agentId lockedWRepo lockedIdentity context database (object payloadFields))
    forM_ mDepId $ \depId -> do
      validateDependencyAddition database identifier depId
      void (appendNoConflict agentId lockedWRepo lockedIdentity context database (object
        [ "operation" .= ("issue.link" :: Text)
        , "id" .= identifier
        , "add" .= True
        , "kind" .= ("depends-on" :: Text)
        , "target" .= depId
        , "updated_at" .= now
        ]))
    pure (identifier, warnings)
 where
  filterNonEmpty (Just t) | not (Text.null (Text.strip t)) = Just (Text.strip t)
  filterNonEmpty _ = Nothing

-- | Save an issue's body (and optional title) atomically under Exclusive lock.
-- Intentionally omits @status@ from @issue.edit@ so editing a @done@ issue's
-- body or title never triggers an invalid-status conflict.
cmdSaveIssueBody
  :: Int
  -> Repository
  -> Identity
  -> Text
  -> Text
  -> Maybe Text
  -> Text
  -> IO SaveIssueBodyOutcome
cmdSaveIssueBody timeoutSeconds repo identity identifier baseRevision maybeTitle nextBodyRaw =
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    let lockedRepo = writableRepository lockedWRepo
    rows <- query database
      "SELECT title,body,revision,updated_at,archived_at,removed_at FROM issues WHERE id=?"
      [SqlText identifier]
    case rows of
      [[SqlText currentTitle, SqlText currentBody, SqlText currentRev, SqlText currentUpdated, archivedAt, removedAt]]
        | removedAt /= SqlNull || archivedAt /= SqlNull ->
            throwGremlinError ErrConflict "Archived or removed issues cannot be edited."
        | currentRev /= baseRevision ->
            pure (IssueBodyConflict currentTitle currentBody currentRev currentUpdated)
        | otherwise -> do
            let nextTitle = case maybeTitle of
                  Just t | not (Text.null (Text.strip t)) -> Text.strip t
                  _ -> currentTitle
            when (Text.length nextTitle > 300) $
              throwGremlinError ErrValidation "Issue titles must be 300 characters or fewer."
            normalizedBody <- normalizeIssueBody lockedRepo nextBodyRaw
            now <- utcTimestamp
            let payload = object
                  [ "operation" .= ("issue.edit" :: Text)
                  , "id" .= identifier
                  , "title" .= nextTitle
                  , "body" .= normalizedBody
                  , "anchors" .= issueAnchorsJson normalizedBody
                  , "status" .= (Nothing :: Maybe Text)
                  , "base_revision" .= baseRevision
                  , "updated_at" .= now
                  ]
            newRev <- appendNoConflict Nothing lockedWRepo lockedIdentity context database payload
            pure (IssueBodySaved nextTitle newRev now)
      _ -> throwGremlinError ErrNotFound "Issue not found."

cmdCreateDoc
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> Text
  -> [Text]
  -> IO Text
cmdCreateDoc timeoutSeconds repo identity agentId rawPath rawTitle content rawTags = do
  let strippedPath = Text.strip rawPath
      maybeTitle = case fmap Text.strip rawTitle of
        Just t | not (Text.null t) -> Just t
        _ -> Nothing
      tags = normalizeTags rawTags
  when (Text.null strippedPath) $
    throwGremlinError ErrValidation "Enter a document path (e.g. gremlin:/notes/plan.md)."
  when (Text.length strippedPath > 240) $
    throwGremlinError ErrValidation "Document path is too long."
  when (maybe False ((> 240) . Text.length) maybeTitle) $
    throwGremlinError ErrValidation "Document title is too long."
  let candidatePath = if "gremlin:/" `Text.isPrefixOf` strippedPath
        then strippedPath
        else "gremlin:/" <> Text.dropWhile (== '/') strippedPath
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    normalizedPath <- Text.pack <$> normalizeDocPath (writableRepository lockedWRepo) (Text.unpack candidatePath)
    existing <- query database "SELECT id FROM documents WHERE path=?" [SqlText normalizedPath]
    unless (null existing) $
      throwGremlinError ErrConflict "A tracked document already exists at that path."
    identifier <- newEntityId
    now <- utcTimestamp
    void (appendNoConflict agentId lockedWRepo lockedIdentity context database (object
      [ "operation" .= ("doc.add" :: Text)
      , "id" .= identifier
      , "path" .= normalizedPath
      , "title" .= maybeTitle
      , "content" .= content
      , "tags" .= tags
      , "updated_at" .= now
      ]))
    pure identifier

cmdSaveDoc
  :: Int
  -> Repository
  -> Identity
  -> Text
  -> Text
  -> Text
  -> IO SaveDocOutcome
cmdSaveDoc timeoutSeconds repo identity identifier baseRevision nextContent =
  withLockedMutation timeoutSeconds repo identity $ \lockedRepo lockedIdentity context database -> do
    rows <- query database
      "SELECT content,revision,updated_at FROM documents WHERE id=?"
      [SqlText identifier]
    case rows of
      [[SqlText currentContent, SqlText currentRev, SqlText currentUpdated]]
        | currentRev /= baseRevision ->
            pure (DocSaveConflict currentRev currentContent currentUpdated)
        | otherwise -> do
            now <- utcTimestamp
            let payload = object
                  [ "operation" .= ("doc.edit" :: Text)
                  , "id" .= identifier
                  , "content" .= nextContent
                  , "base_revision" .= baseRevision
                  , "updated_at" .= now
                  ]
            newRev <- appendNoConflict Nothing lockedRepo lockedIdentity context database payload
            pure (DocSaved newRev now)
      _ -> throwGremlinError ErrNotFound "Document not found."

cmdLinkUnlinkedMention
  :: Int
  -> Repository
  -> Identity
  -> Text
  -> Text
  -> (Text -> Maybe Text)
  -> IO ()
cmdLinkUnlinkedMention timeoutSeconds repo identity sourceKind sourceId replaceFirst =
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    let lockedRepo = writableRepository lockedWRepo
    case sourceKind of
      "doc" -> do
        rows <- query database "SELECT content,revision FROM documents WHERE id=?" [SqlText sourceId]
        case rows of
          [[SqlText currentContent, SqlText currentRev]] ->
            case replaceFirst currentContent of
              Nothing -> throwGremlinError ErrConflict "No unlinked occurrence remained to link."
              Just nextContent -> do
                now <- utcTimestamp
                void (appendNoConflict Nothing lockedWRepo lockedIdentity context database (object
                  [ "operation" .= ("doc.edit" :: Text)
                  , "id" .= sourceId
                  , "content" .= nextContent
                  , "base_revision" .= currentRev
                  , "updated_at" .= now
                  ]))
          _ -> throwGremlinError ErrNotFound "Source document not found."
      "issue" -> do
        rows <- query database
          "SELECT title,body,revision,archived_at,removed_at FROM issues WHERE id=?"
          [SqlText sourceId]
        case rows of
          [[SqlText currentTitle, SqlText currentBody, SqlText currentRev, archivedAt, removedAt]]
            | removedAt /= SqlNull || archivedAt /= SqlNull ->
                throwGremlinError ErrConflict "Archived or removed issues cannot be modified."
            | otherwise ->
                case replaceFirst currentBody of
                  Nothing -> throwGremlinError ErrConflict "No unlinked occurrence remained to link."
                  Just rawNextBody -> do
                    nextBody <- normalizeIssueBody lockedRepo rawNextBody
                    now <- utcTimestamp
                    void (appendNoConflict Nothing lockedWRepo lockedIdentity context database (object
                      [ "operation" .= ("issue.edit" :: Text)
                      , "id" .= sourceId
                      , "title" .= currentTitle
                      , "body" .= nextBody
                      , "anchors" .= issueAnchorsJson nextBody
                      , "status" .= (Nothing :: Maybe Text)
                      , "base_revision" .= currentRev
                      , "updated_at" .= now
                      ]))
          _ -> throwGremlinError ErrNotFound "Source issue not found."
      _ -> throwGremlinError ErrValidation "Unsupported source kind."

-- | Execute any Web issue form action atomically under Exclusive @writer.lock@.
cmdIssueAction
  :: Int
  -> Repository
  -> Identity
  -> Text
  -> IssueAction
  -> IO ()
cmdIssueAction timeoutSeconds repo identity identifier action =
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    let lockedRepo = writableRepository lockedWRepo
    rows <- query database
      "SELECT revision,status,archived_at,removed_at FROM issues WHERE id=?"
      [SqlText identifier]
    (baseRevision, currentStatus, archivedAt, removedAt) <- case rows of
      [[SqlText rev, SqlText st, arch, remAt]] -> pure (rev, st, arch, remAt)
      _ -> throwGremlinError ErrNotFound "This issue no longer exists."
    when (removedAt /= SqlNull) $
      throwGremlinError ErrConflict "Removed issues cannot be changed in the browser."
    let isArchived = archivedAt /= SqlNull
    now <- utcTimestamp
    let runPayload = void . appendNoConflict Nothing lockedWRepo lockedIdentity context database
    case action of
      ActReleaseClaim rawAgent -> do
        let targetAgent = Text.strip rawAgent
        when (Text.null targetAgent) $
          throwGremlinError ErrValidation "Missing agent ID for claim release."
        void (releaseIssue lockedRepo (trustVerificationView context) lockedIdentity targetAgent identifier)
      ActUnarchive ->
        when isArchived $ runPayload (object
          [ "operation" .= ("issue.unarchive" :: Text)
          , "id" .= identifier
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      _ | isArchived ->
          throwGremlinError ErrConflict "Archived or removed issues cannot be changed in the browser."
      ActComment actionId commentBody -> do
        when (Text.null commentBody) $
          throwGremlinError ErrValidation "Write a response before submitting."
        runPayload (object
          [ "operation" .= ("issue.comment" :: Text)
          , "id" .= identifier
          , "comment_id" .= actionId
          , "body" .= commentBody
          , "origin" .= ("user" :: Text)
          , "created_at" .= now
          ])
      ActReject actionId commentBody -> do
        when (Text.null commentBody) $
          throwGremlinError ErrValidation "Write a response before submitting."
        runPayload (object
          [ "operation" .= ("issue.reject" :: Text)
          , "id" .= identifier
          , "comment_id" .= actionId
          , "body" .= commentBody
          , "origin" .= ("user" :: Text)
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActAnswer actionId commentBody -> do
        when (Text.null commentBody) $
          throwGremlinError ErrValidation "Write your answer before marking ready."
        runPayload (object
          [ "operation" .= ("issue.comment" :: Text)
          , "id" .= identifier
          , "comment_id" .= actionId
          , "body" .= commentBody
          , "origin" .= ("user" :: Text)
          , "created_at" .= now
          ])
        runPayload (object
          [ "operation" .= ("issue.edit" :: Text)
          , "id" .= identifier
          , "title" .= (Nothing :: Maybe Text)
          , "body" .= (Nothing :: Maybe Text)
          , "anchors" .= (Nothing :: Maybe [Value])
          , "status" .= ("ready" :: Text)
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActSetStatus nextStatus -> do
        validateEditableStatus nextStatus
        when (nextStatus /= currentStatus) $ do
          cfg <- loadRepoConfig database
          void (evaluatePendingHealth cfg lockedRepo context database False (virtSetStatus identifier nextStatus False))
          runPayload (object
            [ "operation" .= ("issue.edit" :: Text)
            , "id" .= identifier
            , "title" .= (Nothing :: Maybe Text)
            , "body" .= (Nothing :: Maybe Text)
            , "anchors" .= (Nothing :: Maybe [Value])
            , "status" .= nextStatus
            , "base_revision" .= baseRevision
            , "updated_at" .= now
            ])
      ActEdit rawTitle rawBody -> do
        let nextTitle = Text.strip rawTitle
        when (Text.null nextTitle) $
          throwGremlinError ErrValidation "Title cannot be empty."
        nextBody <- normalizeIssueBody lockedRepo (Text.strip rawBody)
        runPayload (object
          [ "operation" .= ("issue.edit" :: Text)
          , "id" .= identifier
          , "title" .= nextTitle
          , "body" .= nextBody
          , "anchors" .= issueAnchorsJson nextBody
          , "status" .= (Nothing :: Maybe Text)
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActResolve forceResolve maybeReason -> do
        anchorRows <- query database
          "SELECT path,snippet FROM issue_anchors WHERE issue_id=? AND predicate='absent'"
          [SqlText identifier]
        let anchorPairs = [(p, s) | [SqlText p, SqlText s] <- anchorRows]
        failures <- failingAnchorPaths lockedRepo anchorPairs
        let reason = case fmap Text.strip maybeReason of
              Just r | not (Text.null r) -> Just r
              _ -> Nothing
        when (not (null failures) && not forceResolve) $
          throwGremlinError ErrConflict
            ("Source snippets still exist: " <> Text.intercalate ", " failures <>
              ". Update the source or force resolve with a reason.")
        when (forceResolve && not (isJust reason)) $
          throwGremlinError ErrValidation
            "Provide a reason when force-resolving with failing source anchors."
        cfg <- loadRepoConfig database
        void (evaluatePendingHealth cfg lockedRepo context database forceResolve (virtSetStatus identifier "done" False))
        runPayload (object
          [ "operation" .= ("issue.resolve" :: Text)
          , "id" .= identifier
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          , "force" .= forceResolve
          , "reason" .= reason
          , "failed_anchors" .= failures
          ])
      ActReopen -> do
        cfg <- loadRepoConfig database
        void (evaluatePendingHealth cfg lockedRepo context database False (virtSetStatus identifier "ready" True))
        runPayload (object
          [ "operation" .= ("issue.reopen" :: Text)
          , "id" .= identifier
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActArchive -> do
        when (currentStatus `notElem` ["done", "cancelled"]) $
          throwGremlinError ErrConflict "Only done or cancelled issues can be archived."
        leases <- activeLeases lockedRepo (trustVerificationView context)
        when (any ((== identifier) . liveLeaseIssue) leases) $
          throwGremlinError ErrConflict "Claimed issues cannot be archived."
        runPayload (object
          [ "operation" .= ("issue.archive" :: Text)
          , "id" .= identifier
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActTagAdd rawTags -> do
        let tags = normalizeTags rawTags
        when (null tags) $ throwGremlinError ErrValidation "Enter at least one tag to add."
        cfg <- loadRepoConfig database
        void (evaluatePendingHealth cfg lockedRepo context database False (virtTag True identifier tags))
        runPayload (object
          [ "operation" .= ("issue.tag" :: Text)
          , "id" .= identifier
          , "add" .= True
          , "tags" .= tags
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActTagRemove rawTags -> do
        let tags = normalizeTags rawTags
        when (null tags) $ throwGremlinError ErrValidation "Missing tag name."
        cfg <- loadRepoConfig database
        void (evaluatePendingHealth cfg lockedRepo context database False (virtTag False identifier tags))
        runPayload (object
          [ "operation" .= ("issue.tag" :: Text)
          , "id" .= identifier
          , "add" .= False
          , "tags" .= tags
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
      ActLinkAdd rawKind rawTarget -> do
        let targetRef = Text.strip rawTarget
        when (Text.null targetRef) $
          throwGremlinError ErrValidation "Enter an issue ID prefix to link."
        targetId <- resolveIssueRef database targetRef
        when (targetId == identifier) $
          throwGremlinError ErrValidation "An issue cannot link to itself."
        cfg <- loadRepoConfig database
        relKind <- either (throwGremlinError ErrValidation) pure (resolveRelationKind cfg rawKind)
        let (srcId, normKind, dstId) = case relKind of
              Blocks -> (targetId, "depends-on" :: Text, identifier)
              other -> (identifier, Text.pack (show other), targetId)
        when (normKind == "depends-on") $ do
          validateDependencyAddition database srcId dstId
          void (evaluatePendingHealth cfg lockedRepo context database False (virtLink True srcId dstId))
        runPayload (object
          [ "operation" .= ("issue.link" :: Text)
          , "id" .= srcId
          , "add" .= True
          , "kind" .= normKind
          , "target" .= dstId
          , "updated_at" .= now
          ])
      ActLinkRemove rawKind targetId direction -> do
        let cleanKind = Text.strip rawKind
            cleanTarget = Text.strip targetId
            (srcId, dstId) = if direction == "in" then (cleanTarget, identifier) else (identifier, cleanTarget)
        when (Text.null cleanKind || Text.null cleanTarget) $
          throwGremlinError ErrValidation "Missing relation details."
        cfg <- loadRepoConfig database
        relKind <- either (throwGremlinError ErrValidation) pure (resolveRelationKind cfg cleanKind)
        let normKind = Text.pack (show relKind)
        when (normKind == "depends-on") $
          void (evaluatePendingHealth cfg lockedRepo context database False (virtLink False srcId dstId))
        runPayload (object
          [ "operation" .= ("issue.link" :: Text)
          , "id" .= srcId
          , "add" .= False
          , "kind" .= normKind
          , "target" .= dstId
          , "updated_at" .= now
          ])

-- ---------------------------------------------------------------------------
-- Margin review commands (shared by CLI and Web, atomic under writer.lock)
-- ---------------------------------------------------------------------------

data ReviewTargetInput
  = ReviewTargetAuto !Text
  | ReviewTargetExplicit !ReviewTargetKind !Text
  deriving stock (Eq, Show)

cmdOpenReview
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> ReviewTargetInput
  -> Text
  -> Text
  -> Text
  -> Text
  -> IO (Text, ReviewTargetKind, Text)
cmdOpenReview = cmdOpenReviewWithEnv defaultHostEnv

cmdOpenReviewWithEnv
  :: HostEnv
  -> Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> ReviewTargetInput
  -> Text
  -> Text
  -> Text
  -> Text
  -> IO (Text, ReviewTargetKind, Text)
cmdOpenReviewWithEnv hostEnv timeoutSeconds repo identity agentId targetInput quote prefix suffix body = do
  let cleanQuote = Text.strip quote
      cleanBody = Text.strip body
  when (Text.null cleanQuote) $
    throwGremlinError ErrValidation "Review quote must not be empty."
  when (Text.null cleanBody) $
    throwGremlinError ErrValidation "Review comment body must not be empty."
  withLockedMutationWithEnv hostEnv timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    let lockedRepo = writableRepository lockedWRepo
    requireReviewsEnabled database
    (tkind, tid) <- case targetInput of
      ReviewTargetAuto rawTarget -> resolveReviewTarget lockedRepo database rawTarget
      ReviewTargetExplicit kind targetId -> resolveTypedReviewTarget lockedRepo database kind targetId
    rid <- newEntityId
    now <- utcTimestampWithEnv hostEnv
    void (appendAndRefreshWithEnv hostEnv agentId lockedWRepo lockedIdentity context database (object
      [ "operation" .= ("review.open" :: Text)
      , "id" .= rid
      , "target_kind" .= reviewTargetKindText tkind
      , "target_id" .= tid
      , "quote" .= quote
      , "prefix" .= prefix
      , "suffix" .= suffix
      , "body" .= cleanBody
      , "created_at" .= now
      ]))
    pure (rid, tkind, tid)

lookupReviewTargetKind :: Database -> Text -> IO (ReviewTargetKind, Text)
lookupReviewTargetKind database rid = do
  rows <- query database "SELECT target_kind,target_id FROM margin_reviews WHERE id=?" [SqlText rid]
  case rows of
    [[SqlText k, SqlText t]] ->
      maybe (throwGremlinError ErrInternal ("invalid margin review target_kind: " <> k))
        (\kind -> pure (kind, t))
        (parseReviewTargetKind k)
    _ -> throwGremlinError ErrNotFound "Margin review not found."

cmdReplyReview
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Text
  -> IO (Text, Text, ReviewTargetKind, Text)
cmdReplyReview = cmdReplyReviewWithEnv defaultHostEnv

cmdReplyReviewWithEnv
  :: HostEnv
  -> Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Text
  -> IO (Text, Text, ReviewTargetKind, Text)
cmdReplyReviewWithEnv hostEnv timeoutSeconds repo identity agentId reviewRef body = do
  let cleanBody = Text.strip body
  when (Text.null cleanBody) $
    throwGremlinError ErrValidation "Reply body must not be empty."
  withLockedMutationWithEnv hostEnv timeoutSeconds repo identity $ \lockedRepo lockedIdentity context database -> do
    requireReviewsEnabled database
    rid <- resolveReviewRef database reviewRef
    (tkind, tid) <- lookupReviewTargetKind database rid
    replyId <- newEntityId
    now <- utcTimestampWithEnv hostEnv
    void (appendAndRefreshWithEnv hostEnv agentId lockedRepo lockedIdentity context database (object
      [ "operation" .= ("review.reply" :: Text)
      , "id" .= replyId
      , "review_id" .= rid
      , "body" .= cleanBody
      , "created_at" .= now
      ]))
    pure (replyId, rid, tkind, tid)

cmdResolveReview
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> IO (Text, ReviewTargetKind, Text)
cmdResolveReview = cmdResolveReviewWithEnv defaultHostEnv

cmdResolveReviewWithEnv
  :: HostEnv
  -> Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> IO (Text, ReviewTargetKind, Text)
cmdResolveReviewWithEnv hostEnv timeoutSeconds repo identity agentId reviewRef maybeNote =
  withLockedMutationWithEnv hostEnv timeoutSeconds repo identity $ \lockedRepo lockedIdentity context database -> do
    requireReviewsEnabled database
    rid <- resolveReviewRef database reviewRef
    (tkind, tid) <- lookupReviewTargetKind database rid
    now <- utcTimestampWithEnv hostEnv
    let cleanNote = case fmap Text.strip maybeNote of
          Just t | not (Text.null t) -> Just t
          _ -> Nothing
    void (appendAndRefreshWithEnv hostEnv agentId lockedRepo lockedIdentity context database (object
      [ "operation" .= ("review.resolve" :: Text)
      , "id" .= rid
      , "resolution_note" .= cleanNote
      , "resolved_at" .= now
      ]))
    pure (rid, tkind, tid)

cmdReopenReview
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> IO (Text, ReviewTargetKind, Text)
cmdReopenReview = cmdReopenReviewWithEnv defaultHostEnv

cmdReopenReviewWithEnv
  :: HostEnv
  -> Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> IO (Text, ReviewTargetKind, Text)
cmdReopenReviewWithEnv hostEnv timeoutSeconds repo identity agentId reviewRef =
  withLockedMutationWithEnv hostEnv timeoutSeconds repo identity $ \lockedRepo lockedIdentity context database -> do
    requireReviewsEnabled database
    rid <- resolveReviewRef database reviewRef
    (tkind, tid) <- lookupReviewTargetKind database rid
    now <- utcTimestampWithEnv hostEnv
    void (appendAndRefreshWithEnv hostEnv agentId lockedRepo lockedIdentity context database (object
      [ "operation" .= ("review.reopen" :: Text)
      , "id" .= rid
      , "reopened_at" .= now
      ]))
    pure (rid, tkind, tid)

-- ---------------------------------------------------------------------------
-- Typed canonical domain writes (single wire-format authority for CLI & Web)
-- ---------------------------------------------------------------------------

data BatchIssueWrite = BatchIssueWrite
  { biwId :: !Text
  , biwTitle :: !Text
  , biwBody :: !Text
  , biwStatus :: !Text
  , biwTags :: ![Text]
  , biwAnchors :: ![Value]
  , biwCreatedAt :: !Text
  , biwRepoState :: !Value
  }
  deriving stock (Eq, Show)

data BatchRelationWrite = BatchRelationWrite
  { brwSourceId :: !Text
  , brwKind :: !RelationKind
  , brwTargetId :: !Text
  }
  deriving stock (Eq, Show)

data DomainWrite
  = WriteConfigSet !ConfigKey !Int !Bool !Value !(Maybe Text) !Text
  | WriteIssueAdd !Text !Text !Text !Text ![Text] ![Value] !Text !Value
  | WriteIssueBatch ![BatchIssueWrite] ![BatchRelationWrite]
  | WriteIssueEdit !Text !(Maybe Text) !(Maybe Text) !(Maybe [Value]) !(Maybe Text) !Text !Text
  | WriteIssueComment !Text !Text !Text !Text
  | WriteIssueTag !Text !Bool ![Text] !Text !Text
  | WriteIssueLink !Text !Bool !RelationKind !Text !Text
  | WriteIssueResolve !Text !Text !Text !Bool !(Maybe Text) ![Text]
  | WriteIssueReopen !Text !Text !Text
  | WriteIssueRemove !Text !Text !Text !Text
  | WriteIssueLifecycleBatch !Bool ![(Text, Text)] !Text
  | WriteTagMutation !Text !(Maybe Text) ![Text] ![Text] !Text
  | WriteDocAdd !Text !FilePath !(Maybe Text) !Text ![Text] !Text
  | WriteDocEdit !Text !Text !Text !Text
  | WriteDocMove !Text !FilePath !Text !Text
  | WriteDocRemove !Text !Text !Text
  | WriteDocTag !Text !Bool ![Text] !Text !Text
  | WriteDocLink !Text !Bool !RelationKind !Text !Text !Text
  | WriteSecretSet !Text !(Maybe Text) !Int !Text !Text
  | WriteSecretRemove !Text
  deriving stock (Eq, Show)

encodeDomainWrite :: DomainWrite -> Value
encodeDomainWrite = \case
  WriteConfigSet key keyVersion isReset rawValue baseRevision now -> object
    [ "operation" .= ("config.set" :: Text)
    , "key" .= configKeyText key
    , "key_version" .= keyVersion
    , "reset" .= isReset
    , "value" .= rawValue
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    ]
  WriteIssueAdd identifier title body initialStatus tags anchors now state -> object $
    [ "operation" .= ("issue.add" :: Text)
    , "id" .= identifier
    , "title" .= title
    , "body" .= body
    , "tags" .= tags
    , "anchors" .= anchors
    , "created_at" .= now
    , "repository_state" .= state
    ] <> if initialStatus == "backlog"
           then []
           else ["schema" .= (2 :: Int), "status" .= initialStatus]
  WriteIssueBatch issues relations ->
    let issueItems =
          [ object $
              [ "operation" .= ("issue.add" :: Text)
              , "id" .= biwId
              , "title" .= biwTitle
              , "body" .= biwBody
              , "tags" .= biwTags
              , "anchors" .= biwAnchors
              , "created_at" .= biwCreatedAt
              , "repository_state" .= biwRepoState
              ] <> if biwStatus == "backlog"
                     then ["schema" .= (1 :: Int)]
                     else ["schema" .= (2 :: Int), "status" .= biwStatus]
          | BatchIssueWrite {..} <- issues
          ]
        relationItems =
          [ let (src, kindTxt, dst) = case brwKind of
                  Blocks -> (brwTargetId, "depends-on" :: Text, brwSourceId)
                  other -> (brwSourceId, Text.pack (show other), brwTargetId)
            in object
              [ "schema" .= (1 :: Int)
              , "operation" .= ("issue.link" :: Text)
              , "id" .= src
              , "add" .= True
              , "kind" .= kindTxt
              , "target" .= dst
              ]
          | BatchRelationWrite {..} <- relations
          ]
    in object ["operation" .= ("issue.batch" :: Text), "items" .= (issueItems <> relationItems)]
  WriteIssueEdit identifier title body anchors status baseRevision now -> object
    [ "operation" .= ("issue.edit" :: Text)
    , "id" .= identifier
    , "title" .= title
    , "body" .= body
    , "anchors" .= anchors
    , "status" .= status
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    ]
  WriteIssueComment identifier commentId body now -> object
    [ "operation" .= ("issue.comment" :: Text)
    , "id" .= identifier
    , "comment_id" .= commentId
    , "body" .= body
    , "created_at" .= now
    ]
  WriteIssueTag identifier add tags baseRevision now -> object
    [ "operation" .= ("issue.tag" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    , "add" .= add
    , "tags" .= tags
    ]
  WriteIssueLink sourceId add kind targetId now -> object
    [ "operation" .= ("issue.link" :: Text)
    , "id" .= sourceId
    , "add" .= add
    , "kind" .= Text.pack (show kind)
    , "target" .= targetId
    , "updated_at" .= now
    ]
  WriteIssueResolve identifier baseRevision now force reason failedAnchors -> object
    [ "operation" .= ("issue.resolve" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    , "force" .= force
    , "reason" .= reason
    , "failed_anchors" .= failedAnchors
    ]
  WriteIssueReopen identifier baseRevision now -> object
    [ "operation" .= ("issue.reopen" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    ]
  WriteIssueRemove identifier baseRevision now reason -> object
    [ "operation" .= ("issue.remove" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "removed_at" .= now
    , "reason" .= reason
    ]
  WriteIssueLifecycleBatch isArchive targets now ->
    let op = if isArchive then ("issue.archive" :: Text) else "issue.unarchive"
        items =
          [ object
              [ "schema" .= (1 :: Int)
              , "operation" .= op
              , "id" .= identifier
              , "base_revision" .= revision
              , "updated_at" .= now
              ]
          | (identifier, revision) <- targets
          ]
    in object ["operation" .= ("issue.lifecycle.batch" :: Text), "items" .= items]
  WriteTagMutation oldTag replacement issueIds docIds now ->
    let op = maybe ("tag.remove" :: Text) (const "tag.rename") replacement
        replacementField = maybe [] (\tag -> ["replacement" .= tag]) replacement
    in object $
      [ "operation" .= op
      , "tag" .= oldTag
      , "issue_ids" .= issueIds
      , "document_ids" .= docIds
      , "updated_at" .= now
      ] <> replacementField
  WriteDocAdd identifier virtualPath title content tags now -> object
    [ "operation" .= ("doc.add" :: Text)
    , "id" .= identifier
    , "path" .= virtualPath
    , "title" .= title
    , "content" .= content
    , "tags" .= tags
    , "updated_at" .= now
    ]
  WriteDocEdit identifier content baseRevision now -> object
    [ "operation" .= ("doc.edit" :: Text)
    , "id" .= identifier
    , "content" .= content
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    ]
  WriteDocMove identifier virtualPath baseRevision now -> object
    [ "operation" .= ("doc.move" :: Text)
    , "id" .= identifier
    , "path" .= virtualPath
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    ]
  WriteDocRemove identifier baseRevision now -> object
    [ "operation" .= ("doc.remove" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    ]
  WriteDocTag identifier add tags baseRevision now -> object
    [ "operation" .= ("doc.tag" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    , "add" .= add
    , "tags" .= tags
    ]
  WriteDocLink identifier add kind target baseRevision now -> object
    [ "operation" .= ("doc.link" :: Text)
    , "id" .= identifier
    , "base_revision" .= baseRevision
    , "updated_at" .= now
    , "add" .= add
    , "kind" .= Text.pack (show kind)
    , "target" .= target
    ]
  WriteSecretSet name description epoch nonceB64 cipherB64 -> object
    [ "operation" .= ("secret.set" :: Text)
    , "name" .= name
    , "description" .= description
    , "epoch" .= epoch
    , "nonce" .= nonceB64
    , "ciphertext" .= cipherB64
    , "cipher_suite" .= ("xchacha20-poly1305-ietf-v1" :: Text)
    ]
  WriteSecretRemove name -> object
    [ "operation" .= ("secret.remove" :: Text)
    , "name" .= name
    ]

executeDomainWrite
  :: HostEnv
  -> Maybe Text
  -> WritableRepository
  -> Identity
  -> TrustContext
  -> Database
  -> DomainWrite
  -> IO Text
executeDomainWrite hostEnv agentId wrepo identity context database writeCmd =
  appendAndRefreshWithEnv hostEnv agentId wrepo identity context database (encodeDomainWrite writeCmd)

cmdSetSecret
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> BS.ByteString
  -> IO Int
cmdSetSecret timeoutSeconds repo identity agentId rawName rawDesc plaintext = do
  let name = Text.strip rawName
      description = case fmap Text.strip rawDesc of
        Just d | not (Text.null d) -> Just d
        _ -> Nothing
  when (Text.null name) $
    throwGremlinError ErrValidation "Enter a secret name."
  when (Text.length name > 160 || Text.any (\c -> isSpace c || isControl c) name) $
    throwGremlinError ErrValidation "Secret name must be 1–160 non-whitespace characters."
  when (BS.null plaintext) $
    throwGremlinError ErrValidation "Secret value cannot be empty."
  when (maybe False ((> 500) . Text.length) description) $
    throwGremlinError ErrValidation "Secret description is too long."
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    let state = trustContextState context
        epoch = trustStateEpoch state
        associated = AssociatedData (Text.encodeUtf8 (trustStateRepository state <> "\NUL" <> name))
    nonce <- generateAeadNonce
    key <- deriveSecretKey context epoch
    ciphertext <- aeadEncrypt key nonce associated plaintext
    void $ executeDomainWrite defaultHostEnv agentId lockedWRepo lockedIdentity context database $
      WriteSecretSet name description epoch (encodeBase64Url (aeadNonceBytes nonce)) (encodeBase64Url ciphertext)
    pure epoch

cmdRemoveSecret
  :: Int
  -> Repository
  -> Identity
  -> Maybe Text
  -> Text
  -> IO ()
cmdRemoveSecret timeoutSeconds repo identity agentId rawName = do
  let name = Text.strip rawName
  when (Text.null name) $
    throwGremlinError ErrValidation "Enter a secret name to remove."
  withLockedMutation timeoutSeconds repo identity $ \lockedWRepo lockedIdentity context database -> do
    existing <- query database "SELECT 1 FROM secrets WHERE name=? LIMIT 1" [SqlText name]
    when (null existing) $
      throwGremlinError ErrNotFound ("Unknown secret: " <> name)
    void $ executeDomainWrite defaultHostEnv agentId lockedWRepo lockedIdentity context database $
      WriteSecretRemove name
