module Gremlin.Web
  ( serveGremlin
  , removeGremlinRepository
  , unregisterGremlinRepositoryIfRunning
  , stopGremlinDaemon
  , repairGremlinDaemonState
  , renderMarkdown
  , renderMarkdownWith
  , markdownPlainText
  , MarkdownLinkResolver (..)
  , RefTarget (..)
  , CommitSummary (..)
  , LinkedWorktree (..)
  , GitFileHistory (..)
  , GitRefKind (..)
  , ResolvedGitFileRef (..)
  , BacklinkItem (..)
  , IssueBacklinkOrigin (..)
  , issueBacklinkOriginText
  , issueBacklinkHref
  , defaultMarkdownLink
  , resolveCommitSummaries
  , listLinkedWorktrees
  , findPathInLocalBranches
  , findPathInGitHistory
  , findBacklinks
  , backlinksSection
  , searchWorkspaceResults
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (MVar, forkIO, modifyMVar, modifyMVar_, newMVar, readMVar,
  threadDelay, tryPutMVar, tryTakeMVar)
import Control.Exception (Handler (..), IOException, bracket_, catches, finally, try)
import Control.Monad (filterM, forever, mfilter, unless, void, when)
import Data.Aeson (FromJSON (..), Value, encode, object,
  withObject, (.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Builder as BSBuilder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isHexDigit, isSpace)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, groupBy, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Gremlin.Anchor (rollbackAnchorRevision, validateAnchor)
import Gremlin.Anchors
  ( AnchorCheckResult (..)
  , checkSourceAnchor
  )
import Gremlin.Commands
  ( HealthRefused (..)
  , IssueAction (..)
  , ReviewTargetInput (..)
  , SaveDocOutcome (..)
  , SaveIssueBodyOutcome (..)
  , cmdCreateDoc
  , cmdCreateIssue
  , cmdIssueAction
  , cmdLinkUnlinkedMention
  , cmdOpenReview
  , cmdReopenReview
  , cmdReplyReview
  , cmdResolveReview
  , cmdSaveDoc
  , cmdSaveIssueBody
  )
import Gremlin.Config
  ( ConfigEntry (..)
  , RepoConfig
  , configKeyText
  , configReviewsEnabled
  , loadConfigEntries
  , loadRepoConfig
  )
import Gremlin.Conversations (ConversationConfig (..), ConversationDetail (..), ConversationIndexStats (..),
  ConversationLink (..), ConversationMention (..), ConversationTurn (..), clearRepoConversationIndex,
  conversationConfigPath, isRepoConversationsEnabled, loadConversationConfig, loadConversationDetailFocused,
  loadConversationStats, queryConversationMentions, refreshRepoConversationsWithMatcher, saveConversationConfig)
import Gremlin.Crypto (CryptoError (..), randomBytes, sha256)
import Gremlin.Database
import Gremlin.Event
  ( dataEventActor
  , dataEventId
  , dataEventPayload
  )
import Gremlin.FileIndex (FileIndexTier (..), FileMention (..), clearRepoFileIndex, loadFileIndexStats,
  loadRepoRefMatcher, queryFileMentions, refreshRepoFileIndexWithMatcher)
import Gremlin.Health (HealthFinding (..), HealthGraph (..), HealthIssue (..), HealthReport (..),
  HealthSummary (..), WaitingOnUser (..), WhyDependency (..), WhyReason (..), WhyReport (..), analyzeHealth,
  computeUnblocksCounts, explainWhy, findingCode, loadHealthGraphWithLeases, renderWhyReasonText, severityText)
import Gremlin.Identity
  ( Identity
  , encodeBase64Url
  , identityPublic
  , loadIdentity
  , publicIdentityFingerprint
  )
import Gremlin.Lease
  ( Lease
  , LeaseCache
  , activeLeasesCached
  , claimState
  , leaseAgentId
  , leaseExpiresAt
  , leaseFingerprint
  , leaseIssue
  , newLeaseCache
  )
import Gremlin.PathSafety
  ( ensureSafeSubdirectory
  , isRepoMarkdownPath
  , safeRepoMarkdown
  , safeRepoMarkdownInRoot
  )
import Gremlin.Projection (ensureProjection, loadVerifiedEvents, newEntityId)
import Gremlin.Projection.Schema (initializeSchema)
import Gremlin.Query
  ( loadMarginReviews
  , marginReviewToJson
  )
import Gremlin.Repository
  ( Repository (..)
  , discoverRepository
  , gitBytes
  , gitText
  , gitTextInput
  , isInternalEventCommit
  , listRefTips
  )
import Gremlin.TagExpression (TagExpression, matchesTagExpression, parseTagExpression)
import Gremlin.Trust
  ( TrustContext
  , deriveDatabaseKey
  , loadTrust
  , protocolGeneration
  , protocolMinimumReader
  , protocolMinimumWriter
  , trustContextState
  , trustMemberFingerprint
  , trustMemberPublicKey
  , trustMemberRole
  , trustStateEpoch
  , trustStateMembers
  , trustStateProtocol
  , trustStateRepository
  , trustStateRolesEnabled
  , trustStateVisibility
  , trustVerificationView
  )
import Gremlin.Types
  ( ClaimState (..)
  , ErrorCode (ErrValidation)
  , GremlinError (..)
  , HealthSeverity (..)
  , ReviewTargetKind (..)
  , Role (..)
  , VisibilityMode (..)
  , claimStateText
  , errorCodeHttpStatus
  , parseReviewTargetKind
  , throwGremlinError
  )
import Gremlin.Watch
import Gremlin.Web.Daemon
  ( AddRequest (..)
  , DaemonFile (..)
  , Presence (..)
  , RemoveRequest (..)
  , RevisionTracker (..)
  , Revisions (..)
  , authenticated
  , browserUrl
  , cleanupDaemonFile
  , constantTimeEquals
  , cookie
  , daemonChallengeProof
  , ensureDaemon
  , idleMonitor
  , openBrowserWithFallback
  , openLoopbackPort
  , pageRevision
  , registerRepository
  , removeGremlinRepository
  , repairGremlinDaemonState
  , stopGremlinDaemon
  , touchIdle
  , unregisterGremlinRepositoryIfRunning
  , validHost
  , writeDaemonFile
  )
import Gremlin.Web.Markdown
  ( CommitSummary (..)
  , MarkdownLinkResolver (..)
  , RefTarget (..)
  , defaultMarkdownLink
  , escape
  , extractHexCandidates
  , extractMarkdownCandidates
  , extractMarkdownHeadings
  , fragmentHref
  , isExternalLink
  , isLowerHexChar
  , isWordBoundaryChar
  , lookupRefTarget
  , markdownPlainText
  , normalizePortablePath
  , orElse
  , renderCodeSpan
  , renderMarkdown
  , renderMarkdownWith
  , renderMarkdownWithOffset
  , renderPlainWithAutolinks
  , resolveCommitSummaries
  , resolveMarkdownPath
  , splitLinkFragment
  , stripDuplicateLeadingHeading
  , textBuilder
  , tshow
  , urlComponent
  )
import Gremlin.Web.Routes
  ( ControlRoute (..)
  , RepoRoute (..)
  , StaticAsset (..)
  , TopRoute (..)
  , decodeBoundedFormLimit
  , decodeBoundedJsonLimit
  , formField
  , parseRepoRoute
  , parseTopRoute
  , queryText
  , validOrigin
  , verifyCsrf
  )
import Gremlin.WebAssets (appStylesheet, editorJavascript, editorStylesheet, gremlinIcon, katexFonts,
  liveJavascript, mermaidJavascriptGzip, pagellaBold, pagellaItalic, pagellaRegular, themeJavascript)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import System.Directory (canonicalizePath, doesDirectoryExist,
  doesFileExist, getModificationTime, pathIsSymbolicLink, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.FileLock (SharedExclusive (Exclusive, Shared), withFileLock)
import qualified System.FSNotify as FS
import System.FilePath ((</>), isAbsolute, makeRelative, takeDirectory, takeExtension,
  takeFileName)
import System.IO (IOMode (ReadMode), hFileSize, hPutStrLn, stderr, withBinaryFile)
import System.IO.Error (tryIOError)
import Text.Read (readMaybe)

-- Default writer lock timeout (seconds) for browser mutations.
webLockTimeoutSeconds :: Int
webLockTimeoutSeconds = 10

data VerifiedLiveState = VerifiedLiveState
  { verifiedRefs :: ![(Text, Text)]
  , verifiedValidationRevision :: !Text
  , verifiedContext :: !TrustContext
  }

data IssueView = OpenIssues | CurrentIssues | ArchivedIssues | StateIssues !Text !Bool
  deriving stock (Eq)

data IssueSortMode = SortByUpdated | SortByImpact
  deriving stock (Eq)

data IssueFilters = IssueFilters
  { filterTag :: !(Maybe Text)
  , filterQuery :: !(Maybe Text)
  , filterSort :: !IssueSortMode
  , filterQuick :: !(Maybe Text)
  }

data NavLocation
  = NavIssues !IssueView
  | NavDecisions
  | NavHealth
  | NavDocuments
  | NavRepo
  | NavRecord
  deriving stock (Eq)

-- A rejected browser response. The issue page is rendered again with the
-- user's unsent text and the same action ID instead of a bare error page.
data FormFailure = FormFailure
  { failureAction :: !Text
  , failureActionId :: !Text
  , failureBody :: !Text
  , failureTitle :: !(Maybe Text)
  , failureStatus :: !(Maybe Text)
  , failureTags :: !(Maybe Text)
  , failureDependsOn :: !(Maybe Text)
  , failureMessage :: !Text
  }

data DocFormFailure = DocFormFailure
  { docFailurePath :: !Text
  , docFailureTitle :: !Text
  , docFailureTags :: !Text
  , docFailureContent :: !Text
  , docFailureMessage :: !Text
  }

data DocSaveRequest = DocSaveRequest
  { docSaveCsrf :: !Text
  , docSaveContent :: !Text
  , docSaveBaseRevision :: !Text
  }

instance FromJSON DocSaveRequest where
  parseJSON = withObject "DocSaveRequest" $ \obj ->
    DocSaveRequest
      <$> obj .: "csrf"
      <*> obj .: "content"
      <*> obj .: "base_revision"

data FileSaveRequest = FileSaveRequest
  { fileSaveCsrf :: !Text
  , fileSavePath :: !Text
  , fileSaveContent :: !Text
  , fileSaveBaseSha256 :: !Text
  }

instance FromJSON FileSaveRequest where
  parseJSON = withObject "FileSaveRequest" $ \obj ->
    FileSaveRequest
      <$> obj .: "csrf"
      <*> obj .: "path"
      <*> obj .: "content"
      <*> obj .: "base_sha256"

data IssueBodySaveRequest = IssueBodySaveRequest
  { issueBodySaveCsrf :: !Text
  , issueBodySaveTitle :: !(Maybe Text)
  , issueBodySaveBody :: !Text
  , issueBodySaveBaseRevision :: !Text
  }

instance FromJSON IssueBodySaveRequest where
  parseJSON = withObject "IssueBodySaveRequest" $ \obj ->
    IssueBodySaveRequest
      <$> obj .: "csrf"
      <*> obj .:? "title"
      <*> obj .: "body"
      <*> obj .: "base_revision"

data UnlinkedLinkRequest = UnlinkedLinkRequest
  { unlinkedLinkCsrf :: !Text
  , unlinkedLinkSourceKind :: !Text
  , unlinkedLinkSourceId :: !Text
  , unlinkedLinkMatchTerm :: !Text
  , unlinkedLinkTargetRef :: !Text
  }

instance FromJSON UnlinkedLinkRequest where
  parseJSON = withObject "UnlinkedLinkRequest" $ \obj ->
    UnlinkedLinkRequest
      <$> obj .: "csrf"
      <*> obj .: "source_kind"
      <*> obj .: "source_id"
      <*> obj .: "match_term"
      <*> obj .: "target_ref"

data ReviewOpenRequest = ReviewOpenRequest
  { reviewOpenCsrf :: !Text
  , reviewOpenTargetKind :: !Text
  , reviewOpenTargetId :: !Text
  , reviewOpenQuote :: !Text
  , reviewOpenPrefix :: !(Maybe Text)
  , reviewOpenSuffix :: !(Maybe Text)
  , reviewOpenBody :: !Text
  }

instance FromJSON ReviewOpenRequest where
  parseJSON = withObject "ReviewOpenRequest" $ \obj ->
    ReviewOpenRequest
      <$> obj .: "csrf"
      <*> obj .: "target_kind"
      <*> obj .: "target_id"
      <*> obj .: "quote"
      <*> obj .:? "prefix"
      <*> obj .:? "suffix"
      <*> obj .: "body"

data ReviewReplyRequest = ReviewReplyRequest
  { reviewReplyCsrf :: !Text
  , reviewReplyBody :: !Text
  }

instance FromJSON ReviewReplyRequest where
  parseJSON = withObject "ReviewReplyRequest" $ \obj ->
    ReviewReplyRequest
      <$> obj .: "csrf"
      <*> obj .: "body"

data ReviewResolveRequest = ReviewResolveRequest
  { reviewResolveCsrf :: !Text
  , reviewResolveNote :: !(Maybe Text)
  }

instance FromJSON ReviewResolveRequest where
  parseJSON = withObject "ReviewResolveRequest" $ \obj ->
    ReviewResolveRequest
      <$> obj .: "csrf"
      <*> obj .:? "resolution_note"

data ReviewReopenRequest = ReviewReopenRequest
  { reviewReopenCsrf :: !Text
  }

instance FromJSON ReviewReopenRequest where
  parseJSON = withObject "ReviewReopenRequest" $ \obj ->
    ReviewReopenRequest <$> obj .: "csrf"

data IssueCreateApiRequest = IssueCreateApiRequest
  { issueCreateCsrf :: !Text
  , issueCreateTitle :: !Text
  , issueCreateBody :: !Text
  , issueCreateStatus :: !(Maybe Text)
  , issueCreateTags :: !(Maybe Text)
  }

instance FromJSON IssueCreateApiRequest where
  parseJSON = withObject "IssueCreateApiRequest" $ \obj ->
    IssueCreateApiRequest
      <$> obj .: "csrf"
      <*> obj .: "title"
      <*> obj .: "body"
      <*> obj .:? "status"
      <*> obj .:? "tags"

data ImageUploadRequest = ImageUploadRequest
  { imageUploadCsrf :: !Text
  , imageUploadDocPath :: !Text
  , imageUploadFilename :: !(Maybe Text)
  , imageUploadDataBase64 :: !Text
  }

instance FromJSON ImageUploadRequest where
  parseJSON = withObject "ImageUploadRequest" $ \obj ->
    ImageUploadRequest
      <$> obj .: "csrf"
      <*> obj .: "doc_path"
      <*> obj .:? "filename"
      <*> obj .: "data_base64"

data WatchedRepo = WatchedRepo
  { watchedId :: !Text
  , watchedRepository :: !Repository
  , watchedIdentity :: !Identity
  , watchedVerifiedState :: !(MVar VerifiedLiveState)
  , watchedLeaseCache :: !LeaseCache
  , watchedFiles :: !RepositoryWatch
  , watchedFileIndex :: !(MVar (Maybe (Integer, UTCTime)))
  , watchedConvRefresh :: !(MVar (Maybe UTCTime))
  , watchedIndexRevision :: !(IORef Integer)
  }

serveGremlin :: Repository -> Identity -> Text -> Int -> Bool -> IO ()
serveGremlin repo identity repoId requestedPort noOpen = do
  unless (requestedPort >= 0 && requestedPort <= 65535) $
    throwGremlinError ErrValidation "serve port must be between 0 and 65535"
  daemonMode <- (== Just "1") <$> lookupEnv "GREMLIN_SERVE_DAEMON"
  if daemonMode
    then runDaemon repo identity requestedPort
    else do
      state <- ensureDaemon repo identity requestedPort
      registerRepository state repo identity
      let url = browserUrl state (Just repoId)
      putStrLn ("Gremlin is watching " <> repositoryRoot repo <> " at " <> url)
      unless noOpen (openBrowserWithFallback url)

runDaemon :: Repository -> Identity -> Int -> IO ()
runDaemon initialRepo initialIdentity requestedPort = do
  browserToken <- encodeBase64Url <$> randomBytes 32
  controlToken <- encodeBase64Url <$> randomBytes 32
  csrfToken <- encodeBase64Url <$> randomBytes 32
  initial <- watchedRepo initialRepo initialIdentity
  registry <- newMVar (Map.singleton (watchedId initial) initial)
  revisionRef <- newIORef (Revisions "starting" Map.empty)
  now <- getCurrentTime
  presence <- newMVar (Presence 0 now)
  shutdown <- newMVar (pure ())
  (port, socket) <- if requestedPort == 0 then openFreePort else openLoopbackPort requestedPort
  let daemonFile = DaemonFile port controlToken browserToken
  writeDaemonFile daemonFile
  warmIndexes initial
  _ <- forkIO (revisionWatcher registry revisionRef)
  let configured = setHost "127.0.0.1" (setPort port
        (setGracefulShutdownTimeout (Just 3)
          (setInstallShutdownHandler (\close -> do
            modifyMVar_ shutdown (const (pure close))
            void (forkIO (idleMonitor presence close))) defaultSettings)))
  runSettingsSocket configured socket
    (application registry browserToken controlToken csrfToken revisionRef presence shutdown)
    `finally` cleanupDaemonFile daemonFile

watchedRepo :: Repository -> Identity -> IO WatchedRepo
watchedRepo repo identity =
  withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Shared $ \_ -> do
    context <- loadTrust repo identity
    -- Opening the live state now rejects inaccessible or corrupt registrations.
    validateAnchor repo context
    validationKey <- rollbackAnchorRevision repo context
    refs <- listRefTips repo "refs/gremlin/"
    withLiveStateDatabase repo context (\_ _ -> pure ())
    verified <- newMVar (VerifiedLiveState refs validationKey context)
    leaseCache <- newLeaseCache
    files <- newRepositoryWatch
    fileIdxState <- newMVar Nothing
    convRefreshState <- newMVar Nothing
    indexRevision <- newIORef 0
    pure WatchedRepo
          { watchedId = trustStateRepository (trustContextState context)
          , watchedRepository = repo
          , watchedIdentity = identity
          , watchedVerifiedState = verified
          , watchedLeaseCache = leaseCache
          , watchedFiles = files
          , watchedFileIndex = fileIdxState
          , watchedConvRefresh = convRefreshState
          , watchedIndexRevision = indexRevision
          }

warmIndexes :: WatchedRepo -> IO ()
warmIndexes watched = do
  context <- verifiedContext <$> readMVar (watchedVerifiedState watched)
  triggerFileIndexRefresh watched context
  triggerConversationRefresh watched context

publishIndexChanges :: WatchedRepo -> Int -> IO ()
publishIndexChanges watched count = when (count > 0) $
  atomicModifyIORef' (watchedIndexRevision watched) (\revision -> (revision + 1, ()))

triggerConversationRefresh :: WatchedRepo -> TrustContext -> IO ()
triggerConversationRefresh watched context = do
  now <- getCurrentTime
  mToken <- tryTakeMVar (watchedConvRefresh watched)
  case mToken of
    Nothing -> pure () -- Already refreshing in background.
    Just lastRun -> case lastRun of
      Just t | diffUTCTime now t < 60 -> void (tryPutMVar (watchedConvRefresh watched) lastRun)
      _ -> void $ forkIO $
        (void $ tryGitOrIO $ do
          let repo = watchedRepository watched
          -- Release the projection locks before scanning transcripts.
          matcher <- withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Shared $ \_ ->
            withLiveStateDatabase repo context $ \_ db -> loadRepoRefMatcher repo db
          refreshed <- refreshRepoConversationsWithMatcher repo matcher (watchedId watched) []
          publishIndexChanges watched refreshed)
        `finally` (getCurrentTime >>= \doneAt -> void (tryPutMVar (watchedConvRefresh watched) (Just doneAt)))

triggerFileIndexRefresh :: WatchedRepo -> TrustContext -> IO ()
triggerFileIndexRefresh watched context = do
  gen <- watchGeneration (watchedFiles watched)
  now <- getCurrentTime
  mToken <- tryTakeMVar (watchedFileIndex watched)
  case mToken of
    Nothing -> pure () -- Already refreshing in background; never block HTTP requests.
    Just lastState -> case lastState of
      Just (lastGen, lastAt) | lastGen == gen && diffUTCTime now lastAt < 30 ->
        void (tryPutMVar (watchedFileIndex watched) lastState)
      _ -> void $ forkIO $
        (void $ tryGitOrIO $ do
          let repo = watchedRepository watched
          matcher <- withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Shared $ \_ ->
            withLiveStateDatabase repo context $ \_ db -> loadRepoRefMatcher repo db
          refreshed <- refreshRepoFileIndexWithMatcher repo matcher
          publishIndexChanges watched refreshed)
        `finally` (do
          doneAt <- getCurrentTime
          void (tryPutMVar (watchedFileIndex watched) (Just (gen, doneAt))))

forceTriggerConversationRefresh :: WatchedRepo -> TrustContext -> IO ()
forceTriggerConversationRefresh watched context = do
  -- Clear cooldown if idle, then immediately launch a background refresh.
  mToken <- tryTakeMVar (watchedConvRefresh watched)
  case mToken of
    Nothing -> pure () -- Already refreshing in background.
    Just _ -> do
      void (tryPutMVar (watchedConvRefresh watched) Nothing)
      triggerConversationRefresh watched context

forceTriggerFileIndexRefresh :: WatchedRepo -> TrustContext -> IO ()
forceTriggerFileIndexRefresh watched context = do
  mToken <- tryTakeMVar (watchedFileIndex watched)
  case mToken of
    Nothing -> pure () -- Already refreshing in background.
    Just _ -> do
      void (tryPutMVar (watchedFileIndex watched) Nothing)
      triggerFileIndexRefresh watched context

application :: MVar (Map.Map Text WatchedRepo) -> Text -> Text -> Text -> IORef Revisions ->
  MVar Presence -> MVar (IO ()) -> Application
application registry token controlToken csrfToken revisionRef presence shutdown request respond
  | not (validHost request) = respond (plain status400 "Invalid Host header.")
  | otherwise = case parseTopRoute (requestMethod request) (pathInfo request) of
      TopControl ControlChallenge ->
        case queryText "nonce" request of
          Nothing -> respond (plain status400 "Challenge nonce is required.")
          Just nonce -> do
            proof <- daemonChallengeProof controlToken nonce
            respond (jsonResponse status200 (object ["nonce" .= nonce, "proof" .= proof]))
      TopControl ctrlRoute ->
        controlApplication ctrlRoute registry controlToken presence shutdown request respond
      TopAuth -> case lookup "token" (queryString request) of
        Just (Just candidate) | constantTimeEquals (Text.encodeUtf8 token) candidate -> do
          repos <- readMVar registry
          let selected = queryText "repo" request >>= (`Map.lookup` repos)
              selectedId = (watchedId <$> selected) `orElse`
                (watchedId <$> listToMaybe (Map.elems repos))
              destination = maybe "/" (\identifier -> "/?repo=" <> Text.encodeUtf8 (urlComponent identifier)) selectedId
              headers = [(hLocation, destination), (hSetCookie, cookie token)] <>
                maybe [] (\identifier -> [(hSetCookie, selectionCookie identifier)]) selectedId
          respond $ responseLBS status303 headers ""
        _ -> respond (plain status403 "Invalid or expired browser token.")
      TopSelect -> withBrowserAuth $ do
        repos <- readMVar registry
        case queryText "repo" request >>= (`Map.lookup` repos) of
          Just selected -> respond $ responseLBS status303
            [(hLocation, "/?repo=" <> Text.encodeUtf8 (urlComponent (watchedId selected))),
             (hSetCookie, selectionCookie (watchedId selected))] ""
          Nothing -> respond (plain status404 "Unknown repository.")
      TopEvents -> withBrowserAuth $
        liveEvents revisionRef presence request >>= respond
      TopStatic asset -> withBrowserAuth $
        serveStaticAsset asset respond
      TopRepo -> withBrowserAuth $ do
        repos <- readMVar registry
        case selectedRepository request repos of
          Nothing -> noRepositoriesPage revisionRef (Map.elems repos) >>= respond
          Just selected -> repositoryApplication selected (Map.elems repos) csrfToken revisionRef request respond
 where
  withBrowserAuth action
    | not (authenticated token request) = respond (plain status401
        "Authenticate using the URL printed by gremlin serve.")
    | otherwise = action
  serveStaticAsset asset send = case asset of
    AssetLiveJs -> send liveScript
    AssetThemeJs -> send themeScript
    AssetEditorJs -> send editorScript
    AssetEditorCss -> send editorStyle
    AssetMermaidJs -> send mermaidScript
    AssetKatexFont name -> case Map.lookup name katexFontMap of
      Just bytes -> send (font bytes)
      Nothing -> send (plain status404 "Font not found.")
    AssetGremlinIcon -> send (png gremlinIcon)
    AssetPagellaRegular -> send (font pagellaRegular)
    AssetPagellaBold -> send (font pagellaBold)
    AssetPagellaItalic -> send (font pagellaItalic)

controlApplication :: ControlRoute -> MVar (Map.Map Text WatchedRepo) -> Text -> MVar Presence ->
  MVar (IO ()) -> Application
controlApplication ctrlRoute registry token presence shutdown request respond
  | not (authorizedControl token request) = respond (plain status403 "Invalid daemon control token.")
  | otherwise = case ctrlRoute of
      ControlStatus -> do
        repos <- Map.elems <$> readMVar registry
        Presence browserCount _ <- readMVar presence
        respond (jsonResponse status200 (object
          [ "browser_count" .= browserCount
          , "repositories" .= map (repositoryRoot . watchedRepository) repos
          ]))
      ControlAdd -> do
        decoded <- decodeBoundedJsonLimit 65536 request
        case decoded of
          Left (st, message) -> respond (plain st (Text.encodeUtf8 message))
          Right (AddRequest root identityPathValue) -> do
            repo <- discoverRepository (Just root)
            identity <- loadIdentity identityPathValue
            candidate <- watchedRepo repo identity
            watched <- modifyMVar registry $ \repos -> do
              let keep current = watchedRepository current == repo && watchedIdentity current == identity
              case Map.lookup (watchedId candidate) repos of
                Just current | keep current -> pure (repos, current)
                _ -> pure (Map.insert (watchedId candidate) candidate repos, candidate)
            warmIndexes watched
            touchIdle presence
            respond (plain status204 "")
      ControlRemove -> do
        decoded <- decodeBoundedJsonLimit 65536 request
        case decoded of
          Left (st, message) -> respond (plain st (Text.encodeUtf8 message))
          Right (RemoveRequest root) -> do
            canonicalRoot <- canonicalizePath root
            removed <- modifyMVar registry $ \repos -> do
              let kept = Map.filter ((/= canonicalRoot) . repositoryRoot . watchedRepository) repos
              pure (kept, Map.size kept /= Map.size repos)
            when removed (touchIdle presence)
            respond (plain status204 "")
      ControlStop -> do
        received <- respond (plain status202 "stopping")
        close <- readMVar shutdown
        void (forkIO (threadDelay 50000 >> close))
        pure received
      ControlChallenge -> respond (plain status404 "Unknown daemon control operation.")
      ControlUnknown -> respond (plain status404 "Unknown daemon control operation.")

authorizedControl :: Text -> Request -> Bool
authorizedControl expected request = case lookup hAuthorization (requestHeaders request) of
  Just header -> case BS.stripPrefix "Bearer " header of
    Just supplied -> constantTimeEquals (Text.encodeUtf8 expected) supplied
    Nothing -> False
  Nothing -> False

selectedRepository :: Request -> Map.Map Text WatchedRepo -> Maybe WatchedRepo
selectedRepository request repos = case queryText "repo" request of
  Just identifier -> Map.lookup identifier repos
  Nothing -> (selectionFromCookie request >>= (`Map.lookup` repos)) `orElse` listToMaybe (Map.elems repos)

selectionFromCookie :: Request -> Maybe Text
selectionFromCookie request = do
  header <- lookup hCookie (requestHeaders request)
  value <- find ("gremlin_repo=" `BS.isPrefixOf`) (map (BS8.dropWhile (== ' ')) (BS8.split ';' header))
  either (const Nothing) Just (Text.decodeUtf8' (BS.drop (BS.length "gremlin_repo=") value))

selectionCookie :: Text -> BS.ByteString
selectionCookie identifier = "gremlin_repo=" <> Text.encodeUtf8 identifier <>
  "; HttpOnly; SameSite=Strict; Path=/"

repositoryApplication :: WatchedRepo -> [WatchedRepo] -> Text -> IORef Revisions -> Application
repositoryApplication selected repos csrfToken revisionRef request respond =
  case parseRepoRoute (requestMethod request) (pathInfo request) of
    PostCreateIssue -> withFormOrigin $ do
      result <- createIssueWebMutation selected csrfToken request
      case result of
        Left failure -> withLiveState selected (\_ refs database leases markdown ->
          newIssuePage repos csrfToken repo database leases refs markdown revisionRef selectedId (Just failure)) >>= respond
        Right identifier -> respond $ responseLBS status303
          [(hLocation, Text.encodeUtf8 ("/issue/" <> identifier <> "?repo=" <> urlComponent selectedId))] ""
    PostIssueAction iid -> withFormOrigin $ do
      result <- issueWebMutation selected csrfToken iid request
      case result of
        Left failure -> withLiveState selected (\_ refs database leases markdown ->
          issuePage repos csrfToken localFingerprint repo database leases refs markdown revisionRef selectedId
            iid (Just failure)) >>= respond
        Right (identifier, returnTo) ->
          let dest = case returnTo of
                Just "/decisions" -> "/decisions?repo=" <> urlComponent selectedId
                _ -> "/issue/" <> identifier <> "?repo=" <> urlComponent selectedId
          in respond $ responseLBS status303 [(hLocation, Text.encodeUtf8 dest)] ""
    PostRepoIndexing -> withFormOrigin $ do
      formRes <- decodeBoundedFormLimit 16384 request
      case formRes of
        Left st -> respond (plain st "Form payload too large.")
        Right fields
          | not (verifyCsrf csrfToken (formField "csrf" fields)) ->
              respond (plain status403 "Out-of-date form token; reload and try again.")
          | otherwise -> do
              currentCfg <- loadConversationConfig
              let checked name = formField name fields == Just "1"
                  nextGlobal = checked "global_enabled"
                  nextRepoOn = checked "repo_enabled"
                  otherDisabled = filter (/= selectedId) (convDisabledRepos currentCfg)
                  nextDisabled = if nextRepoOn then otherDisabled else selectedId : otherDisabled
                  nextCfg = currentCfg
                    { convEnabled = nextGlobal
                    , convAntigravity = checked "src_antigravity"
                    , convCodex = checked "src_codex"
                    , convClaude = checked "src_claude"
                    , convT3 = checked "src_t3"
                    , convDisabledRepos = nextDisabled
                    }
              saveConversationConfig nextCfg
              when (isRepoConversationsEnabled nextCfg selectedId) $
                withLiveState selected (\context _ _ _ _ -> forceTriggerConversationRefresh selected context)
              respond $ responseLBS status303
                [(hLocation, Text.encodeUtf8 ("/repo?repo=" <> urlComponent selectedId <> "&notice=saved"))] ""
    PostRepoReindex -> withFormOrigin $ do
      formRes <- decodeBoundedFormLimit 16384 request
      case formRes of
        Left st -> respond (plain st "Form payload too large.")
        Right fields
          | not (verifyCsrf csrfToken (formField "csrf" fields)) ->
              respond (plain status403 "Out-of-date form token; reload and try again.")
          | otherwise -> do
              clearRepoFileIndex repo
              clearRepoConversationIndex Nothing selectedId
              withLiveState selected (\context _ _ _ _ -> do
                forceTriggerFileIndexRefresh selected context
                forceTriggerConversationRefresh selected context)
              respond $ responseLBS status303
                [(hLocation, Text.encodeUtf8 ("/repo?repo=" <> urlComponent selectedId <> "&notice=reindexing"))] ""
    PostCreateDoc -> withFormOrigin $ do
      result <- createDocumentWebMutation selected csrfToken request
      case result of
        Left failure -> withLiveState selected (\_ refs database leases markdown ->
          newDocumentPage repos csrfToken repo database leases refs markdown revisionRef selectedId (Just failure)) >>= respond
        Right identifier -> respond $ responseLBS status303
          [(hLocation, Text.encodeUtf8 ("/doc/" <> identifier <> "?repo=" <> urlComponent selectedId))] ""
    PostApiDocSave did -> withJsonOrigin $
      saveDocumentApi selected csrfToken did request >>= respond
    PostApiFileSave -> withJsonOrigin $
      saveFileApi selected csrfToken request >>= respond
    PostApiFileUploadImage -> withJsonOrigin $
      uploadFileImageApi selected csrfToken selectedId request >>= respond
    PostApiCreateIssue -> withJsonOrigin $
      createIssueApi selected csrfToken selectedId request >>= respond
    PostApiLinkUnlinked -> withJsonOrigin $
      linkUnlinkedMentionApi selected csrfToken request >>= respond
    PostApiReviewOpen -> withJsonOrigin $
      openMarginReviewApi selected csrfToken request >>= respond
    PostApiReviewReply rid -> withJsonOrigin $
      replyMarginReviewApi selected csrfToken rid request >>= respond
    PostApiReviewResolve rid -> withJsonOrigin $
      resolveMarginReviewApi selected csrfToken rid request >>= respond
    PostApiReviewReopen rid -> withJsonOrigin $
      reopenMarginReviewApi selected csrfToken rid request >>= respond
    PostApiIssueBodySave iid -> withJsonOrigin $
      saveIssueBodyApi selected csrfToken iid request >>= respond
    MethodNotAllowed ->
      respond (plain status405 "Method not allowed.")
    GetNewIssue ->
      withLiveState selected (\_ refs database leases markdown ->
        newIssuePage repos csrfToken repo database leases refs markdown revisionRef selectedId Nothing) >>= respond
    GetNewDoc ->
      withLiveState selected (\_ refs database leases markdown ->
        newDocumentPage repos csrfToken repo database leases refs markdown revisionRef selectedId Nothing) >>= respond
    GetDecisions ->
      withLiveState selected (\_ refs database leases markdown ->
        decisionsPage repos csrfToken repo database leases refs markdown revisionRef selectedId) >>= respond
    GetHealth ->
      withLiveState selected (\_ refs database leases markdown ->
        healthPage repos repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetRepo ->
      withLiveState selected (\context refs database leases markdown ->
        repoPage repos csrfToken repo context refs database leases markdown revisionRef selectedId
          (queryText "notice" request)) >>= respond
    GetDocs ->
      withLiveState selected (\_ refs database leases markdown ->
        documentsPage repos repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetFile ->
      withLiveState selected (\_ refs database leases markdown ->
        repositoryDocumentPage repos csrfToken repo database leases refs markdown revisionRef selectedId
          (queryText "path" request) (queryText "ref" request) (queryText "worktree" request)) >>= respond
    GetApiPreview ->
      withLiveState selected (\_ _ database leases markdown ->
        previewEndpoint repo database leases markdown
          (queryText "kind" request) (queryText "id" request)) >>= respond
    GetApiSearch ->
      withLiveState selected (\_ _ database _ markdown ->
        searchEndpoint repo database markdown (queryText "q" request)) >>= respond
    GetApiReviewsList ->
      withLiveState selected (\_ _ database _ _ ->
        listMarginReviewsApi database (queryText "target_kind" request) (queryText "target_id" request)) >>= respond
    GetApiDocHistory did ->
      withLiveState selected (\context _ _ _ _ ->
        getDocHistoryApi repo context did) >>= respond
    GetApiDoc did ->
      withLiveState selected (\_ _ database _ _ ->
        getDocumentApi database did) >>= respond
    GetApiFileHistory ->
      getFileHistoryApi repo (queryText "path" request) >>= respond
    GetApiFileRevision ->
      getFileRevisionApi repo (queryText "path" request) (queryText "sha" request) >>= respond
    GetApiFileAsset ->
      getFileAssetApi repo (queryText "path" request) >>= respond
    GetApiFile ->
      getFileApi repo (queryText "path" request) >>= respond
    GetApiIssueHistory iid ->
      withLiveState selected (\context _ _ _ _ ->
        getIssueHistoryApi repo context iid) >>= respond
    GetApiIssue iid ->
      withLiveState selected (\_ _ database _ _ ->
        getIssueApi database iid) >>= respond
    GetConversation convPath ->
      withLiveState selected (\_ refs database leases markdown ->
        conversationPage repos repo database leases refs markdown revisionRef selectedId
          convPath
          (queryText "target_type" request)
          (queryText "target_id" request)
          (queryText "launched" request)
          (queryText "all" request == Just "1")) >>= respond
    GetDashboard ->
      withLiveState selected (\_ refs database leases markdown ->
        dashboard repos repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetIssue iid ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerFileIndexRefresh selected context
        triggerConversationRefresh selected context
        issuePage repos csrfToken localFingerprint repo database leases refs markdown revisionRef selectedId
          iid Nothing) >>= respond
    GetDoc did ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerFileIndexRefresh selected context
        triggerConversationRefresh selected context
        documentPage repos csrfToken repo database leases refs markdown revisionRef selectedId did) >>= respond
    GetCommit sha ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerFileIndexRefresh selected context
        triggerConversationRefresh selected context
        commitPage repos repo database leases refs markdown revisionRef selectedId sha) >>= respond
    NotFound ->
      withLiveState selected (\_ refs database leases markdown ->
        notFoundPage repos repo database leases refs markdown revisionRef selectedId) >>= respond
 where
  repo = watchedRepository selected
  selectedId = watchedId selected
  localFingerprint = publicIdentityFingerprint (identityPublic (watchedIdentity selected))
  withFormOrigin action =
    if not (validOrigin request)
      then respond (plain status403 "Invalid form origin.")
      else action
  withJsonOrigin action =
    if not (validOrigin request)
      then respond (jsonResponse status403 (object ["error" .= ("Invalid request origin." :: Text)]))
      else action

parseWebTags :: Text -> [Text]
parseWebTags raw =
  nub (filter (not . Text.null) (map (Text.toLower . Text.strip) (Text.split (\c -> c == ',' || isSpace c) raw)))

createIssueWebMutation :: WatchedRepo -> Text -> Request ->
  IO (Either (Status, FormFailure) Text)
createIssueWebMutation selected csrfToken request = do
  formRes <- decodeBoundedFormLimit 65536 request
  case formRes of
    Left st -> pure (Left (st, FormFailure
      { failureAction = "create"
      , failureActionId = ""
      , failureBody = ""
      , failureTitle = Nothing
      , failureStatus = Nothing
      , failureTags = Nothing
      , failureDependsOn = Nothing
      , failureMessage = "Issue submissions are limited to 64 KiB."
      }))
    Right fields -> do
      let issueTitle = Text.strip (fromMaybe "" (formField "title" fields))
          issueBody = Text.strip (fromMaybe "" (formField "body" fields))
          rawStatus = Text.strip (fromMaybe "ready" (formField "status" fields))
          rawTags = Text.strip (fromMaybe "" (formField "tags" fields))
          rawDependsOn = Text.strip (fromMaybe "" (formField "depends_on" fields))
          suppliedCsrf = formField "csrf" fields
          failure status message = pure (Left (status, FormFailure
            { failureAction = "create"
            , failureActionId = ""
            , failureBody = issueBody
            , failureTitle = Just issueTitle
            , failureStatus = Just rawStatus
            , failureTags = Just rawTags
            , failureDependsOn = Just rawDependsOn
            , failureMessage = message
            }))
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 "This form was out of date. Your text is kept below; submit it again."
        else do
          let mDep = if Text.null rawDependsOn then Nothing else Just rawDependsOn
          applied <- tryDomain (cmdCreateIssue webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing issueTitle issueBody rawStatus (parseWebTags rawTags) mDep False)
          case applied of
            Left (st, errMsg) -> failure st errMsg
            Right (identifier, _) -> pure (Right identifier)

createDocumentWebMutation :: WatchedRepo -> Text -> Request ->
  IO (Either (Status, DocFormFailure) Text)
createDocumentWebMutation selected csrfToken request = do
  formRes <- decodeBoundedFormLimit (2 * 1024 * 1024) request
  case formRes of
    Left st -> pure (Left (st, DocFormFailure
      { docFailurePath = ""
      , docFailureTitle = ""
      , docFailureTags = ""
      , docFailureContent = ""
      , docFailureMessage = "Document submissions are limited to 2 MiB."
      }))
    Right fields -> do
      let rawPath = Text.strip (fromMaybe "" (formField "path" fields))
          rawTitle = Text.strip (fromMaybe "" (formField "title" fields))
          rawTags = Text.strip (fromMaybe "" (formField "tags" fields))
          rawContent = fromMaybe "" (formField "content" fields)
          suppliedCsrf = formField "csrf" fields
          failure status message = pure (Left (status, DocFormFailure
            { docFailurePath = rawPath
            , docFailureTitle = rawTitle
            , docFailureTags = rawTags
            , docFailureContent = rawContent
            , docFailureMessage = message
            }))
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 "This form was out of date. Your text is kept below; submit it again."
        else do
          let titleVal = if Text.null rawTitle then Nothing else Just rawTitle
          applied <- tryDomain (cmdCreateDoc webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing rawPath titleVal rawContent (parseWebTags rawTags))
          case applied of
            Left (st, errMsg) -> failure st errMsg
            Right identifier -> pure (Right identifier)

getDocumentApi :: Database -> Text -> IO Response
getDocumentApi database identifier = do
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,revision,updated_at FROM documents WHERE id=?"
    [SqlText identifier]
  pure $ case rows of
    [[SqlText docId, SqlText path, SqlText title, SqlText content, SqlText rev, SqlText updated]] ->
      jsonResponse status200 $ object
        [ "id" .= docId
        , "path" .= path
        , "title" .= title
        , "content" .= content
        , "revision" .= rev
        , "updated_at" .= updated
        ]
    _ -> jsonResponse status404 (object ["error" .= ("Document not found." :: Text)])

saveDocumentApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
saveDocumentApi selected csrfToken identifier request = do
  decoded <- decodeBoundedJsonLimit (2 * 1024 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right DocSaveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 docSaveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdSaveDoc webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) identifier docSaveBaseRevision docSaveContent)
          pure $ case applied of
            Right (DocSaved newRev newUpdated) ->
              jsonResponse status200 (object
                [ "ok" .= True
                , "revision" .= newRev
                , "updated_at" .= newUpdated
                ])
            Right (DocSaveConflict currentRevision currentContent currentUpdated) ->
              jsonResponse status409 (object
                [ "conflict" .= True
                , "current_revision" .= currentRevision
                , "current_content" .= currentContent
                , "updated_at" .= currentUpdated
                ])
            Left (st, errMsg) ->
              jsonResponse st (object ["error" .= errMsg])

getFileApi :: Repository -> Maybe Text -> IO Response
getFileApi repo requestedPath = case requestedPath >>= normalizePortablePath of
  Nothing -> pure (jsonResponse status400 (object ["error" .= ("Missing or invalid file path." :: Text)]))
  Just path -> do
    allowed <- safeRepositoryMarkdownPath repo path
    if not allowed
      then pure (jsonResponse status404 (object ["error" .= ("Repository Markdown file not found or not editable." :: Text)]))
      else do
        result <- readRepositoryMarkdown repo path
        case result of
          Left err -> pure (jsonResponse status422 (object ["error" .= err]))
          Right content -> do
            digest <- encodeBase64Url <$> sha256 (Text.encodeUtf8 content)
            pure (jsonResponse status200 (object
              [ "path" .= path
              , "content" .= content
              , "sha256" .= digest
              , "editable" .= True
              ]))

saveFileApi :: WatchedRepo -> Text -> Request -> IO Response
saveFileApi selected csrfToken request = do
  decoded <- decodeBoundedJsonLimit (2 * 1024 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right FileSaveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 fileSaveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> case normalizePortablePath fileSavePath of
          Nothing -> pure (jsonResponse status400 (object ["error" .= ("Invalid repository file path." :: Text)]))
          Just path -> do
            let repo = watchedRepository selected
            allowed <- safeRepositoryMarkdownPath repo path
            if not allowed
              then pure (jsonResponse status403 (object ["error" .= ("Only existing safe repository Markdown files can be edited." :: Text)]))
              else do
                let target = repositoryRoot repo </> Text.unpack path
                    nextBytes = Text.encodeUtf8 fileSaveContent
                if BS.length nextBytes > 2 * 1024 * 1024
                  then pure (jsonResponse status413 (object ["error" .= ("Markdown files larger than 2 MiB cannot be saved from the browser." :: Text)]))
                  else withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Exclusive $ \_ -> do
                    stillAllowed <- safeRepositoryMarkdownPath repo path
                    if not stillAllowed
                      then pure (jsonResponse status403 (object ["error" .= ("File is no longer a safe repository Markdown path." :: Text)]))
                      else do
                        diskResult <- try (BS.readFile target) :: IO (Either IOException BS.ByteString)
                        case diskResult of
                          Left _ -> pure (jsonResponse status404 (object ["error" .= ("File no longer exists on disk." :: Text)]))
                          Right currentBytes -> do
                            currentDigest <- encodeBase64Url <$> sha256 currentBytes
                            if currentDigest /= fileSaveBaseSha256
                              then pure (jsonResponse status409 (object
                                [ "conflict" .= True
                                , "current_sha256" .= currentDigest
                                , "current_content" .= either (const ("" :: Text)) id (Text.decodeUtf8' currentBytes)
                                ]))
                              else do
                                suffix <- encodeBase64Url <$> randomBytes 12
                                let tmpPath = takeDirectory target </> (".gremlin-edit-" <> Text.unpack suffix <> ".tmp")
                                written <- try (BS.writeFile tmpPath nextBytes >> renameFile tmpPath target) :: IO (Either IOException ())
                                case written of
                                  Left problem -> do
                                    void (try (removeFile tmpPath) :: IO (Either IOException ()))
                                    pure (jsonResponse status500 (object
                                      [ "error" .= Text.pack (show problem) ]))
                                  Right () -> do
                                    nextDigest <- encodeBase64Url <$> sha256 nextBytes
                                    pure (jsonResponse status200 (object
                                      [ "ok" .= True
                                      , "path" .= path
                                      , "sha256" .= nextDigest
                                      ]))

getIssueApi :: Database -> Text -> IO Response
getIssueApi database identifier = do
  rows <- query database
    "SELECT id,title,body,revision,status,archived_at,removed_at,updated_at FROM issues WHERE id=?"
    [SqlText identifier]
  pure $ case rows of
    [[SqlText issueId, SqlText title, SqlText body, SqlText rev, SqlText status, archivedAt, removedAt, SqlText updated]] ->
      jsonResponse status200 $ object
        [ "id" .= issueId
        , "title" .= title
        , "body" .= body
        , "revision" .= rev
        , "status" .= status
        , "archived" .= (archivedAt /= SqlNull)
        , "removed" .= (removedAt /= SqlNull)
        , "updated_at" .= updated
        ]
    _ -> jsonResponse status404 (object ["error" .= ("Issue not found." :: Text)])

saveIssueBodyApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
saveIssueBodyApi selected csrfToken identifier request = do
  decoded <- decodeBoundedJsonLimit (256 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right IssueBodySaveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 issueBodySaveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdSaveIssueBody webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) identifier issueBodySaveBaseRevision issueBodySaveTitle issueBodySaveBody)
          pure $ case applied of
            Right (IssueBodySaved newTitle newRev newUpdated) ->
              jsonResponse status200 (object
                [ "ok" .= True
                , "title" .= newTitle
                , "revision" .= newRev
                , "updated_at" .= newUpdated
                ])
            Right (IssueBodyConflict currentTitle currentBody currentRevision currentUpdated) ->
              jsonResponse status409 (object
                [ "conflict" .= True
                , "current_revision" .= currentRevision
                , "current_title" .= currentTitle
                , "current_body" .= currentBody
                , "updated_at" .= currentUpdated
                ])
            Left (st, errMsg) ->
              jsonResponse st (object ["error" .= errMsg])

linkUnlinkedMentionApi :: WatchedRepo -> Text -> Request -> IO Response
linkUnlinkedMentionApi selected csrfToken request = do
  decoded <- decodeBoundedJsonLimit (64 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right UnlinkedLinkRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 unlinkedLinkCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | not (isSafeUnlinkedTargetRef unlinkedLinkTargetRef) ->
          pure (jsonResponse status400 (object ["error" .= ("Invalid link destination." :: Text)]))
      | Text.length (Text.strip unlinkedLinkMatchTerm) < 3 ->
          pure (jsonResponse status400 (object ["error" .= ("Match term is too short to link." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdLinkUnlinkedMention webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) unlinkedLinkSourceKind unlinkedLinkSourceId
            (replaceFirstUnlinkedTerm unlinkedLinkMatchTerm unlinkedLinkTargetRef))
          pure $ case applied of
            Right () -> jsonResponse status200 (object ["ok" .= True, "linked" .= True])
            Left (st, errMsg) -> jsonResponse st (object ["error" .= errMsg])

isSafeUnlinkedTargetRef :: Text -> Bool
isSafeUnlinkedTargetRef raw =
  let ref = Text.strip raw
  in not (Text.null ref)
     && not (Text.any (\c -> c == '\n' || c == '\r' || c == ')' || c == ']' || c == '<' || c == '>') ref)
     && ( "gremlin:/" `Text.isPrefixOf` ref
          || "/issue/" `Text.isPrefixOf` ref
          || "/doc/" `Text.isPrefixOf` ref
          || (isJust (normalizePortablePath ref) && isRepoMarkdownPath ref)
        )

loadMarginReviewsJson :: Database -> ReviewTargetKind -> Text -> IO [Value]
loadMarginReviewsJson database targetKind targetId =
  map marginReviewToJson <$> loadMarginReviews database (Just (targetKind, targetId)) Nothing True

listMarginReviewsApi :: Database -> Maybe Text -> Maybe Text -> IO Response
listMarginReviewsApi database maybeKind maybeId = do
  cfg <- loadRepoConfig database
  if not (configReviewsEnabled cfg)
    then pure (jsonResponse status403 (object
      [ "error" .= ("Margin reviews are disabled for this repository." :: Text)
      , "enabled" .= False
      ]))
    else case (maybeKind >>= parseReviewTargetKind, maybeId) of
      (Just tkind, Just tid) | not (Text.null tid) -> do
        items <- loadMarginReviewsJson database tkind tid
        pure (jsonResponse status200 (object ["enabled" .= True, "reviews" .= items]))
      _ -> pure (jsonResponse status400 (object ["error" .= ("Expected target_kind (doc|issue|file) and target_id." :: Text)]))

openMarginReviewApi :: WatchedRepo -> Text -> Request -> IO Response
openMarginReviewApi selected csrfToken request = do
  decoded <- decodeBoundedJsonLimit (128 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewOpenRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewOpenCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> case parseReviewTargetKind reviewOpenTargetKind of
          Nothing ->
            pure (jsonResponse status400 (object ["error" .= ("target_kind must be doc, issue, or file." :: Text)]))
          Just tkind -> do
            let cleanQuote = Text.take 600 reviewOpenQuote
                cleanPrefix = Text.takeEnd 120 (fromMaybe "" reviewOpenPrefix)
                cleanSuffix = Text.take 120 (fromMaybe "" reviewOpenSuffix)
            applied <- tryDomain (cmdOpenReview webLockTimeoutSeconds (watchedRepository selected)
              (watchedIdentity selected) Nothing (ReviewTargetExplicit tkind reviewOpenTargetId)
              cleanQuote cleanPrefix cleanSuffix reviewOpenBody)
            case applied of
              Right (rid, resolvedKind, resolvedId) -> do
                items <- withLiveState selected $ \_ _ database _ _ ->
                  loadMarginReviewsJson database resolvedKind resolvedId
                pure (jsonResponse status200 (object
                  [ "ok" .= True
                  , "id" .= rid
                  , "short_id" .= Text.take 8 rid
                  , "reviews" .= items
                  ]))
              Left (st, errMsg) ->
                pure (jsonResponse st (object ["error" .= errMsg]))

replyMarginReviewApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
replyMarginReviewApi selected csrfToken reviewId request = do
  decoded <- decodeBoundedJsonLimit (64 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewReplyRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewReplyCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdReplyReview webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing reviewId reviewReplyBody)
          case applied of
            Right (replyId, _, tkind, tid) -> do
              items <- withLiveState selected $ \_ _ database _ _ ->
                loadMarginReviewsJson database tkind tid
              pure (jsonResponse status200 (object ["ok" .= True, "id" .= replyId, "reviews" .= items]))
            Left (st, errMsg) ->
              pure (jsonResponse st (object ["error" .= errMsg]))

resolveMarginReviewApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
resolveMarginReviewApi selected csrfToken reviewId request = do
  decoded <- decodeBoundedJsonLimit (32 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewResolveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewResolveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdResolveReview webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing reviewId reviewResolveNote)
          case applied of
            Right (_, tkind, tid) -> do
              items <- withLiveState selected $ \_ _ database _ _ ->
                loadMarginReviewsJson database tkind tid
              pure (jsonResponse status200 (object ["ok" .= True, "status" .= ("resolved" :: Text), "reviews" .= items]))
            Left (st, errMsg) ->
              pure (jsonResponse st (object ["error" .= errMsg]))

reopenMarginReviewApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
reopenMarginReviewApi selected csrfToken reviewId request = do
  decoded <- decodeBoundedJsonLimit (16 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewReopenRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewReopenCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdReopenReview webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing reviewId)
          case applied of
            Right (_, tkind, tid) -> do
              items <- withLiveState selected $ \_ _ database _ _ ->
                loadMarginReviewsJson database tkind tid
              pure (jsonResponse status200 (object ["ok" .= True, "status" .= ("open" :: Text), "reviews" .= items]))
            Left (st, errMsg) ->
              pure (jsonResponse st (object ["error" .= errMsg]))

createIssueApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
createIssueApi selected csrfToken repositoryId request = do
  decoded <- decodeBoundedJsonLimit (128 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right IssueCreateApiRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 issueCreateCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          let issueTitle = Text.strip issueCreateTitle
              issueBody = Text.strip issueCreateBody
              rawStatus = Text.strip (fromMaybe "backlog" issueCreateStatus)
              tags = parseWebTags (fromMaybe "" issueCreateTags)
          applied <- tryDomain (cmdCreateIssue webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing issueTitle issueBody rawStatus tags Nothing False)
          pure $ case applied of
            Left (st, errMsg) ->
              jsonResponse st (object ["error" .= errMsg])
            Right (identifier, _) ->
              jsonResponse status200 (object
                [ "ok" .= True
                , "id" .= identifier
                , "short_id" .= Text.take 8 identifier
                , "title" .= issueTitle
                , "status" .= rawStatus
                , "href" .= ("/issue/" <> identifier <> "?repo=" <> urlComponent repositoryId)
                ])

getDocHistoryApi :: Repository -> TrustContext -> Text -> IO Response
getDocHistoryApi repo context identifier = do
  eventsResult <- tryDomain (loadVerifiedEvents repo context)
  case eventsResult of
    Left (_, errMsg) ->
      pure (jsonResponse status500 (object ["error" .= errMsg]))
    Right events -> do
      let revisions = reverse $ concatMap extractDocEvent events
      pure (jsonResponse status200 (object
        [ "kind" .= ("doc" :: Text)
        , "id" .= identifier
        , "revisions" .= revisions
        ]))
 where
  extractDocEvent ev = fromMaybe [] $ AesonTypes.parseMaybe (withObject "doc event" $ \obj -> do
    op <- obj .: "operation" :: AesonTypes.Parser Text
    evId <- obj .: "id" :: AesonTypes.Parser Text
    if evId /= identifier || op `notElem` ["doc.add", "doc.edit"]
      then pure []
      else do
        content <- obj .: "content" :: AesonTypes.Parser Text
        ts <- obj .:? "updated_at" :: AesonTypes.Parser (Maybe Text)
        agent <- obj .:? "agent_id" :: AesonTypes.Parser (Maybe Text)
        origin <- obj .:? "origin" :: AesonTypes.Parser (Maybe Text)
        let actorLabel = case agent of
              Just a | not (Text.null a) -> a
              _ -> case origin of
                Just "user" -> "user"
                _ -> Text.take 12 (dataEventActor ev)
        pure [object
          [ "revision" .= dataEventId ev
          , "short_id" .= Text.take 8 (dataEventId ev)
          , "operation" .= op
          , "timestamp" .= fromMaybe "" ts
          , "actor" .= actorLabel
          , "agent_id" .= agent
          , "content" .= content
          ]]) (dataEventPayload ev)

getIssueHistoryApi :: Repository -> TrustContext -> Text -> IO Response
getIssueHistoryApi repo context identifier = do
  eventsResult <- tryDomain (loadVerifiedEvents repo context)
  case eventsResult of
    Left (_, errMsg) ->
      pure (jsonResponse status500 (object ["error" .= errMsg]))
    Right events -> do
      let revisions = reverse $ concatMap extractIssueEvent events
      pure (jsonResponse status200 (object
        [ "kind" .= ("issue" :: Text)
        , "id" .= identifier
        , "revisions" .= revisions
        ]))
 where
  extractIssueEvent ev = fromMaybe [] $ AesonTypes.parseMaybe (withObject "issue event" $ \obj -> do
    op <- obj .: "operation" :: AesonTypes.Parser Text
    evId <- obj .: "id" :: AesonTypes.Parser Text
    if evId /= identifier || op `notElem` ["issue.add", "issue.edit"]
      then pure []
      else do
        body <- obj .:? "body" :: AesonTypes.Parser (Maybe Text)
        title <- obj .:? "title" :: AesonTypes.Parser (Maybe Text)
        ts1 <- obj .:? "updated_at" :: AesonTypes.Parser (Maybe Text)
        ts2 <- obj .:? "created_at" :: AesonTypes.Parser (Maybe Text)
        agent <- obj .:? "agent_id" :: AesonTypes.Parser (Maybe Text)
        origin <- obj .:? "origin" :: AesonTypes.Parser (Maybe Text)
        let actorLabel = case agent of
              Just a | not (Text.null a) -> a
              _ -> case origin of
                Just "user" -> "user"
                _ -> Text.take 12 (dataEventActor ev)
        case body of
          Nothing -> pure []
          Just content -> pure [object
            [ "revision" .= dataEventId ev
            , "short_id" .= Text.take 8 (dataEventId ev)
            , "operation" .= op
            , "timestamp" .= fromMaybe "" (ts1 <|> ts2)
            , "actor" .= actorLabel
            , "agent_id" .= agent
            , "title" .= title
            , "content" .= content
            ]]) (dataEventPayload ev)

getFileHistoryApi :: Repository -> Maybe Text -> IO Response
getFileHistoryApi repo requestedPath = case requestedPath >>= normalizePortablePath of
  Nothing -> pure (jsonResponse status400 (object ["error" .= ("Missing or invalid file path." :: Text)]))
  Just path
    | not (isRepoMarkdownPath path) ->
        pure (jsonResponse status400 (object ["error" .= ("Only repository Markdown files support revision history." :: Text)]))
    | otherwise -> do
        logRes <- tryGitOrIO (gitText repo ["log", "-n", "30", "--format=%H\x1f%aI\x1f%an\x1f%s", "--", Text.unpack path])
        let revisions = case logRes of
              Left _ -> []
              Right out -> concatMap parseLogLine (Text.lines out)
        pure (jsonResponse status200 (object
          [ "kind" .= ("file" :: Text)
          , "path" .= path
          , "revisions" .= revisions
          ]))
 where
  parseLogLine line = case Text.splitOn "\x1f" line of
    [sha, isoDate, author, subject] | not (Text.null sha) ->
      [object
        [ "revision" .= sha
        , "short_id" .= Text.take 8 sha
        , "operation" .= ("git.commit" :: Text)
        , "timestamp" .= isoDate
        , "actor" .= author
        , "summary" .= subject
        ]]
    _ -> []

getFileRevisionApi :: Repository -> Maybe Text -> Maybe Text -> IO Response
getFileRevisionApi repo requestedPath requestedSha =
  case (requestedPath >>= normalizePortablePath, Text.strip <$> requestedSha) of
    (Just path, Just sha)
      | isRepoMarkdownPath path
      , Text.length sha >= 7 && Text.length sha <= 40 && Text.all isLowerHexChar sha -> do
          res <- readGitMarkdownBlob repo sha path
          case res of
            Right content -> pure (jsonResponse status200 (object
              [ "path" .= path
              , "revision" .= sha
              , "content" .= content
              ]))
            Left err -> pure (jsonResponse status404 (object ["error" .= err]))
    _ -> pure (jsonResponse status400 (object ["error" .= ("Invalid file path or commit SHA." :: Text)]))

imageExtensionMime :: Text -> Maybe BS.ByteString
imageExtensionMime ext = case Text.toLower ext of
  ".png" -> Just "image/png"
  ".jpg" -> Just "image/jpeg"
  ".jpeg" -> Just "image/jpeg"
  ".gif" -> Just "image/gif"
  ".webp" -> Just "image/webp"
  ".avif" -> Just "image/avif"
  _ -> Nothing

validRepositoryImagePath :: Text -> Bool
validRepositoryImagePath path =
  let parts = Text.splitOn "/" path
      ext = Text.pack (takeExtension (Text.unpack path))
  in not (Text.null path) && not (isAbsolute (Text.unpack path)) &&
    all (\part -> not (Text.null part) && part /= "." && part /= "..") parts &&
    ".git" `notElem` parts && ".gremlin" `notElem` parts &&
    isJust (imageExtensionMime ext)

safeRepositoryImagePath :: Repository -> Text -> IO Bool
safeRepositoryImagePath repo path
  | not (validRepositoryImagePath path) = pure False
  | otherwise = do
      let rootDir = repositoryRoot repo
          candidate = rootDir </> Text.unpack path
      exists <- doesFileExist candidate
      if not exists then pure False else do
        let components = drop 1 (scanl (</>) rootDir (map Text.unpack (Text.splitOn "/" path)))
        symbolic <- or <$> mapM pathIsSymbolicLink components
        root <- canonicalizePath rootDir
        resolved <- canonicalizePath candidate
        let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
            parts = Text.splitOn "/" relative
        pure (not symbolic && not (isAbsolute (Text.unpack relative)) &&
          not (".." `elem` parts) && ".git" `notElem` parts && ".gremlin" `notElem` parts)

getFileAssetApi :: Repository -> Maybe Text -> IO Response
getFileAssetApi repo requestedPath = case requestedPath >>= normalizePortablePath of
  Nothing -> pure (plain status400 "Invalid asset path.")
  Just path -> do
    allowed <- safeRepositoryImagePath repo path
    if not allowed
      then pure (plain status404 "Image asset not found.")
      else case imageExtensionMime (Text.pack (takeExtension (Text.unpack path))) of
        Nothing -> pure (plain status404 "Unsupported image asset.")
        Just mime -> do
          let target = repositoryRoot repo </> Text.unpack path
          readRes <- try (withBinaryFile target ReadMode $ \handle -> do
            size <- hFileSize handle
            if size > 10 * 1024 * 1024
              then pure (Left ("Image exceeds 10 MiB limit." :: Text))
              else Right <$> BS.hGet handle (fromIntegral size)) :: IO (Either IOException (Either Text BS.ByteString))
          pure $ case readRes of
            Left _ -> plain status404 "Image asset could not be read."
            Right (Left msg) -> plain status400 (Text.encodeUtf8 msg)
            Right (Right bytes) -> responseBuilder status200
              [ (hContentType, mime)
              , (hCacheControl, "private, max-age=300")
              , ("X-Content-Type-Options", "nosniff")
              ] (BSBuilder.byteString bytes)

sniffImageExtension :: BS.ByteString -> Maybe Text
sniffImageExtension bytes
  | BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a] `BS.isPrefixOf` bytes = Just ".png"
  | BS.pack [0xff, 0xd8, 0xff] `BS.isPrefixOf` bytes = Just ".jpg"
  | "GIF87a" `BS.isPrefixOf` bytes || "GIF89a" `BS.isPrefixOf` bytes = Just ".gif"
  | BS.length bytes >= 12 && "RIFF" `BS.isPrefixOf` bytes && BS.take 4 (BS.drop 8 bytes) == "WEBP" = Just ".webp"
  | otherwise = Nothing

computeRelativePortablePath :: Text -> Text -> Text
computeRelativePortablePath fromDocPath toRepoPath =
  let fromParts = case reverse (Text.splitOn "/" fromDocPath) of
        [] -> []
        (_ : revDir) -> reverse revDir
      toParts = Text.splitOn "/" toRepoPath
      stripShared (x : xs) (y : ys) | x == y = stripShared xs ys
      stripShared xs ys = (xs, ys)
      (remFrom, remTo) = stripShared fromParts toParts
      ups = replicate (length remFrom) ".."
  in Text.intercalate "/" (ups <> remTo)

uploadFileImageApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
uploadFileImageApi selected csrfToken repositoryId request = do
  decoded <- decodeBoundedJsonLimit (7 * 1024 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ImageUploadRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 imageUploadCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> case normalizePortablePath imageUploadDocPath of
          Nothing -> pure (jsonResponse status400 (object ["error" .= ("Invalid target document path." :: Text)]))
          Just docPath -> do
            let repo = watchedRepository selected
            allowedDoc <- safeRepositoryMarkdownPath repo docPath
            if not allowedDoc
              then pure (jsonResponse status403 (object ["error" .= ("Image uploads are only supported for writable repository Markdown files." :: Text)]))
              else do
                let rawB64 = case Text.breakOn ";base64," imageUploadDataBase64 of
                      (_, rest) | not (Text.null rest) -> Text.drop 8 rest
                      _ -> imageUploadDataBase64
                    cleanedB64 = Text.filter (not . isSpace) rawB64
                case Base64.decode (Text.encodeUtf8 cleanedB64) of
                  Left _ -> pure (jsonResponse status400 (object ["error" .= ("Invalid Base64 image payload." :: Text)]))
                  Right rawBytes
                    | BS.length rawBytes > 5 * 1024 * 1024 ->
                        pure (jsonResponse status413 (object ["error" .= ("Images are limited to 5 MiB." :: Text)]))
                    | otherwise -> case sniffImageExtension rawBytes of
                        Nothing ->
                          pure (jsonResponse status422 (object ["error" .= ("Unsupported image format; use PNG, JPEG, GIF, or WebP." :: Text)]))
                        Just ext -> withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Exclusive $ \_ -> do
                          ensureSafeSubdirectory (repositoryRoot repo) ["assets", "images"] >>= \case
                            Left dirErr -> pure (jsonResponse status403 (object ["error" .= dirErr]))
                            Right imagesDir -> do
                              randId <- Text.take 8 <$> newEntityId
                              let rawName = fromMaybe "image" imageUploadFilename
                                  baseName = Text.pack (takeFileName (Text.unpack rawName))
                                  stemRaw = fst (Text.breakOnEnd "." baseName)
                                  stemNoDot = if Text.null stemRaw then baseName else Text.dropEnd 1 stemRaw
                                  cleanStem = Text.take 32 (Text.filter (\c -> isAlphaNum c || c == '-' || c == '_') stemNoDot)
                                  finalStem = if Text.null cleanStem then "image" else cleanStem
                                  fileName = finalStem <> "-" <> randId <> ext
                                  repoRelPath = "assets/images/" <> fileName
                                  target = imagesDir </> Text.unpack fileName
                                  tmpPath = imagesDir </> (".gremlin-img-" <> Text.unpack randId <> ".tmp")
                              written <- try (BS.writeFile tmpPath rawBytes >> renameFile tmpPath target) :: IO (Either IOException ())
                              case written of
                                Left problem -> do
                                  void (try (removeFile tmpPath) :: IO (Either IOException ()))
                                  pure (jsonResponse status500 (object
                                    [ "error" .= Text.pack (show problem) ]))
                                Right () -> do
                                  let relMdPath = computeRelativePortablePath docPath repoRelPath
                                      previewUrl = "/api/file/asset?path=" <> urlComponent repoRelPath <> "&repo=" <> urlComponent repositoryId
                                  pure (jsonResponse status200 (object
                                    [ "ok" .= True
                                    , "repo_path" .= repoRelPath
                                    , "relative_path" .= relMdPath
                                    , "preview_url" .= previewUrl
                                    ]))

safeJsonForScriptTag :: Value -> Text
safeJsonForScriptTag value =
  Text.replace "\x2029" "\\u2029"
    . Text.replace "\x2028" "\\u2028"
    . Text.replace "&" "\\u0026"
    . Text.replace ">" "\\u003e"
    . Text.replace "<" "\\u003c"
    . Text.decodeUtf8
    . LBS.toStrict
    $ encode value

editorRefsJson :: Text -> Workspace -> Value
editorRefsJson repositoryId workspace =
  let repoQuery = "?repo=" <> urlComponent repositoryId
      issueEntries = take 500 $ concat
        [ let href = "/issue/" <> iid <> repoQuery
              status = maybe "" healthIssueStatus (Map.lookup iid (healthGraphIssues (workspaceHealthGraph workspace)))
              val = object ["title" .= title, "status" .= status, "href" .= href]
          in (Key.fromText (Text.toLower iid), val) :
             [ (Key.fromText prefix, val)
             | let prefix = Text.toLower (Text.take 8 iid)
             , Just (IssueRef targetId _) <- [Map.lookup prefix (workspaceRefPrefixes workspace)]
             , targetId == iid
             ]
        | (iid, title) <- Map.toList (workspaceIssueTitles workspace)
        ]
      docPathEntries = take 500
        [ ( Key.fromText docPath
          , object ["title" .= docTitle, "href" .= ("/doc/" <> docId <> repoQuery)]
          )
        | (docPath, (docId, docTitle)) <- Map.toList (workspaceDocPaths workspace)
        ]
      docIdEntries = take 500 $ concat
        [ let href = "/doc/" <> docId <> repoQuery
              val = object ["title" .= docTitle, "href" .= href]
          in (Key.fromText (Text.toLower docId), val) :
             [ (Key.fromText prefix, val)
             | let prefix = Text.toLower (Text.take 8 docId)
             , Just (DocRef targetId _ _) <- [Map.lookup prefix (workspaceRefPrefixes workspace)]
             , targetId == docId
             ]
        | (_, (docId, docTitle)) <- Map.toList (workspaceDocPaths workspace)
        ]
      fileBaseCounts = Map.fromListWith (+)
        [(lastPathPart path, (1 :: Int)) | path <- workspaceRepositoryMarkdown workspace]
      fileEntries = take 500 $ concat
        [ let href = "/file?path=" <> urlComponent path <> "&repo=" <> urlComponent repositoryId
              base = lastPathPart path
              val = object ["title" .= base, "path" .= path, "href" .= href]
          in (Key.fromText path, val) :
             [ (Key.fromText base, val)
             | base /= path
             , Map.findWithDefault 0 base fileBaseCounts == 1
             ]
        | path <- workspaceRepositoryMarkdown workspace
        ]
  in object
      [ "issues" .= object issueEntries
      , "docPaths" .= object docPathEntries
      , "docIds" .= object docIdEntries
      , "files" .= object fileEntries
      ]

editorBootstrapScript :: Value -> Text
editorBootstrapScript cfg =
  "<script type='application/json' class='editor-bootstrap'>" <> safeJsonForScriptTag cfg <> "</script>"

-- Extracts outbound links/mentions inside Markdown prose (issues, docs, repo .md)
-- and merges them with explicit relations & backlinks for the Local Graph widget.
localGraphJson :: Text -> (Text, Text, Text) -> [(Text, Text, Text, Text, Text, Text)] -> Value
localGraphJson repositoryId (centerKind, centerId, centerTitle) extraEdges =
  let repoQuery = "?repo=" <> urlComponent repositoryId
      dedup [] _ = []
      dedup ((nid, val) : rest) seen
        | nid == centerId || Set.member nid seen = dedup rest seen
        | otherwise = val : dedup rest (Set.insert nid seen)
      neighborVals = take 14 $ dedup
        [ ( nid
          , object
              [ "id" .= nid
              , "kind" .= nkind
              , "label" .= nlabel
              , "title" .= ntitle
              , "relation" .= nrel
              , "relationLabel" .= nrelLabel
              , "href" .= (nhref <> (if "?" `Text.isInfixOf` nhref then "&repo=" <> urlComponent repositoryId else repoQuery))
              ]
          )
        | (nid, nkind, nlabel, ntitle, nrel, nrelLabel, nhref) <- map expandEdge extraEdges
        ] Set.empty
  in object
      [ "center" .= object ["id" .= centerId, "kind" .= centerKind, "title" .= centerTitle]
      , "neighbors" .= neighborVals
      ]
 where
  expandEdge (nid, nkind, nlabel, ntitle, nrel, nrelLabel) =
    let href = case nkind of
          "issue" -> "/issue/" <> urlComponent nid
          "doc" -> "/doc/" <> urlComponent nid
          "file" -> "/file?path=" <> urlComponent nid
          _ -> "/"
    in (nid, nkind, nlabel, ntitle, nrel, nrelLabel, href)

bodyOutboundGraphEdges :: Workspace -> Text -> [(Text, Text, Text, Text, Text, Text)]
bodyOutboundGraphEdges workspace content =
  let lowerContent = Text.toLower content
      docHits =
        [ (docId, "doc", lastPathPart docPath, docTitle, "mention", "links to")
        | (docPath, (docId, docTitle)) <- Map.toList (workspaceDocPaths workspace)
        , docPath `Text.isInfixOf` content || Text.take 8 (Text.toLower docId) `Text.isInfixOf` lowerContent
        ]
      issueHits =
        [ (iid, "issue", Text.take 8 iid, title, "mention", "mentions")
        | (iid, title) <- Map.toList (workspaceIssueTitles workspace)
        , Text.length iid >= 8
        , Text.take 8 (Text.toLower iid) `Text.isInfixOf` lowerContent
        ]
      fileHits =
        [ (path, "file", lastPathPart path, path, "mention", "references")
        | path <- workspaceRepositoryMarkdown workspace
        , path `Text.isInfixOf` content
        ]
  in take 16 (docHits <> issueHits <> fileHits)

backlinkGraphEdges :: [BacklinkItem] -> [FileMention] -> [(Text, Text, Text, Text, Text, Text)]
backlinkGraphEdges items fileMentions =
  [ case item of
      IssueBacklink iid title _ _ _ _ _ -> (iid, "issue", Text.take 8 iid, title, "backlink", "mentioned in")
      DocBacklink did path title _ _ _ -> (did, "doc", lastPathPart path, title, "backlink", "mentioned in")
  | item <- items
  ] <>
  [ (fileMentionPath fm, "file", lastPathPart (fileMentionPath fm), fileMentionPath fm, "backlink", "mentioned in")
  | fm <- fileMentions
  , isRepoMarkdownPath (fileMentionPath fm)
  ]

unlinkedStopTerms :: Set.Set Text
unlinkedStopTerms = Set.fromList
  [ "readme", "readme.md", "index", "index.md", "notes", "notes.md"
  , "docs", "todo", "todo.md", "changelog", "changelog.md"
  , "license", "license.md", "document", "issue", "design", "spec"
  ]

stripMarkdownExt :: Text -> Text
stripMarkdownExt name
  | ".markdown" `Text.isSuffixOf` Text.toLower name = Text.dropEnd 9 name
  | ".md" `Text.isSuffixOf` Text.toLower name = Text.dropEnd 3 name
  | otherwise = name

unlinkedCandidateTerms :: Text -> Text -> Maybe Text -> [Text]
unlinkedCandidateTerms targetKind title maybePath =
  let minLen = if targetKind == "issue" then 6 else 4
      rawList =
        [ Text.strip title ] <>
        case maybePath of
          Nothing -> []
          Just p ->
            let base = lastPathPart p
                stem = stripMarkdownExt base
            in [base, stem]
      cleaned = nub $ filter (\t -> Text.length t >= minLen && not (Set.member (Text.toLower t) unlinkedStopTerms)) rawList
  in sortOn (Down . Text.length) cleaned

isUnlinkedBoundary :: Maybe Char -> Bool
isUnlinkedBoundary Nothing = True
isUnlinkedBoundary (Just c) = not (isAlphaNum c)

-- Scans a single Markdown prose line, yielding (charOffset, plainSegment) chunks
-- that are NOT inside inline code, inline math, Markdown links, or bare URLs.
plainProseSegments :: Text -> [(Int, Text)]
plainProseSegments line = go 0 0 (Text.length line) []
 where
  go segStart idx total acc
    | idx >= total = finish segStart total acc
    | otherwise =
        let rest = Text.drop idx line
        in case Text.uncons rest of
          Nothing -> finish segStart total acc
          Just (c, _)
            | c == '`' ->
                let ticks = Text.length (Text.takeWhile (== '`') rest)
                    afterOpen = Text.drop ticks rest
                    needle = Text.replicate ticks "`"
                    (inside, afterClose) = Text.breakOn needle afterOpen
                    nextIdx = if Text.null afterClose then total else idx + ticks + Text.length inside + ticks
                in go nextIdx nextIdx total (appendSeg segStart idx acc)
            | c == '[' ->
                case skipMarkdownLink rest of
                  Just consumed -> go (idx + consumed) (idx + consumed) total (appendSeg segStart idx acc)
                  Nothing -> go segStart (idx + 1) total acc
            | c == '$' && not ("$$" `Text.isPrefixOf` rest) ->
                let afterOpen = Text.drop 1 rest
                    (inside, afterClose) = Text.breakOn "$" afterOpen
                in if not (Text.null inside) && not (Text.null afterClose)
                    then let nextIdx = idx + 1 + Text.length inside + 1
                         in go nextIdx nextIdx total (appendSeg segStart idx acc)
                    else go segStart (idx + 1) total acc
            | "http://" `Text.isPrefixOf` rest || "https://" `Text.isPrefixOf` rest || "gremlin:/" `Text.isPrefixOf` rest ->
                let urlLen = Text.length (Text.takeWhile (not . isSpace) rest)
                    nextIdx = idx + max 1 urlLen
                in go nextIdx nextIdx total (appendSeg segStart idx acc)
            | otherwise -> go segStart (idx + 1) total acc
  appendSeg s e acc
    | e > s = (s, Text.take (e - s) (Text.drop s line)) : acc
    | otherwise = acc
  finish s e acc = reverse (appendSeg s e acc)

skipMarkdownLink :: Text -> Maybe Int
skipMarkdownLink rest =
  let afterBracket = Text.drop 1 rest
      (label, afterLabel) = Text.breakOn "](" afterBracket
  in if Text.null afterLabel
      then Nothing
      else
        let afterMid = Text.drop 2 afterLabel
            (dest, afterDest) = Text.breakOn ")" afterMid
        in if Text.null afterDest
            then Nothing
            else Just (1 + Text.length label + 2 + Text.length dest + 1)

findTermInLine :: Text -> Text -> Maybe (Int, Text)
findTermInLine needle line
  | Text.null needle = Nothing
  | otherwise =
      let lowerNeedle = Text.toLower needle
          needleLen = Text.length needle
          searchSeg (segOffset, segText) =
            let lowerSeg = Text.toLower segText
                loop pos =
                  let sub = Text.drop pos lowerSeg
                      (before, rest) = Text.breakOn lowerNeedle sub
                  in if Text.null rest
                      then Nothing
                      else
                        let rel = pos + Text.length before
                            absPos = segOffset + rel
                            prevCh = if absPos > 0 then Just (Text.index line (absPos - 1)) else Nothing
                            afterIdx = absPos + needleLen
                            nextCh = if afterIdx < Text.length line then Just (Text.index line afterIdx) else Nothing
                        in if isUnlinkedBoundary prevCh && isUnlinkedBoundary nextCh
                            then Just (absPos, Text.take needleLen (Text.drop absPos line))
                            else loop (rel + 1)
            in loop 0
      in listToMaybe [hit | seg <- plainProseSegments line, Just hit <- [searchSeg seg]]

findUnlinkedTermInMarkdown :: [Text] -> Text -> Maybe (Int, Int, Text, Text, Text, Text)
findUnlinkedTermInMarkdown terms content =
  let ls = Text.splitOn "\n" content
      hasFm = case ls of
        (firstLine : _) -> Text.strip firstLine == "---"
        _ -> False
      scan _ _ _ [] = Nothing
      scan ln inFm fence (line : rest)
        | inFm =
            let st = Text.strip line
                stillFm = not (ln > 0 && (st == "---" || st == "..."))
            in scan (ln + 1) stillFm fence rest
        | Just (fChar, fLen) <- fence =
            let trimmed = Text.dropWhile (== ' ') line
                fenceRun = Text.takeWhile (== fChar) trimmed
                closes = Text.length fenceRun >= fLen && Text.null (Text.strip (Text.drop (Text.length fenceRun) trimmed))
            in scan (ln + 1) False (if closes then Nothing else fence) rest
        | otherwise =
            let trimmed = Text.dropWhile (== ' ') line
            in if "```" `Text.isPrefixOf` trimmed || "~~~" `Text.isPrefixOf` trimmed
                then
                  let fChar = fromMaybe '`' (fst <$> Text.uncons trimmed)
                      fLen = Text.length (Text.takeWhile (== fChar) trimmed)
                  in scan (ln + 1) False (Just (fChar, fLen)) rest
                else
                  case listToMaybe [(term, col, matched) | term <- terms, Just (col, matched) <- [findTermInLine term line]] of
                    Just (term, col, matched) ->
                      let rawBefore = Text.take col line
                          rawAfter = Text.drop (col + Text.length matched) line
                          snBefore = if Text.length rawBefore > 38 then "…" <> Text.takeEnd 36 rawBefore else rawBefore
                          snAfter = if Text.length rawAfter > 46 then Text.take 44 rawAfter <> "…" else rawAfter
                      in Just (ln, col, term, snBefore, matched, snAfter)
                    Nothing -> scan (ln + 1) False Nothing rest
  in scan 0 hasFm Nothing ls

replaceFirstUnlinkedTerm :: Text -> Text -> Text -> Maybe Text
replaceFirstUnlinkedTerm matchTerm targetRef content =
  case findUnlinkedTermInMarkdown [matchTerm] content of
    Nothing -> Nothing
    Just (lineIdx, col, _, _, matched, _) ->
      let ls = Text.splitOn "\n" content
          updated =
            [ if idx == lineIdx
                then
                  let prefix = Text.take col line
                      suffix = Text.drop (col + Text.length matched) line
                  in prefix <> "[" <> matched <> "](" <> targetRef <> ")" <> suffix
                else line
            | (idx, line) <- zip [0 ..] ls
            ]
      in Just (Text.intercalate "\n" updated)

queryUnlinkedMentions :: Database -> Text -> (Text, Text, Text, Maybe Text, Text) -> Set.Set Text -> IO [Value]
queryUnlinkedMentions database repositoryId (targetKind, targetId, targetTitle, targetPath, targetLinkRef) alreadyLinked = do
  let terms = unlinkedCandidateTerms targetKind targetTitle targetPath
      repoQuery = "?repo=" <> urlComponent repositoryId
      shortId = Text.toLower (Text.take 8 targetId)
      alreadyExplicit txt =
        let low = Text.toLower txt
        in (Text.length targetId >= 8 && shortId `Text.isInfixOf` low)
           || targetLinkRef `Text.isInfixOf` txt
           || maybe False (`Text.isInfixOf` txt) targetPath
  if null terms
    then pure []
    else do
      docRows <- query database
        "SELECT id,path,COALESCE(title,''),content FROM documents ORDER BY updated_at DESC LIMIT 120"
        []
      issueRows <- query database
        "SELECT id,title,body FROM issues WHERE removed_at IS NULL AND archived_at IS NULL ORDER BY updated_at DESC LIMIT 120"
        []
      let docHits =
            [ object
                [ "sourceKind" .= ("doc" :: Text)
                , "sourceId" .= did
                , "label" .= lastPathPart dpath
                , "title" .= (if Text.null dtitle then lastPathPart dpath else dtitle)
                , "href" .= ("/doc/" <> urlComponent did <> repoQuery)
                , "matchTerm" .= matchTerm
                , "snippetBefore" .= snBefore
                , "snippetMatch" .= snMatch
                , "snippetAfter" .= snAfter
                , "targetLinkRef" .= targetLinkRef
                ]
            | [SqlText did, SqlText dpath, SqlText dtitle, SqlText dcontent] <- docRows
            , did /= targetId
            , not (Set.member did alreadyLinked)
            , not (alreadyExplicit dcontent)
            , Just (_, _, matchTerm, snBefore, snMatch, snAfter) <- [findUnlinkedTermInMarkdown terms dcontent]
            ]
          issueHits =
            [ object
                [ "sourceKind" .= ("issue" :: Text)
                , "sourceId" .= iid
                , "label" .= Text.take 8 iid
                , "title" .= ititle
                , "href" .= ("/issue/" <> urlComponent iid <> repoQuery)
                , "matchTerm" .= matchTerm
                , "snippetBefore" .= snBefore
                , "snippetMatch" .= snMatch
                , "snippetAfter" .= snAfter
                , "targetLinkRef" .= targetLinkRef
                ]
            | [SqlText iid, SqlText ititle, SqlText ibody] <- issueRows
            , iid /= targetId
            , not (Set.member iid alreadyLinked)
            , not (alreadyExplicit ibody)
            , Just (_, _, matchTerm, snBefore, snMatch, snAfter) <- [findUnlinkedTermInMarkdown terms ibody]
            ]
      pure (take 8 (docHits <> issueHits))

issueWebMutation :: WatchedRepo -> Text -> Text -> Request ->
  IO (Either (Status, FormFailure) (Text, Maybe Text))
issueWebMutation selected csrfToken identifier request = do
  formRes <- decodeBoundedFormLimit 65536 request
  case formRes of
    Left st -> pure (Left (st, FormFailure
      { failureAction = "comment"
      , failureActionId = ""
      , failureBody = ""
      , failureTitle = Nothing
      , failureStatus = Nothing
      , failureTags = Nothing
      , failureDependsOn = Nothing
      , failureMessage = "Responses are limited to 64 KiB."
      }))
    Right fields -> do
      let commentBody = Text.strip (fromMaybe "" (formField "body" fields))
          rawAction = formField "action" fields
          markReady = formField "mark_ready" fields == Just "1"
          action = case rawAction of
            Just "comment" | markReady -> Just "answer"
            other -> other
          actionId = Text.strip (fromMaybe "" (formField "action_id" fields))
          suppliedCsrf = formField "csrf" fields
          returnTo = mfilter (`elem` ["/decisions"]) (Text.strip <$> formField "return_to" fields)
          failure status message = pure (Left (status, FormFailure
            { failureAction = fromMaybe "comment" action
            , failureActionId = actionId
            , failureBody = commentBody
            , failureTitle = formField "title" fields
            , failureStatus = formField "status" fields
            , failureTags = formField "tags" fields
            , failureDependsOn = Nothing
            , failureMessage = message
            }))
          outdated = "This page was out of date. Your text is kept below; submit it again."
          runAction cmdAct = do
            applied <- tryDomain (cmdIssueAction webLockTimeoutSeconds
              (watchedRepository selected) (watchedIdentity selected) identifier cmdAct)
            case applied of
              Right () -> do
                case cmdAct of
                  ActReleaseClaim _ -> invalidateRepositoryWatch (watchedFiles selected) False
                  _ -> pure ()
                pure (Right (identifier, returnTo))
              Left (st, errMsg) -> failure st errMsg
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 outdated
        else case action of
          Just "release_claim" ->
            runAction (ActReleaseClaim (fromMaybe "" (formField "agent_id" fields)))
          Just "unarchive" ->
            runAction ActUnarchive
          Just "comment" ->
            if not (validActionId actionId)
              then failure status400 outdated
              else runAction (ActComment actionId commentBody)
          Just "reject" ->
            if not (validActionId actionId)
              then failure status400 outdated
              else runAction (ActReject actionId commentBody)
          Just "answer" ->
            if not (validActionId actionId)
              then failure status400 outdated
              else runAction (ActAnswer actionId commentBody)
          Just "status" ->
            runAction (ActSetStatus (Text.strip (fromMaybe "" (formField "status" fields))))
          Just "edit" ->
            runAction (ActEdit (fromMaybe "" (formField "title" fields)) (fromMaybe "" (formField "body" fields)))
          Just "resolve" ->
            let forceResolve = formField "force" fields == Just "1"
                reason = mfilter (not . Text.null) (Text.strip <$> formField "reason" fields)
            in runAction (ActResolve forceResolve reason)
          Just "reopen" ->
            runAction ActReopen
          Just "archive" ->
            runAction ActArchive
          Just "tag_add" ->
            runAction (ActTagAdd (parseWebTags (fromMaybe "" (formField "tags" fields))))
          Just "tag_remove" ->
            runAction (ActTagRemove (parseWebTags (fromMaybe "" (formField "tag" fields))))
          Just "link_add" ->
            runAction (ActLinkAdd (fromMaybe "depends-on" (formField "kind" fields))
              (fromMaybe "" (formField "target" fields)))
          Just "link_remove" ->
            runAction (ActLinkRemove (fromMaybe "" (formField "kind" fields))
              (fromMaybe "" (formField "target" fields))
              (Text.strip (fromMaybe "out" (formField "direction" fields))))
          _ -> failure status400 "This form was not recognized. Your text is kept below."

tryGitOrIO :: IO a -> IO (Either Text a)
tryGitOrIO action =
  (Right <$> action) `catches`
    [ Handler (\(err :: GremlinError) -> pure (Left (gremlinErrorMessage err)))
    , Handler (\(problem :: IOException) -> pure (Left (Text.pack (show problem))))
    ]

tryDomain :: IO a -> IO (Either (Status, Text) a)
tryDomain action =
  (Right <$> action) `catches`
    [ Handler (\(HealthRefused findings) ->
        let summary = Text.intercalate "; " (map (\f -> findingCode f <> ": " <> findingMessage f) findings)
        in pure (Left (status422, "Blocked by repository health check: " <> summary)))
    , Handler (\(err :: GremlinError) ->
        pure (Left (httpStatusFor (errorCodeHttpStatus (gremlinErrorCode err)), gremlinErrorMessage err)))
    , Handler (\(err :: DatabaseError) -> case err of
        DatabaseBusy msg -> pure (Left (status503, msg))
        DatabaseAuthFailed msg -> pure (Left (status403, msg))
        DatabaseFault _ msg -> pure (Left (status500, msg)))
    , Handler (\(err :: CryptoError) ->
        pure (Left (status500, cryptoErrorMessage err)))
    , Handler (\(problem :: IOException) ->
        pure (Left (status500, Text.pack (show problem))))
    ]
 where
  httpStatusFor code = case code of
    400 -> status400
    403 -> status403
    404 -> status404
    409 -> status409
    422 -> status422
    503 -> status503
    _ -> status500

noRepositoriesPage :: IORef Revisions -> [WatchedRepo] -> IO Response
noRepositoriesPage revisionRef repos = do
  revision <- pageRevision revisionRef Nothing
  pure $ html status200 $ "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
    "<meta name='viewport' content='width=device-width,initial-scale=1'><title>Gremlin</title>" <>
    "<script src='/theme.js'></script><style>" <>
    styles <> "</style><script src='/live.js' data-revision='" <> escape revision <> "' data-repository='" <>
    "' defer></script></head><body><main class='empty-daemon'><img src='/assets/gremlin-icon.png' alt=''>" <>
    (if null repos then
      "<h1>No repositories watched</h1><p>Run <code>gremlin serve</code> in a repository to add it.</p>"
    else "<h1>Repository no longer watched</h1><p>Choose another repository:</p><nav>" <>
      foldMap (\watched -> "<p><a href='/select?repo=" <> urlComponent (watchedId watched) <> "'>" <>
        escape (Text.pack (repositoryRoot (watchedRepository watched))) <> "</a></p>") repos <> "</nav>") <>
    "<p>The daemon will stop after 15 minutes without an attached browser.</p></main></body></html>"

revisionWatcher :: MVar (Map.Map Text WatchedRepo) -> IORef Revisions -> IO ()
revisionWatcher registry revisionRef = do
  result <- tryIOError $ FS.withManager $ \manager -> do
    active <- newIORef Map.empty
    now <- getCurrentTime
    loop manager active now `finally`
      (readIORef active >>= mapM_ trackerStop . Map.elems)
  case result of
    Right () -> pure ()
    Left failure -> do
      hPutStrLn stderr ("gremlin: filesystem notifications unavailable; using polling: " <> show failure)
      forever $ do
        repos <- readMVar registry
        revisions <- traverse reconcileDigest repos
        publish repos revisions
        threadDelay 1000000
 where
  loop manager active lastReconciliation = do
    repos <- readMVar registry
    previous <- readIORef active
    let retained = Map.filterWithKey (\identifier tracker ->
          maybe False ((== trackerFiles tracker) . watchedFiles)
            (Map.lookup identifier repos)) previous
        obsolete = previous `Map.difference` retained
    mapM_ trackerStop (Map.elems obsolete)
    writeIORef active retained
    trackers <- Map.traverseWithKey (\identifier watched -> case Map.lookup identifier retained of
      Just tracker -> pure tracker
      Nothing -> do
        installed <- tryIOError (startRepositoryWatch manager (watchedRepository watched) (watchedFiles watched))
        token <- encodeBase64Url <$> randomBytes 16
        digest <- reconcileDigest watched
        let tracker = RevisionTracker (watchedFiles watched)
              (either (const (pure ())) id installed)
              (either (const False) (const True) installed) token digest
        modifyIORefTrackers active identifier tracker
        pure tracker) repos
    now <- getCurrentTime
    let reconcile = diffUTCTime now lastReconciliation >= 30
    updated <- Map.traverseWithKey (\identifier tracker ->
      if reconcile || not (trackerNative tracker)
        then do
          let watched = repos Map.! identifier
          digest <- reconcileDigest watched
          -- A native event for one file must not mask a missed event for
          -- another. A changed reconciliation snapshot always advances the
          -- revision, even if that occasionally repeats a native notification.
          when (digest /= trackerDigest tracker)
            (invalidateRepositoryWatch (trackerFiles tracker) False)
          pure tracker {trackerDigest = digest}
        else pure tracker) trackers
    writeIORef active updated
    revisions <- traverse (\tracker -> do
      generation <- watchGeneration (trackerFiles tracker)
      pure (trackerToken tracker <> ":" <> Text.pack (show generation))) updated
    publish repos revisions
    threadDelay 1000000
    loop manager active (if reconcile then now else lastReconciliation)
  modifyIORefTrackers active identifier tracker = do
    current <- readIORef active
    writeIORef active (Map.insert identifier tracker current)
  reconcileDigest watched = do
    clearMarkdownInventory (watchedFiles watched)
    result <- tryGitOrIO (browserRevision watched)
    pure (either (const "unavailable") id result)
  publish repos revisions = do
    let registryDescription = Text.intercalate "\NUL"
          [identifier <> "=" <> Text.pack (repositoryRoot (watchedRepository repo))
          | (identifier, repo) <- Map.toAscList repos]
    conversationConfig <- loadConversationConfig
    registryRevision <- encodeBase64Url <$> sha256
      (LBS.toStrict (encode conversationConfig) <> "\NUL" <> Text.encodeUtf8 registryDescription)
    indexRevisions <- traverse (readIORef . watchedIndexRevision) repos
    let revisionsWithIndexes = Map.intersectionWith
          (\revision indexRevision -> revision <> ":" <> tshow indexRevision) revisions indexRevisions
    writeIORef revisionRef (Revisions registryRevision revisionsWithIndexes)

dashboard :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
dashboard repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  let filters = requestFilters request
      issueView = case queryText "view" request of
        Just "all" -> CurrentIssues
        Just "archived" -> ArchivedIssues
        Just state | state `elem` workflowStates -> StateIssues state False
        Just value | Just state <- Text.stripPrefix "archived-" value, state `elem` workflowStates -> StateIssues state True
        _ -> OpenIssues
      tagExprResult = parseQueryTagExpression (filterQuery filters)
      sqlFilters = case tagExprResult of
        Just _ -> filters {filterQuery = Nothing}
        Nothing -> filters
      (filterSql, filterParameters) = issueFilterSql sqlFilters
      scope = "FROM issues WHERE removed_at IS NULL AND " <> issueViewSql issueView <> " AND " <> filterSql
      requestedPage = fromMaybe 1 (queryText "page" request >>= readPositivePage)
  workspace <- loadWorkspace database leases refs markdown filters
  issueTags <- query database "SELECT issue_id,tag FROM issue_tags ORDER BY tag" []
  let tagMap = Map.fromListWith (<>)
        [(identifier, [tag]) | [SqlText identifier, SqlText tag] <- issueTags]
      unblocksMap = workspaceUnblocks workspace
      claimedSet = Set.fromList (map leaseIssue (workspaceClaims workspace))
      matchesQuick = \case
        [SqlText iid, _, _, _, _] -> case filterQuick filters of
          Just "claimed" -> Set.member iid claimedSet
          Just "unclaimed" -> not (Set.member iid claimedSet)
          Just "blocking" -> Map.findWithDefault 0 iid unblocksMap > 0
          _ -> True
        _ -> True
      needsHaskellFilter = isJust tagExprResult || isJust (filterQuick filters) || filterSort filters == SortByImpact
  (issues, finalTotal, finalPage, finalStatusCounts, filterNotice) <- case tagExprResult of
    Just (Left err) -> pure ([], 0, 1, [], Just err)
    _ | needsHaskellFilter -> do
      rows <- query database
        ("SELECT id,title,body,status,updated_at " <> scope <> " ORDER BY " <> statusOrderSql <> ",updated_at DESC,id")
        filterParameters
      let afterTag = case tagExprResult of
            Just (Right expr) -> filter (rowMatchesTagExpr tagMap expr) rows
            _ -> rows
          matched = filter matchesQuick afterTag
          ordered = orderIssues (filterSort filters) unblocksMap matched
          matchedTotal = length ordered
          pNum = min requestedPage (max 1 ((matchedTotal + issueLimit - 1) `div` issueLimit))
          sliced = take issueLimit (drop ((pNum - 1) * issueLimit) ordered)
          counts = countRowStatuses ordered
      pure (sliced, matchedTotal, pNum, counts, Nothing)
    _ -> do
      statusRows <- query database ("SELECT status,COUNT(*) " <> scope <> " GROUP BY status") filterParameters
      let counts = [(status, fromIntegral count) | [SqlText status, SqlInteger count] <- statusRows]
          matchedTotal = sum (map snd counts)
          pNum = min requestedPage (max 1 ((matchedTotal + issueLimit - 1) `div` issueLimit))
      rows <- query database
        ("SELECT id,title,body,status,updated_at " <> scope <> " ORDER BY " <> statusOrderSql <>
         ",updated_at DESC,id LIMIT " <> tshow issueLimit <> " OFFSET " <> tshow ((pNum - 1) * issueLimit))
        filterParameters
      pure (rows, matchedTotal, pNum, counts, Nothing)
  let title = viewName issueView <> filterQualifier filters
      hidden = [("view", value) | Just value <- [viewParameter issueView]] <>
        [("tag", tag) | Just tag <- [filterTag filters]] <>
        [("quick", quick) | Just quick <- [filterQuick filters]] <>
        [("sort", "impact") | filterSort filters == SortByImpact]
      showGroupHeadings = case issueView of
        StateIssues _ _ -> False
        _ -> True
      listHtml = if null issues
        then issueEmptyState issueView filters
        else case filterSort filters of
          SortByImpact -> issueFlatList workspace tagMap issues
          SortByUpdated -> issueGroups workspace showGroupHeadings tagMap issues
      content =
        "<div class='workspace-heading workspace-heading-row'><div><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>" <> escape title <> "</h1></div><a class='btn-primary new-issue-btn' href='/new'>+ New issue</a></div>" <>
        "<div class='filter-toolbar'>" <>
        listFilter repositoryId "/" hidden (filterQuery filters) "Filter by text, ID, tag, or tags:(a AND b)" <>
        sortToggle issueView filters <> "</div>" <>
        quickFilterBar issueView filters <>
        maybe "" (\err -> "<p class='form-error filter-error' role='alert'>Invalid tag expression: " <> escape err <> "</p>") filterNotice <>
        resultSummary issueView filters finalTotal (length issues) finalPage <>
        (case issueView of
          StateIssues _ _ -> ""
          _ -> statusSummary issueView filters finalStatusCounts) <>
        listHtml <>
        issuePagination issueView filters finalTotal finalPage
  pure (html status200 (page revision repositoryId title repos repo workspace (NavIssues issueView) content))
 where
  rowMatchesTagExpr tagMap expr = \case
    [SqlText iid, _, _, _, _] ->
      matchesTagExpression (Set.fromList (Map.findWithDefault [] iid tagMap)) expr
    _ -> False
  orderIssues SortByUpdated _ rows = rows
  orderIssues SortByImpact unblocks rows =
    sortOn (\case
      [SqlText iid, _, _, SqlText st, SqlText upd] ->
        (Down (Map.findWithDefault 0 iid unblocks), statusRank st, Down upd, iid)
      _ -> (Down 0, 99, Down "", "")) rows
  countRowStatuses rows =
    Map.toList $ Map.fromListWith (+)
      [(st, 1 :: Int) | [_, _, _, SqlText st, _] <- rows]

quickFilterBar :: IssueView -> IssueFilters -> Text
quickFilterBar view filters =
  "<div class='quick-filters' aria-label='Quick filters'>" <>
  chip "claimed" "Claimed" <> chip "unclaimed" "Unclaimed" <> chip "blocking" "Blocking others" <>
  "</div>"
 where
  chip key label =
    let active = filterQuick filters == Just key
        href = issuesHref view (filters {filterQuick = if active then Nothing else Just key})
    in "<a class='quick-chip" <> (if active then " selected" else "") <> "'" <>
       (if active then " aria-current='true'" else "") <> " href='" <> escape href <>
       "'>" <> label <> "</a>"

parseQueryTagExpression :: Maybe Text -> Maybe (Either Text TagExpression)
parseQueryTagExpression Nothing = Nothing
parseQueryTagExpression (Just raw) =
  let stripped = Text.strip raw
  in if "tags:" `Text.isPrefixOf` Text.toLower stripped
       then Just (parseTagExpression (Text.strip (Text.drop 5 stripped)))
       else Nothing

sortToggle :: IssueView -> IssueFilters -> Text
sortToggle view filters =
  "<nav class='sort-toggle' aria-label='Sort issues'>" <>
  sortLink SortByUpdated "Updated" <> sortLink SortByImpact "Impact" <> "</nav>"
 where
  sortLink mode label =
    let active = filterSort filters == mode
        href = issuesHref view (filters {filterSort = mode})
    in "<a href='" <> escape href <> "'" <> (if active then " aria-current='true'" else "") <>
       ">" <> label <> "</a>"

issueLimit :: Int
issueLimit = 300

workflowStates :: [Text]
workflowStates = ["backlog", "ready", "in_progress", "blocked", "done", "cancelled"]

readPositivePage :: Text -> Maybe Int
readPositivePage value = case reads (Text.unpack value) of
  [(number, "")] | number > (0 :: Integer) && number <= 1000000000 -> Just (fromInteger number)
  _ -> Nothing

issuePagination :: IssueView -> IssueFilters -> Int -> Int -> Text
issuePagination view filters total current
  | total <= issueLimit = ""
  | otherwise = "<nav class='pagination result-summary' aria-label='Issue pages'>" <>
      (if current > 1 then link (current - 1) "← Previous" else "") <>
      " <span>Page " <> tshow current <> " of " <> tshow pages <> "</span> " <>
      (if current < pages then link (current + 1) "Next →" else "") <> "</nav>"
 where
  pages = (total + issueLimit - 1) `div` issueLimit
  base = issuesHref view filters
  link number label = "<a href='" <> escape (base <> (if "?" `Text.isInfixOf` base then "&" else "?") <>
    "page=" <> tshow number) <> "'>" <> label <> "</a>"

topPaginationInline :: IssueView -> IssueFilters -> Int -> Int -> Text
topPaginationInline view filters total current
  | total <= issueLimit = ""
  | otherwise =
      " <span class='top-pagination'>" <>
      (if current > 1 then link (current - 1) "← Prev" else "<span class='page-disabled'>← Prev</span>") <>
      " <span>" <> tshow current <> "/" <> tshow pages <> "</span> " <>
      (if current < pages then link (current + 1) "Next →" else "<span class='page-disabled'>Next →</span>") <>
      "</span>"
 where
  pages = (total + issueLimit - 1) `div` issueLimit
  base = issuesHref view filters
  link number label = "<a href='" <> escape (base <> (if "?" `Text.isInfixOf` base then "&" else "?") <>
    "page=" <> tshow number) <> "'>" <> label <> "</a>"

statusOrderSql :: Text
statusOrderSql = "CASE status WHEN 'in_progress' THEN 0 WHEN 'blocked' THEN 1 WHEN 'ready' THEN 2 " <>
  "WHEN 'backlog' THEN 3 WHEN 'done' THEN 4 WHEN 'cancelled' THEN 5 ELSE 6 END"

issueViewSql :: IssueView -> Text
issueViewSql issueView = case issueView of
  OpenIssues -> "archived_at IS NULL AND status NOT IN ('done','cancelled')"
  CurrentIssues -> "archived_at IS NULL"
  ArchivedIssues -> "archived_at IS NOT NULL"
  StateIssues state archived -> "archived_at IS " <> (if archived then "NOT " else "") <>
    "NULL AND status='" <> Text.replace "'" "''" state <> "'"

-- One predicate over `issues`, shared by the listing, its status counts and
-- the navigation counts, so every number on a filtered page agrees.
issueFilterSql :: IssueFilters -> (Text, [SqlValue])
issueFilterSql IssueFilters {..} =
  ( "(? IS NULL OR EXISTS (SELECT 1 FROM issue_tags t WHERE t.issue_id=issues.id AND t.tag=?)) AND " <>
    "(? IS NULL OR instr(lower(issues.id || ' ' || issues.title || ' ' || issues.body), ?) > 0 OR " <>
    "EXISTS (SELECT 1 FROM issue_tags s WHERE s.issue_id=issues.id AND instr(lower(s.tag), ?) > 0))"
  , [tag, tag, needle, needle, needle] )
 where
  tag = maybe SqlNull SqlText filterTag
  needle = case parseQueryTagExpression filterQuery of
    Just _ -> SqlNull
    Nothing -> maybe SqlNull (SqlText . Text.toLower) filterQuery

requestFilters :: Request -> IssueFilters
requestFilters request = IssueFilters (parameter "tag") (parameter "q") sortMode quickMode
 where
  parameter name = mfilter (not . Text.null) (Text.strip <$> queryText name request)
  sortMode = case parameter "sort" of
    Just "impact" -> SortByImpact
    _ -> SortByUpdated
  quickMode = mfilter (`elem` ["claimed", "unclaimed", "blocking"]) (parameter "quick")

noFilters :: IssueFilters
noFilters = IssueFilters Nothing Nothing SortByUpdated Nothing

filtered :: IssueFilters -> Bool
filtered filters = isJust (filterTag filters) || isJust (filterQuery filters) || isJust (filterQuick filters)

filterQualifier :: IssueFilters -> Text
filterQualifier IssueFilters {..} =
  maybe "" (\tag -> " tagged “" <> tag <> "”") filterTag <>
  maybe "" (\needle -> " matching “" <> needle <> "”") filterQuery <>
  case filterQuick of
    Just "claimed" -> " (claimed)"
    Just "unclaimed" -> " (unclaimed)"
    Just "blocking" -> " (blocking others)"
    _ -> ""

viewName :: IssueView -> Text
viewName issueView = case issueView of
  OpenIssues -> "Open work"
  CurrentIssues -> "All issues"
  ArchivedIssues -> "Archived issues"
  StateIssues state archived -> (if archived then "Archived " else "") <> statusLabel state <> " issues"

viewParameter :: IssueView -> Maybe Text
viewParameter issueView = case issueView of
  OpenIssues -> Nothing
  CurrentIssues -> Just "all"
  ArchivedIssues -> Just "archived"
  StateIssues state archived -> Just ((if archived then "archived-" else "") <> state)

issuesHref :: IssueView -> IssueFilters -> Text
issuesHref issueView IssueFilters {..} = "/" <> queryHref
  ([("view", value) | Just value <- [viewParameter issueView]] <>
   [("tag", tag) | Just tag <- [filterTag]] <>
   [("q", needle) | Just needle <- [filterQuery]] <>
   [("quick", quick) | Just quick <- [filterQuick]] <>
   [("sort", "impact") | filterSort == SortByImpact])

queryHref :: [(Text, Text)] -> Text
queryHref [] = ""
queryHref parameters = "?" <> Text.intercalate "&"
  [name <> "=" <> urlComponent value | (name, value) <- parameters]

-- A plain GET form, so filtering works without JavaScript; live.js applies it
-- while typing. The repository selector is a field because a GET submission
-- replaces the action's query string.
listFilter :: Text -> Text -> [(Text, Text)] -> Maybe Text -> Text -> Text
listFilter repositoryId action hidden current label =
  "<form class='list-filter' role='search' method='get' action='" <> action <> "'>" <>
  foldMap (uncurry hiddenField) (("repo", repositoryId) : hidden) <>
  "<label class='visually-hidden' for='list-filter-q'>" <> label <> "</label>" <>
  "<input id='list-filter-q' type='search' name='q' value='" <> escape (fromMaybe "" current) <>
  "' placeholder='" <> label <> "…' autocomplete='off' spellcheck='false'>" <>
  "<button type='submit'>Filter</button></form>"

hiddenField :: Text -> Text -> Text
hiddenField name value = "<input type='hidden' name='" <> name <> "' value='" <> escape value <> "'>"

resultSummary :: IssueView -> IssueFilters -> Int -> Int -> Int -> Text
resultSummary issueView filters total shown pageNumber
  | not (filtered filters) && shown >= total = ""
  | otherwise = "<div class='result-summary-row'><p class='result-summary'>" <> count <>
      (if filtered filters
        then " · <a href='" <> escape (issuesHref issueView noFilters) <> "'>Clear filters</a>"
        else "") <> "</p>" <> topPaginationInline issueView filters total pageNumber <> "</div>"
 where
  count
    | shown < total = "Showing " <> tshow ((pageNumber - 1) * issueLimit + 1) <> "–" <>
        tshow ((pageNumber - 1) * issueLimit + shown) <> " of " <> tshow total <> " issues"
    | total == 1 = "1 matching issue"
    | otherwise = tshow total <> " matching issues"

statusSummary :: IssueView -> IssueFilters -> [(Text, Int)] -> Text
statusSummary view filters counts
  | null present = ""
  | otherwise = "<nav class='status-summary' aria-label='Issues by status'>" <>
      foldMap item present <> "</nav>"
 where
  present = sortOn (statusRank . fst) (filter ((> 0) . snd) counts)
  archived = case view of ArchivedIssues -> True; StateIssues _ value -> value; _ -> False
  item (status, count) = "<a href='" <> escape (issuesHref (StateIssues status archived) filters) <> "'><strong>" <> tshow count <>
    "</strong><span><i class='status-dot status-" <> statusClass status <> "'></i>" <>
    escape (statusLabel status) <> "</span></a>"

issueEmptyState :: IssueView -> IssueFilters -> Text
issueEmptyState issueView filters
  | filtered filters = emptyState False "No matching issues"
      ("Nothing in " <> Text.toLower (viewName issueView) <> " matches these filters. <a href='" <>
       escape (issuesHref issueView noFilters) <> "'>Clear filters</a>")
  | otherwise = case issueView of
      OpenIssues -> emptyState True "Clear for now" "No open work."
      CurrentIssues -> emptyState False "No issues yet" "Create one with <code>gremlin issue add</code>."
      ArchivedIssues -> emptyState False "Nothing archived"
        "Issues archived with <code>gremlin issue archive</code> appear here."
      StateIssues state _ -> emptyState False ("No " <> Text.toLower (statusLabel state) <> " issues")
        "Choose Open work or All issues to see other states."

issuePage :: [WatchedRepo] -> Text -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Text -> Maybe (Status, FormFailure) -> IO Response
issuePage repos csrfToken localFingerprint repo database leases refs markdown revisionRef repositoryId identifier failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  commentAction <- encodeBase64Url <$> randomBytes 16
  rejectAction <- encodeBase64Url <$> randomBytes 16
  rows <- query database
    "SELECT id,title,body,status,created_at,updated_at,creation_branch,creation_commit,creation_dirty,archived_at,removed_at,removal_reason,removal_actor,removal_agent_id,revision FROM issues WHERE id=?"
    [SqlText identifier]
  tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag"
    [SqlText identifier]
  comments <- query database
    "SELECT id,body,actor,agent_id,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id"
    [SqlText identifier]
  outgoing <- query database
    ("SELECT r.kind,r.target_id,COALESCE(i.title,''),COALESCE(i.status,'') FROM issue_relations r " <>
     "LEFT JOIN issues i ON i.id=r.target_id WHERE r.source_id=? ORDER BY r.kind,r.target_id")
    [SqlText identifier]
  incoming <- query database
    ("SELECT r.kind,r.source_id,COALESCE(i.title,''),COALESCE(i.status,'') FROM issue_relations r " <>
     "LEFT JOIN issues i ON i.id=r.source_id WHERE r.target_id=? ORDER BY r.kind,r.source_id")
    [SqlText identifier]
  anchors <- query database
    "SELECT path,snippet,predicate FROM issue_anchors WHERE issue_id=? ORDER BY path,snippet"
    [SqlText identifier]
  anchorStatuses <- traverse (\case
    [SqlText p, SqlText s, SqlText predName] -> do
      statusRes <- if predName == "absent"
        then checkSourceAnchor repo p s
        else pure AnchorSatisfied
      pure (p, s, predName, statusRes)
    _ -> pure ("", "", "", AnchorInvalid "invalid source-anchor projection")) anchors
  let claims = filter ((== identifier) . leaseIssue) leases
      pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      failingAnchorCount = length [() | (_, _, "absent", res) <- anchorStatuses, res /= AnchorSatisfied]
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let commitTexts = case rows of
        [[_, _, SqlText body, _, _, _, _, _, _, _, SqlNull, _, _, _, _]] ->
          body : [cBody | [_, SqlText cBody, _, _, _] <- comments]
        _ -> []
  workspace <- withResolvedCommits repo workspace0 commitTexts
  (backlinks, fileMentions, convMentions) <- case rows of
    [[SqlText issueId, _, _, _, _, _, _, _, _, _, SqlNull, _, _, _, _]] ->
      (,,) <$> findBacklinks database "issue" issueId Nothing
           <*> queryFileMentions repo "issue" issueId
           <*> queryConversationMentions Nothing repositoryId "issue" issueId
    _ -> pure ([], [], [])
  unlinkedMentions <- case rows of
    [[SqlText issueId, SqlText title, _, _, _, _, _, _, _, _, SqlNull, _, _, _, _]] ->
      let linkedIds = Set.fromList $
            [ case b of IssueBacklink iid _ _ _ _ _ _ -> iid; DocBacklink did _ _ _ _ _ -> did | b <- backlinks ] <>
            [ tid | [_, SqlText tid, _, _] <- outgoing ] <>
            [ sid | [_, SqlText sid, _, _] <- incoming ]
      in queryUnlinkedMentions database repositoryId ("issue", issueId, title, Nothing, "/issue/" <> issueId) linkedIds
    _ -> pure []
  let reviewsEnabled = configReviewsEnabled (workspaceConfig workspace)
  marginReviews <- case rows of
    [[SqlText issueId, _, _, _, _, _, _, _, _, _, SqlNull, _, _, _, _]] | reviewsEnabled ->
      loadMarginReviewsJson database ReviewTargetIssue issueId
    _ -> pure []
  let totalBacklinks = length backlinks + length fileMentions + length convMentions
      render status title = html status . page revision repositoryId title repos repo workspace NavRecord
  pure $ case rows of
    [[SqlText issueId, _, _, _, _, _, _, _, _, _, SqlText removedAt,
      SqlText reason, SqlText actor, agentId, _]] ->
        render pageStatus "Removed issue" $
          breadcrumb "/" "Open work" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue tombstone</p>" <>
          "<h1>Removed issue</h1></div><div class='record-status'><span class='status status-cancelled'>Removed</span></div>" <>
          "<p class='record-meta'><code>" <> escape issueId <> "</code><span>Removed " <>
          timeElement displayTimestamp removedAt <> " by " <> escape actor <>
          (case agentId of SqlText value -> " (" <> escape value <> ")"; _ -> "") <> "</span></p></header>" <>
          "<article class='markdown paper'><p>" <> escape reason <> "</p></article>" <>
          maybe "" unsentResponse formFailure
    [[SqlText issueId, SqlText title, SqlText body, SqlText status,
      SqlText created, SqlText updated, branch, commit, dirty, archivedAt,
      SqlNull, _, _, _, SqlText issueRevision]] ->
        let archived = archivedAt /= SqlNull
            blockerCount = Map.findWithDefault 0 issueId (workspaceBlockerCounts workspace)
            whyHtml = if archived || status `elem` ["done", "cancelled"]
              then ""
              else maybe "" (whyPanel workspace) (explainWhy (workspaceConfig workspace) (workspaceHealthGraph workspace) issueId)
            waitingBadge = if status == "ready" && blockerCount > 0 && not archived
              then "<span class='status status-waiting' title='Status is ready, but " <> tshow blockerCount <>
                   " prerequisite(s) are not done yet'>Waiting on " <> tshow blockerCount <> "</span>"
              else ""
            unblocksCount = Map.findWithDefault 0 issueId (workspaceUnblocks workspace)
            unblocksBadge = if unblocksCount > 0
              then "<span class='status status-impact' title='Unblocks " <> tshow unblocksCount <>
                   " downstream issue(s) including transitive dependents'>Unblocks " <> tshow unblocksCount <> "</span>"
              else ""
            showJumpBar = length comments >= 3 || Text.length body > 1500
            jumpBar = if showJumpBar
              then "<nav class='jump-bar' aria-label='Issue sections'>" <>
                   "<a href='#triage'>Triage</a>" <>
                   (if null outgoing && null incoming then "" else "<a href='#relations'>Relations (" <> tshow (length outgoing + length incoming) <> ")</a>") <>
                   (if totalBacklinks == 0 then "" else "<a href='#backlinks'>Mentioned in (" <> tshow totalBacklinks <> ")</a>") <>
                   "<a href='#comments'>Comments (" <> tshow (length comments) <> ")</a>" <>
                   (if archived then "" else "<a href='#respond'>Respond</a>") <> "</nav>"
              else ""
            repoQuery = "?repo=" <> urlComponent repositoryId
            relOutEdges =
              [ (tid, "issue", Text.take 8 tid, if Text.null ttitle then Text.take 8 tid else ttitle, kind, kind)
              | [SqlText kind, SqlText tid, SqlText ttitle, _] <- outgoing
              ]
            relInEdges =
              [ (sid, "issue", Text.take 8 sid, if Text.null stitle then Text.take 8 sid else stitle, kind, "incoming " <> kind)
              | [SqlText kind, SqlText sid, SqlText stitle, _] <- incoming
              ]
            issueLocalGraph = localGraphJson repositoryId ("issue", issueId, title)
              (relOutEdges <> relInEdges <> backlinkGraphEdges backlinks fileMentions <> bodyOutboundGraphEdges workspace body)
            issueEditorCfg = object
              [ "kind" .= ("issue" :: Text)
              , "repoId" .= repositoryId
              , "key" .= ("issue:" <> issueId)
              , "content" .= body
              , "title" .= title
              , "baseRevision" .= issueRevision
              , "csrf" .= csrfToken
              , "readUrl" .= ("/api/issue/" <> issueId <> repoQuery)
              , "saveUrl" .= ("/api/issue/" <> issueId <> "/body" <> repoQuery)
              , "historyUrl" .= ("/api/issue/" <> issueId <> "/history" <> repoQuery)
              , "createIssueUrl" .= ("/api/issues" <> repoQuery)
              , "searchUrl" .= ("/api/search" <> repoQuery)
              , "assetBaseUrl" .= ("/api/file/asset" <> repoQuery)
              , "sourceLabel" .= ("issue " <> Text.take 8 issueId)
              , "editable" .= not archived
              , "placeholder" .= ("Describe the problem, context, math, or acceptance criteria…" :: Text)
              , "refs" .= editorRefsJson repositoryId workspace
              , "localGraph" .= issueLocalGraph
              , "unlinkedMentions" .= unlinkedMentions
              , "linkUnlinkedUrl" .= ("/api/unlinked/link" <> repoQuery)
              , "reviewsEnabled" .= reviewsEnabled
              , "reviews" .= marginReviews
              , "reviewsUrl" .= ("/api/reviews" <> repoQuery)
              , "reviewTargetKind" .= ("issue" :: Text)
              , "reviewTargetId" .= issueId
              ]
            bodyPaper = if archived
              then "<article class='markdown paper'>" <> renderWorkspaceMarkdownAt 1 workspace Nothing body <> "</article>"
              else "<div class='paper ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-issue-" <>
                   escape issueId <> "'>" <> editorBootstrapScript issueEditorCfg <>
                   "<article class='markdown' data-gremlin-ssr='true'>" <>
                   renderWorkspaceMarkdownAt 1 workspace Nothing body <> "</article></div>"
        in render pageStatus title $
          "<div class='doc-layout'><div class='doc-main'>" <>
          breadcrumb "/" "Open work" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue</p><h1>" <>
          escape title <> "</h1></div><div class='record-status'>" <> statusBadge status <> waitingBadge <> unblocksBadge <>
          (if archived then "<span class='status status-archived'>Archived</span>" else "") <> "</div>" <>
          editableTagRow csrfToken archived (workspaceAllTags workspace) tags <>
          "<p class='record-meta'><span class='id-with-copy'><code>" <> escape issueId <> "</code>" <>
          copyButton issueId "Copy full issue ID" <> "</span><span>Created " <>
          timeElement displayTimestamp created <> "</span><span>Updated " <>
          timeElement displayTimestamp updated <> "</span>" <> renderRepositoryState branch commit dirty <>
          "</p>" <> claimSummary csrfToken localFingerprint claims formFailure <> jumpBar <> "</header>" <>
          whyHtml <>
          bodyPaper <>
          triageSection csrfToken title body status archived (not (null claims)) failingAnchorCount formFailure <>
          relationSection csrfToken archived outgoing incoming formFailure <>
          backlinksSection "issue" issueId backlinks fileMentions convMentions <>
          (if null anchors then "" else detailSection "Source anchors" (anchorStatusList anchorStatuses)) <>
          commentSection workspace comments <>
          issueActions csrfToken commentAction rejectAction status archived formFailure <>
          "</div><aside class='outline-rail' data-gremlin-outline='true' aria-label='On this page' hidden></aside></div>"
    _ -> render status404 "Issue not found" $
      breadcrumb "/" "Open work" <>
      emptyState False "Issue not found"
        ("No issue with ID <code>" <> escape identifier <> "</code> exists in this repository.") <>
      maybe "" unsentResponse formFailure

copyButton :: Text -> Text -> Text
copyButton value label =
  "<button type='button' class='copy-btn' data-copy='" <> escape value <>
  "' title='" <> escape label <> "' aria-label='" <> escape label <> "'>⧉</button>"

tagDatalist :: [Text] -> Text
tagDatalist tags =
  "<datalist id='repo-tags-list'>" <>
  foldMap (\t -> "<option value='" <> escape t <> "'></option>") tags <> "</datalist>"

newIssuePage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Maybe (Status, FormFailure) -> IO Response
newIssuePage repos csrfToken repo database leases refs markdown revisionRef repositoryId failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialTitle = fromMaybe "" (formFailure >>= failureTitle)
      initialBody = maybe "" failureBody formFailure
      initialStatus = fromMaybe "ready" (formFailure >>= failureStatus)
      initialTags = fromMaybe "" (formFailure >>= failureTags)
      initialDependsOn = fromMaybe "" (formFailure >>= failureDependsOn)
      statusOption value label =
        "<option value='" <> value <> "'" <> (if initialStatus == value then " selected" else "") <>
        ">" <> label <> "</option>"
      content =
        breadcrumb "/" "Open work" <>
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>New issue</h1></div>" <>
        "<section class='paper create-issue-panel'>" <>
        maybe "" failureNotice formFailure <>
        "<form method='post' action='/issues' class='create-issue-form' data-live-key='create-issue-form'>" <>
        hiddenField "csrf" csrfToken <>
        "<div class='form-field'><label for='new-issue-title'>Title</label>" <>
        "<input id='new-issue-title' type='text' name='title' required maxlength='300' value='" <> escape initialTitle <>
        "' placeholder='Short, specific summary of the issue or decision…'></div>" <>
        "<div class='form-row'>" <>
        "<div class='form-field'><label for='new-issue-status'>Initial status</label>" <>
        "<select id='new-issue-status' name='status'>" <>
        statusOption "ready" "Ready" <> statusOption "backlog" "Backlog" <>
        statusOption "blocked" "Blocked" <> statusOption "in_progress" "In progress" <>
        "</select></div>" <>
        "<div class='form-field'><label for='new-issue-tags'>Tags</label>" <>
        "<input id='new-issue-tags' type='text' name='tags' list='repo-tags-list' value='" <> escape initialTags <>
        "' placeholder='e.g. bug, ui, decision'></div>" <>
        "<div class='form-field'><label for='new-issue-dep'>Depends on (optional)</label>" <>
        "<input id='new-issue-dep' type='text' name='depends_on' value='" <> escape initialDependsOn <>
        "' placeholder='Issue ID or 8-char prefix…'></div></div>" <>
        tagDatalist (workspaceAllTags workspace) <>
        "<div class='form-field'><label for='new-issue-body'>Description (Markdown)</label>" <>
        "<div class='ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-new-issue'>" <>
        editorBootstrapScript (object
          [ "kind" .= ("new-issue" :: Text)
          , "repoId" .= repositoryId
          , "key" .= ("new-issue" :: Text)
          , "content" .= initialBody
          , "editable" .= True
          , "searchUrl" .= ("/api/search?repo=" <> urlComponent repositoryId)
          , "assetBaseUrl" .= ("/api/file/asset?repo=" <> urlComponent repositoryId)
          , "formFieldSelector" .= ("#new-issue-body" :: Text)
          , "placeholder" .= ("Context, acceptance criteria, math, tables, or links to files…" :: Text)
          , "refs" .= editorRefsJson repositoryId workspace
          ]) <>
        "<textarea id='new-issue-body' name='body' maxlength='65536' placeholder='Context, acceptance criteria, or links to files…'>\n" <>
        escape initialBody <> "</textarea></div></div>" <>
        "<div class='form-actions'><button type='submit' class='btn-primary'>Create issue</button>" <>
        "<a class='btn-secondary' href='/'>Cancel</a></div></form></section>"
  pure (html pageStatus (page revision repositoryId "New issue" repos repo workspace NavRecord content))

newDocumentPage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Maybe (Status, DocFormFailure) -> IO Response
newDocumentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialPath = maybe "" docFailurePath formFailure
      initialTitle = maybe "" docFailureTitle formFailure
      initialTags = maybe "" docFailureTags formFailure
      initialContent = maybe "" docFailureContent formFailure
      errBanner = maybe "" (\f -> "<p class='form-error' role='alert'>" <> escape (docFailureMessage f) <> "</p>") formFailure
      docEditorCfg = object
        [ "kind" .= ("new-doc" :: Text)
        , "repoId" .= repositoryId
        , "key" .= ("new-doc" :: Text)
        , "content" .= initialContent
        , "editable" .= True
        , "searchUrl" .= ("/api/search?repo=" <> urlComponent repositoryId)
        , "assetBaseUrl" .= ("/api/file/asset?repo=" <> urlComponent repositoryId)
        , "formFieldSelector" .= ("#new-doc-content" :: Text)
        , "placeholder" .= ("Write project notes, design docs, math ($E=mc^2$), or tables…" :: Text)
        , "refs" .= editorRefsJson repositoryId workspace
        ]
      content =
        breadcrumb "/docs" "Documents" <>
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>New document</h1></div>" <>
        "<section class='paper create-issue-panel'>" <>
        errBanner <>
        "<form method='post' action='/docs' class='create-issue-form' data-live-key='create-doc-form'>" <>
        hiddenField "csrf" csrfToken <>
        "<div class='form-field'><label for='new-doc-path'>Virtual path</label>" <>
        "<input id='new-doc-path' type='text' name='path' required maxlength='300' value='" <> escape initialPath <>
        "' placeholder='gremlin:/notes/architecture.md'></div>" <>
        "<div class='form-row'>" <>
        "<div class='form-field'><label for='new-doc-title'>Title (optional)</label>" <>
        "<input id='new-doc-title' type='text' name='title' maxlength='300' value='" <> escape initialTitle <>
        "' placeholder='Defaults to filename'></div>" <>
        "<div class='form-field'><label for='new-doc-tags'>Tags (optional)</label>" <>
        "<input id='new-doc-tags' type='text' name='tags' list='repo-tags-list' value='" <> escape initialTags <>
        "' placeholder='e.g. design, architecture'></div></div>" <>
        tagDatalist (workspaceAllTags workspace) <>
        "<div class='form-field'><label for='new-doc-content'>Content (Markdown)</label>" <>
        "<div class='ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-new-doc'>" <>
        editorBootstrapScript docEditorCfg <>
        "<textarea id='new-doc-content' name='content' placeholder='Write project memory Markdown…'>\n" <>
        escape initialContent <> "</textarea></div></div>" <>
        "<div class='form-actions'><button type='submit' class='btn-primary'>Create document</button>" <>
        "<a class='btn-secondary' href='/docs'>Cancel</a></div></form></section>"
  pure (html pageStatus (page revision repositoryId "New document" repos repo workspace NavDocuments content))

decisionsPage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
decisionsPage repos csrfToken repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let waiting = sortOn (\w -> (Down (length (waitingIssues w)), Down (Map.findWithDefault 0 (waitingDecisionId w) (workspaceUnblocks workspace0)), waitingDecisionTitle w))
        (reportWaitingOnUser (workspaceHealthReport workspace0))
      totalBlocked = summaryIssuesWaitingOnUser (reportSummary (workspaceHealthReport workspace0))
      autoExpand = length waiting <= 3
  bodyRows <- query database "SELECT id,body,status,updated_at FROM issues WHERE removed_at IS NULL" []
  let issueInfo = Map.fromList
        [(iid, (body, st, upd)) | [SqlText iid, SqlText body, SqlText st, SqlText upd] <- bodyRows]
      decisionBodies =
        [ body
        | WaitingOnUser {..} <- waiting
        , Just (body, _, _) <- [Map.lookup waitingDecisionId issueInfo]
        ]
  workspace <- withResolvedCommits repo workspace0 decisionBodies
  cards <- traverse (renderDecisionCard workspace csrfToken autoExpand issueInfo) waiting
  let summaryLine = if null waiting
        then ""
        else "<p class='result-summary'>" <> tshow (length waiting) <>
          (if length waiting == 1 then " decision" else " decisions") <>
          " waiting on your input · blocking " <> tshow totalBlocked <>
          (if totalBlocked == 1 then " downstream task" else " downstream tasks") <> "</p>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Decisions waiting on you</h1></div>" <>
        summaryLine <>
        (if null waiting
          then emptyState True "No pending decisions"
            "No agents or tasks are currently blocked on a human decision."
          else "<div class='decision-list'>" <> mconcat cards <> "</div>")
  pure (html status200 (page revision repositoryId "Decisions" repos repo workspace NavDecisions content))
 where
  renderDecisionCard workspace csrf autoExpand issueInfo WaitingOnUser {..} = do
    actionId <- encodeBase64Url <$> randomBytes 16
    let (body, st, upd) = Map.findWithDefault ("", "blocked", "") waitingDecisionId issueInfo
        unblocks = Map.findWithDefault (length waitingIssues) waitingDecisionId (workspaceUnblocks workspace)
        excerpt = summarize (markdownPlainText body)
        waitingLinks = foldMap (\wid ->
          let wTitle = Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)
              (_, wStatus, _) = Map.findWithDefault ("", "ready", "") wid issueInfo
          in "<li><a href='/issue/" <> escape wid <> "'>" <> statusBadge wStatus <> "<span>" <>
             escape wTitle <> "</span><code>" <> escape (Text.take 8 wid) <> "</code></a></li>") waitingIssues
    pure $
      "<article class='decision-card' data-live-key='decision:" <> escape waitingDecisionId <> "'>" <>
      "<header class='decision-top'><div class='decision-badges'>" <> statusBadge st <>
      "<span class='status status-impact' title='Unblocks " <> tshow unblocks <> " downstream issue(s)'>Unblocks " <> tshow unblocks <> "</span>" <>
      "<span class='id-with-copy'><code>" <> escape (Text.take 8 waitingDecisionId) <> "</code>" <>
      copyButton waitingDecisionId "Copy issue ID" <> "</span></div>" <>
      (if Text.null upd then "" else timeElement displayDate upd) <> "</header>" <>
      "<h2 class='decision-title'><a href='/issue/" <> escape waitingDecisionId <> "'>" <> escape waitingDecisionTitle <> "</a></h2>" <>
      (if Text.null excerpt then "" else "<p class='decision-excerpt'>" <> escape excerpt <> "</p>") <>
      "<details class='decision-expand' data-live-key='decision-expand:" <> escape waitingDecisionId <> "'" <>
      (if autoExpand then " open" else "") <> "><summary>Details &amp; answer" <>
      (if null waitingIssues then "" else " · " <> tshow (length waitingIssues) <>
        (if length waitingIssues == 1 then " waiting task" else " waiting tasks")) <> "</summary>" <>
      (if Text.null (Text.strip body) then "" else "<div class='decision-body markdown'>" <> renderWorkspaceMarkdownAt 2 workspace Nothing body <> "</div>") <>
      (if null waitingIssues then "" else
        "<div class='decision-waiting'><h3>Waiting on this decision <b>" <> tshow (length waitingIssues) <>
        "</b></h3><ul>" <> waitingLinks <> "</ul></div>") <>
      "<form method='post' action='/issue/" <> escape waitingDecisionId <> "' class='decision-answer-form' data-live-key='decision-form:" <>
      escape waitingDecisionId <> "'>" <>
      hiddenField "csrf" csrf <> hiddenField "action_id" actionId <>
      hiddenField "action" "answer" <> hiddenField "return_to" "/decisions" <>
      "<label for='answer-" <> escape waitingDecisionId <> "'>Record your decision &amp; mark ready</label>" <>
      "<textarea id='answer-" <> escape waitingDecisionId <> "' name='body' required maxlength='65536' placeholder='Write your decision so blocked agents can proceed…'></textarea>" <>
      "<div class='form-actions'><button type='submit' class='btn-primary'>Answer &amp; mark ready</button>" <>
      "<a class='btn-secondary' href='/issue/" <> escape waitingDecisionId <> "'>Open full issue</a></div></form></details></article>"

healthPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
healthPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let report = workspaceHealthReport workspace
      summary = reportSummary report
      graph = workspaceHealthGraph workspace
      allFindings = sortOn (\f -> (severityRank (findingSeverity f), findingCode f, findingRoot f)) (reportFindings report)
      codeCounts = sortOn (\(c, n) -> (Down n, c)) $ Map.toList $
        Map.fromListWith (+) [(findingCode f, 1 :: Int) | f <- allFindings]
      activeCode = mfilter (not . Text.null) (Text.strip <$> queryText "code" request)
      findings = case activeCode of
        Nothing -> allFindings
        Just code -> filter ((== code) . findingCode) allFindings
      codeFilterBar = if length codeCounts <= 1 then "" else
        "<nav class='rule-filter-bar' aria-label='Filter findings by rule'>" <>
        "<a class='quick-chip" <> (if activeCode == Nothing then " selected" else "") <> "' href='/health'>All <b>" <>
        tshow (length allFindings) <> "</b></a>" <>
        foldMap (\(c, n) ->
          let sel = activeCode == Just c
              href = if sel then "/health" else "/health?code=" <> urlComponent c
          in "<a class='quick-chip" <> (if sel then " selected" else "") <> "'" <>
             (if sel then " aria-current='true'" else "") <> " href='" <> escape href <>
             "'><code>" <> escape c <> "</code> <b>" <> tshow n <> "</b></a>") codeCounts <> "</nav>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Dependency health</h1></div>" <>
        "<div class='health-summary'>" <>
        metricCard (if summaryErrors summary > 0 then "metric-error" else "") (tshow (summaryErrors summary)) "Errors" <>
        metricCard (if summaryWarnings summary > 0 then "metric-warn" else "") (tshow (summaryWarnings summary)) "Warnings" <>
        metricLinkCard "/decisions" (if summaryDecisionsWaitingOnUser summary > 0 then "metric-warn" else "")
          (tshow (summaryDecisionsWaitingOnUser summary)) ("Decisions waiting (" <> tshow (summaryIssuesWaitingOnUser summary) <> " tasks)") <>
        metricCard "" (tshow (healthGraphActiveLeases graph)) ("Active claims (" <> tshow (healthGraphTotalLeaseRefs graph) <> " refs)") <>
        "</div>" <>
        codeFilterBar <>
        (if null findings
          then if isJust activeCode
            then emptyState False "No findings for this rule" "Select <a href='/health'>All findings</a> to view other checks."
            else emptyState True "Dependency graph is healthy"
              "No cycles, deadlocks, orphaned claims, or invalid dependency links detected."
          else "<section class='finding-list' aria-label='Health findings'>" <>
            foldMap (renderFinding workspace) findings <> "</section>")
  pure (html status200 (page revision repositoryId "Dependency health" repos repo workspace NavHealth content))
 where
  severityRank SeverityError = 0 :: Int
  severityRank SeverityWarning = 1
  metricCard cls val label =
    "<div class='health-metric " <> cls <> "'><strong>" <> escape val <> "</strong><span>" <> escape label <> "</span></div>"
  metricLinkCard href cls val label =
    "<a class='health-metric " <> cls <> "' href='" <> href <> "'><strong>" <> escape val <> "</strong><span>" <> escape label <> "</span></a>"
  renderFinding workspace finding@HealthFinding {..} =
    let sevCls = case findingSeverity of
          SeverityError -> "sev-error"
          SeverityWarning -> "sev-warn"
        rootLink = case Map.lookup findingRoot (workspaceIssueTitles workspace) of
          Just t -> "<div class='finding-root-row'><a class='finding-root' href='/issue/" <> escape findingRoot <> "'><strong>" <>
            escape t <> "</strong></a><span class='id-with-copy'><code>" <> escape (Text.take 8 findingRoot) <> "</code>" <>
            copyButton findingRoot "Copy issue ID" <> "</span></div>"
          Nothing -> case findingRootTitle of
            Just t -> "<div class='finding-root-row'><span class='finding-root'><strong>" <> escape t <>
              "</strong></span><code>" <> escape (Text.take 8 findingRoot) <> "</code></div>"
            Nothing -> "<div class='finding-root-row'><code>" <> escape findingRoot <> "</code></div>"
        otherWaiting = filter (/= findingRoot) findingWaiting
        waitingHtml = if null otherWaiting then "" else
          "<div class='finding-waiting'><span>Affected tasks:</span> " <>
          Text.intercalate " · " (map (\wid ->
            "<a href='/issue/" <> escape wid <> "'>" <>
            escape (Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)) <> "</a>") otherWaiting) <>
          "</div>"
        hintHtml = maybe "" (\h -> "<p class='finding-hint'><strong>Hint:</strong> " <> renderDiagnosticTextWith workspace h <> "</p>") findingHint
    in "<article class='finding-card " <> sevCls <> "'><header><span class='sev-badge " <> sevCls <> "'>" <>
       escape (severityText findingSeverity) <> "</span><code class='finding-code'>" <> escape (findingCode finding) <>
       "</code></header>" <> rootLink <> "<p class='finding-message'>" <> renderDiagnosticTextWith workspace findingMessage <> "</p>" <>
       waitingHtml <> hintHtml <> "</article>"

repoPage :: [WatchedRepo] -> Text -> Repository -> TrustContext -> [(Text, Text)] -> Database -> [Lease] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> IO Response
repoPage repos csrfToken repo context refs database leases markdown revisionRef repositoryId maybeNotice = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  configEntries <- loadConfigEntries database
  convCfg <- loadConversationConfig
  cfgPath <- conversationConfigPath
  convStats <- loadConversationStats Nothing repositoryId
  (fileScanCount, fileMentionCount) <- loadFileIndexStats repo
  let state = trustContextState context
      proto = trustStateProtocol state
      members = sortOn (\m -> (roleSort (trustMemberRole m), trustMemberFingerprint m))
        (Map.elems (trustStateMembers state))
      visibilityText = case trustStateVisibility state of
        Private -> "Private (encrypted SQLCipher cache + XChaCha20-Poly1305 refs)"
        Public -> "Public (signed plaintext refs)"
      countPrefix prefix = length (filter ((prefix `Text.isPrefixOf`) . fst) refs)
      repoConvEnabled = repositoryId `notElem` convDisabledRepos convCfg
      noticeHtml = case maybeNotice of
        Just "saved" -> "<p class='notice-banner'>Saved local indexing settings to <code>" <> escape (Text.pack cfgPath) <> "</code>.</p>"
        Just "reindexing" -> "<p class='notice-banner'>Cleared local index caches for this repository; background reindexing has started.</p>"
        _ -> ""
      sourceBreakdownHtml = if null (cisBySource convStats)
        then "<span class='muted-cell'>None indexed yet</span>"
        else Text.intercalate " · "
          [ "<span class='conv-badge conv-src-" <> escape src <> "'>" <> escape (conversationSourceLabel src) <>
            "</span> " <> tshow cnt
          | (src, cnt) <- cisBySource convStats
          ]
      checkboxRow name label checked =
        "<label class='idx-check'><input type='checkbox' name='" <> name <> "' value='1'" <>
        (if checked then " checked" else "") <> "><span>" <> label <> "</span></label>"
      indexingSection =
        "<section class='detail-section'><h2>Local search &amp; conversation indexing</h2>" <>
        noticeHtml <>
        "<p class='section-note'>Machine-local settings stored in <code>" <> escape (Text.pack cfgPath) <>
        "</code> and <code>~/.gremlin/conversations-index.sqlite3</code>. Never written to <code>.gremlin/</code> or Git refs.</p>" <>
        "<div class='health-summary ref-inventory'>" <>
        refStat fileScanCount "Indexed repo files" <>
        refStat fileMentionCount "Repo file mentions" <>
        refStat (cisTotalConversations convStats) "Indexed conversations" <>
        refStat (cisTotalMentions convStats) "Conversation mentions" <>
        "</div>" <>
        "<p class='idx-breakdown'><strong>Conversations by tool:</strong> " <> sourceBreakdownHtml <> "</p>" <>
        "<form class='idx-form' method='post' action='/repo/indexing'>" <>
        "<input type='hidden' name='csrf' value='" <> escape csrfToken <> "'>" <>
        "<div class='idx-check-group'>" <>
        checkboxRow "global_enabled" "Enable local conversation indexing globally" (convEnabled convCfg) <>
        checkboxRow "repo_enabled" "Enable conversation indexing for this repository" repoConvEnabled <>
        "</div>" <>
        "<div class='idx-sources'><span class='idx-sources-label'>Sources:</span>" <>
        checkboxRow "src_antigravity" "Antigravity" (convAntigravity convCfg) <>
        checkboxRow "src_codex" "Codex" (convCodex convCfg) <>
        checkboxRow "src_claude" "Claude" (convClaude convCfg) <>
        checkboxRow "src_t3" "T3 Code" (convT3 convCfg) <>
        "</div>" <>
        "<div class='idx-actions'><button type='submit' class='btn-primary'>Save local settings</button></div>" <>
        "</form>" <>
        "<form class='idx-reindex-form' method='post' action='/repo/reindex'>" <>
        "<input type='hidden' name='csrf' value='" <> escape csrfToken <> "'>" <>
        "<button type='submit' class='btn-secondary'>Reindex repo files &amp; conversations now</button>" <>
        "</form></section>"
      memberRow member =
        "<tr><td data-label='Fingerprint'><code>" <> escape (trustMemberFingerprint member) <>
        "</code></td><td data-label='Role'><span class='status " <>
        (if trustMemberRole member == RoleAdmin then "status-in-progress" else "status-backlog") <> "'>" <>
        (if trustMemberRole member == RoleAdmin then "Admin" else "Member") <>
        "</span></td><td data-label='Ed25519 key'><code>" <>
        escape (Text.take 24 (trustMemberPublicKey member)) <> "…</code></td></tr>"
      configRow ConfigEntry {..} =
        let effJson = Text.decodeUtf8 (LBS.toStrict (encode configEntryValue))
            defJson = Text.decodeUtf8 (LBS.toStrict (encode configEntryDefault))
        in "<tr" <> (if configEntryOverridden then " class='config-overridden'" else "") <>
           "><td data-label='Key'><code>" <> escape (configKeyText configEntryKey) <>
           "</code></td><td data-label='Effective'><code>" <> escape effJson <>
           "</code></td><td data-label='Default'>" <>
           (if configEntryOverridden then "<code>" <> escape defJson <> "</code>"
             else "<span class='muted-cell'>(same)</span>") <>
           "</td><td data-label='Source'>" <>
           (if configEntryOverridden then "<span class='status status-blocked'>Overridden</span>"
             else "<span class='status status-backlog'>Default</span>") <> "</td></tr>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Repository &amp; trust</h1></div>" <>
        "<section class='detail-section repo-overview'><h2>Trust &amp; protocol</h2><dl class='kv-grid'>" <>
        kv "Repository ID" ("<span class='id-with-copy'><code>" <> escape (trustStateRepository state) <> "</code>" <>
          copyButton (trustStateRepository state) "Copy repository ID" <> "</span>") <>
        kv "Checkout path" ("<span class='id-with-copy'><code>" <> escape (Text.pack (repositoryRoot repo)) <> "</code>" <>
          copyButton (Text.pack (repositoryRoot repo)) "Copy checkout path" <> "</span>") <>
        kv "Visibility" (escape visibilityText) <>
        kv "Trust epoch" (tshow (trustStateEpoch state)) <>
        kv "Roles enforced" (if trustStateRolesEnabled state then "Yes" else "No") <>
        kv "Protocol" ("Gen " <> tshow (protocolGeneration proto) <> " (min reader " <>
          tshow (protocolMinimumReader proto) <> ", min writer " <> tshow (protocolMinimumWriter proto) <> ")") <>
        "</dl></section>" <>
        indexingSection <>
        "<section class='detail-section'><h2>Git ref inventory</h2><div class='health-summary ref-inventory'>" <>
        refStat (countPrefix "refs/gremlin/events/") "Replica event logs" <>
        refStat (countPrefix "refs/gremlin/trust/") "Trust refs" <>
        refStat (countPrefix "refs/gremlin/leases/") "Lease refs" <>
        refStat (countPrefix "refs/gremlin/secrets/") "Encrypted secrets" <>
        refStat (countPrefix "refs/gremlin/snapshots/") "Snapshots" <>
        "</div></section>" <>
        "<section class='detail-section'><h2>Trusted identities<b>" <> tshow (length members) <>
        "</b></h2><div class='table-scroll'><table class='data-table responsive-table'><thead><tr><th>Fingerprint</th><th>Role</th><th>Ed25519 public key</th></tr></thead><tbody>" <>
        foldMap memberRow members <> "</tbody></table></div></section>" <>
        "<section class='detail-section'><h2>Repository configuration<b>" <> tshow (length configEntries) <>
        "</b></h2><div class='table-scroll'><table class='data-table responsive-table'><thead><tr><th>Key</th><th>Effective</th><th>Default</th><th>Source</th></tr></thead><tbody>" <>
        foldMap configRow configEntries <> "</tbody></table></div></section>"
  pure (html status200 (page revision repositoryId "Repository & trust" repos repo workspace NavRepo content))
 where
  roleSort RoleAdmin = 0 :: Int
  roleSort RoleMember = 1
  kv label val = "<div><dt>" <> label <> "</dt><dd>" <> val <> "</dd></div>"
  refStat count label =
    "<div class='health-metric'><strong>" <> tshow count <> "</strong><span>" <> label <> "</span></div>"

-- Render inline `code` spans inside system diagnostic copy.
renderDiagnosticText :: Text -> Text
renderDiagnosticText = go
 where
  go input
    | Text.null input = ""
    | otherwise = case Text.breakOn "`" input of
        (before, rest)
          | Text.null rest -> escape before
          | otherwise -> case Text.breakOn "`" (Text.drop 1 rest) of
              (code, after)
                | Text.null after -> escape before <> "`" <> escape code
                | otherwise -> escape before <> "<code>" <> escape code <> "</code>" <> go (Text.drop 1 after)

renderDiagnosticTextWith :: Workspace -> Text -> Text
renderDiagnosticTextWith workspace =
  LazyText.toStrict . Builder.toLazyText . go
 where
  resolve = workspaceMarkdownLink workspace Nothing
  go input
    | Text.null input = mempty
    | otherwise = case Text.breakOn "`" input of
        (before, rest)
          | Text.null rest -> renderPlainWithAutolinks resolve before
          | otherwise -> case Text.breakOn "`" (Text.drop 1 rest) of
              (code, after)
                | Text.null after -> renderPlainWithAutolinks resolve before <> textBuilder "`" <> renderPlainWithAutolinks resolve code
                | otherwise -> renderPlainWithAutolinks resolve before <> renderCodeSpan resolve code <> go (Text.drop 1 after)

whyPanel :: Workspace -> WhyReport -> Text
whyPanel workspace WhyReport {..}
  | whyReady =
      "<section class='why-panel why-ready' data-live-key='why-panel'>" <>
      "<span class='why-icon' aria-hidden='true'>✓</span><div><strong>Ready to work</strong>" <>
      "<span>All prerequisites are satisfied.</span></div></section>"
  | otherwise =
      "<section class='why-panel why-blocked' data-live-key='why-panel'>" <>
      "<header><h2>Why isn’t this ready?</h2></header>" <>
      (if null whyReasons then "" else
        "<ul class='why-reasons'>" <> foldMap (\r -> "<li>" <> renderWhyReason r <> "</li>") whyReasons <> "</ul>") <>
      (if null whyUnsatisfiedDeps then "" else
        "<div class='why-deps'><h3>Unsatisfied prerequisites <b>" <> tshow (length whyUnsatisfiedDeps) <> "</b></h3><ul>" <>
        foldMap depItem whyUnsatisfiedDeps <> "</ul></div>") <>
      (if null whySelfFindings then "" else
        "<div class='why-findings'><h3>Health findings</h3><ul>" <>
        foldMap (\f -> "<li><code>" <> escape (findingCode f) <> "</code> " <> renderDiagnosticTextWith workspace (findingMessage f) <> "</li>") whySelfFindings <>
        "</ul></div>") <>
      "</section>"
 where
  renderWhyReason = \case
    WhyRemoved -> "Issue has been removed."
    WhyArchived st -> "Issue is archived (status: <code>" <> escape st <> "</code>)."
    WhyWaitingOnUser st tag ->
      "Status is <code>" <> escape st <> "</code> (waiting on user via <code>" <> escape tag <> "</code> tag)."
    WhyStatusNotReady st ->
      "Status is <code>" <> escape st <> "</code> (must be <code>ready</code>)."
    WhyClaimed agent expiresAt ->
      "Claimed by <code>" <> escape agent <> "</code> until " <>
      "<time datetime='" <> escape (formatUtc "%Y-%m-%dT%H:%M:%SZ" expiresAt) <> "'>" <>
      escape (formatUtc timestampFormat expiresAt) <> "</time>."
    WhyUnsatisfiedDep dep ->
      renderDiagnosticTextWith workspace (renderWhyReasonText (WhyUnsatisfiedDep dep))
  depItem WhyDependency {..} =
    let titleText = fromMaybe (Map.findWithDefault (Text.take 8 whyDepId) whyDepId (workspaceIssueTitles workspace)) whyDepTitle
        statusHtml = maybe "" statusBadge whyDepStatus
        claimHtml = maybe "" (\l -> " <span class='card-chip chip-claim'><span class='claim-dot'></span>" <> escape (leaseAgentId l) <> "</span>") whyDepClaim
        waitingNote = if null whyDepWaitingOnUser then "" else " <span class='card-chip chip-warn'>Waiting on user</span>"
    in "<li><a href='/issue/" <> escape whyDepId <> "'>" <> statusHtml <> "<span>" <> escape titleText <>
       "</span></a>" <> claimHtml <> waitingNote <> "</li>"

editableTagRow :: Text -> Bool -> [Text] -> [[SqlValue]] -> Text
editableTagRow csrf archived allTags rows =
  "<div class='tag-row record-tags'>" <>
  foldMap renderTag rows <>
  (if archived then "" else
    "<details class='tag-add-disclosure' data-live-key='tag-add-disclosure'><summary>+ Tag</summary>" <>
    "<form method='post' class='inline-tag-add' data-live-key='tag-add-form'>" <>
    hiddenField "csrf" csrf <> hiddenField "action" "tag_add" <>
    "<label class='visually-hidden' for='inline-tag-input'>Add tag</label>" <>
    "<input id='inline-tag-input' type='text' name='tags' list='repo-tags-list' placeholder='tag1, tag2' autocomplete='off' size='12'>" <>
    "<button type='submit' aria-label='Add tag'>Add</button></form></details>" <>
    tagDatalist allTags) <>
  "</div>"
 where
  renderTag [SqlText tag]
    | archived = tagPill tag
    | otherwise =
        "<span class='tag-pill-group'>" <> tagPill tag <>
        "<form method='post' class='tag-remove-form'>" <> hiddenField "csrf" csrf <>
        hiddenField "action" "tag_remove" <> hiddenField "tag" tag <>
        "<button type='submit' class='tag-remove-btn' title='Remove tag " <> escape tag <>
        "' aria-label='Remove tag " <> escape tag <> "'>×</button></form></span>"
  renderTag _ = ""

triageSection :: Text -> Text -> Text -> Text -> Bool -> Bool -> Int -> Maybe FormFailure -> Text
triageSection csrf title body status archived claimed failingAnchors failure
  | archived =
      "<section class='detail-section triage-section' id='triage' data-live-key='triage-section'><h2>Triage</h2>" <>
      maybe "" failureNotice (mfilter ((== "unarchive") . failureAction) failure) <>
      "<div class='triage-bar'><form method='post'>" <> hiddenField "csrf" csrf <>
      hiddenField "action" "unarchive" <>
      "<button type='submit' class='btn-secondary'>Unarchive issue</button></form></div></section>"
  | otherwise =
      "<section class='detail-section triage-section' id='triage' data-live-key='triage-section'><h2>Triage</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["status", "resolve", "reopen", "archive", "tag_add", "tag_remove"]) failure) <>
      "<div class='triage-bar'>" <>
      foldMap statusBtn transitions <>
      (if terminal
        then "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "reopen" <>
             "<button type='submit' class='btn-secondary'>Reopen (Ready)</button></form>" <>
             (if claimed then "<span class='triage-note'>Release active claim before archiving.</span>"
               else "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "archive" <>
                    "<button type='submit' class='btn-secondary'>Archive</button></form>")
        else if failingAnchors == 0
          then "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "resolve" <>
               "<button type='submit' class='btn-resolve'>✓ Resolve (Done)</button></form>"
          else "<details class='force-resolve-disclosure'" <>
               (if failedAction == Just "resolve" then " open" else "") <>
               "><summary class='btn-resolve-warn'>Resolve (" <> tshow failingAnchors <> " anchor still present)…</summary>" <>
               "<form method='post' class='force-resolve-form'>" <> hiddenField "csrf" csrf <>
               hiddenField "action" "resolve" <> hiddenField "force" "1" <>
               "<label for='force-resolve-reason'>Reason for resolving while source anchor snippets still exist</label>" <>
               "<input id='force-resolve-reason' type='text' name='reason' required placeholder='Explain why this is complete…'>" <>
               "<button type='submit' class='btn-resolve'>Force resolve (Done)</button></form></details>") <>
      "</div>" <>
      "<details class='edit-disclosure' data-live-key='edit-disclosure'" <>
      (if failedAction == Just "edit" then " open" else "") <> "><summary>Edit title &amp; description…</summary>" <>
      maybe "" failureNotice (mfilter ((== "edit") . failureAction) failure) <>
      "<form method='post' class='edit-issue-form' data-live-key='edit-issue-form'>" <>
      hiddenField "csrf" csrf <> hiddenField "action" "edit" <>
      "<label for='edit-title'>Title</label>" <>
      "<input id='edit-title' type='text' name='title' required maxlength='300' value='" <>
      escape (fromMaybe title (mfilter ((== "edit") . failureAction) failure >>= failureTitle)) <> "'>" <>
      "<label for='edit-body'>Description (Markdown)</label>" <>
      "<textarea id='edit-body' name='body' maxlength='65536'>\n" <>
      escape (maybe body failureBody (mfilter ((== "edit") . failureAction) failure)) <> "</textarea>" <>
      "<button type='submit' class='btn-primary'>Save changes</button></form></details></section>"
 where
  terminal = status `elem` ["done", "cancelled"]
  failedAction = failureAction <$> failure
  transitions = case status of
    "backlog" -> [("ready", "Move to Ready"), ("blocked", "Mark Blocked")]
    "ready" -> [("backlog", "Move to Backlog"), ("blocked", "Mark Blocked")]
    "in_progress" -> [("ready", "Move to Ready"), ("blocked", "Mark Blocked")]
    "blocked" -> [("ready", "Mark Ready"), ("backlog", "Move to Backlog")]
    _ -> []
  statusBtn (nextSt, label) =
    "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "status" <>
    hiddenField "status" nextSt <> "<button type='submit' class='btn-secondary'>" <> label <> "</button></form>"

anchorStatusList :: [(Text, Text, Text, AnchorCheckResult)] -> Text
anchorStatusList rows = "<div class='anchor-list'>" <> foldMap anchor rows <> "</div>"
 where
  anchor (path, snippet, predicate, checkRes) =
    let pill = if predicate == "absent"
          then case checkRes of
            AnchorSatisfied -> "<span class='anchor-state anchor-ok'>✓ Absent (satisfied)</span>"
            AnchorStillPresent -> "<span class='anchor-state anchor-fail'>● Still present</span>"
            AnchorInvalid err -> "<span class='anchor-state anchor-fail'>⚠ Invalid: " <> escape err <> "</span>"
          else "<span>must be " <> escape predicate <> "</span>"
    in "<article><header><code>" <> escape path <> "</code>" <> pill <> "</header><pre>" <>
       escape snippet <> "</pre></article>"

documentToc :: [(Int, Text, Text)] -> Text
documentToc headings
  | length headings < 3 = ""
  | otherwise =
      "<details class='doc-toc' data-live-key='doc-toc'><summary>Contents <b>" <>
      tshow (length headings) <> "</b></summary><nav aria-label='Table of contents'><ul>" <>
      foldMap item headings <> "</ul></nav></details>"
 where
  item (lvl, heading, ident) =
    "<li class='toc-l" <> tshow (min 4 lvl) <> "'><a href='#" <> escape ident <> "'>" <>
    renderDiagnosticText heading <> "</a></li>"

documentPage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
documentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId identifier = do
  revision <- pageRevision revisionRef (Just repositoryId)
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,updated_at,revision FROM documents WHERE id=?"
    [SqlText identifier]
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let docTexts = [content | [_, _, _, SqlText content, _, _] <- rows]
  workspace <- withResolvedCommits repo workspace0 docTexts
  (backlinks, fileMentions, convMentions) <- case rows of
    [[SqlText docId, SqlText path, _, _, _, _]] ->
      (,,) <$> findBacklinks database "doc" docId (Just path)
           <*> queryFileMentions repo "doc" docId
           <*> queryConversationMentions Nothing repositoryId "doc" docId
    _ -> pure ([], [], [])
  unlinkedMentions <- case rows of
    [[SqlText docId, SqlText path, SqlText title, _, _, _]] ->
      let displayTitle = if Text.null title then lastPathPart path else title
          linkedIds = Set.fromList
            [ case b of IssueBacklink iid _ _ _ _ _ _ -> iid; DocBacklink did _ _ _ _ _ -> did | b <- backlinks ]
      in queryUnlinkedMentions database repositoryId ("doc", docId, displayTitle, Just path, path) linkedIds
    _ -> pure []
  let reviewsEnabled = configReviewsEnabled (workspaceConfig workspace)
  marginReviews <- case rows of
    [[SqlText docId, _, _, _, _, _]] | reviewsEnabled ->
      loadMarginReviewsJson database ReviewTargetDoc docId
    _ -> pure []
  let render status title = html status . page revision repositoryId title repos repo workspace NavDocuments
  pure $ case rows of
    [[SqlText docId, SqlText path, SqlText title, SqlText content, SqlText updated, SqlText docRevision]] ->
      let displayTitle = if Text.null title then lastPathPart path else title
          cleanedContent = stripDuplicateLeadingHeading displayTitle content
          tocHtml = documentToc (extractMarkdownHeadings 1 cleanedContent)
          repoQuery = "?repo=" <> urlComponent repositoryId
          docLocalGraph = localGraphJson repositoryId ("doc", docId, displayTitle)
            (backlinkGraphEdges backlinks fileMentions <> bodyOutboundGraphEdges workspace content)
          docEditorCfg = object
            [ "kind" .= ("doc" :: Text)
            , "repoId" .= repositoryId
            , "key" .= ("doc:" <> docId)
            , "content" .= content
            , "title" .= displayTitle
            , "baseRevision" .= docRevision
            , "csrf" .= csrfToken
            , "readUrl" .= ("/api/doc/" <> docId <> repoQuery)
            , "saveUrl" .= ("/api/doc/" <> docId <> repoQuery)
            , "historyUrl" .= ("/api/doc/" <> docId <> "/history" <> repoQuery)
            , "createIssueUrl" .= ("/api/issues" <> repoQuery)
            , "searchUrl" .= ("/api/search" <> repoQuery)
            , "assetBaseUrl" .= ("/api/file/asset" <> repoQuery)
            , "sourceLabel" .= path
            , "editable" .= True
            , "placeholder" .= ("Write Markdown, math ($E=mc^2$), or tables…" :: Text)
            , "refs" .= editorRefsJson repositoryId workspace
            , "localGraph" .= docLocalGraph
            , "unlinkedMentions" .= unlinkedMentions
            , "linkUnlinkedUrl" .= ("/api/unlinked/link" <> repoQuery)
            , "reviewsEnabled" .= reviewsEnabled
            , "reviews" .= marginReviews
            , "reviewsUrl" .= ("/api/reviews" <> repoQuery)
            , "reviewTargetKind" .= ("doc" :: Text)
            , "reviewTargetId" .= docId
            ]
      in render status200 displayTitle $
          "<div class='doc-layout'><div class='doc-main'>" <>
          breadcrumb "/docs" "Documents" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Project memory</p><h1>" <>
          escape displayTitle <> "</h1></div><p class='record-meta'><span class='id-with-copy'><code>" <> escape path <>
          "</code>" <> copyButton path "Copy document path" <> "</span><span>Updated " <>
          timeElement displayTimestamp updated <> "</span></p></header>" <>
          tocHtml <>
          "<div class='paper ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-doc-" <>
          escape docId <> "'>" <> editorBootstrapScript docEditorCfg <>
          "<article class='markdown' data-gremlin-ssr='true'>" <>
          renderWorkspaceMarkdownAt 1 workspace (Just path) cleanedContent <>
          "</article></div>" <>
          backlinksSection "doc" docId backlinks fileMentions convMentions <>
          "</div><aside class='outline-rail' data-gremlin-outline='true' aria-label='On this page' hidden></aside></div>"
    _ -> render status404 "Document not found" $
      breadcrumb "/docs" "Documents" <>
      emptyState False "Document not found" "It may have been removed or moved to another path."

repositoryDocumentPage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO Response
repositoryDocumentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId requestedPath requestedRef requestedWorktree = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let renderWith ws status title = html status . page revision repositoryId title repos repo ws NavDocuments
      missing status heading message = renderWith workspace0 status heading $
        breadcrumb "/docs" "Documents" <> emptyState False heading message
      renderMarkdownDoc writable eyebrow path bannerHtml content = do
        workspace <- withResolvedCommits repo workspace0 [content]
        let displayTitle = lastPathPart path
            cleanedContent = stripDuplicateLeadingHeading displayTitle content
            tocHtml = documentToc (extractMarkdownHeadings 1 cleanedContent)
            ssrBody = renderWorkspaceMarkdownAt 1 workspace (Just path) cleanedContent
        paperHtml <- if writable
          then do
            digest <- encodeBase64Url <$> sha256 (Text.encodeUtf8 content)
            unlinkedMentions <- queryUnlinkedMentions database repositoryId
              ("file", path, displayTitle, Just path, path) Set.empty
            let reviewsEnabled = configReviewsEnabled (workspaceConfig workspace)
            marginReviews <- if reviewsEnabled
              then loadMarginReviewsJson database ReviewTargetFile path
              else pure []
            let repoQuery = urlComponent repositoryId
                fileLocalGraph = localGraphJson repositoryId ("file", path, displayTitle)
                  (bodyOutboundGraphEdges workspace content)
                fileEditorCfg = object
                  [ "kind" .= ("file" :: Text)
                  , "repoId" .= repositoryId
                  , "key" .= ("file:" <> path)
                  , "filePath" .= path
                  , "docPath" .= path
                  , "content" .= content
                  , "title" .= displayTitle
                  , "baseSha256" .= digest
                  , "csrf" .= csrfToken
                  , "readUrl" .= ("/api/file?path=" <> urlComponent path <> "&repo=" <> repoQuery)
                  , "saveUrl" .= ("/api/file?repo=" <> repoQuery)
                  , "historyUrl" .= ("/api/file/history?path=" <> urlComponent path <> "&repo=" <> repoQuery)
                  , "fileRevisionUrl" .= ("/api/file/revision?path=" <> urlComponent path <> "&repo=" <> repoQuery)
                  , "uploadImageUrl" .= ("/api/file/upload-image?repo=" <> repoQuery)
                  , "createIssueUrl" .= ("/api/issues?repo=" <> repoQuery)
                  , "searchUrl" .= ("/api/search?repo=" <> repoQuery)
                  , "assetBaseUrl" .= ("/api/file/asset?repo=" <> repoQuery)
                  , "sourceLabel" .= path
                  , "editable" .= True
                  , "placeholder" .= ("Edit repository Markdown, math, or tables…" :: Text)
                  , "refs" .= editorRefsJson repositoryId workspace
                  , "localGraph" .= fileLocalGraph
                  , "unlinkedMentions" .= unlinkedMentions
                  , "linkUnlinkedUrl" .= ("/api/unlinked/link?repo=" <> repoQuery)
                  , "reviewsEnabled" .= reviewsEnabled
                  , "reviews" .= marginReviews
                  , "reviewsUrl" .= ("/api/reviews?repo=" <> repoQuery)
                  , "reviewTargetKind" .= ("file" :: Text)
                  , "reviewTargetId" .= path
                  ]
            pure $ "<div class='paper ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-file-" <>
              escape path <> "'>" <> editorBootstrapScript fileEditorCfg <>
              "<article class='markdown' data-gremlin-ssr='true'>" <> ssrBody <> "</article></div>"
          else pure ("<article class='markdown paper'>" <> ssrBody <> "</article>")
        pure $ renderWith workspace status200 displayTitle $
          "<div class='doc-layout'><div class='doc-main'>" <>
          breadcrumb "/docs" "Documents" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>" <> escape eyebrow <> "</p><h1>" <>
          escape displayTitle <> "</h1></div><p class='record-meta'><span class='id-with-copy'><code>" <> escape path <>
          "</code>" <> copyButton path "Copy file path" <> "</span></p></header>" <>
          bannerHtml <> tocHtml <> paperHtml <>
          "</div><aside class='outline-rail' data-gremlin-outline='true' aria-label='On this page' hidden></aside></div>"
      normalizedRequest = requestedPath >>= normalizePortablePath
  case normalizedRequest of
    Nothing -> pure (missing status404 "File not found"
      "No valid repository Markdown path was requested.")
    Just path | not (isRepoMarkdownPath path) -> pure (missing status404 "File not found"
      "Only Markdown files inside the repository can be shown.")
    Just path -> case (mfilter (not . Text.null) (Text.strip <$> requestedRef), mfilter (not . Text.null) (Text.strip <$> requestedWorktree)) of
      -- Explicit ?ref=<branch-or-commit>
      (Just refParam, _) -> do
        resolvedRef <- validateGitFileRef repo refParam
        case resolvedRef of
          Nothing -> pure (missing status404 "Revision not found"
            ("No local branch or source commit matching <code>" <> escape refParam <> "</code> was found."))
          Just ResolvedGitFileRef {..} -> do
            result <- readGitMarkdownBlob repo rgfSpec path
            case result of
              Right content -> do
                let inCheckout = path `elem` workspaceRepositoryMarkdown workspace0
                    checkoutLink = if inCheckout
                      then " · <a href='/file?path=" <> escape (urlComponent path) <> "'>View current checkout</a>"
                      else ""
                    commitLink = "<a class='commit-ref-link' href='/commit/" <> escape rgfSha <> "'><code>" <> escape (Text.take 8 rgfSha) <> "</code></a>"
                    refLabel = case rgfKind of
                      GitRefLocalBranch branch -> "local branch <code>" <> escape branch <> "</code>"
                      GitRefCommit -> "commit"
                    banner = fileNotice "info"
                      ("Viewing <code>" <> escape path <> "</code> from " <> refLabel <> " (" <> commitLink <> ")" <> checkoutLink <> ".")
                renderMarkdownDoc False "Repository file (Git revision)" path banner content
              Left msg -> pure (missing status404 "File not found at revision" (escape msg))

      -- Explicit ?worktree=<key> (opt-in only, strictly matched against git worktree list)
      (Nothing, Just wtParam) -> do
        worktrees <- listLinkedWorktrees repo
        case find ((== wtParam) . worktreeKey) worktrees of
          Nothing -> pure (missing status404 "Worktree not found"
            ("No active sibling worktree matching <code>" <> escape wtParam <> "</code> was found."))
          Just wt -> do
            result <- readRepositoryMarkdownInRoot (worktreeRoot wt) path
            case result of
              Right content -> do
                let branchNote = maybe "detached HEAD" (\b -> "branch <code>" <> escape b <> "</code>") (worktreeBranch wt)
                    banner = fileNotice "warn"
                      ("Uncommitted working copy from sibling worktree <code>" <> escape (worktreeLabel wt) <>
                       "</code> (" <> branchNote <> ") — not in the current checkout.")
                renderMarkdownDoc False "Sibling worktree file" path banner content
              Left msg -> pure (missing status404 "File not found in worktree" (escape msg))

      -- Default lookup: fast path -> gitignored local file -> branches / history / worktrees / filename matches
      (Nothing, Nothing)
        | path `elem` workspaceRepositoryMarkdown workspace0 -> do
            result <- readRepositoryMarkdown repo path
            case result of
              Right content -> renderMarkdownDoc True "Repository file" path "" content
              Left message -> pure (missing status422 "File cannot be shown" (escape message))
        | otherwise -> do
            localIgnored <- safeRepositoryMarkdownPath repo path
            if localIgnored
              then do
                result <- readRepositoryMarkdown repo path
                case result of
                  Right content ->
                    let banner = fileNotice "info"
                          "Gitignored local file — present in this checkout, excluded from <code>/docs</code> by <code>.gitignore</code>."
                    in renderMarkdownDoc True "Local file (gitignored)" path banner content
                  Left message -> pure (missing status422 "File cannot be shown" (escape message))
              else do
                branchMatches <- findPathInLocalBranches repo path
                historyMatch <- findPathInGitHistory repo path
                worktrees <- listLinkedWorktrees repo
                matchingWorktrees <- filterM (\wt -> safeRepositoryMarkdownPathInRoot (worktreeRoot wt) path) worktrees
                let exactDoc = Map.lookup ("gremlin:/" <> path) (workspaceDocPaths workspace0)
                    targetBase = Text.toCaseFold (lastPathPart path)
                    sameNameDocs =
                      [ (docId, docPath, if Text.null docTitle then lastPathPart docPath else docTitle)
                      | [SqlText docId, SqlText docPath, SqlText docTitle] <- workspaceDocuments workspace0
                      , Text.toCaseFold (lastPathPart docPath) == targetBase
                      , docPath /= ("gremlin:/" <> path)
                      ]
                    sameNameRepo =
                      [ repoPath
                      | repoPath <- workspaceRepositoryMarkdown workspace0
                      , Text.toCaseFold (lastPathPart repoPath) == targetBase
                      , repoPath /= path
                      ]
                    extraLinksHtml branchesToShow =
                      let branchLinks = if null branchesToShow then "" else
                            " · Also on: " <> Text.intercalate ", "
                              [ "<a href='/file?path=" <> escape (urlComponent path) <> "&amp;ref=" <> escape (urlComponent b) <>
                                "'><code>" <> escape b <> "</code></a>"
                              | (b, _) <- take 5 branchesToShow
                              ]
                          wtLinks = if null matchingWorktrees then "" else
                            " · Sibling worktree: " <> Text.intercalate ", "
                              [ "<a href='/file?path=" <> escape (urlComponent path) <> "&amp;worktree=" <> escape (urlComponent (worktreeKey wt)) <>
                                "'><code>" <> escape (worktreeLabel wt) <> "</code></a>"
                              | wt <- take 5 matchingWorktrees
                              ]
                      in branchLinks <> wtLinks
                -- Priority 1: committed on another local branch (deterministic, immutable)
                case branchMatches of
                  (firstBranch, firstSha) : otherBranches -> do
                    blobRes <- readGitMarkdownBlob repo ("refs/heads/" <> firstBranch) path
                    case blobRes of
                      Right content ->
                        let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape firstSha <> "'><code>" <> escape (Text.take 8 firstSha) <> "</code></a>"
                            banner = fileNotice "info"
                              ("Not in current checkout — showing committed copy from local branch <code>" <> escape firstBranch <>
                               "</code> (" <> commitLink <> ")" <> extraLinksHtml otherBranches <> ".")
                        in renderMarkdownDoc False "Repository file (other branch)" path banner content
                      Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc [] historyMatch matchingWorktrees sameNameDocs sameNameRepo
                  -- Priority 2: renamed or deleted in current branch's Git history
                  [] -> case historyMatch of
                    Just (HistoryRenamed sha date subject newPath) -> do
                      newExists <- safeRepositoryMarkdownPath repo newPath
                      if newExists
                        then do
                          res <- readRepositoryMarkdown repo newPath
                          case res of
                            Right content ->
                              let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape sha <> "' title='" <> escape subject <> "'><code>" <> escape (Text.take 8 sha) <> "</code></a>"
                                  banner = fileNotice "info"
                                    ("Moved from <code>" <> escape path <> "</code> to <a href='/file?path=" <> escape (urlComponent newPath) <>
                                     "'><code>" <> escape newPath <> "</code></a> in commit " <> commitLink <> " (" <> timeElement displayTimestamp date <> ")" <>
                                     extraLinksHtml [] <> ".")
                              in renderMarkdownDoc False "Repository file (moved)" newPath banner content
                            Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                        else renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Just (HistoryDeleted deleteSha parentSha date subject) -> do
                      blobRes <- readGitMarkdownBlob repo parentSha path
                      case blobRes of
                        Right content ->
                          let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape deleteSha <> "' title='" <> escape subject <> "'><code>" <> escape (Text.take 8 deleteSha) <> "</code></a>"
                              banner = fileNotice "warn"
                                ("Deleted in commit " <> commitLink <> " (" <> timeElement displayTimestamp date <> ") — showing last revision before deletion" <>
                                 extraLinksHtml [] <> ".")
                          in renderMarkdownDoc False "Repository file (deleted)" path banner content
                        Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Just (HistoryRevision sha date subject) -> do
                      blobRes <- readGitMarkdownBlob repo sha path
                      case blobRes of
                        Right content ->
                          let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape sha <> "' title='" <> escape subject <> "'><code>" <> escape (Text.take 8 sha) <> "</code></a>"
                              banner = fileNotice "warn"
                                ("Not in working tree — showing last committed revision from " <> commitLink <>
                                 " (" <> timeElement displayTimestamp date <> ")" <> extraLinksHtml [] <> ".")
                          in renderMarkdownDoc False "Repository file (Git history)" path banner content
                        Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Nothing ->
                      renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
 where
  fileNotice kind bodyHtml =
    "<aside class='file-notice file-notice-" <> kind <> "' role='note'>" <> bodyHtml <> "</aside>"
  renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo = do
    let sections = concat
          [ case exactDoc of
              Just (docId, docTitle) ->
                [ "<section class='file-fallback-card'><h2>Found in Gremlin project memory</h2><ul class='file-fallback-list'><li>" <>
                  "<a href='/doc/" <> escape (urlComponent docId) <> "'><strong>" <> escape docTitle <>
                  "</strong> <code>gremlin:/" <> escape path <> "</code></a></li></ul></section>"
                ]
              Nothing -> []
          , if null matchingWorktrees then [] else
              [ "<section class='file-fallback-card'><h2>Found in sibling worktree" <>
                (if length matchingWorktrees == 1 then "" else "s") <>
                "</h2><p class='section-note'>These are uncommitted or branch-local copies in other Git worktrees of this repository. Open explicitly to inspect.</p>" <>
                "<ul class='file-fallback-list'>" <>
                foldMap (\wt ->
                  let branchLabel = maybe "detached HEAD" (\b -> "branch " <> b) (worktreeBranch wt)
                  in "<li><a href='/file?path=" <> escape (urlComponent path) <> "&amp;worktree=" <> escape (urlComponent (worktreeKey wt)) <>
                     "'><strong>" <> escape (worktreeLabel wt) <> "</strong> <code>" <> escape branchLabel <> "</code></a></li>")
                  matchingWorktrees <>
                "</ul></section>"
              ]
          , if null branchMatches then [] else
              [ "<section class='file-fallback-card'><h2>Found on other local branches</h2><ul class='file-fallback-list'>" <>
                foldMap (\(b, sha) ->
                  "<li><a href='/file?path=" <> escape (urlComponent path) <> "&amp;ref=" <> escape (urlComponent b) <>
                  "'><strong>" <> escape b <> "</strong> <code>" <> escape (Text.take 8 sha) <> "</code></a></li>")
                  (take 10 branchMatches) <>
                "</ul></section>"
              ]
          , case historyMatch of
              Just (HistoryRenamed sha _ _ newPath) ->
                [ "<section class='file-fallback-card'><h2>Moved in Git history</h2><ul class='file-fallback-list'><li>" <>
                  "<a href='/file?path=" <> escape (urlComponent newPath) <> "'><code>" <> escape newPath <>
                  "</code></a> (renamed in <a href='/commit/" <> escape sha <> "'><code>" <> escape (Text.take 8 sha) <> "</code></a>)</li></ul></section>"
                ]
              _ -> []
          , if null sameNameRepo && null sameNameDocs then [] else
              [ "<section class='file-fallback-card'><h2>Files with the same name</h2><ul class='file-fallback-list'>" <>
                foldMap (\p -> "<li><a href='/file?path=" <> escape (urlComponent p) <> "'><code>" <> escape p <> "</code></a></li>") (take 10 sameNameRepo) <>
                foldMap (\(did, dp, dt) -> "<li><a href='/doc/" <> escape (urlComponent did) <> "'><strong>" <> escape dt <>
                  "</strong> <code>" <> escape dp <> "</code></a></li>") (take 10 sameNameDocs) <>
                "</ul></section>"
              ]
          ]
    pure $ if null sections
      then renderWith workspace0 status404 "File not found" $
        breadcrumb "/docs" "Documents" <>
        emptyState False "File not found"
          ("<code>" <> escape path <> "</code> was not found in this checkout (tracked or gitignored), sibling worktrees, local branches, Git history, or project memory.")
      else renderWith workspace0 status200 (lastPathPart path <> " (not in checkout)") $
        breadcrumb "/docs" "Documents" <>
        "<header class='record-header'><div class='record-title'><p class='eyebrow'>Not in current checkout</p><h1>" <>
        escape (lastPathPart path) <> "</h1></div><p class='record-meta'><code>" <> escape path <> "</code></p></header>" <>
        mconcat sections

commitPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
commitPage repos repo database leases refs markdown revisionRef repositoryId rawSha = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let sha = Text.toLower (Text.strip rawSha)
      validSha = Text.length sha >= 7 && Text.length sha <= 40 && Text.all isHexDigit sha
      renderWith ws status title = html status . page revision repositoryId title repos repo ws NavRecord
      notFound = renderWith workspace0 status404 "Commit not found" $
        breadcrumb "/" "Open work" <>
        emptyState False "Commit not found"
          ("No source commit matching <code>" <> escape rawSha <> "</code> exists in this repository.")
  if not validSha
    then pure notFound
    else do
      typeResult <- tryGitOrIO (Text.strip <$> gitText repo ["cat-file", "-t", Text.unpack sha])
      case typeResult of
        Right "commit" -> do
          metaResult <- tryGitOrIO $ gitText repo
            ["show", "-s", "--format=%H%n%P%n%an%n%ae%n%aI%n%s%n%b", Text.unpack sha]
          case metaResult of
            Right metaText -> case Text.lines metaText of
              (fullSha : parentLine : authorName : authorEmail : authorDate : subject : bodyLines)
                | not (isInternalEventCommit authorEmail subject) -> do
                    let bodyText = Text.strip (Text.unlines bodyLines)
                        parents = filter (not . Text.null) (Text.words parentLine)
                    workspace <- withResolvedCommits repo workspace0 [bodyText]
                    commitBacklinks <- findBacklinks database "commit" fullSha Nothing
                    commitFileMentions <- queryFileMentions repo "commit" fullSha
                    commitConvMentions <- queryConversationMentions Nothing repositoryId "commit" fullSha
                    statResult <- tryGitOrIO $ gitText repo
                      ["show", "--stat", "--format=", Text.unpack fullSha]
                    patchResult <- tryGitOrIO $ gitText repo
                      ["show", "--format=", "--patch", Text.unpack fullSha]
                    remoteUrl <- tryGitOrIO (Text.strip <$> gitText repo ["remote", "get-url", "origin"])
                    let statText = either (const "") Text.stripEnd statResult
                        rawPatch = either (const "") id patchResult
                        maxPatchChars = 256 * 1024
                        (patchText, truncated) =
                          if Text.length rawPatch > maxPatchChars
                            then (Text.take maxPatchChars rawPatch, True)
                            else (rawPatch, False)
                        forgeLink = case remoteUrl of
                          Right url -> case forgeCommitUrl url fullSha of
                            Just (forgeName, commitUrl) ->
                              "<a class='btn-secondary' href='" <> escape commitUrl <>
                              "' target='_blank' rel='noreferrer'>Open on " <> escape forgeName <> " ↗</a>"
                            Nothing -> ""
                          Left _ -> ""
                        parentHtml = if null parents then "" else
                          "<span>Parents " <> Text.intercalate " "
                            [ "<a class='commit-ref-link' href='/commit/" <> escape p <>
                              "' title='Parent commit " <> escape p <> "'><code>" <> escape (Text.take 10 p) <> "</code></a>"
                            | p <- parents
                            ] <> "</span>"
                        bodyHtml = if Text.null bodyText then "" else
                          "<article class='markdown paper'>" <>
                          renderWorkspaceMarkdownAt 2 workspace Nothing bodyText <> "</article>"
                        statHtml = if Text.null statText then "" else
                          detailSection "Changed files"
                            ("<pre class='commit-stat'><code>" <> escape statText <> "</code></pre>")
                        diffHtml = if Text.null (Text.strip patchText) then "" else
                          detailSection "Diff"
                            ("<pre class='commit-diff'><code>" <> renderDiffHtml patchText <> "</code></pre>" <>
                             (if truncated
                                then "<p class='muted-cell'>Diff truncated at 256 KB. Run <code>git show " <>
                                     escape (Text.take 12 fullSha) <> "</code> locally for the complete patch.</p>"
                                else ""))
                    pure $ renderWith workspace status200 (Text.take 10 fullSha <> " · " <> subject) $
                      breadcrumb "/" "Open work" <>
                      "<header class='record-header'><div class='record-title'><p class='eyebrow'>Git commit</p><h1>" <>
                      escape subject <> "</h1></div><div class='record-status'>" <> forgeLink <> "</div>" <>
                      "<p class='record-meta'><span class='id-with-copy'><code>" <> escape fullSha <> "</code>" <>
                      copyButton fullSha "Copy full commit SHA" <> "</span><span>Author " <>
                      escape authorName <> "</span><span>" <> escape authorDate <> "</span>" <>
                      parentHtml <> "</p></header>" <>
                      bodyHtml <> backlinksSection "commit" fullSha commitBacklinks commitFileMentions commitConvMentions <> statHtml <> diffHtml
              _ -> pure notFound
            Left _ -> pure notFound
        _ -> pure notFound

forgeCommitUrl :: Text -> Text -> Maybe (Text, Text)
forgeCommitUrl remoteUrl fullSha =
  let cleaned = fromMaybe remoteUrl (Text.stripSuffix ".git" (Text.strip remoteUrl))
  in parseHost "GitHub" "github.com" cleaned <|> parseHost "GitLab" "gitlab.com" cleaned
 where
  parseHost label host url
    | Just rest <- Text.stripPrefix ("https://" <> host <> "/") url = Just (label, buildUrl host rest)
    | Just rest <- Text.stripPrefix ("http://" <> host <> "/") url = Just (label, buildUrl host rest)
    | Just rest <- Text.stripPrefix ("git@" <> host <> ":") url = Just (label, buildUrl host rest)
    | Just rest <- Text.stripPrefix ("ssh://git@" <> host <> "/") url = Just (label, buildUrl host rest)
    | otherwise = Nothing
  buildUrl host repoPath = "https://" <> host <> "/" <> repoPath <>
    (if host == "gitlab.com" then "/-/commit/" else "/commit/") <> fullSha

renderDiffHtml :: Text -> Text
renderDiffHtml = Text.intercalate "\n" . map styleLine . Text.lines
 where
  styleLine line
    | "+++" `Text.isPrefixOf` line || "---" `Text.isPrefixOf` line || "diff --git " `Text.isPrefixOf` line =
        "<span class='diff-meta'>" <> escape line <> "</span>"
    | "@@" `Text.isPrefixOf` line =
        "<span class='diff-hunk'>" <> escape line <> "</span>"
    | "+" `Text.isPrefixOf` line =
        "<span class='diff-add'>" <> escape line <> "</span>"
    | "-" `Text.isPrefixOf` line =
        "<span class='diff-del'>" <> escape line <> "</span>"
    | otherwise = escape line

documentsPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
documentsPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let needle = filterQuery (requestFilters request)
      matches row = case (needle, row) of
        (Nothing, _) -> True
        (Just value, [_, SqlText path, SqlText documentTitle]) ->
          Text.toLower value `Text.isInfixOf` Text.toLower (path <> " " <> documentTitle)
        _ -> False
      memory = filter matches (workspaceDocuments workspace)
      files = filter matches (repositoryMarkdownRows (workspaceRepositoryMarkdown workspace))
      total = length memory + length files
      section heading note rows route =
        let expandDefault = isJust needle || length rows <= 40
            controls = if length rows <= 1 then "" else
              "<div class='tree-controls'><button type='button' class='tree-toggle-btn' data-tree-action='expand'>Expand all</button>" <>
              "<button type='button' class='tree-toggle-btn' data-tree-action='collapse'>Collapse all</button></div>"
        in "<section class='document-section'><div class='section-heading-row'><div class='section-heading'><h2>" <> heading <>
           "</h2><span>" <> tshow (length rows) <> "</span></div>" <> controls <> "</div><p class='section-note'>" <> note <>
           "</p>" <> documentTree expandDefault route rows <> "</section>"
      title = "Documents" <> maybe "" (\value -> " matching “" <> value <> "”") needle
      content =
        "<div class='workspace-heading workspace-heading-row'><div><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>" <> escape title <> "</h1></div><a class='btn-primary new-doc-btn' href='/docs/new'>+ New doc</a></div>" <>
        listFilter repositoryId "/docs" [] needle "Filter by title or path" <>
        (case needle of
          Nothing -> ""
          Just _ -> "<p class='result-summary'>" <> tshow total <>
            (if total == 1 then " matching document" else " matching documents") <>
            " · <a href='/docs'>Clear filter</a></p>") <>
        (if isJust needle && total == 0
          then emptyState False "No matching documents" "Try part of a title or path. <a href='/docs'>Clear filter</a>"
          else section "Project memory" "Markdown documents stored in Gremlin." memory "/doc/" <>
            section "Repository Markdown" "Tracked and unignored Markdown files in this checkout."
              files "/file?path=")
  pure (html status200 (page revision repositoryId title repos repo workspace NavDocuments content))

notFoundPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
notFoundPage repos repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  pure $ html status404 $ page revision repositoryId "Page not found" repos repo workspace NavRecord $
    breadcrumb "/" "Open work" <> emptyState False "Page not found" "This address is not part of the Gremlin workspace."

data Workspace = Workspace
  { workspaceDocuments :: ![[SqlValue]]
  , workspaceRepositoryMarkdown :: ![Text]
  , workspaceTagCounts :: ![[SqlValue]]
  , workspaceClaims :: ![Lease]
  , workspaceIssueTitles :: !(Map.Map Text Text)
  , workspaceRefPrefixes :: !(Map.Map Text RefTarget)
  , workspaceDocPaths :: !(Map.Map Text (Text, Text))
  , workspaceLocalMarkdown :: !(Set.Set Text)
  , workspaceCommits :: !(Map.Map Text CommitSummary)
  , workspaceAllTags :: ![Text]
  , workspaceFilters :: !IssueFilters
  , workspaceOpenIssues :: !Int
  , workspaceTotalIssues :: !Int
  , workspaceArchivedIssues :: !Int
  , workspaceBacklogIssues :: !Int
  , workspaceConfig :: !RepoConfig
  , workspaceHealthGraph :: !HealthGraph
  , workspaceHealthReport :: !HealthReport
  , workspaceUnblocks :: !(Map.Map Text Int)
  , workspaceBlockerCounts :: !(Map.Map Text Int)
  , workspaceCommentCounts :: !(Map.Map Text Int)
  }

-- Navigation counts honor the dashboard's filters so they match its listing.
loadWorkspace :: Database -> [Lease] -> [(Text, Text)] -> [Text] -> IssueFilters -> IO Workspace
loadWorkspace database leases refs repositoryMarkdown filters = do
  documents <- query database
    "SELECT id,path,COALESCE(title,'') FROM documents ORDER BY path" []
  tagCounts <- query database
    "SELECT t.tag,COUNT(*) FROM issue_tags t JOIN issues i ON i.id=t.issue_id WHERE i.removed_at IS NULL AND i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') GROUP BY t.tag ORDER BY COUNT(*) DESC,t.tag" []
  allTagRows <- query database "SELECT DISTINCT tag FROM issue_tags ORDER BY tag" []
  activeIssueRows <- query database "SELECT id,title FROM issues WHERE removed_at IS NULL" []
  commentCountRows <- query database "SELECT issue_id,COUNT(*) FROM issue_comments GROUP BY issue_id" []
  cfg <- loadRepoConfig database
  let totalLeaseRefs = length (filter (("refs/gremlin/leases/" `Text.isPrefixOf`) . fst) refs)
  graph <- loadHealthGraphWithLeases database leases totalLeaseRefs
  let report = analyzeHealth cfg graph
      unblocks = computeUnblocksCounts graph
      isDoneDep targetId = case Map.lookup targetId (healthGraphIssues graph) of
        Just target -> not (healthIssueRemoved target) && healthIssueStatus target == "done"
        Nothing -> False
      blockerCounts = Map.fromList
        [ (iid, count)
        | (iid, issue) <- Map.toList (healthGraphIssues graph)
        , not (healthIssueRemoved issue)
        , healthIssueStatus issue `notElem` ["done", "cancelled"]
        , let count = length (filter (not . isDoneDep) (healthIssueDependsOn issue))
        , count > 0
        ]
      commentCounts = Map.fromList
        [(iid, fromIntegral count) | [SqlText iid, SqlInteger count] <- commentCountRows]
      issueTitles = Map.fromList [(identifier, title) | [SqlText identifier, SqlText title] <- activeIssueRows]
      issueBuckets =
        [ (Text.toLower (Text.take 8 identifier), [IssueRef identifier title])
        | [SqlText identifier, SqlText title] <- activeIssueRows, Text.length identifier >= 8
        ]
      docBuckets =
        [ (Text.toLower (Text.take 8 identifier), [DocRef identifier displayTitle path])
        | [SqlText identifier, SqlText path, SqlText title] <- documents
        , Text.length identifier >= 8
        , let displayTitle = if Text.null title then lastPathPart path else title
        ]
      prefixBuckets = Map.fromListWith (<>) (issueBuckets <> docBuckets)
      refPrefixes = Map.mapMaybe (\case [single] -> Just single; _ -> Nothing) prefixBuckets
      docPaths = Map.fromList
        [ (path, (identifier, if Text.null title then lastPathPart path else title))
        | [SqlText identifier, SqlText path, SqlText title] <- documents
        ]
      allTags = [tag | [SqlText tag] <- allTagRows]
      claims = filter ((`Map.member` issueTitles) . leaseIssue) leases
      claimedSet = Set.fromList (map leaseIssue claims)
      matchesQuick iid = case filterQuick filters of
        Just "claimed" -> Set.member iid claimedSet
        Just "unclaimed" -> not (Set.member iid claimedSet)
        Just "blocking" -> Map.findWithDefault 0 iid unblocks > 0
        _ -> True
      (filterSql, filterParameters) = issueFilterSql filters
  (openCount, totalCount, archivedCount, backlogCount) <- case parseQueryTagExpression (filterQuery filters) of
    Just (Left _) -> pure (0, 0, 0, 0)
    Just (Right expr) -> do
      let matchingIssues =
            [ issue
            | issue <- Map.elems (healthGraphIssues graph)
            , not (healthIssueRemoved issue)
            , maybe True (`Set.member` healthIssueTags issue) (filterTag filters)
            , matchesTagExpression (healthIssueTags issue) expr
            , matchesQuick (healthIssueId issue)
            ]
          openC = length [() | i <- matchingIssues, not (healthIssueArchived i), healthIssueStatus i `notElem` ["done", "cancelled"]]
          totalC = length [() | i <- matchingIssues, not (healthIssueArchived i)]
          archC = length [() | i <- matchingIssues, healthIssueArchived i]
          backC = length [() | i <- matchingIssues, not (healthIssueArchived i), healthIssueStatus i == "backlog"]
      pure (openC, totalC, archC, backC)
    Nothing -> case filterQuick filters of
      Just _ -> do
        rows <- query database
          ("SELECT id,status,archived_at FROM issues WHERE removed_at IS NULL AND " <> filterSql) filterParameters
        let matched = [(st, arch /= SqlNull) | [SqlText iid, SqlText st, arch] <- rows, matchesQuick iid]
            openC = length [() | (st, arch) <- matched, not arch, st `notElem` ["done", "cancelled"]]
            totalC = length [() | (_, arch) <- matched, not arch]
            archC = length [() | (_, arch) <- matched, arch]
            backC = length [() | (st, arch) <- matched, not arch, st == "backlog"]
        pure (openC, totalC, archC, backC)
      Nothing -> do
        counts <- query database
          ("SELECT SUM(CASE WHEN archived_at IS NULL AND status NOT IN ('done','cancelled') THEN 1 ELSE 0 END)," <>
           "SUM(CASE WHEN archived_at IS NULL THEN 1 ELSE 0 END)," <>
           "SUM(CASE WHEN archived_at IS NOT NULL THEN 1 ELSE 0 END)," <>
           "SUM(CASE WHEN archived_at IS NULL AND status='backlog' THEN 1 ELSE 0 END) FROM issues WHERE removed_at IS NULL AND " <>
           filterSql) filterParameters
        pure $ case counts of
          [[openValue, totalValue, archivedValue, backlogValue]] ->
            (sqlCount openValue, sqlCount totalValue, sqlCount archivedValue, sqlCount backlogValue)
          _ -> (0, 0, 0, 0)
  pure Workspace
    { workspaceDocuments = documents
    , workspaceRepositoryMarkdown = repositoryMarkdown
    , workspaceTagCounts = tagCounts
    , workspaceClaims = claims
    , workspaceIssueTitles = issueTitles
    , workspaceRefPrefixes = refPrefixes
    , workspaceDocPaths = docPaths
    , workspaceLocalMarkdown = Set.empty
    , workspaceCommits = Map.empty
    , workspaceAllTags = allTags
    , workspaceFilters = filters
    , workspaceOpenIssues = openCount
    , workspaceTotalIssues = totalCount
    , workspaceArchivedIssues = archivedCount
    , workspaceBacklogIssues = backlogCount
    , workspaceConfig = cfg
    , workspaceHealthGraph = graph
    , workspaceHealthReport = report
    , workspaceUnblocks = unblocks
    , workspaceBlockerCounts = blockerCounts
    , workspaceCommentCounts = commentCounts
    }
 where
  sqlCount (SqlInteger value) = fromIntegral value
  sqlCount _ = 0

repositoryMarkdownFiles :: Repository -> IO [Text]
repositoryMarkdownFiles repo = do
  res <- tryGitOrIO (gitBytes repo ["ls-files", "--cached", "--others", "--exclude-standard", "-z"])
  case res of
    Left _ -> pure []
    Right output ->
      let paths = [p | raw <- BS.split 0 output, not (BS.null raw), Right p <- [Text.decodeUtf8' raw]]
      in filterM available (filter isRepoMarkdownPath paths)
 where
  available path = safeRepositoryMarkdownPath repo path

data LinkedWorktree = LinkedWorktree
  { worktreeKey :: !Text
  , worktreeRoot :: !FilePath
  , worktreeLabel :: !Text
  , worktreeBranch :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data GitFileHistory
  = HistoryRenamed !Text !Text !Text !Text -- commitSha, date, subject, newPath
  | HistoryDeleted !Text !Text !Text !Text -- deleteSha, parentSha, date, subject
  | HistoryRevision !Text !Text !Text      -- commitSha, date, subject
  deriving stock (Eq, Show)

readRepositoryMarkdown :: Repository -> Text -> IO (Either Text Text)
readRepositoryMarkdown repo = readRepositoryMarkdownInRoot (repositoryRoot repo)

readRepositoryMarkdownInRoot :: FilePath -> Text -> IO (Either Text Text)
readRepositoryMarkdownInRoot rootDir path = do
  let fullPath = rootDir </> Text.unpack path
  safe <- safeRepositoryMarkdownPathInRoot rootDir path
  if not safe then pure (Left "Repository Markdown path escapes the repository.") else do
    result <- tryIOError $ withBinaryFile fullPath ReadMode $ \handle -> do
      size <- hFileSize handle
      if size > maxMarkdownBytes
        then pure (Left "Repository Markdown files larger than 2 MiB are not rendered.")
        else do
          bytes <- BS.hGet handle (fromIntegral size)
          pure $ either (const (Left "Repository Markdown must be UTF-8.")) Right (Text.decodeUtf8' bytes)
    pure (either (Left . Text.pack . show) id result)
 where
  maxMarkdownBytes = 2 * 1024 * 1024

safeRepositoryMarkdownPath :: Repository -> Text -> IO Bool
safeRepositoryMarkdownPath = safeRepoMarkdown

safeRepositoryMarkdownPathInRoot :: FilePath -> Text -> IO Bool
safeRepositoryMarkdownPathInRoot = safeRepoMarkdownInRoot

listLinkedWorktrees :: Repository -> IO [LinkedWorktree]
listLinkedWorktrees repo = do
  res <- tryGitOrIO (gitText repo ["worktree", "list", "--porcelain"])
  case res of
    Left _ -> pure []
    Right output -> do
      currentRoot <- canonicalizePath (repositoryRoot repo)
      let blocks = parseWorktreeBlocks (Text.lines output)
      valid <- fmap concat $ mapM (\(wtPath, wtBranch, isBare, isPrunable) -> do
        if isBare || isPrunable
          then pure []
          else do
            exists <- doesDirectoryExist wtPath
            if not exists then pure [] else do
              canon <- canonicalizePath wtPath
              if canon == currentRoot then pure [] else pure [(canon, wtBranch)]
        ) blocks
      let sorted = take 32 (sortOn fst valid)
      pure
        [ LinkedWorktree
            { worktreeKey = tshow idx <> "-" <> sanitizeKey (Text.pack (takeFileName wtRoot))
            , worktreeRoot = wtRoot
            , worktreeLabel = Text.pack (takeFileName wtRoot)
            , worktreeBranch = wtBranch
            }
        | (idx, (wtRoot, wtBranch)) <- zip [1 :: Int ..] sorted
        ]
 where
  sanitizeKey = Text.filter (\c -> isAlphaNum c || c == '-' || c == '_' || c == '.')
  parseWorktreeBlocks [] = []
  parseWorktreeBlocks ls =
    let (block, rest) = break (Text.null . Text.strip) ls
        after = dropWhile (Text.null . Text.strip) rest
    in maybe id (:) (parseBlock block) (parseWorktreeBlocks after)
  parseBlock ls = do
    pathLine <- find ("worktree " `Text.isPrefixOf`) ls
    let wtPath = Text.unpack (Text.drop 9 pathLine)
        wtBranch = do
          branchLine <- find ("branch " `Text.isPrefixOf`) ls
          let rawRef = Text.drop 7 branchLine
          pure (fromMaybe rawRef (Text.stripPrefix "refs/heads/" rawRef))
        isBare = any (== "bare") ls
        isPrunable = any ("prunable" `Text.isPrefixOf`) ls
    pure (wtPath, wtBranch, isBare, isPrunable)

listLocalBranches :: Repository -> IO [(Text, Text)]
listLocalBranches repo = do
  res <- tryGitOrIO (gitText repo ["for-each-ref", "--sort=-committerdate", "--format=%(refname:short)%09%(objectname)", "refs/heads/"])
  pure $ case res of
    Left _ -> []
    Right out ->
      [ (branch, sha)
      | line <- take 200 (Text.lines out)
      , [branch, sha] <- [Text.splitOn "\t" line]
      , not (Text.null branch)
      ]

findPathInLocalBranches :: Repository -> Text -> IO [(Text, Text)]
findPathInLocalBranches repo normPath = do
  branches <- listLocalBranches repo
  curBranchRes <- tryGitOrIO (Text.strip <$> gitText repo ["symbolic-ref", "--short", "HEAD"])
  let curBranch = either (const Nothing) (\b -> if Text.null b then Nothing else Just b) curBranchRes
      otherBranches = filter (\(b, _) -> Just b /= curBranch) branches
  if null otherBranches
    then pure []
    else do
      let specs = ["refs/heads/" <> b <> ":" <> normPath | (b, _) <- otherBranches]
      checkRes <- tryGitOrIO (gitTextInput repo ["cat-file", "--batch-check"] (Text.encodeUtf8 (Text.unlines specs)))
      pure $ case checkRes of
        Left _ -> []
        Right out ->
          [ branchEntry
          | (branchEntry, line) <- zip otherBranches (Text.lines out)
          , _ : "blob" : _ <- [Text.words line]
          ]

findPathInGitHistory :: Repository -> Text -> IO (Maybe GitFileHistory)
findPathInGitHistory repo normPath = do
  logRes <- tryGitOrIO (gitText repo ["log", "-n", "1", "--format=%H%x09%P%x09%aI%x09%s", "--", Text.unpack normPath])
  case logRes of
    Left _ -> pure Nothing
    Right out -> case Text.lines out of
      (line : _) -> case Text.splitOn "\t" line of
        [sha, parentsText, date, subject] | Text.length sha == 40 -> do
          statusRes <- tryGitOrIO (gitText repo ["show", "--name-status", "--find-renames", "--format=", Text.unpack sha])
          let statusLines = either (const []) Text.lines statusRes
              renameTarget = listToMaybe
                [ newP
                | sl <- statusLines
                , (code : oldP : newP : _) <- [Text.splitOn "\t" sl]
                , "R" `Text.isPrefixOf` code
                , oldP == normPath
                ]
              wasDeleted = any (\sl -> case Text.splitOn "\t" sl of
                ("D" : oldP : _) -> oldP == normPath
                _ -> False) statusLines
          case renameTarget of
            Just newPath | isRepoMarkdownPath newPath ->
              pure (Just (HistoryRenamed sha date subject newPath))
            _ | wasDeleted -> case Text.words parentsText of
                (parentSha : _) -> do
                  hasBlob <- gitObjectIsBlob repo (parentSha <> ":" <> normPath)
                  pure (if hasBlob then Just (HistoryDeleted sha parentSha date subject) else Nothing)
                [] -> pure Nothing
            _ -> do
              hasBlob <- gitObjectIsBlob repo (sha <> ":" <> normPath)
              pure (if hasBlob then Just (HistoryRevision sha date subject) else Nothing)
        _ -> pure Nothing
      [] -> pure Nothing

gitObjectIsBlob :: Repository -> Text -> IO Bool
gitObjectIsBlob repo spec = do
  res <- tryGitOrIO (Text.strip <$> gitText repo ["cat-file", "-t", Text.unpack spec])
  pure (res == Right "blob")

data GitRefKind
  = GitRefLocalBranch !Text
  | GitRefCommit
  deriving stock (Eq, Show)

data ResolvedGitFileRef = ResolvedGitFileRef
  { rgfSpec :: !Text
  , rgfKind :: !GitRefKind
  , rgfSha :: !Text
  }
  deriving stock (Eq, Show)

validateGitFileRef :: Repository -> Text -> IO (Maybe ResolvedGitFileRef)
validateGitFileRef repo rawRef
  | Text.null rawRef || "-" `Text.isPrefixOf` rawRef || Text.any isSpace rawRef ||
    "refs/gremlin/" `Text.isPrefixOf` rawRef || ".." `Text.isInfixOf` rawRef || "@{" `Text.isInfixOf` rawRef =
      pure Nothing
  | otherwise = do
      branches <- listLocalBranches repo
      case lookup rawRef branches of
        Just sha -> pure (Just (ResolvedGitFileRef ("refs/heads/" <> rawRef) (GitRefLocalBranch rawRef) sha))
        Nothing ->
          let lower = Text.toLower rawRef
          in if Text.length lower >= 7 && Text.length lower <= 40 && Text.all isLowerHexChar lower
               then do
                 summaries <- resolveCommitSummaries repo [lower]
                 case Map.lookup lower summaries of
                   Just CommitSummary {..} ->
                     pure (Just (ResolvedGitFileRef commitFullSha GitRefCommit commitFullSha))
                   Nothing -> pure Nothing
               else pure Nothing

readGitMarkdownBlob :: Repository -> Text -> Text -> IO (Either Text Text)
readGitMarkdownBlob repo refSpec normPath = do
  let spec = Text.unpack (refSpec <> ":" <> normPath)
  sizeRes <- tryGitOrIO (Text.strip <$> gitText repo ["cat-file", "-s", spec])
  case sizeRes of
    Left _ -> pure (Left "File does not exist at this Git revision.")
    Right sizeText -> case readMaybe (Text.unpack sizeText) :: Maybe Integer of
      Nothing -> pure (Left "Could not read Git blob size.")
      Just size | size > maxMarkdownBytes ->
        pure (Left "Repository Markdown files larger than 2 MiB are not rendered.")
      Just _ -> do
        bytesRes <- tryGitOrIO (gitBytes repo ["cat-file", "blob", spec])
        pure $ case bytesRes of
          Left _ -> Left "Could not read file from Git."
          Right bytes -> either (const (Left "Repository Markdown must be UTF-8.")) Right (Text.decodeUtf8' bytes)
 where
  maxMarkdownBytes = 2 * 1024 * 1024

previewEndpoint :: Repository -> Database -> [Lease] -> [Text] -> Maybe Text -> Maybe Text -> IO Response
previewEndpoint repo database leases markdown maybeKind maybeId = case (maybeKind, mfilter (not . Text.null) (Text.strip <$> maybeId)) of
  (Just "issue", Just ident) -> do
    rows <- query database
      "SELECT id,title,body,status,updated_at,archived_at,removed_at FROM issues WHERE id=? LIMIT 1"
      [SqlText ident]
    case rows of
      [[SqlText iid, SqlText title, SqlText body, SqlText st, SqlText updated, archivedAt, SqlNull]] -> do
        tagRows <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag" [SqlText iid]
        let tags = [t | [SqlText t] <- tagRows]
            issueClaims = [leaseAgentId l | l <- leases, leaseIssue l == iid]
            excerpt = summarize (markdownPlainText body)
        pure $ jsonResponse status200 $ object
          [ "kind" .= ("issue" :: Text)
          , "id" .= iid
          , "short_id" .= Text.take 8 iid
          , "title" .= title
          , "status" .= st
          , "status_label" .= statusLabel st
          , "status_class" .= statusClass st
          , "archived" .= (archivedAt /= SqlNull)
          , "tags" .= tags
          , "claims" .= issueClaims
          , "excerpt" .= excerpt
          , "updated_at" .= displayTimestamp updated
          ]
      [[SqlText iid, _, _, _, _, _, SqlText removedAt]] ->
        pure $ jsonResponse status200 $ object
          [ "kind" .= ("issue" :: Text)
          , "id" .= iid
          , "short_id" .= Text.take 8 iid
          , "title" .= ("Removed issue" :: Text)
          , "status" .= ("cancelled" :: Text)
          , "status_label" .= ("Removed" :: Text)
          , "status_class" .= ("cancelled" :: Text)
          , "archived" .= False
          , "tags" .= ([] :: [Text])
          , "claims" .= ([] :: [Text])
          , "excerpt" .= ("Removed " <> displayTimestamp removedAt)
          , "updated_at" .= displayTimestamp removedAt
          ]
      _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))

  (Just "doc", Just ident) -> do
    rows <- query database
      "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE id=? LIMIT 1"
      [SqlText ident]
    case rows of
      [[SqlText did, SqlText path, SqlText title, SqlText content, SqlText updated]] -> do
        let displayTitle = if Text.null title then lastPathPart path else title
            excerpt = summarize (markdownPlainText (stripDuplicateLeadingHeading displayTitle content))
        pure $ jsonResponse status200 $ object
          [ "kind" .= ("doc" :: Text)
          , "id" .= did
          , "short_id" .= Text.take 8 did
          , "title" .= displayTitle
          , "path" .= path
          , "excerpt" .= excerpt
          , "updated_at" .= displayTimestamp updated
          ]
      _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))

  (Just "commit", Just rawSha) -> do
    let sha = Text.toLower rawSha
    if Text.length sha < 7 || Text.length sha > 40 || not (Text.all isHexDigit sha)
      then pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))
      else do
        metaRes <- tryGitOrIO $ gitText repo
          ["show", "-s", "--format=%H%n%an%n%ae%n%aI%n%s%n%b", Text.unpack sha]
        case metaRes of
          Right out -> case Text.lines out of
            (fullSha : authorName : authorEmail : authorDate : subject : bodyLines)
              | not (isInternalEventCommit authorEmail subject) -> do
                  let bodyText = Text.strip (Text.unlines bodyLines)
                      excerpt = if Text.null bodyText then "" else summarize (markdownPlainText bodyText)
                  pure $ jsonResponse status200 $ object
                    [ "kind" .= ("commit" :: Text)
                    , "id" .= fullSha
                    , "short_id" .= Text.take 8 fullSha
                    , "title" .= subject
                    , "author" .= authorName
                    , "date" .= displayTimestamp authorDate
                    , "excerpt" .= excerpt
                    ]
            _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))
          Left _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))

  (Just "file", Just rawPath) -> case normalizePortablePath rawPath of
    Just normPath | isRepoMarkdownPath normPath -> do
      let tracked = normPath `elem` markdown
      onDisk <- if tracked then pure True else safeRepositoryMarkdownPath repo normPath
      if onDisk
        then do
          res <- readRepositoryMarkdown repo normPath
          case res of
            Right content -> do
              let displayTitle = lastPathPart normPath
                  excerpt = summarize (markdownPlainText (stripDuplicateLeadingHeading displayTitle content))
              pure $ jsonResponse status200 $ object
                [ "kind" .= ("file" :: Text)
                , "id" .= normPath
                , "title" .= displayTitle
                , "path" .= normPath
                , "gitignored" .= (not tracked)
                , "missing" .= False
                , "excerpt" .= excerpt
                ]
            Left msg ->
              pure $ jsonResponse status200 $ object
                [ "kind" .= ("file" :: Text)
                , "id" .= normPath
                , "title" .= lastPathPart normPath
                , "path" .= normPath
                , "gitignored" .= (not tracked)
                , "missing" .= True
                , "excerpt" .= msg
                ]
        else do
          docRows <- query database
            "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE path=? LIMIT 1"
            [SqlText ("gremlin:/" <> normPath)]
          case docRows of
            [[SqlText did, SqlText dpath, SqlText title, SqlText content, SqlText updated]] -> do
              let displayTitle = if Text.null title then lastPathPart dpath else title
                  excerpt = summarize (markdownPlainText (stripDuplicateLeadingHeading displayTitle content))
              pure $ jsonResponse status200 $ object
                [ "kind" .= ("doc" :: Text)
                , "id" .= did
                , "short_id" .= Text.take 8 did
                , "title" .= displayTitle
                , "path" .= dpath
                , "excerpt" .= excerpt
                , "updated_at" .= displayTimestamp updated
                ]
            _ -> pure $ jsonResponse status200 $ object
              [ "kind" .= ("file" :: Text)
              , "id" .= normPath
              , "title" .= lastPathPart normPath
              , "path" .= normPath
              , "gitignored" .= False
              , "missing" .= True
              , "excerpt" .= ("Not in current checkout — click to check other branches, Git history, or sibling worktrees." :: Text)
              ]
    _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))

  (Just "tag", Just tagName) -> do
    countRows <- query database
      ("SELECT SUM(CASE WHEN i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') THEN 1 ELSE 0 END)," <>
       "COUNT(*) FROM issue_tags t JOIN issues i ON i.id=t.issue_id WHERE i.removed_at IS NULL AND t.tag=?")
      [SqlText tagName]
    sampleRows <- query database
      ("SELECT i.id,i.title,i.status FROM issue_tags t JOIN issues i ON i.id=t.issue_id " <>
       "WHERE i.removed_at IS NULL AND i.archived_at IS NULL AND t.tag=? " <>
       "ORDER BY CASE WHEN i.status IN ('done','cancelled') THEN 1 ELSE 0 END, " <> statusOrderSql <> ", i.updated_at DESC LIMIT 4")
      [SqlText tagName]
    let (openCount, totalCount) = case countRows of
          [[SqlInteger o, SqlInteger tot]] -> (o, tot)
          [[SqlNull, SqlInteger tot]] -> (0, tot)
          _ -> (0, 0)
        issuesJson =
          [ object
              [ "id" .= iid
              , "short_id" .= Text.take 8 iid
              , "title" .= title
              , "status" .= st
              , "status_label" .= statusLabel st
              , "status_class" .= statusClass st
              ]
          | [SqlText iid, SqlText title, SqlText st] <- sampleRows
          ]
    pure $ jsonResponse status200 $ object
      [ "kind" .= ("tag" :: Text)
      , "id" .= tagName
      , "title" .= tagName
      , "open_count" .= openCount
      , "total_count" .= totalCount
      , "issues" .= issuesJson
      ]

  _ -> pure (jsonResponse status400 (object ["error" .= ("invalid_preview_request" :: Text)]))

data IssueBacklinkOrigin = IssueBacklinkOrigin
  { originInDescription :: !Bool
  , originCommentCount :: !Int
  , originCreationCommit :: !Bool
  }
  deriving stock (Eq, Show)

issueBacklinkOriginText :: IssueBacklinkOrigin -> Text
issueBacklinkOriginText IssueBacklinkOrigin {..} =
  Text.intercalate " & " $
    [ "description" | originInDescription ] <>
    [ if originCommentCount == 1 then "comment" else tshow originCommentCount <> " comments" | originCommentCount > 0 ] <>
    [ "creation commit" | originCreationCommit ]

issueBacklinkHref :: Text -> IssueBacklinkOrigin -> Text
issueBacklinkHref blIssueId IssueBacklinkOrigin {..} =
  if originCommentCount > 0 && not originInDescription
    then "/issue/" <> urlComponent blIssueId <> "#comments"
    else "/issue/" <> urlComponent blIssueId

issueBacklinkWherePhrase :: IssueBacklinkOrigin -> Text
issueBacklinkWherePhrase origin@IssueBacklinkOrigin {..}
  | originCreationCommit && not originInDescription && originCommentCount == 0 = "created at commit"
  | otherwise = "in " <> issueBacklinkOriginText origin

data BacklinkItem
  = IssueBacklink !Text !Text !Text !Bool !IssueBacklinkOrigin !Text !Text
  | DocBacklink !Text !Text !Text !Text !Text !Text
  deriving stock (Eq, Show)

findBacklinks :: Database -> Text -> Text -> Maybe Text -> IO [BacklinkItem]
findBacklinks database targetKind targetId maybeDocPath = do
  let lowerTarget = Text.toLower targetId
      minHexLen = if targetKind == "commit" then 7 else 8
      maxHexLen = if targetKind == "commit" then 40 else 32
      shortId = Text.take minHexLen lowerTarget
      hasShortId = Text.length shortId == minHexLen && Text.all isLowerHexChar shortId
      bareDocPath = maybeDocPath >>= \p ->
        let stripped = fromMaybe p (Text.stripPrefix "gremlin:/" p)
        in if Text.null stripped then Nothing else Just stripped
      escapeFts s = "\"" <> Text.replace "\"" "\"\"" s <> "\""
      ftsTerms =
        [ escapeFts shortId <> "*" | hasShortId ] <>
        [ escapeFts bp | Just bp <- [bareDocPath] ]
      ftsQuery = Text.intercalate " OR " ftsTerms
      excludeIssueId = if targetKind == "issue" then targetId else ""
      excludeDocId = if targetKind == "doc" then targetId else ""
  if null ftsTerms
    then pure []
    else do
      -- 1. Candidate issue bodies (via FTS5 search_index with INSTR fallback)
      issueBodyRows <- do
        res <- tryDatabaseOrIO $ query database
          ("SELECT i.id,i.title,i.status,i.archived_at,i.body,i.updated_at " <>
           "FROM search_index s JOIN issues i ON i.id=s.entity_id " <>
           "WHERE s.entity_type='issue' AND search_index MATCH ? AND i.removed_at IS NULL AND i.id<>? LIMIT 80")
          [SqlText ftsQuery, SqlText excludeIssueId]
        case res of
          Right rs -> pure rs
          Left _ -> query database
            ("SELECT id,title,status,archived_at,body,updated_at FROM issues " <>
             "WHERE removed_at IS NULL AND id<>? AND (INSTR(lower(body),?)>0 OR (?<>'' AND INSTR(body,?)>0)) LIMIT 80")
            [SqlText excludeIssueId, SqlText shortId, SqlText (fromMaybe "" bareDocPath), SqlText (fromMaybe "" bareDocPath)]

      -- 1b. For commits, also include issues whose creation_commit matches this commit
      creationCommitRows <- if targetKind == "commit"
        then query database
          "SELECT id,title,status,archived_at,updated_at FROM issues WHERE removed_at IS NULL AND lower(creation_commit)=? LIMIT 40"
          [SqlText lowerTarget]
        else pure []

      -- 2. Candidate issue comments (issue_comments is not in search_index)
      commentRows <- query database
        ("SELECT c.issue_id,i.title,i.status,i.archived_at,c.body,c.created_at " <>
         "FROM issue_comments c JOIN issues i ON i.id=c.issue_id " <>
         "WHERE i.removed_at IS NULL AND c.issue_id<>? AND " <>
         "(INSTR(lower(c.body),?)>0 OR (?<>'' AND INSTR(c.body,?)>0)) " <>
         "ORDER BY c.created_at DESC LIMIT 120")
        [SqlText excludeIssueId, SqlText shortId, SqlText (fromMaybe "" bareDocPath), SqlText (fromMaybe "" bareDocPath)]

      let bodyHits = Map.fromList
            [ (iid, (title, st, arch /= SqlNull, True, 0 :: Int, False, snippet, upd))
            | [SqlText iid, SqlText title, SqlText st, arch, SqlText body, SqlText upd] <- issueBodyRows
            , Just snippet <- [extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath body]
            ]
          mergeComment acc [SqlText iid, SqlText title, SqlText st, arch, SqlText cBody, SqlText created] =
            case extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath cBody of
              Nothing -> acc
              Just snippet ->
                let combine (t, s, a, hasB, cCnt, hasC, existingSnip, prevTime) =
                      let bestSnip = if Text.null existingSnip then snippet else existingSnip
                          bestTime = max prevTime created
                      in (t, s, a, hasB, cCnt + 1, hasC, bestSnip, bestTime)
                    initial = (title, st, arch /= SqlNull, False, 1, False, snippet, created)
                in Map.insertWith (\_ old -> combine old) iid initial acc
          mergeComment acc _ = acc
          mergeCreation acc [SqlText iid, SqlText title, SqlText st, arch, SqlText upd] =
            let combine (t, s, a, hasB, cCnt, _, existingSnip, prevTime) =
                  (t, s, a, hasB, cCnt, True, existingSnip, max prevTime upd)
                initial = (title, st, arch /= SqlNull, False, 0, True, "", upd)
            in Map.insertWith (\_ old -> combine old) iid initial acc
          mergeCreation acc _ = acc
          mergedIssues = foldl' mergeCreation (foldl' mergeComment bodyHits commentRows) creationCommitRows
          issueBacklinks =
            [ IssueBacklink iid title st archived (IssueBacklinkOrigin hasB cCnt hasC) snip upd
            | (iid, (title, st, archived, hasB, cCnt, hasC, snip, upd)) <- Map.toList mergedIssues
            ]

      -- 3. Candidate documents (FTS5 + explicit references_index)
      docBodyRows <- do
        res <- tryDatabaseOrIO $ query database
          ("SELECT d.id,d.path,COALESCE(d.title,''),d.content,d.updated_at " <>
           "FROM search_index s JOIN documents d ON d.id=s.entity_id " <>
           "WHERE s.entity_type='doc' AND search_index MATCH ? AND d.id<>? LIMIT 80")
          [SqlText ftsQuery, SqlText excludeDocId]
        case res of
          Right rs -> pure rs
          Left _ -> query database
            ("SELECT id,path,COALESCE(title,''),content,updated_at FROM documents " <>
             "WHERE id<>? AND (INSTR(lower(content),?)>0 OR (?<>'' AND INSTR(content,?)>0)) LIMIT 80")
            [SqlText excludeDocId, SqlText shortId, SqlText (fromMaybe "" bareDocPath), SqlText (fromMaybe "" bareDocPath)]

      refDocRows <- query database
        ("SELECT d.id,d.path,COALESCE(d.title,''),d.updated_at,r.kind " <>
         "FROM references_index r JOIN documents d ON d.id=r.source_id " <>
         "WHERE r.source_type='doc' AND d.id<>? AND (r.target=? OR (?<>'' AND r.target=?)) LIMIT 40")
        [SqlText excludeDocId, SqlText targetId, SqlText (fromMaybe "" maybeDocPath), SqlText (fromMaybe "" maybeDocPath)]

      let docHits0 = Map.fromList
            [ (did, DocBacklink did path (if Text.null title then lastPathPart path else title) "document" snippet upd)
            | [SqlText did, SqlText path, SqlText title, SqlText content, SqlText upd] <- docBodyRows
            , Just snippet <- [extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath content]
            ]
          addRefDoc acc [SqlText did, SqlText path, SqlText title, SqlText upd, SqlText kind] =
            Map.insertWith (\_ existing -> existing) did
              (DocBacklink did path (if Text.null title then lastPathPart path else title) ("linked (" <> kind <> ")") "" upd)
              acc
          addRefDoc acc _ = acc
          docBacklinks = Map.elems (foldl' addRefDoc docHits0 refDocRows)

      let issueRank (IssueBacklink _ _ st arch _ _ upd) =
            let activeBucket :: Int
                activeBucket = if arch then 2 else if st `elem` ["done", "cancelled"] then 1 else 0
            in (0 :: Int, activeBucket, Down upd)
          issueRank (DocBacklink _ _ _ _ _ upd) = (1 :: Int, 0 :: Int, Down upd)
      pure (take 30 (sortOn issueRank (issueBacklinks <> docBacklinks)))

extractMentionSnippet :: Int -> Int -> Text -> Maybe Text -> Text -> Maybe Text
extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath rawText =
  case docPathMatch `orElse` hexIdMatch of
    Just idx -> Just (snippetAround rawText idx)
    Nothing -> Nothing
 where
  docPathMatch = case maybeDocPath of
    Nothing -> Nothing
    Just docPath ->
      let bare = fromMaybe docPath (Text.stripPrefix "gremlin:/" docPath)
      in findPathOccurrence docPath rawText `orElse`
         (if Text.null bare then Nothing else findPathOccurrence bare rawText)
  findPathOccurrence needle haystack = go 0 haystack
   where
    nLen = Text.length needle
    go offset remaining
      | Text.null remaining = Nothing
      | otherwise = case Text.breakOn needle remaining of
          (before, match)
            | Text.null match -> Nothing
            | otherwise ->
                let pos = offset + Text.length before
                    after = Text.drop nLen match
                    prevOk = case Text.unsnoc (Text.take pos haystack) of
                      Nothing -> True
                      Just (_, c) -> not (isPathChar c)
                    nextOk = case Text.uncons after of
                      Nothing -> True
                      Just (c, _) -> not (isPathChar c)
                in if prevOk && nextOk
                     then Just pos
                     else go (pos + 1) (Text.drop 1 match)
    isPathChar c = isAlphaNum c || c `elem` ("_/-." :: String)
  hexIdMatch
    | Text.length lowerTarget < minHexLen = Nothing
    | otherwise = go 0 rawText
   where
    shortPrefix = Text.take minHexLen lowerTarget
    go offset remaining
      | Text.null remaining = Nothing
      | otherwise = case Text.breakOn shortPrefix remaining of
          (before, match)
            | Text.null match -> Nothing
            | otherwise ->
                let pos = offset + Text.length before
                    prevOk = case Text.unsnoc (Text.take pos rawText) of
                      Nothing -> True
                      Just (_, c) -> not (isWordBoundaryChar c)
                    (hexRun, afterHex) = Text.span isLowerHexChar match
                    nextOk = case Text.uncons afterHex of
                      Nothing -> True
                      Just (c, _) -> not (isWordBoundaryChar c)
                    len = Text.length hexRun
                in if prevOk && nextOk && len >= minHexLen && len <= maxHexLen && hexRun `Text.isPrefixOf` lowerTarget
                     then Just pos
                     else go (pos + 1) (Text.drop 1 match)
  snippetAround text pos =
    let start = max 0 (pos - 55)
        window = Text.take 165 (Text.drop start text)
        cleaned = Text.unwords (Text.words (markdownPlainText window))
        prefix = if start > 0 then "…" else ""
        suffix = if start + 165 < Text.length text then "…" else ""
    in prefix <> cleaned <> suffix

backlinksSection :: Text -> Text -> [BacklinkItem] -> [FileMention] -> [ConversationMention] -> Text
backlinksSection _ _ [] [] [] = ""
backlinksSection targetType targetId items fileMentions convMentions =
  let total = length items + length fileMentions + length convMentions
      renderCapped groupKey renderFn xs =
        let (shown, rest) = splitAt 3 xs
            restHtml = if null rest then "" else
              "<details class='backlink-more' data-live-key='backlinks-more-" <> groupKey <> "'>" <>
              "<summary><span class='more-closed'>Show " <> tshow (length rest) <> " more…</span>" <>
              "<span class='more-open'>Show fewer</span></summary>" <>
              "<ul class='backlink-list'>" <> foldMap renderFn rest <> "</ul></details>"
        in "<ul class='backlink-list'>" <> foldMap renderFn shown <> "</ul>" <> restHtml
      renderGroup groupKey heading renderFn xs = if null xs then "" else
        "<details class='backlink-group' open data-live-key='backlinks-group-" <> groupKey <> "'>" <>
        "<summary class='backlink-subhead'><span class='backlink-chevron' aria-hidden='true'></span>" <>
        heading <> " <b>" <> tshow (length xs) <> "</b></summary>" <>
        renderCapped groupKey renderFn xs <> "</details>"
      gremlinList = renderGroup "gremlin" "Issues &amp; documents" renderBacklink items
      fileList = renderGroup "files" "Repository files" renderFileMention fileMentions
      convList = renderGroup "convs" "Agent conversations" renderConvMention convMentions
  in "<section class='detail-section backlinks-section' id='backlinks' data-live-key='backlinks-section'>" <>
     "<h2>Mentioned in <b>" <> tshow total <> "</b></h2>" <>
     gremlinList <> fileList <> convList <> "</section>"
 where
  renderBacklink (IssueBacklink blIssueId blIssueTitle blIssueStatus blIssueArchived blOrigin blSnippet blUpdatedAt) =
    let href = issueBacklinkHref blIssueId blOrigin
        archBadge = if blIssueArchived then "<span class='status status-archived'>Archived</span>" else ""
        whereTxt = issueBacklinkWherePhrase blOrigin
    in "<li class='backlink-item'><div class='backlink-top'><a class='backlink-link' href='" <> escape href <> "'>" <>
       statusBadge blIssueStatus <> archBadge <> "<strong>" <> escape blIssueTitle <> "</strong></a>" <>
       "<span class='backlink-meta'><code>" <> escape (Text.take 8 blIssueId) <> "</code> · " <>
       escape whereTxt <> " · " <> timeElement displayDate blUpdatedAt <> "</span></div>" <>
       (if Text.null blSnippet then "" else "<p class='backlink-snippet'>" <> escape blSnippet <> "</p>") <> "</li>"
  renderBacklink (DocBacklink blDocId blDocPath blDocTitle blWhere blSnippet blUpdatedAt) =
    "<li class='backlink-item'><div class='backlink-top'><a class='backlink-link' href='/doc/" <>
    escape (urlComponent blDocId) <> "'><span class='status status-backlog'>Doc</span><strong>" <>
    escape blDocTitle <> "</strong></a><span class='backlink-meta'><code>" <> escape blDocPath <>
    "</code> · " <> escape blWhere <> " · " <> timeElement displayDate blUpdatedAt <> "</span></div>" <>
    (if Text.null blSnippet then "" else "<p class='backlink-snippet'>" <> escape blSnippet <> "</p>") <> "</li>"
  renderFileMention FileMention {..} =
    let locText = fileMentionPath <> ":" <> tshow fileMentionLineNo
        cntMeta = if fileMentionCount > 1 then " · " <> tshow fileMentionCount <> " mentions" else ""
        headHtml = if isRepoMarkdownPath fileMentionPath
          then "<a class='backlink-link' href='/file?path=" <> escape (urlComponent fileMentionPath) <>
               "'><span class='status status-ready'>Doc</span><strong>" <> escape fileMentionPath <> "</strong></a>"
          else let badgeText = if fileMentionTier == TierProse then "Text" else "Code"
               in "<span class='backlink-file-label'><span class='status status-backlog'>" <> badgeText <>
                  "</span><code>" <> escape locText <> "</code>" <>
                  copyButton locText "Copy file path and line" <> "</span>"
        metaHtml = "<span class='backlink-meta'>line " <> tshow fileMentionLineNo <> cntMeta <> "</span>"
    in "<li class='backlink-item'><div class='backlink-top'>" <> headHtml <> metaHtml <> "</div>" <>
       (if Text.null fileMentionSnippet then "" else "<p class='backlink-snippet'><code>" <> escape fileMentionSnippet <> "</code></p>") <> "</li>"
  renderConvMention ConversationMention {..} =
    let srcLabel = conversationSourceLabel cmSource
        srcCls = "conv-badge conv-src-" <> cmSource
        runBadge = if cmStatus == "running" then "<span class='card-chip chip-claim'><span class='claim-dot'></span>Running</span>" else ""
        pinBadge = if cmPinned then "<span class='status status-impact'>Pinned</span>" else ""
        archBadge = if cmArchived then "<span class='status status-archived'>Archived</span>" else ""
        branchHtml = maybe "" (\b -> "<code>" <> escape b <> "</code>") cmGitBranch
        cntHtml = if cmMentionCount > 1 then " · " <> tshow cmMentionCount <> " mentions" else ""
        datesTip = Text.intercalate " · " $
          [ "Created " <> displayTimestamp t | Just t <- [cmCreatedAt] ] <>
          [ "Last messaged " <> displayTimestamp t | Just t <- [cmLastMessagedAt] ] <>
          [ "Last opened " <> displayTimestamp t | Just t <- [cmLastOpenedAt] ]
        dateHtml = case cmLastMessagedAt `orElse` cmCreatedAt of
          Just t -> "<span title='" <> escape datesTip <> "'>" <> timeElement displayDate t <> "</span>"
          Nothing -> ""
        targetQuery = "target_type=" <> urlComponent targetType <> "&target_id=" <> urlComponent targetId
        convHref cid extra = "/conversation/" <> urlComponent cmSource <> "/" <> urlComponent cid <>
          "?" <> targetQuery <> extra <> "#match"
        rootMentions = cmMatchConvId == cmConvId
        -- When only a subagent mentioned the target, show the path from the parent to that subagent.
        -- The parent link opens where it launched the branch; the subagent link opens the mention.
        titleHtml
          | rootMentions =
              "<a class='backlink-link' href='" <> escape (convHref cmConvId "") <> "'><strong>" <> escape cmTitle <> "</strong></a>"
          | otherwise =
              "<a class='backlink-link backlink-parent' href='" <>
              escape (convHref cmConvId ("&launched=" <> urlComponent cmMatchConvId)) <>
              "' title='Open where this conversation launched the subagent'>" <> escape cmTitle <> "</a>" <>
              "<span class='backlink-path-sep' aria-hidden='true'>›</span>" <>
              "<a class='backlink-link' href='" <> escape (convHref cmMatchConvId "") <>
              "' title='Subagent'><span class='conv-subagent-tag'>Subagent</span><strong>" <>
              escape cmMatchTitle <> "</strong></a>"
        otherSubagents = filter ((/= cmMatchConvId) . clConvId) cmSubagents
        subagentsHtml = if null otherSubagents then "" else
          let n = length otherSubagents
              label = "Also mentioned by " <> tshow n <> (if rootMentions then "" else " other") <>
                (if n == 1 then " subagent" else " subagents")
          in "<details class='backlink-subagents' data-live-key='backlink-subagents-" <> escape cmSource <> "-" <>
             escape cmConvId <> "'><summary>" <> label <> "</summary><ul>" <>
             foldMap (\ConversationLink {..} ->
               "<li><a href='" <> escape (convHref clConvId "") <> "'>" <> escape clTitle <> "</a>" <>
               maybe "" (\t -> " <span class='backlink-meta'>" <> timeElement displayDate t <> "</span>") clLastMessagedAt <>
               "</li>") otherSubagents <>
             "</ul></details>"
        openAppBtn = foldMap (\(lbl, deepUrl) ->
          "<a class='open-app-btn' href='" <> escape deepUrl <> "' title='Open in " <> escape lbl <> "'>Open in " <>
          escape lbl <> " ↗</a>") cmAppLinks
        resumeHtml = maybe "" (\cmd ->
          copyButton cmd ("Copy resume command: " <> cmd)) cmResumeCommand
        itemCls = "backlink-item" <> if cmArchived then " backlink-archived" else ""
        metaParts = filter (not . Text.null) [branchHtml, dateHtml]
        metaLine = Text.intercalate " · " metaParts <> cntHtml
    in "<li class='" <> itemCls <> "'><div class='backlink-top'><span class='backlink-conv-title'>" <>
       "<span class='" <> escape srcCls <> "'>" <> escape srcLabel <> "</span>" <>
       runBadge <> pinBadge <> archBadge <> titleHtml <> openAppBtn <>
       resumeHtml <> "</span><span class='backlink-meta'>" <> metaLine <> "</span></div>" <>
       (if Text.null cmSnippet then "" else "<p class='backlink-snippet'>" <> escape cmSnippet <> "</p>") <>
       subagentsHtml <> "</li>"

conversationSourceLabel :: Text -> Text
conversationSourceLabel "codex" = "Codex"
conversationSourceLabel "claude" = "Claude"
conversationSourceLabel "antigravity" = "Antigravity"
conversationSourceLabel "t3" = "T3 Code"
conversationSourceLabel other = other

conversationPage
  :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text]
  -> IORef Revisions -> Text -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Bool -> IO Response
conversationPage repos repo database leases refs markdown revisionRef repositoryId rawRoute maybeTType maybeTId maybeLaunched showAll = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let renderWith ws status title = html status . page revision repositoryId title repos repo ws NavRecord
      (srcPart, restPart) = Text.breakOn "/" rawRoute
      convIdPart = Text.drop 1 restPart
      maybeTarget = case (maybeTType, maybeTId) of
        (Just tt, Just tid) | not (Text.null tt) && not (Text.null tid) -> Just (tt, tid)
        _ -> Nothing
      backBreadcrumb = case maybeTarget of
        Just ("issue", iid) -> breadcrumb ("/issue/" <> urlComponent iid) ("Issue " <> Text.take 8 iid)
        Just ("doc", did) -> breadcrumb ("/doc/" <> urlComponent did) ("Document " <> Text.take 8 did)
        Just ("commit", sha) -> breadcrumb ("/commit/" <> urlComponent sha) ("Commit " <> Text.take 10 sha)
        _ -> breadcrumb "/" "Open work"
  if Text.null srcPart || Text.null convIdPart
    then pure $ renderWith workspace0 status404 "Conversation not found" $
      backBreadcrumb <> emptyState False "Conversation not found" "No valid conversation route was requested."
    else do
      detailRes <- loadConversationDetailFocused Nothing repositoryId srcPart convIdPart maybeTarget
        (mfilter (not . Text.null) maybeLaunched) showAll
      case detailRes of
        Left err -> pure $ renderWith workspace0 status404 "Conversation not found" $
          backBreadcrumb <> emptyState False "Conversation not found" (escape err)
        Right ConversationDetail {..} -> do
          let totalTurns = length cdTurns
              matchedSet = Set.fromList cdMatchedTurnIndices
              -- Window around the matching turn(s) when not showing all.
              (hiddenBefore, visibleTurns, hiddenAfter) =
                if showAll || null cdMatchedTurnIndices || (totalTurns <= 3 && not cdWindowClippedBefore && not cdWindowClippedAfter)
                  then (0, cdTurns, 0)
                  else
                    let firstHit = minimum cdMatchedTurnIndices
                        lastHit = maximum cdMatchedTurnIndices
                        -- Show the matched turn(s); if multiple scattered hits, show the first hit cleanly unless ?all=1.
                        focusEnd = if lastHit - firstHit <= 2 then lastHit else firstHit
                        beforeCount = length [t | t <- cdTurns, ctIndex t < firstHit]
                        shown = [t | t <- cdTurns, ctIndex t >= firstHit && ctIndex t <= focusEnd]
                        afterCount = length [t | t <- cdTurns, ctIndex t > focusEnd]
                    in (beforeCount, shown, afterCount)
              turnTexts = concat
                [ maybe [] pure (ctUserPrompt t) <> maybe [] pure (ctAssistantAnswer t)
                | t <- visibleTurns
                ]
          workspace <- withResolvedCommits repo workspace0 turnTexts
          let srcLabel = conversationSourceLabel cdSource
              srcCls = "conv-badge conv-src-" <> cdSource
              targetParams = case maybeTarget of
                Just (tt, tid) -> ["target_type=" <> urlComponent tt, "target_id=" <> urlComponent tid]
                Nothing -> []
              conversationHref cid params = "/conversation/" <> urlComponent cdSource <> "/" <> urlComponent cid <>
                (if null params then "" else "?" <> Text.intercalate "&" params)
              launchHref cid child = conversationHref cid (targetParams <> ["launched=" <> urlComponent child]) <> "#match"
              childHref cid = conversationHref cid targetParams <> (if isJust maybeTarget then "#match" else "")
              baseHref = conversationHref cdConvId
                (targetParams <> maybe [] (\c -> ["launched=" <> urlComponent c]) cdLaunchFocus)
              allHref = baseHref <> (if "?" `Text.isInfixOf` baseHref then "&all=1" else "?all=1") <> "#match"
              focusHref = baseHref
              childTitles = Map.fromList [(clConvId c, clTitle c) | c <- cdChildren]
              -- Each ancestor links to the turn where it launched the next conversation on the path.
              lineageHtml = if null cdLineage then "" else
                let nextHops = [(clConvId c, clTitle c) | c <- drop 1 cdLineage] <> [(cdConvId, cdTitle)]
                in "<nav class='conv-lineage' aria-label='Subagent lineage'><span class='conv-lineage-label'>Launched from</span>" <>
                   foldMap (\(ConversationLink {..}, (nextId, nextTitle)) ->
                     "<a href='" <> escape (launchHref clConvId nextId) <> "' title='Open the turn that launched " <>
                     escape nextTitle <> "'>" <> escape clTitle <>
                     "</a><span class='conv-lineage-sep' aria-hidden='true'>›</span>") (zip cdLineage nextHops) <>
                   "<span class='conv-lineage-current' aria-current='page'>" <> escape cdTitle <> "</span></nav>"
              childrenHtml = if null cdChildren then "" else
                let n = length cdChildren
                    openAttr = if n <= 5 then " open" else ""
                in "<details class='conv-children' data-live-key='conv-children'" <> openAttr <> "><summary>" <>
                   (if n == 1 then "1 subagent" else tshow n <> " subagents") <> " launched here</summary><ul>" <>
                   foldMap (\ConversationLink {..} ->
                     "<li><a class='conv-child-link' href='" <> escape (childHref clConvId) <> "'>" <> escape clTitle <> "</a>" <>
                     (if clStatus == "running" then "<span class='card-chip chip-claim'><span class='claim-dot'></span>Running</span>" else "") <>
                     maybe "" (\t -> "<span class='conv-child-meta'>" <> timeElement displayDate t <> "</span>") clLastMessagedAt <>
                     "<a class='conv-launch-link' href='" <> escape (launchHref cdConvId clConvId) <> "'>Launch point</a></li>") cdChildren <>
                   "</ul></details>"
              launchedHtml cids = foldMap (\cid ->
                "<div class='conv-launched'><span>Launched subagent</span><a href='" <> escape (childHref cid) <> "'>" <>
                escape (Map.findWithDefault cid cid childTitles) <> " →</a></div>") cids
              matchPill = if isJust cdLaunchFocus then "Launch point" else "Mention match"
              openBtn = case cdAppLinks of
                [] -> ""
                ((lbl, u) : rest) ->
                  "<a class='btn-primary' href='" <> escape u <> "'>Open in " <> escape lbl <> " ↗</a>" <>
                  foldMap (\(rLbl, rUrl) ->
                    "<a class='btn-secondary' href='" <> escape rUrl <> "'>Open in " <> escape rLbl <> " ↗</a>") rest
              resumeBtn = case cdResumeCommand of
                Just cmd -> "<button type='button' class='btn-secondary copy-btn conv-copy-btn' data-copy='" <>
                  escape cmd <> "' title='Copy CLI resume command'>Copy: <code>" <> escape cmd <> "</code></button>"
                Nothing -> ""
              statusBadges =
                (if cdStatus == "running" then "<span class='card-chip chip-claim'><span class='claim-dot'></span>Running</span>" else "") <>
                (if cdPinned then "<span class='status status-impact'>Pinned</span>" else "") <>
                (if cdArchived then "<span class='status status-archived'>Archived</span>" else "")
              metaItems = filter (not . Text.null)
                [ "<span class='id-with-copy'><code>" <> escape cdConvId <> "</code>" <> copyButton cdConvId "Copy conversation ID" <> "</span>"
                , maybe "" (\b -> "<span>Branch <code>" <> escape b <> "</code></span>") cdGitBranch
                , maybe "" (\m -> "<span>Model <code>" <> escape m <> "</code></span>") cdModel
                , maybe "" (\t -> "<span>Created " <> timeElement displayTimestamp t <> "</span>") cdCreatedAt
                , maybe "" (\t -> "<span>Last messaged " <> timeElement displayTimestamp t <> "</span>") cdLastMessagedAt
                , maybe "" (\t -> "<span>Last opened " <> timeElement displayTimestamp t <> "</span>") cdLastOpenedAt
                , "<span>" <> tshow totalTurns <> (if totalTurns == 1 then " turn" else " turns") <> "</span>"
                ]
              ellipsisBar clipped count dirLabel =
                if not clipped && count <= 0 then ""
                else
                  let labelTxt = if clipped
                        then (if dirLabel == "earlier" then "Earlier turns" else "Later turns")
                        else tshow count <> " " <> dirLabel <> " " <> (if count == 1 then "turn" else "turns")
                  in "<a class='conv-ellipsis' href='" <> escape allHref <> "'><span>…</span><strong>" <>
                     labelTxt <> "</strong><small>Show full conversation</small></a>"
              focusBar = if showAll && not (null cdMatchedTurnIndices) && totalTurns > 3
                then "<div class='conv-view-bar'><span>Showing all " <> tshow totalTurns <>
                     " turns</span><a class='btn-secondary' href='" <> escape focusHref <> "'>Focus matching turn</a></div>"
                else ""
              renderTurn ConversationTurn {..} =
                let isMatch = Set.member ctIndex matchedSet
                    turnIdAttr = if isMatch && Just ctIndex == listToMaybe cdMatchedTurnIndices then " id='match'" else ""
                    turnCls = "conv-turn" <> if isMatch then " conv-turn-match" else ""
                    userHtml = case ctUserPrompt of
                      Nothing -> ""
                      Just uTxt ->
                        let (msgCls, speakerLabel, metaChip) = case ctTriggerKind of
                              "task-notification" ->
                                ( "conv-msg conv-msg-notify"
                                , "Task notification"
                                , maybe "" (\m -> "<span class='conv-notify-meta'>" <> escape m <> "</span>") ctTriggerMeta
                                )
                              "command" ->
                                ( "conv-msg conv-msg-notify"
                                , "Command"
                                , ""
                                )
                              _ ->
                                ( "conv-msg conv-msg-user"
                                , "User"
                                , ""
                                )
                        in "<div class='" <> msgCls <> "'><header><strong>" <> speakerLabel <> "</strong>" <>
                           metaChip <>
                           maybe "" (timeElement displayTimestamp) ctUserAt <>
                           "</header><div class='markdown'>" <>
                           renderWorkspaceMarkdownAt 3 workspace Nothing uTxt <> "</div></div>"
                    traceCountParts =
                      [ tshow (length ctThoughts) <> (if length ctThoughts == 1 then " thought" else " thoughts") | not (null ctThoughts) ] <>
                      [ tshow (length ctToolCalls) <> (if length ctToolCalls == 1 then " tool call" else " tool calls") | not (null ctToolCalls) ]
                    traceHtml = if null ctThoughts && null ctToolCalls then "" else
                      "<details class='conv-trace'><summary>" <> Text.intercalate " · " traceCountParts <> "</summary>" <>
                      "<div class='conv-trace-body'>" <>
                      foldMap (\th -> "<div class='conv-thought'><span class='conv-trace-label'>Thought</span><pre>" <>
                        escape th <> "</pre></div>") ctThoughts <>
                      foldMap (\(nm, body) -> "<div class='conv-tool'><span class='conv-trace-label'>" <> escape nm <>
                        "</span><pre>" <> escape body <> "</pre></div>") ctToolCalls <>
                      "</div></details>"
                    ansHtml = case ctAssistantAnswer of
                      Nothing -> ""
                      Just aTxt ->
                        "<div class='conv-msg conv-msg-assistant'><header><strong>" <> escape srcLabel <> "</strong>" <>
                        maybe "" (timeElement displayTimestamp) ctAssistantAt <>
                        "</header><div class='markdown'>" <>
                        renderWorkspaceMarkdownAt 3 workspace Nothing aTxt <> "</div></div>"
                in "<section class='" <> turnCls <> "'" <> turnIdAttr <> ">" <>
                   "<div class='conv-turn-label'>Turn " <> tshow ctIndex <>
                   (if isMatch then " · <span class='conv-match-pill'>" <> matchPill <> "</span>" else "") <>
                   "</div>" <> userHtml <> traceHtml <> launchedHtml ctLaunched <> ansHtml <> "</section>"
              turnsHtml = if null visibleTurns
                then emptyState False "No readable turns found" "The local transcript may have been removed or contains only tool telemetry."
                else focusBar <> ellipsisBar cdWindowClippedBefore hiddenBefore "earlier" <>
                     foldMap renderTurn visibleTurns <>
                     ellipsisBar cdWindowClippedAfter hiddenAfter "later"
          pure $ renderWith workspace status200 cdTitle $
            backBreadcrumb <> lineageHtml <>
            "<header class='record-header'><div class='record-title'><p class='eyebrow'><span class='" <>
            escape srcCls <> "'>" <> escape srcLabel <> "</span> " <>
            (if cdIsSubagent then "Subagent" else "Conversation") <> "</p><h1>" <>
            escape cdTitle <> "</h1></div><div class='record-status'>" <> statusBadges <> openBtn <> "</div>" <>
            "<p class='record-meta'>" <> mconcat metaItems <> "</p>" <>
            (if Text.null resumeBtn then "" else "<div class='conv-actions'>" <> resumeBtn <> "</div>") <>
            "</header>" <> childrenHtml <>
            "<div class='conv-thread'>" <> turnsHtml <> "</div>"

searchEndpoint :: Repository -> Database -> [Text] -> Maybe Text -> IO Response
searchEndpoint repo database markdown maybeQ = do
  let q = Text.strip (fromMaybe "" maybeQ)
  results <- searchWorkspaceResults repo database markdown q
  pure $ jsonResponse status200 $ object
    [ "query" .= q
    , "results" .= results
    ]

searchWorkspaceResults :: Repository -> Database -> [Text] -> Text -> IO [Value]
searchWorkspaceResults repo database markdown rawQuery = do
  let q = Text.strip rawQuery
      qLower = Text.toLower q
      terms = filter (not . Text.null) (Text.words q)
  if Text.null q
    then do
      recentIssues <- query database
        ("SELECT id,title,status FROM issues WHERE removed_at IS NULL AND archived_at IS NULL " <>
         "AND status NOT IN ('done','cancelled') ORDER BY updated_at DESC LIMIT 5") []
      recentDocs <- query database
        "SELECT id,path,COALESCE(title,'') FROM documents ORDER BY updated_at DESC LIMIT 4" []
      let issueResults =
            [ object
                [ "kind" .= ("issue" :: Text)
                , "id" .= iid
                , "short_id" .= Text.take 8 iid
                , "title" .= title
                , "subtitle" .= statusLabel st
                , "status_label" .= statusLabel st
                , "status_class" .= statusClass st
                , "href" .= ("/issue/" <> urlComponent iid)
                ]
            | [SqlText iid, SqlText title, SqlText st] <- recentIssues
            ]
          docResults =
            [ object
                [ "kind" .= ("doc" :: Text)
                , "id" .= did
                , "short_id" .= Text.take 8 did
                , "title" .= (if Text.null title then lastPathPart path else title)
                , "subtitle" .= path
                , "href" .= ("/doc/" <> urlComponent did)
                ]
            | [SqlText did, SqlText path, SqlText title] <- recentDocs
            ]
          fileResults =
            [ object
                [ "kind" .= ("file" :: Text)
                , "id" .= path
                , "title" .= lastPathPart path
                , "subtitle" .= path
                , "href" .= ("/file?path=" <> urlComponent path)
                ]
            | path <- take 4 markdown
            ]
      pure (issueResults <> docResults <> fileResults)
    else do
      -- 1. Commit hit (when query is a single 7-40 lower-hex token)
      commitResults <-
        if length terms == 1 && Text.length qLower >= 7 && Text.length qLower <= 40 && Text.all isLowerHexChar qLower
          then do
            summaries <- resolveCommitSummaries repo [qLower]
            pure $ case Map.lookup qLower summaries of
              Just CommitSummary {..} ->
                [ object
                    [ "kind" .= ("commit" :: Text)
                    , "id" .= commitFullSha
                    , "short_id" .= Text.take 8 commitFullSha
                    , "title" .= commitSubject
                    , "subtitle" .= ("Git commit " <> Text.take 12 commitFullSha)
                    , "href" .= ("/commit/" <> urlComponent commitFullSha)
                    ]
                ]
              Nothing -> []
          else pure []

      let ftsQuery = Text.intercalate " AND "
            [ "\"" <> Text.replace "\"" "\"\"" t <> "\"*" | t <- take 8 terms ]
          likePat = "%" <> escapeLike qLower <> "%"
          prefixPat = escapeLike qLower <> "%"

      -- 2. Issues (ID prefix + FTS5 + title substring)
      idIssueRows <- query database
        ("SELECT id,title,status,archived_at,updated_at FROM issues " <>
         "WHERE removed_at IS NULL AND lower(id) LIKE ? ESCAPE '\\' LIMIT 6")
        [SqlText prefixPat]
      ftsIssueRows <- do
        res <- tryDatabaseOrIO $ query database
          ("SELECT i.id,i.title,i.status,i.archived_at,i.updated_at " <>
           "FROM search_index s JOIN issues i ON i.id=s.entity_id " <>
           "WHERE s.entity_type='issue' AND search_index MATCH ? AND i.removed_at IS NULL " <>
           "ORDER BY rank LIMIT 12")
          [SqlText ftsQuery]
        pure (either (const []) id res)
      likeIssueRows <- query database
        ("SELECT id,title,status,archived_at,updated_at FROM issues " <>
         "WHERE removed_at IS NULL AND lower(title) LIKE ? ESCAPE '\\' " <>
         "ORDER BY updated_at DESC LIMIT 10")
        [SqlText likePat]

      let dedupIssues = Map.elems $ Map.fromListWith (\_ old -> old)
            [ (iid, (rankBoost, iid, title, st, arch /= SqlNull, upd))
            | (rankBoost, row) <-
                [(0 :: Int, r) | r <- idIssueRows] <>
                [(1 :: Int, r) | r <- likeIssueRows] <>
                [(2 :: Int, r) | r <- ftsIssueRows]
            , [SqlText iid, SqlText title, SqlText st, arch, SqlText upd] <- [row]
            ]
          sortedIssues = take 8 $ sortOn (\(_, _, _, st, arch, upd) ->
            let activeBucket :: Int
                activeBucket = if arch then 2 else if st `elem` ["done", "cancelled"] then 1 else 0
            in (activeBucket, Down upd)) $ sortOn (\(b, _, _, _, _, _) -> b) dedupIssues

      -- Fetch tags for the top matched issues
      issueTagPairs <- concat <$> mapM (\(_, iid, _, _, _, _) -> do
        tRows <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag LIMIT 4" [SqlText iid]
        pure [(iid, [t | [SqlText t] <- tRows])]) sortedIssues
      let issueTagMap = Map.fromList issueTagPairs
          issueResults =
            [ object
                [ "kind" .= ("issue" :: Text)
                , "id" .= iid
                , "short_id" .= Text.take 8 iid
                , "title" .= title
                , "subtitle" .=
                    let ts = Map.findWithDefault [] iid issueTagMap
                        tagPart = if null ts then "" else " · " <> Text.intercalate " " (map ("#" <>) ts)
                        archPart = if arch then " · Archived" else ""
                    in statusLabel st <> archPart <> tagPart
                , "status_label" .= statusLabel st
                , "status_class" .= statusClass st
                , "href" .= ("/issue/" <> urlComponent iid)
                ]
            | (_, iid, title, st, arch, _) <- sortedIssues
            ]

      -- 3. Gremlin Docs (ID prefix + path/title substring + FTS5)
      likeDocRows <- query database
        ("SELECT id,path,COALESCE(title,''),updated_at FROM documents " <>
         "WHERE lower(id) LIKE ? ESCAPE '\\' OR lower(path) LIKE ? ESCAPE '\\' OR lower(COALESCE(title,'')) LIKE ? ESCAPE '\\' " <>
         "ORDER BY updated_at DESC LIMIT 8")
        [SqlText prefixPat, SqlText likePat, SqlText likePat]
      ftsDocRows <- do
        res <- tryDatabaseOrIO $ query database
          ("SELECT d.id,d.path,COALESCE(d.title,''),d.updated_at " <>
           "FROM search_index s JOIN documents d ON d.id=s.entity_id " <>
           "WHERE s.entity_type='doc' AND search_index MATCH ? ORDER BY rank LIMIT 8")
          [SqlText ftsQuery]
        pure (either (const []) id res)
      let dedupDocs = take 6 $ Map.elems $ Map.fromListWith (\_ old -> old)
            [ (did, (did, path, if Text.null title then lastPathPart path else title))
            | [SqlText did, SqlText path, SqlText title, _] <- likeDocRows <> ftsDocRows
            ]
          docResults =
            [ object
                [ "kind" .= ("doc" :: Text)
                , "id" .= did
                , "short_id" .= Text.take 8 did
                , "title" .= title
                , "subtitle" .= path
                , "href" .= ("/doc/" <> urlComponent did)
                ]
            | (did, path, title) <- dedupDocs
            ]

      -- 4. Repository Markdown files (in-memory multi-term match, basename hits ranked first)
      let foldedTerms = map Text.toCaseFold terms
          matchingFiles =
            [ (baseScore, path)
            | path <- markdown
            , let foldedPath = Text.toCaseFold path
                  foldedBase = Text.toCaseFold (lastPathPart path)
            , all (`Text.isInfixOf` foldedPath) foldedTerms
            , let baseScore :: Int
                  baseScore = if all (`Text.isInfixOf` foldedBase) foldedTerms then 0 else 1
            ]
          fileResults =
            [ object
                [ "kind" .= ("file" :: Text)
                , "id" .= path
                , "title" .= lastPathPart path
                , "subtitle" .= path
                , "href" .= ("/file?path=" <> urlComponent path)
                ]
            | (_, path) <- take 6 (sortOn fst matchingFiles)
            ]

      -- 5. Tags
      let tagQuery = fromMaybe qLower (Text.stripPrefix "#" qLower)
          tagLike = "%" <> escapeLike tagQuery <> "%"
      tagRows <- if Text.null tagQuery then pure [] else query database
        ("SELECT t.tag, SUM(CASE WHEN i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') THEN 1 ELSE 0 END), COUNT(*) " <>
         "FROM issue_tags t JOIN issues i ON i.id=t.issue_id " <>
         "WHERE i.removed_at IS NULL AND lower(t.tag) LIKE ? ESCAPE '\\' " <>
         "GROUP BY t.tag ORDER BY CASE WHEN lower(t.tag)=? THEN 0 ELSE 1 END, 2 DESC, t.tag LIMIT 4")
        [SqlText tagLike, SqlText tagQuery]
      let tagResults =
            [ object
                [ "kind" .= ("tag" :: Text)
                , "id" .= tagName
                , "title" .= ("#" <> tagName)
                , "subtitle" .= (tshow openC <> " open" <> if totC > openC then " · " <> tshow totC <> " total" else "")
                , "href" .= ("/?tag=" <> urlComponent tagName)
                ]
            | [SqlText tagName, openVal, SqlInteger totC] <- tagRows
            , let openC = case openVal of SqlInteger n -> n; _ -> 0
            ]

      pure (commitResults <> issueResults <> docResults <> fileResults <> tagResults)
 where
  escapeLike = Text.replace "_" "\\_" . Text.replace "%" "\\%" . Text.replace "\\" "\\\\"

page :: Text -> Text -> Text -> [WatchedRepo] -> Repository -> Workspace -> NavLocation -> Text -> Text
page revision repositoryId title repos repo workspace location content =
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>" <>
  escape title <> " · Gremlin</title><link rel='icon' href='/assets/gremlin-icon.png?v=2'>" <>
  "<script src='/theme.js'></script><link rel='stylesheet' href='/assets/editor.css'><style>" <> styles <>
  "</style><script src='/live.js' data-revision='" <> escape revision <>
  "' data-repository='" <> escape repositoryId <>
  "' defer></script><script src='/assets/editor.js' defer></script></head><body><a class='skip-link' href='#main'>Skip to workspace</a>" <>
  -- The narrow-screen navigation drawer works without JavaScript via the checkbox,
  -- while live.js wires the accessible button in topbar.
  "<input type='checkbox' id='nav-toggle' class='nav-toggle' aria-hidden='true' tabindex='-1'>" <>
  topbar repos repo <> "<div class='app-layout'>" <>
  sidebar workspace location <> "<main id='main' class='workspace'>" <> content <>
  "</main></div>" <> keyboardHelpDialog <> commandPaletteDialog <>
  "<div class='hover-preview' id='hover-preview' role='tooltip' hidden></div></body></html>"

commandPaletteDialog :: Text
commandPaletteDialog =
  "<div class='cmd-palette' id='cmd-palette' role='dialog' aria-modal='true' aria-label='Quick jump' hidden>" <>
  "<div class='cmd-palette-card'>" <>
  "<div class='cmd-palette-input-row'>" <>
  "<span class='cmd-palette-icon' aria-hidden='true'>⌕</span>" <>
  "<input id='cmd-palette-input' type='search' autocomplete='off' spellcheck='false' placeholder='Jump to issue, doc, file, tag, or commit…' aria-label='Quick jump search'>" <>
  "<kbd>Esc</kbd></div>" <>
  "<ul class='cmd-palette-results' id='cmd-palette-results' role='listbox'></ul>" <>
  "<footer class='cmd-palette-foot'><span><kbd>↑</kbd><kbd>↓</kbd> navigate</span><span><kbd>Enter</kbd> open</span><span><kbd>⌘</kbd><kbd>Enter</kbd> new tab</span></footer>" <>
  "</div></div>"

keyboardHelpDialog :: Text
keyboardHelpDialog =
  "<div class='kbd-modal' id='kbd-modal' role='dialog' aria-modal='true' aria-labelledby='kbd-modal-title' hidden>" <>
  "<div class='kbd-modal-card'><header><h2 id='kbd-modal-title'>Keyboard shortcuts</h2>" <>
  "<button type='button' class='kbd-close' aria-label='Close keyboard shortcuts'>×</button></header>" <>
  "<dl class='kbd-list'>" <>
  "<div><dt><kbd>⌘P</kbd></dt><dd>Quick jump to any issue, doc, file, tag, or commit</dd></div>" <>
  "<div><dt><kbd>⌘K</kbd></dt><dd>Command &amp; shortcuts palette</dd></div>" <>
  "<div><dt><kbd>/</kbd></dt><dd>Focus filter input</dd></div>" <>
  "<div><dt><kbd>j</kbd> / <kbd>k</kbd></dt><dd>Move selection down / up in issue list</dd></div>" <>
  "<div><dt><kbd>Enter</kbd></dt><dd>Open selected issue</dd></div>" <>
  "<div><dt><kbd>n</kbd></dt><dd>Create a new issue</dd></div>" <>
  "<div><dt><kbd>c</kbd></dt><dd>Focus comment box on an issue</dd></div>" <>
  "<div><dt><kbd>⌘S</kbd></dt><dd>Save current Markdown document or issue draft</dd></div>" <>
  "<div><dt><kbd>⌘E</kbd></dt><dd>Toggle Live Preview / Raw Source editor mode</dd></div>" <>
  "<div><dt><kbd>?</kbd></dt><dd>Toggle this help dialog</dd></div>" <>
  "<div><dt><kbd>Esc</kbd></dt><dd>Close dialogs, menus, or blur search</dd></div>" <>
  "</dl></div></div>"

topbar :: [WatchedRepo] -> Repository -> Text
topbar repos repo =
  "<header class='topbar'><a class='brand' href='/' aria-label='Gremlin home'><span class='brand-mark'>" <>
  "<img src='/assets/gremlin-icon.png?v=2' alt=''></span>" <>
  "<span><strong>Gremlin</strong><small>" <> escape (repositoryName repo) <> "</small></span></a>" <>
  repositorySwitcher repos repo <>
  "<div class='topbar-actions'><button type='button' class='nav-toggle-btn' aria-controls='sidebar' aria-expanded='false'>" <>
  "<span aria-hidden='true'>☰</span>Menu</button>" <>
  "<button class='cmd-palette-btn' type='button' aria-label='Quick jump (Cmd+P)' title='Quick jump (⌘P) · Commands (⌘K)'><span>Jump…</span><kbd>⌘P</kbd></button>" <>
  "<button class='kbd-help-btn' type='button' aria-label='Keyboard shortcuts' title='Keyboard shortcuts (? / ⌘K)'>?</button>" <>
  "<button class='theme-toggle' type='button' aria-label='Use dark theme' title='Use dark theme'>☾</button>" <>
  "<p class='live-indicator' aria-label='Local live view'><span></span><span class='live-label'>Local live view</span></p></div></header>"

repositorySwitcher :: [WatchedRepo] -> Repository -> Text
repositorySwitcher repos current =
  "<details class='repo-switcher'><summary><span>Repository</span><strong>" <>
  escape (repositoryName current) <> "</strong><small>" <> escape (Text.pack (repositoryRoot current)) <>
  "</small></summary><nav aria-label='Watched repositories'>" <> foldMap repositoryLink repos <> "</nav></details>"
 where
  repositoryLink watched =
    let watchedRepoValue = watchedRepository watched
        selected = repositoryRoot watchedRepoValue == repositoryRoot current
    in "<a" <> (if selected then " aria-current='page'" else "") <>
      " href='/select?repo=" <> urlComponent (watchedId watched) <> "'><strong>" <>
      escape (repositoryName watchedRepoValue) <> "</strong><small>" <>
      escape (Text.pack (repositoryRoot watchedRepoValue)) <> "</small></a>"

repositoryName :: Repository -> Text
repositoryName = Text.pack . takeFileName . repositoryRoot

sidebar :: Workspace -> NavLocation -> Text
sidebar workspace location =
  "<aside class='sidebar' id='sidebar' aria-label='Repository navigation'>" <>
  "<nav class='primary-nav' aria-label='Views'>" <>
  navLink (NavIssues OpenIssues) (issuesHref OpenIssues filters) "Open work" (tshow (workspaceOpenIssues workspace)) "" <>
  navLink NavDecisions "/decisions" "Decisions" (tshow decisionCount) (if decisionCount > 0 then " nav-badge-warn" else "") <>
  navLink (NavIssues (StateIssues "backlog" False)) (issuesHref (StateIssues "backlog" False) filters) "Backlog" (tshow (workspaceBacklogIssues workspace)) "" <>
  navLink (NavIssues CurrentIssues) (issuesHref CurrentIssues filters) "All issues" (tshow (workspaceTotalIssues workspace)) "" <>
  navLink (NavIssues ArchivedIssues) (issuesHref ArchivedIssues filters) "Archived" (tshow (workspaceArchivedIssues workspace)) "" <>
  navLink NavHealth "/health" "Health" healthBadgeText healthBadgeClass <>
  navLink NavDocuments "/docs" "Documents"
    (tshow (length (workspaceDocuments workspace) + length (workspaceRepositoryMarkdown workspace))) "" <>
  navLink NavRepo "/repo" "Repo & trust" "" "" <> "</nav>" <>
  "<section class='side-section claims'><div class='side-heading'><h2>Active claims</h2><span>" <>
  tshow (length (workspaceClaims workspace)) <> "</span></div>" <> compactClaims workspace <> "</section>" <>
  "<section class='side-section'><div class='side-heading'><h2>Open work by tag</h2>" <>
  maybe "" (const ("<a href='" <> escape (issuesHref OpenIssues filters {filterTag = Nothing}) <>
    "'>clear</a>")) (filterTag filters) <> "</div>" <>
  tagCloud OpenIssues filters (workspaceTagCounts workspace) <> "</section></aside>"
 where
  filters = workspaceFilters workspace
  summary = reportSummary (workspaceHealthReport workspace)
  decisionCount = summaryDecisionsWaitingOnUser summary
  healthIssuesCount = summaryErrors summary + summaryWarnings summary
  healthBadgeText = if healthIssuesCount == 0 then "✓" else tshow healthIssuesCount
  healthBadgeClass
    | summaryErrors summary > 0 = " nav-badge-error"
    | summaryWarnings summary > 0 = " nav-badge-warn"
    | otherwise = " nav-badge-ok"
  navLink target href label badgeText badgeClass =
    "<a class='nav-link' href='" <> escape href <> "'" <>
    (if location == target then " aria-current='page'" else "") <> "><span>" <> label <>
    "</span>" <> (if Text.null badgeText then "" else "<b class='" <> Text.strip badgeClass <> "'>" <> badgeText <> "</b>") <> "</a>"

issueGroups :: Workspace -> Bool -> Map.Map Text [Text] -> [[SqlValue]] -> Text
issueGroups workspace showHeading byIssue rows =
  foldMap issueGroup (groupBy (\left right -> rowStatus left == rowStatus right) rows)
 where
  rowStatus = \case
    [_, _, _, SqlText status, _] -> status
    _ -> ""
  issueGroup [] = ""
  issueGroup members@(first : _) =
    let status = rowStatus first
        headingHtml = if showHeading
          then "<h2><i class='status-dot status-" <> statusClass status <> "'></i>" <>
               escape (statusLabel status) <> "<b>" <> tshow (length members) <> "</b></h2>"
          else ""
    in "<section class='status-group' id='status-" <> statusClass status <> "' data-live-key='group:" <>
       statusClass status <> "'>" <> headingHtml <> "<div class='issue-list'>" <>
       foldMap (issueCard workspace byIssue) members <> "</div></section>"

issueFlatList :: Workspace -> Map.Map Text [Text] -> [[SqlValue]] -> Text
issueFlatList workspace byIssue rows =
  "<section class='status-group' id='status-impact' data-live-key='group:impact'><div class='issue-list'>" <>
  foldMap (issueCard workspace byIssue) rows <> "</div></section>"

issueCard :: Workspace -> Map.Map Text [Text] -> [SqlValue] -> Text
issueCard workspace byIssue [SqlText identifier, SqlText title, SqlText body, SqlText status, SqlText updated] =
  let sortedTags = sort (Map.findWithDefault [] identifier byIssue)
      allLeases = workspaceClaims workspace
      issueLeases = filter ((== identifier) . leaseIssue) allLeases
      claimChips = foldMap (\lease ->
        let state = claimState allLeases lease
            contested = state /= ClaimActive
            cls = if contested then "card-chip chip-contested" else "card-chip chip-claim"
        in "<span class='" <> cls <> "'><span class='claim-dot'></span>" <> escape (leaseAgentId lease) <>
           (if contested then " · " <> escape (claimStateText state) else "") <> "</span>") issueLeases
      unclaimedInProgressChip = if status == "in_progress" && null issueLeases
        then "<span class='card-chip chip-warn' title='In progress without an active agent claim'>Unclaimed</span>"
        else ""
      blockerCount = Map.findWithDefault 0 identifier (workspaceBlockerCounts workspace)
      blockerChip = if blockerCount > 0 && status `notElem` ["done", "cancelled"]
        then "<span class='card-chip chip-blocked'>Blocked by " <> tshow blockerCount <> "</span>"
        else ""
      unblocksCount = Map.findWithDefault 0 identifier (workspaceUnblocks workspace)
      impactChip = if unblocksCount > 0
        then "<span class='card-chip chip-impact' title='Unblocks " <> tshow unblocksCount <>
             " downstream issue(s) including transitive dependents'>Unblocks " <> tshow unblocksCount <> "</span>"
        else ""
      commentCount = Map.findWithDefault 0 identifier (workspaceCommentCounts workspace)
      commentChip = if commentCount > 0
        then "<span class='card-chip chip-comments'>" <> tshow commentCount <>
             (if commentCount == 1 then " comment" else " comments") <> "</span>"
        else ""
      signals = claimChips <> unclaimedInProgressChip <> blockerChip <> impactChip <> commentChip
      tagHtml = foldMap tagPill sortedTags
      footerHtml = if Text.null signals && Text.null tagHtml then "" else
        "<div class='tag-row'>" <> signals <> tagHtml <> "</div>"
  in "<article class='issue-card' data-live-key='issue:" <> escape identifier <> "'>" <>
     "<div class='issue-card-top'><div class='issue-card-top-left'>" <> statusBadge status <>
     "<span class='id-with-copy'><code>" <> escape (Text.take 8 identifier) <> "</code>" <>
     copyButton identifier "Copy issue ID" <> "</span></div>" <>
     timeElement displayDate updated <> "</div>" <>
     "<h3><a href='/issue/" <> escape identifier <> "'>" <> escape title <> "</a></h3>" <>
     "<p>" <> escape (summarize (markdownPlainText body)) <> "</p>" <> footerHtml <> "</article>"
issueCard _ _ _ = ""

summarize :: Text -> Text
summarize compact =
  let prefix = Text.take 220 compact
      wholeWords = Text.stripEnd (Text.dropWhileEnd (/= ' ') prefix)
      clipped = if Text.null wholeWords then prefix else wholeWords
  in if Text.length compact > 220 then clipped <> "…" else compact

tagCloud :: IssueView -> IssueFilters -> [[SqlValue]] -> Text
tagCloud _ _ [] = "<p class='empty compact'>No tags on open work.</p>"
tagCloud issueView filters rows =
  "<div class='tag-cloud'>" <> foldMap tag leading <> "</div>" <>
  (if null rest then "" else
    "<details class='more-tags' data-live-key='more-tags'" <> (if selectedInRest then " open" else "") <>
    "><summary>More tags <b>" <> tshow (length rest) <> "</b></summary><div class='tag-cloud'>" <>
    foldMap tag rest <> "</div></details>")
 where
  (leading, rest) = splitAt 12 rows
  selected = filterTag filters
  selectedInRest = any (\case [SqlText name, _] -> selected == Just name; _ -> False) rest
  tag [SqlText name, SqlInteger count] =
    let active = selected == Just name
        target = filters {filterTag = if active then Nothing else Just name}
    in "<a class='tag-filter" <> (if active then " selected" else "") <> "'" <>
       (if active then " aria-current='true'" else "") <> " href='" <> escape (issuesHref issueView target) <>
       "'><span>" <> escape name <> "</span><b>" <> tshow count <> "</b></a>"
  tag _ = ""

tagPill :: Text -> Text
tagPill tag = "<a class='tag-pill' href='/?tag=" <> urlComponent tag <> "'>" <> escape tag <> "</a>"

compactClaims :: Workspace -> Text
compactClaims workspace = case workspaceClaims workspace of
  [] -> "<p class='empty compact'>Nothing claimed right now.</p>"
  leases -> "<ul class='claim-list'>" <> foldMap (claim leases) leases <> "</ul>"
 where
  claim leases lease =
    let issue = leaseIssue lease
    in "<li><span class='claim-dot'></span><a href='/issue/" <> escape issue <> "'><strong>" <>
       escape (Map.findWithDefault (Text.take 8 issue) issue (workspaceIssueTitles workspace)) <>
       "</strong><small>" <> escape (leaseAgentId lease) <> " · until " <>
       escape (formatUtc "%H:%M UTC" (leaseExpiresAt lease)) <> claimStateLabel leases lease <>
       "</small></a></li>"

claimSummary :: Text -> Text -> [Lease] -> Maybe FormFailure -> Text
claimSummary _ _ [] _ = ""
claimSummary csrf localFingerprint claims failure =
  "<ul class='record-claims'>" <> foldMap claim claims <> "</ul>" <>
  maybe "" failureNotice (mfilter ((== "release_claim") . failureAction) failure)
 where
  claim lease =
    let agent = leaseAgentId lease
        control = if leaseFingerprint lease == localFingerprint
          then "<details class='claim-release-disclosure' data-live-key='release-claim:" <> escape agent <>
               "'><summary>Release…</summary><div class='claim-release-panel'>" <>
               "<span>Drops this lease without stopping the agent.</span>" <>
               "<form method='post' class='claim-release-form'>" <>
               hiddenField "csrf" csrf <> hiddenField "action" "release_claim" <>
               hiddenField "agent_id" agent <>
               "<button type='submit' class='claim-release-btn'>Force release</button></form></div></details>"
          else "<span class='claim-other-owner' title='Signed by another trusted identity key'>(other identity)</span>"
    in "<li><span class='claim-dot'></span><span>Claimed by <strong>" <> escape agent <>
       "</strong> until " <> escape (formatUtc timestampFormat (leaseExpiresAt lease)) <>
       claimStateLabel claims lease <> "</span>" <> control <> "</li>"

renderRepositoryState :: SqlValue -> SqlValue -> SqlValue -> Text
renderRepositoryState branch commit dirty
  | null parts = ""
  | otherwise = "<span>Source " <> Text.intercalate " · " parts <> "</span>"
 where
  parts =
    (case branch of SqlText value -> ["branch " <> escape value]; _ -> []) <>
    (case commit of SqlText value -> ["commit <a class='commit-ref-link' href='/commit/" <> escape value <> "' title='Inspect commit " <> escape value <> "'><code>" <> escape (Text.take 12 value) <> "</code></a>"]; _ -> []) <>
    (case dirty of
      SqlInteger 0 -> ["clean worktree"]
      SqlInteger _ -> ["work in progress present"]
      _ -> [])

-- Comments come first; rejection is a deliberate, collapsed secondary action.
issueActions :: Text -> Text -> Text -> Text -> Bool -> Maybe FormFailure -> Text
issueActions csrf commentAction rejectAction status archived failure
  | archived = "<section class='issue-actions' id='respond' data-live-key='issue-actions'><h2>Archived issue</h2>" <>
      "<p>Unarchive this issue above before adding responses.</p>" <>
      maybe "" unsentResponse (mfilter (\f -> failureAction f `elem` ["comment", "answer", "reject"]) failure) <> "</section>"
  | otherwise =
      "<section class='issue-actions' id='respond' data-live-key='issue-actions'><h2>" <>
      (if isBlocked then "Respond &amp; unblock" else "Respond") <> "</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["comment", "answer"]) failure) <>
      "<form method='post' data-live-key='comment-form'>" <> hiddenField "csrf" csrf <>
      hiddenField "action_id" (actionId commentAction) <> hiddenField "action" "comment" <>
      "<label for='comment-body'>" <> (if isBlocked then "Record your decision or comment" else "Add a comment") <> "</label>" <>
      "<textarea id='comment-body' name='body' required maxlength='65536' placeholder='" <>
      (if isBlocked then "Write your decision or guidance so blocked agents can proceed…" else "Add context, a decision, or feedback…") <> "'>" <>
      draftComment <> "</textarea>" <>
      (if isBlocked
        then "<label class='answer-toggle'><input type='checkbox' name='mark_ready' value='1' checked> Also mark issue <strong>Ready</strong> when posting</label>"
        else "") <>
      "<button type='submit'>" <> (if isBlocked then "Submit response" else "Add comment") <> "</button></form>" <>
      (if terminal then maybe "" unsentResponse (mfilter ((== "reject") . failureAction) failure) else
        "<details class='reject-disclosure' data-live-key='reject-disclosure'" <>
        (if failedAction == Just "reject" then " open" else "") <> "><summary>Reject this issue…</summary>" <>
        maybe "" failureNotice (mfilter ((== "reject") . failureAction) failure) <>
        "<form method='post' class='reject-form' data-live-key='reject-form'>" <> hiddenField "csrf" csrf <>
        hiddenField "action_id" (actionIdFor "reject" rejectAction) <> hiddenField "action" "reject" <>
        "<label for='reject-body'>Why should this issue not be pursued?</label>" <>
        "<textarea id='reject-body' name='body' required maxlength='65536' placeholder='Rejecting records this explanation and cancels the issue.'>" <>
        draft "reject" <> "</textarea><button type='submit'>Reject issue</button></form></details>") <>
      "</section>"
 where
  terminal = status `elem` ["done", "cancelled"]
  isBlocked = status == "blocked"
  failedAction = failureAction <$> failure
  actionId fresh = case failure of
    Just FormFailure {..} | failureAction `elem` ["comment", "answer"] && validActionId failureActionId -> failureActionId
    _ -> fresh
  actionIdFor action fresh = case failure of
    Just FormFailure {..} | failureAction == action && validActionId failureActionId -> failureActionId
    _ -> fresh
  draftComment = case failure of
    Just FormFailure {..} | failureAction `elem` ["comment", "answer"] -> "\n" <> escape failureBody
    _ -> ""
  draft action = case failure of
    Just FormFailure {..} | failureAction == action -> "\n" <> escape failureBody
    _ -> ""

failureNotice :: FormFailure -> Text
failureNotice failure = "<p class='form-error' role='alert'>" <> escape (failureMessage failure) <> "</p>"

-- When the matching form is no longer offered, keep the text copyable.
unsentResponse :: FormFailure -> Text
unsentResponse failure = failureNotice failure <>
  (if Text.null (failureBody failure) then "" else
    "<label class='unsent-label' for='unsent-response'>Your unsent text</label>" <>
    "<textarea id='unsent-response' class='unsent-response' readonly>\n" <> escape (failureBody failure) <>
    "</textarea>")

validActionId :: Text -> Bool
validActionId value = Text.length value == 22 && Text.all (\character ->
  character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] ||
  character `elem` ['0' .. '9'] || character == '-' || character == '_') value

detailSection :: Text -> Text -> Text
detailSection title content = "<section class='detail-section'><h2>" <> escape title <> "</h2>" <> content <> "</section>"

claimStateLabel :: [Lease] -> Lease -> Text
claimStateLabel leases lease = case claimState leases lease of
  ClaimActive -> ""
  state -> " · " <> escape (claimStateText state)

commentSection :: Workspace -> [[SqlValue]] -> Text
commentSection workspace rows =
  "<section class='detail-section comments' id='comments' data-live-key='comments'><h2>Comments" <>
  (if null rows then "" else "<b>" <> tshow (length rows) <> "</b>") <> "</h2>" <>
  commentList workspace rows <> "</section>"

commentList :: Workspace -> [[SqlValue]] -> Text
commentList _ [] = "<p class='empty'>No comments yet.</p>"
commentList workspace rows = "<div class='comment-list'>" <> foldMap comment rows <> "</div>"
 where
  comment [SqlText identifier, SqlText body, SqlText actor, agentId, SqlText created] =
    "<article class='comment' data-live-key='comment:" <> escape identifier <> "'><header><strong>" <>
    escape (displayActor actor agentId) <> "</strong>" <> timeElement displayTimestamp created <>
    "</header><div class='markdown'>" <> renderWorkspaceMarkdownAt 2 workspace Nothing body <> "</div></article>"
  comment _ = ""
  displayActor actor agentId
    | actor == "user" = "User"
    | SqlText agent <- agentId = agent
    | otherwise = Text.take 18 actor <> "…"

-- Relations read from this issue's point of view, with the other issue's
-- title and status instead of a bare identifier, plus add/remove link controls.
relationSection :: Text -> Bool -> [[SqlValue]] -> [[SqlValue]] -> Maybe FormFailure -> Text
relationSection csrf archived outgoing incoming failure
  | null entries && archived = ""
  | otherwise = "<section class='detail-section relations' id='relations' data-live-key='relations'><h2>Relations" <>
      (if null entries then "" else "<b>" <> tshow (length entries) <> "</b>") <> "</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["link_add", "link_remove"]) failure) <>
      (if null entries then "<p class='empty compact'>No linked issues yet.</p>"
        else "<dl class='relation-groups'>" <>
          foldMap relationGroup (groupBy (\(left, _, _, _, _) (right, _, _, _, _) -> fst left == fst right) entries) <>
          "</dl>") <>
      (if archived then "" else
        "<details class='link-disclosure' data-live-key='link-disclosure'" <>
        (if (failureAction <$> failure) == Just "link_add" then " open" else "") <>
        "><summary>+ Link issue…</summary>" <>
        "<form method='post' class='link-add-form' data-live-key='link-add-form'>" <>
        hiddenField "csrf" csrf <> hiddenField "action" "link_add" <>
        "<select name='kind' aria-label='Relation kind'>" <>
        "<option value='depends-on'>Blocked by (depends on)</option>" <>
        "<option value='blocks'>Blocks</option>" <>
        "<option value='related-to'>Related to</option>" <>
        "<option value='duplicate-of'>Duplicate of</option>" <>
        "<option value='references'>References</option></select>" <>
        "<input type='text' name='target' required placeholder='Target issue ID or 8-char prefix…' autocomplete='off'>" <>
        "<button type='submit' class='btn-secondary'>Add link</button></form></details>") <>
      "</section>"
 where
  entries = sortOn (\((rank, _), _, _, _, (_, title, status)) -> (rank, statusRank status, title))
    ([entry True row | row <- outgoing] <> [entry False row | row <- incoming] >>= maybe [] pure)
  entry outgoingDirection = \case
    [SqlText kind, SqlText other, SqlText title, SqlText status] ->
      Just (relationLabel outgoingDirection kind, outgoingDirection, kind, other, (other, title, status))
    _ -> Nothing
  relationGroup [] = ""
  relationGroup members@(((_, label), _, _, _, _) : _) =
    "<div><dt>" <> escape label <> "<b>" <> tshow (length members) <> "</b></dt><dd><ul>" <>
    foldMap relation members <> "</ul></dd></div>"
  relation (_, outgoingDirection, rawKind, _, (other, title, status)) =
    "<li class='relation-row'><a href='/issue/" <> escape other <> "'>" <>
    (if Text.null status then "" else statusBadge status) <>
    "<span>" <> escape (if Text.null title then "Unknown issue" else title) <> "</span><code>" <>
    escape (Text.take 8 other) <> "</code></a>" <>
    (if archived then "" else
      "<form method='post' class='relation-remove-form'>" <> hiddenField "csrf" csrf <>
      hiddenField "action" "link_remove" <> hiddenField "kind" rawKind <>
      hiddenField "target" other <> hiddenField "direction" (if outgoingDirection then "out" else "in") <>
      "<button type='submit' class='relation-remove-btn' title='Remove link' aria-label='Remove link to " <>
      escape (Text.take 8 other) <> "'>×</button></form>") <> "</li>"

relationLabel :: Bool -> Text -> (Int, Text)
relationLabel outgoingDirection kind = case (kind, outgoingDirection) of
  ("depends-on", True) -> (0, "Blocked by")
  ("blocks", False) -> (0, "Blocked by")
  ("depends-on", False) -> (1, "Blocks")
  ("blocks", True) -> (1, "Blocks")
  ("duplicate-of", True) -> (2, "Duplicate of")
  ("duplicate-of", False) -> (3, "Duplicated by")
  ("related-to", _) -> (4, "Related")
  ("references", True) -> (5, "References")
  ("references", False) -> (6, "Referenced by")
  (_, True) -> (7, kind)
  (_, False) -> (8, kind <> " (incoming)")

breadcrumb :: Text -> Text -> Text
breadcrumb href label = "<nav class='breadcrumb'><a href='" <> href <> "'>← " <> escape label <> "</a></nav>"

-- The message is trusted markup assembled by the caller from escaped parts.
emptyState :: Bool -> Text -> Text -> Text
emptyState celebrate heading message = "<section class='empty-state'>" <>
  (if celebrate then "<span aria-hidden='true'>✓</span>" else "") <>
  "<h2>" <> escape heading <> "</h2><p>" <> message <> "</p></section>"

statusBadge :: Text -> Text
statusBadge status = "<span class='status status-" <> statusClass status <> "'>" <>
  escape (statusLabel status) <> "</span>"

statusLabel :: Text -> Text
statusLabel status = case status of
  "backlog" -> "Backlog"
  "ready" -> "Ready"
  "in_progress" -> "In progress"
  "blocked" -> "Blocked"
  "done" -> "Done"
  "cancelled" -> "Cancelled"
  _ -> Text.replace "_" " " status

statusRank :: Text -> Int
statusRank status = fromMaybe 6 (lookup status (zip ["in_progress", "blocked", "ready", "backlog", "done", "cancelled"] [0 ..]))

timeElement :: (Text -> Text) -> Text -> Text
timeElement display raw = "<time datetime='" <> escape raw <> "' title='" <> escape raw <> "'>" <>
  escape (display raw) <> "</time>"

displayTimestamp :: Text -> Text
displayTimestamp raw = maybe raw (formatUtc timestampFormat) (iso8601ParseM (Text.unpack raw))

displayDate :: Text -> Text
displayDate raw = maybe (Text.take 10 raw) (formatUtc "%-d %b %Y") (iso8601ParseM (Text.unpack raw))

timestampFormat :: String
timestampFormat = "%-d %b %Y, %H:%M UTC"

formatUtc :: String -> UTCTime -> Text
formatUtc format = Text.pack . formatTime defaultTimeLocale format

data DocumentLeaf = DocumentLeaf !Text !Text
data DocumentTree = DocumentTree !(Maybe DocumentLeaf) !(Map.Map Text DocumentTree)

repositoryMarkdownRows :: [Text] -> [[SqlValue]]
repositoryMarkdownRows = map $ \path ->
  [SqlText path, SqlText path, SqlText (Text.pack (takeFileName (Text.unpack path)))]

documentTree :: Bool -> Text -> [[SqlValue]] -> Text
documentTree _ _ [] = "<p class='empty compact'>No documents yet.</p>"
documentTree expandDefault route rows = "<nav class='document-tree' aria-label='Document tree'>" <>
  renderTree expandDefault route (foldl insertRow emptyTree rows) <> "</nav>"
 where
  emptyTree = DocumentTree Nothing Map.empty
  insertRow tree [SqlText identifier, SqlText path, SqlText title] =
    insertDocument (pathParts path) (DocumentLeaf identifier title) tree
  insertRow tree _ = tree

insertDocument :: [Text] -> DocumentLeaf -> DocumentTree -> DocumentTree
insertDocument [] leaf (DocumentTree _ children) = DocumentTree (Just leaf) children
insertDocument (part : rest) leaf (DocumentTree current children) =
  let child = Map.findWithDefault (DocumentTree Nothing Map.empty) part children
  in DocumentTree current (Map.insert part (insertDocument rest leaf child) children)

treeDocCount :: DocumentTree -> Int
treeDocCount (DocumentTree leaf children) =
  (if isJust leaf then 1 else 0) + sum (map treeDocCount (Map.elems children))

renderTree :: Bool -> Text -> DocumentTree -> Text
renderTree expandDefault route = renderAt ""
 where
  renderAt prefix (DocumentTree _ children) =
    "<ul>" <> foldMap (uncurry (renderNode prefix)) (Map.toAscList children) <> "</ul>"
  renderNode prefix name node@(DocumentTree leaf nested)
    | Map.null nested = "<li class='file'>" <> maybe (escape name) (leafLink name) leaf <> "</li>"
    | otherwise = "<li class='folder' data-live-key='folder:" <> escape (route <> prefix <> name) <> "'><details" <>
        (if expandDefault then " open" else "") <> "><summary><span>" <> escape name <> "</span> <b>" <>
        tshow (treeDocCount node) <> "</b></summary>" <>
        maybe "" (\value -> "<div class='folder-index'>" <> leafLink name value <> "</div>") leaf <>
        renderAt (prefix <> name <> "/") (DocumentTree Nothing nested) <> "</details></li>"
  leafLink name (DocumentLeaf identifier title) = "<a href='" <> route <> urlComponent identifier <> "'>" <>
    (if Text.null title || title == name then "<span>" <> escape name <> "</span>"
      else "<span>" <> escape title <> "</span><code>" <> escape name <> "</code>") <> "</a>"

pathParts :: Text -> [Text]
pathParts path = filter (not . Text.null) (Text.splitOn "/" withoutScheme)
 where
  withoutScheme = fromMaybe path (Text.stripPrefix "gremlin:/" path)

lastPathPart :: Text -> Text
lastPathPart path = case reverse (pathParts path) of
  value : _ -> value
  [] -> path

renderWorkspaceMarkdownAt :: Int -> Workspace -> Maybe Text -> Text -> Text
renderWorkspaceMarkdownAt headingOffset workspace basePath =
  renderMarkdownWithOffset headingOffset (workspaceMarkdownLink workspace basePath)

workspaceMarkdownLink :: Workspace -> Maybe Text -> MarkdownLinkResolver
workspaceMarkdownLink workspace basePath = MarkdownLinkResolver
  { mdLink = resolve
  , mdMissingFileLink = resolveMissing
  , mdImageSrc = resolveImage
  , mdRefPrefixes = workspaceRefPrefixes workspace
  , mdDocPaths = workspaceDocPaths workspace
  , mdRepoMarkdown = allRepoMarkdown
  , mdCommits = workspaceCommits workspace
  , mdAutolinks = True
  }
 where
  resolveImage target =
    let (rawPath, _) = splitLinkFragment target
    in if Text.null rawPath || isExternalLink rawPath || "gremlin:/" `Text.isPrefixOf` rawPath
         then Nothing
         else case resolveMarkdownPath basePath rawPath of
           Just resolved | validRepositoryImagePath resolved ->
             Just ("/api/file/asset?path=" <> urlComponent resolved)
           _ -> Nothing
  allRepoMarkdown = Set.union (Set.fromList (workspaceRepositoryMarkdown workspace))
    (workspaceLocalMarkdown workspace)
  documents = [(identifier, path) |
    [SqlText identifier, SqlText path, _] <- workspaceDocuments workspace]
  resolve target =
    let (rawPath, fragment) = splitLinkFragment target
        directDocument = listToMaybe [identifier | (identifier, path) <- documents,
          rawPath == identifier || rawPath == path]
        hashTarget =
          let candidate = fromMaybe rawPath (Text.stripPrefix "gremlin:" rawPath)
          in if Text.all isLowerHexChar candidate && not (Text.null candidate)
               then case lookupRefTarget (workspaceRefPrefixes workspace) candidate of
                 Just (IssueRef fullId _) -> Just ("/issue/" <> urlComponent fullId)
                 Just (DocRef fullId _ _) -> Just ("/doc/" <> urlComponent fullId)
                 Nothing -> case Map.lookup candidate (workspaceCommits workspace) of
                   Just CommitSummary {..} -> Just ("/commit/" <> urlComponent commitFullSha)
                   Nothing -> Nothing
               else Nothing
        resolvedPath = resolveMarkdownPath basePath rawPath
        resolvedDocument = resolvedPath >>= \path ->
          listToMaybe [identifier | (identifier, documentPath) <- documents, path == documentPath]
        gremlinDocFallback =
          if "gremlin:/" `Text.isPrefixOf` rawPath then Nothing
          else resolvedPath >>= \path ->
            fst <$> Map.lookup ("gremlin:/" <> path) (workspaceDocPaths workspace)
        repositoryPath = resolvedPath >>= \path ->
          if Set.member path allRepoMarkdown then Just path else Nothing
        suffix = fragmentHref fragment
    in if Text.null rawPath && not (Text.null fragment) then Just suffix
       else case directDocument `orElse` resolvedDocument `orElse` gremlinDocFallback of
        Just identifier -> Just ("/doc/" <> urlComponent identifier <> suffix)
        Nothing -> case hashTarget of
          Just route -> Just (route <> suffix)
          Nothing -> case repositoryPath of
            Just path -> Just ("/file?path=" <> urlComponent path <> suffix)
            Nothing -> Nothing
  resolveMissing target =
    let (rawPath, fragment) = splitLinkFragment target
        suffix = fragmentHref fragment
    in if Text.null rawPath || "gremlin:/" `Text.isPrefixOf` rawPath || isJust (resolve target)
         then Nothing
         else case resolveMarkdownPath basePath rawPath of
           Just path | isRepoMarkdownPath path ->
             Just ("/file?path=" <> urlComponent path <> suffix, path)
           _ -> Nothing

withResolvedCommits :: Repository -> Workspace -> [Text] -> IO Workspace
withResolvedCommits repo workspace texts = do
  let hexCandidates = take 200 $ nub $
        [ tok
        | text <- texts
        , tok <- extractHexCandidates text
        , isNothing (lookupRefTarget (workspaceRefPrefixes workspace) tok)
        ]
      knownRepoMd = Set.fromList (workspaceRepositoryMarkdown workspace)
      mdCandidates = take 100 $ nub $
        [ path
        | text <- texts
        , path <- extractMarkdownCandidates text
        , not (Set.member path knownRepoMd)
        ]
  commits <- resolveCommitSummaries repo hexCandidates
  localMd <- filterM (safeRepositoryMarkdownPath repo) mdCandidates
  pure workspace
    { workspaceCommits = commits
    , workspaceLocalMarkdown = Set.fromList localMd
    }

browserRevision :: WatchedRepo -> IO Text
browserRevision watched = do
  let repo = watchedRepository watched
  refTips <- listRefTips repo "refs/gremlin/"
  markdown <- cachedMarkdownInventory (watchedFiles watched) (repositoryMarkdownFiles repo)
  fileStamps <- mapM (\path -> do
    modified <- getModificationTime (repositoryRoot repo </> Text.unpack path)
    pure (path <> "=" <> Text.pack (show modified))) markdown
  encodeBase64Url <$> sha256 (Text.encodeUtf8 (Text.intercalate "\NUL"
    (map (uncurry (<>)) refTips <> fileStamps)))

withLiveState :: WatchedRepo -> (TrustContext -> [(Text, Text)] -> Database -> [Lease] -> [Text] -> IO a) -> IO a
withLiveState watched action = do
  let repo = watchedRepository watched
      identity = watchedIdentity watched
  withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Shared $ \_ -> do
    refs <- listRefTips repo "refs/gremlin/"
    context <- modifyMVar (watchedVerifiedState watched) $ \cached -> do
      if verifiedRefs cached == refs
        then do
          validationKey <- rollbackAnchorRevision repo (verifiedContext cached)
          if validationKey == verifiedValidationRevision cached
            then pure (cached, verifiedContext cached)
            else do
              validateAnchor repo (verifiedContext cached)
              validatedKey <- rollbackAnchorRevision repo (verifiedContext cached)
              let updated = cached {verifiedValidationRevision = validatedKey}
              pure (updated, verifiedContext updated)
        else do
          loaded <- loadTrust repo identity
          validateAnchor repo loaded
          validationKey <- rollbackAnchorRevision repo loaded
          let updated = VerifiedLiveState refs validationKey loaded
          pure (updated, loaded)
    withLiveStateDatabase repo context $ \_ database -> do
      leases <- activeLeasesCached (watchedLeaseCache watched) repo (trustVerificationView context)
      markdown <- cachedMarkdownInventory (watchedFiles watched) (repositoryMarkdownFiles repo)
      action context refs database leases markdown

withLiveStateDatabase :: Repository -> TrustContext ->
  (TrustContext -> Database -> IO a) -> IO a
withLiveStateDatabase repo context action = do
    key <- case trustStateVisibility (trustContextState context) of
      Private -> Just <$> deriveDatabaseKey context
      Public -> pure Nothing
    withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "cache.lock") Shared $ \_ ->
      withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") key $ \database -> do
        initializeSchema database
        _ <- ensureProjection repo context database
        action context database

liveEvents :: IORef Revisions -> MVar Presence -> Request -> IO Response
liveEvents revisionRef presence request = do
  current <- pageRevision revisionRef selected
  let since = fromMaybe current (requestedRevision request)
  pure $ responseStream status200 eventStreamHeaders $ \write flush ->
    bracket_ attached detached $ do
      _ <- write (BSBuilder.byteString ": connected\n\n")
      _ <- flush
      if current /= since then notify write flush current
        else waitForChange write flush current (0 :: Int)
 where
  selected = queryText "repo" request >>= \value -> if Text.null value then Nothing else Just value
  attached = modifyMVar_ presence $ \(Presence count lastDetached) ->
    pure (Presence (count + 1) lastDetached)
  detached = do
    now <- getCurrentTime
    modifyMVar_ presence $ \(Presence count lastDetached) ->
      pure (Presence (max 0 (count - 1)) (if count <= 1 then now else lastDetached))
  waitForChange write flush previous ticks = do
    threadDelay 250000
    current <- pageRevision revisionRef selected
    if current /= previous
      then notify write flush current
      else if ticks >= 3
        then do
          _ <- write (BSBuilder.byteString ": keepalive\n\n")
          _ <- flush
          waitForChange write flush previous 0
        else waitForChange write flush previous (ticks + 1)
  notify write flush revision = do
    _ <- write (BSBuilder.byteString "id: " <> BSBuilder.byteString (Text.encodeUtf8 revision) <>
      BSBuilder.byteString "\nevent: change\ndata: " <>
      BSBuilder.byteString (Text.encodeUtf8 revision) <> BSBuilder.byteString "\n\n")
    _ <- flush
    waitForChange write flush revision (0 :: Int)

requestedRevision :: Request -> Maybe Text
requestedRevision request =
  (lookup "Last-Event-ID" (requestHeaders request) >>= decode) `orElse` queryText "since" request
 where
  decode bytes = either (const Nothing) Just (Text.decodeUtf8' bytes)

liveScript :: Response
liveScript = javascript status200
  (Text.decodeUtf8 liveJavascript)

themeScript :: Response
themeScript = javascript status200 (Text.decodeUtf8 themeJavascript)

editorScript :: Response
editorScript = responseBuilder status200
  ((hContentType, "text/javascript; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString editorJavascript)

editorStyle :: Response
editorStyle = responseBuilder status200
  ((hContentType, "text/css; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString editorStylesheet)

mermaidScript :: Response
mermaidScript = responseBuilder status200
  [ (hContentType, "text/javascript; charset=utf-8")
  , (hContentEncoding, "gzip")
  , ("Vary", "Accept-Encoding")
  , (hCacheControl, "public, max-age=3600")
  , ("X-Content-Type-Options", "nosniff")
  ]
  (BSBuilder.byteString mermaidJavascriptGzip)

katexFontMap :: Map.Map Text BS.ByteString
katexFontMap = Map.fromList [(Text.pack name, bytes) | (name, bytes) <- katexFonts]

styles :: Text
styles = Text.decodeUtf8 appStylesheet

statusClass :: Text -> Text
statusClass status = case status of
  "backlog" -> "backlog"
  "ready" -> "ready"
  "in_progress" -> "in-progress"
  "blocked" -> "blocked"
  "done" -> "done"
  "cancelled" -> "cancelled"
  _ -> "unknown"

securityHeaders :: ResponseHeaders
securityHeaders =
  [ ("Content-Security-Policy", "default-src 'none'; style-src 'self' 'unsafe-inline'; script-src 'self'; connect-src 'self'; font-src 'self'; img-src 'self' data:; base-uri 'none'; form-action 'self'; frame-ancestors 'none'")
  , ("X-Content-Type-Options", "nosniff")
  -- no-referrer also makes Chrome send Origin: null on native form POSTs.
  -- Retain same-origin provenance while still hiding referrers off-origin.
  , ("Referrer-Policy", "same-origin")
  , ("Cache-Control", "no-store")
  ]

eventStreamHeaders :: ResponseHeaders
eventStreamHeaders =
  [ (hContentType, "text/event-stream; charset=utf-8")
  , (hCacheControl, "no-store")
  , ("X-Accel-Buffering", "no")
  , ("X-Content-Type-Options", "nosniff")
  ]

html :: Status -> Text -> Response
html status body = responseBuilder status ((hContentType, "text/html; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString (Text.encodeUtf8 body))

plain :: Status -> BS.ByteString -> Response
plain status body = responseBuilder status ((hContentType, "text/plain; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString body)

javascript :: Status -> Text -> Response
javascript status body = responseBuilder status ((hContentType, "text/javascript; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString (Text.encodeUtf8 body))

jsonResponse :: Status -> Value -> Response
jsonResponse status body = responseBuilder status
  ((hContentType, "application/json; charset=utf-8") :
   (hContentLength, BS8.pack (show (BS.length payload))) : securityHeaders)
  (BSBuilder.byteString payload)
 where
  payload = LBS.toStrict (encode body)

font :: BS.ByteString -> Response
font body = responseBuilder status200
  [(hContentType, "font/woff2"), (hCacheControl, "public, max-age=3600"),
   ("X-Content-Type-Options", "nosniff")]
  (BSBuilder.byteString body)

png :: BS.ByteString -> Response
png body = responseBuilder status200
  [(hContentType, "image/png"), (hCacheControl, "public, max-age=3600"),
   ("X-Content-Type-Options", "nosniff")]
  (BSBuilder.byteString body)

