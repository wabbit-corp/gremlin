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
  , acceptsGzip
  , mermaidScript
  ) where

import Control.Concurrent (MVar, forkIO, modifyMVar, modifyMVar_, newMVar, readMVar,
  threadDelay, tryPutMVar, tryTakeMVar)
import Control.Exception (bracket_, finally)
import Control.Monad (forever, unless, void, when)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSBuilder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (diffUTCTime, getCurrentTime)
import Gremlin.Anchor (rollbackAnchorRevision, validateAnchor)
import Gremlin.Conversations
  ( ConversationConfig (..)
  , clearRepoConversationIndex
  , isRepoConversationsEnabled
  , loadConversationConfig
  , refreshRepoConversationsWithMatcher
  , saveConversationConfig
  )
import Gremlin.Crypto (randomBytes, sha256)
import Gremlin.FileIndex (clearRepoFileIndex, loadRepoRefMatcher, refreshRepoFileIndexWithMatcher)
import Gremlin.Identity
  ( Identity
  , encodeBase64Url
  , identityPublic
  , loadIdentity
  , publicIdentityFingerprint
  )
import Gremlin.Lease (newLeaseCache)
import Gremlin.Repository (Repository (..), discoverRepository, listRefTips)
import Gremlin.Trust
  ( TrustContext
  , loadTrust
  , trustContextState
  , trustStateRepository
  )
import Gremlin.Types (ErrorCode (ErrValidation), throwGremlinError)
import Gremlin.Watch
import Gremlin.Web.Api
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
import Gremlin.Web.GitFiles
import Gremlin.Web.Markdown
  ( CommitSummary (..)
  , MarkdownLinkResolver (..)
  , RefTarget (..)
  , defaultMarkdownLink
  , markdownPlainText
  , orElse
  , renderMarkdown
  , renderMarkdownWith
  , resolveCommitSummaries
  , tshow
  , urlComponent
  )
import Gremlin.Web.Pages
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
import Gremlin.WebAssets (editorJavascript, editorStylesheet, gremlinIcon, katexFonts,
  liveJavascript, mermaidJavascriptGzip, pagellaBold, pagellaItalic, pagellaRegular, themeJavascript)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import System.Directory (canonicalizePath, getModificationTime)
import System.Environment (lookupEnv)
import qualified System.FSNotify as FS
import System.FileLock (SharedExclusive (Shared), withFileLock)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)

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
          Nothing -> noRepositoriesPage revisionRef (map watchedRepoView (Map.elems repos)) >>= respond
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
    AssetMermaidJs -> send (mermaidScript request)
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
  let repoViews = map watchedRepoView repos in
  case parseRepoRoute (requestMethod request) (pathInfo request) of
    PostCreateIssue -> withFormOrigin $ do
      result <- createIssueWebMutation selected csrfToken request
      case result of
        Left failure -> withLiveState selected (\_ refs database leases markdown ->
          newIssuePage repoViews csrfToken repo database leases refs markdown revisionRef selectedId (Just failure)) >>= respond
        Right identifier -> respond $ responseLBS status303
          [(hLocation, Text.encodeUtf8 ("/issue/" <> identifier <> "?repo=" <> urlComponent selectedId))] ""
    PostIssueAction iid -> withFormOrigin $ do
      result <- issueWebMutation selected csrfToken iid request
      case result of
        Left failure -> withLiveState selected (\_ refs database leases markdown ->
          issuePage repoViews csrfToken localFingerprint repo database leases refs markdown revisionRef selectedId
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
          newDocumentPage repoViews csrfToken repo database leases refs markdown revisionRef selectedId (Just failure)) >>= respond
        Right identifier -> respond $ responseLBS status303
          [(hLocation, Text.encodeUtf8 ("/doc/" <> identifier <> "?repo=" <> urlComponent selectedId))] ""
    PostSecretSet -> withFormOrigin $ do
      result <- setSecretWebMutation selected csrfToken request
      case result of
        Left failure -> withLiveState selected (\context refs database leases markdown ->
          secretsPage repoViews csrfToken repo context database leases refs markdown revisionRef selectedId request Nothing (Just failure)) >>= respond
        Right _ -> respond $ responseLBS status303
          [(hLocation, Text.encodeUtf8 ("/secrets?repo=" <> urlComponent selectedId <> "&notice=saved"))] ""
    PostSecretRemove -> withFormOrigin $ do
      result <- removeSecretWebMutation selected csrfToken request
      case result of
        Left failure -> withLiveState selected (\context refs database leases markdown ->
          secretsPage repoViews csrfToken repo context database leases refs markdown revisionRef selectedId request Nothing (Just failure)) >>= respond
        Right _ -> respond $ responseLBS status303
          [(hLocation, Text.encodeUtf8 ("/secrets?repo=" <> urlComponent selectedId <> "&notice=removed"))] ""
    PostApiSecretReveal -> withJsonOrigin $
      withLiveState selected (\context _ database _ _ ->
        revealSecretApi context database csrfToken request) >>= respond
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
        newIssuePage repoViews csrfToken repo database leases refs markdown revisionRef selectedId Nothing) >>= respond
    GetNewDoc ->
      withLiveState selected (\_ refs database leases markdown ->
        newDocumentPage repoViews csrfToken repo database leases refs markdown revisionRef selectedId Nothing) >>= respond
    GetDecisions ->
      withLiveState selected (\_ refs database leases markdown ->
        decisionsPage repoViews csrfToken repo database leases refs markdown revisionRef selectedId) >>= respond
    GetHealth ->
      withLiveState selected (\_ refs database leases markdown ->
        healthPage repoViews repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetRepo ->
      withLiveState selected (\context refs database leases markdown ->
        repoPage repoViews csrfToken repo context refs database leases markdown revisionRef selectedId
          (queryText "notice" request)) >>= respond
    GetSecrets ->
      withLiveState selected (\context refs database leases markdown ->
        secretsPage repoViews csrfToken repo context database leases refs markdown revisionRef selectedId
          request (queryText "notice" request) Nothing) >>= respond
    GetCommits ->
      withLiveState selected (\_ refs database leases markdown ->
        commitsPage repoViews repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetConversations ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerConversationRefresh selected context
        conversationsPage repoViews repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetDocs ->
      withLiveState selected (\_ refs database leases markdown ->
        documentsPage repoViews repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetFile ->
      withLiveState selected (\_ refs database leases markdown ->
        repositoryDocumentPage repoViews csrfToken repo database leases refs markdown revisionRef selectedId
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
        conversationPage repoViews repo database leases refs markdown revisionRef selectedId
          convPath
          (queryText "target_type" request)
          (queryText "target_id" request)
          (queryText "launched" request)
          (queryText "all" request == Just "1")) >>= respond
    GetDashboard ->
      withLiveState selected (\_ refs database leases markdown ->
        dashboard repoViews repo database leases refs markdown revisionRef selectedId request) >>= respond
    GetIssue iid ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerFileIndexRefresh selected context
        triggerConversationRefresh selected context
        issuePage repoViews csrfToken localFingerprint repo database leases refs markdown revisionRef selectedId
          iid Nothing) >>= respond
    GetDoc did ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerFileIndexRefresh selected context
        triggerConversationRefresh selected context
        documentPage repoViews csrfToken repo database leases refs markdown revisionRef selectedId did) >>= respond
    GetCommit sha ->
      withLiveState selected (\context refs database leases markdown -> do
        triggerFileIndexRefresh selected context
        triggerConversationRefresh selected context
        commitPage repoViews repo database leases refs markdown revisionRef selectedId sha) >>= respond
    NotFound ->
      withLiveState selected (\_ refs database leases markdown ->
        notFoundPage repoViews repo database leases refs markdown revisionRef selectedId) >>= respond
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

-- | RFC 9110 §12.5.3 check for whether the request explicitly accepts @gzip@
-- (or wildcard @*@ without an explicit @gzip;q=0@ rejection).
acceptsGzip :: Request -> Bool
acceptsGzip request = case lookup "Accept-Encoding" (requestHeaders request) of
  Nothing -> False
  Just raw ->
    let entries = map parseCoding (Text.splitOn "," (Text.toLower (Text.decodeUtf8 raw)))
        explicit = lookup "gzip" entries
        wildcard = lookup "*" entries
    in case explicit of
         Just q -> q > 0
         Nothing -> maybe False (> 0) wildcard
 where
  parseCoding entry =
    case map Text.strip (Text.splitOn ";" entry) of
      [] -> ("", 0 :: Double)
      coding : params -> (coding, parseQ params)
  parseQ [] = 1.0
  parseQ (param : rest) = case Text.stripPrefix "q=" (Text.replace " " "" param) of
    Just val -> case reads (Text.unpack val) of
      [(q, "")] | q >= 0 && q <= 1 -> q
      _ -> 0.0
    Nothing -> parseQ rest

mermaidScript :: Request -> Response
mermaidScript request
  | acceptsGzip request = responseBuilder status200
      [ (hContentType, "text/javascript; charset=utf-8")
      , (hContentEncoding, "gzip")
      , ("Vary", "Accept-Encoding")
      , (hCacheControl, "public, max-age=3600")
      , ("X-Content-Type-Options", "nosniff")
      ]
      (BSBuilder.byteString mermaidJavascriptGzip)
  | otherwise = responseBuilder status406
      [ (hContentType, "text/plain; charset=utf-8")
      , ("Vary", "Accept-Encoding")
      , ("X-Content-Type-Options", "nosniff")
      ]
      (BSBuilder.byteString "mermaid.js is served with gzip content-encoding; send Accept-Encoding: gzip")

katexFontMap :: Map.Map Text BS.ByteString
katexFontMap = Map.fromList [(Text.pack name, bytes) | (name, bytes) <- katexFonts]

