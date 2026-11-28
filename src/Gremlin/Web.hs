{-# LANGUAGE CPP #-}

module Gremlin.Web
  ( serveGremlin
  , removeGremlinRepository
  , unregisterGremlinRepositoryIfRunning
  , stopGremlinDaemon
  , repairGremlinDaemonState
  , renderMarkdown
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (MVar, forkIO, modifyMVar, modifyMVar_, newMVar, readMVar,
  threadDelay)
import Control.Exception (IOException, bracket_, finally, throwIO, try)
import Control.Monad (filterM, forever, mfilter, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecodeStrict', encode, object,
  withObject, (.:), (.=))
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSBuilder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, groupBy, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Gremlin.Config (ConfigEntry (..), RepoConfig (..), loadConfigEntries, loadRepoConfig)
import Gremlin.Crypto (hmacSha256, randomBytes, sha256)
import Gremlin.Database
import Gremlin.Event (decodeJsonStrict, rejectUnknownFields)
import Gremlin.Health (HealthFinding (..), HealthGraph (..), HealthIssue (..), HealthReport (..),
  HealthSummary (..), WaitingOnUser (..), WhyDependency (..), WhyReport (..), analyzeHealth,
  computeUnblocksCounts, explainWhy, loadHealthGraphWithLeases, severityText)
import Gremlin.Identity (Identity (..), encodeBase64Url, gremlinHomeDirectory, loadIdentity)
import Gremlin.Lease (Lease (..), LeaseCache, activeLeasesCached, claimState, newLeaseCache)
import Gremlin.Projection (ensureProjection, newEntityId)
import Gremlin.Repository (Repository (..), discoverRepository, gitText, listRefTips)
import Gremlin.TagExpression (TagExpression, matchesTagExpression, parseTagExpression)
import Gremlin.Trust (RepositoryProtocol (..), TrustContext, TrustMember (..), TrustState (..),
  deriveDatabaseKey, loadTrust, trustContextState, trustStateVisibility)
import Gremlin.Types (HealthSeverity (..), Role (..), VisibilityMode (..))
import Gremlin.Watch
import Gremlin.WebAssets (gremlinIcon, liveJavascript, pagellaBold, pagellaItalic, pagellaRegular,
  themeJavascript)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist,
  getModificationTime, pathIsSymbolicLink, removeFile, renameFile)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (Exclusive, Shared), withFileLock)
import qualified System.FSNotify as FS
import System.FilePath ((</>), isAbsolute, makeRelative, takeDirectory, takeExtension,
  takeFileName)
import System.Info (os)
import System.IO (IOMode (ReadMode), hFileSize, hPutStrLn, stderr, withBinaryFile)
import System.IO.Error (ioeGetErrorString, isUserError, tryIOError)
import System.Process (CreateProcess (..), StdStream (NoStream), callProcess,
  createProcess, proc, readProcessWithExitCode)
import System.Timeout (timeout)
#ifndef mingw32_HOST_OS
import System.Posix.Files (setFileMode)
#endif

type WebMutation = Repository -> Identity -> Value -> IO ()
type WebValidation = Repository -> TrustContext -> IO ()
type WebValidationRevision = Repository -> TrustContext -> IO Text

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
  , failureMessage :: !Text
  }

data WatchedRepo = WatchedRepo
  { watchedId :: !Text
  , watchedRepository :: !Repository
  , watchedIdentity :: !Identity
  , watchedValidation :: WebValidation
  , watchedValidationRevision :: WebValidationRevision
  , watchedVerifiedState :: !(MVar VerifiedLiveState)
  , watchedLeaseCache :: !LeaseCache
  , watchedFiles :: !RepositoryWatch
  }

data DaemonFile = DaemonFile
  { daemonPort :: !Int
  , daemonControlToken :: !Text
  , daemonBrowserToken :: !Text
  }
  deriving stock (Eq)

instance ToJSON DaemonFile where
  toJSON DaemonFile {..} = object
    ["version" .= (1 :: Int), "port" .= daemonPort,
     "control_token" .= daemonControlToken, "browser_token" .= daemonBrowserToken]

instance FromJSON DaemonFile where
  parseJSON = withObject "Gremlin web daemon state" $ \value -> do
    rejectUnknownFields "web daemon state"
      ["version", "port", "control_token", "browser_token"] value
    version <- value .: "version"
    unless (version == (1 :: Int)) (fail "unsupported daemon state version")
    port <- value .: "port"
    unless (port >= (0 :: Int) && port <= 65535) (fail "daemon port is outside 0..65535")
    DaemonFile port <$> value .: "control_token" <*> value .: "browser_token"

data ChallengeResponse = ChallengeResponse !Text !Text

instance FromJSON ChallengeResponse where
  parseJSON = withObject "Gremlin daemon challenge" $ \value -> do
    rejectUnknownFields "daemon challenge" ["nonce", "proof"] value
    ChallengeResponse <$> value .: "nonce" <*> value .: "proof"

data AddRequest = AddRequest !FilePath !FilePath

instance ToJSON AddRequest where
  toJSON (AddRequest root identity) = object ["root" .= root, "identity" .= identity]

instance FromJSON AddRequest where
  parseJSON = withObject "repository registration" $ \value -> do
    rejectUnknownFields "repository registration" ["root", "identity"] value
    AddRequest <$> value .: "root" <*> value .: "identity"

newtype RemoveRequest = RemoveRequest FilePath

instance FromJSON RemoveRequest where
  parseJSON = withObject "repository removal" $ \value -> do
    rejectUnknownFields "repository removal" ["root"] value
    RemoveRequest <$> value .: "root"

data Presence = Presence !Int !UTCTime

data Revisions = Revisions !Text !(Map.Map Text Text)

data RevisionTracker = RevisionTracker
  { trackerFiles :: !RepositoryWatch
  , trackerStop :: IO ()
  , trackerNative :: !Bool
  , trackerToken :: !Text
  , trackerDigest :: !Text
  }

serveGremlin :: Repository -> Identity -> Int -> Bool -> WebValidation ->
  WebValidationRevision -> WebMutation -> IO ()
serveGremlin repo identity requestedPort noOpen validate validationRevision mutate = do
  unless (requestedPort >= 0 && requestedPort <= 65535) $
    ioError (userError "serve port must be between 0 and 65535")
  daemonMode <- (== Just "1") <$> lookupEnv "GREMLIN_SERVE_DAEMON"
  if daemonMode
    then runDaemon repo identity requestedPort validate validationRevision mutate
    else do
      state <- ensureDaemon repo identity requestedPort
      registerRepository state repo identity
      registration <- watchedRepo validate validationRevision repo identity
      let url = browserUrl state (Just (watchedId registration))
      putStrLn ("Gremlin is watching " <> repositoryRoot repo <> " at " <> url)
      unless noOpen (openBrowserWithFallback url)

removeGremlinRepository :: Repository -> IO ()
removeGremlinRepository repo = do
  state <- requireDaemon
  controlRequest state methodPost "/control/remove"
    (LBS.toStrict (encode (object ["root" .= repositoryRoot repo])))
  putStrLn ("Gremlin stopped watching " <> repositoryRoot repo)

-- Deinitialization must not leave a live daemon retaining decrypted state or
-- watching paths that are about to disappear. Absence and an older daemon's
-- 404 response are both harmless and make this operation idempotent.
unregisterGremlinRepositoryIfRunning :: Repository -> IO Bool
unregisterGremlinRepositoryIfRunning repo = do
  stateResult <- try readDaemonFile
  case stateResult of
    Left (_ :: IOException) -> pure False
    Right Nothing -> pure False
    Right (Just state) -> do
      alive <- daemonAlive state
      if not alive then pure False else do
        result <- try (controlRequest state methodPost "/control/remove"
          (LBS.toStrict (encode (object ["root" .= repositoryRoot repo]))))
        case result of
          Right () -> pure True
          Left (failure :: IOException)
            | "404" `Text.isInfixOf` Text.pack (show failure) -> pure False
            | otherwise -> throwIO failure

stopGremlinDaemon :: IO ()
stopGremlinDaemon = do
  state <- requireDaemon
  controlRequest state methodPost "/control/stop" ""
  waitForStop state 60
  putStrLn "Gremlin web daemon stopped."

repairGremlinDaemonState :: IO Bool
repairGremlinDaemonState = do
  path <- daemonStatePath
  createPrivateDirectory (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    exists <- doesFileExist path
    if not exists then pure False else do
      result <- try readDaemonFile
      case result of
        Right _ -> pure False
        Left (_ :: IOException) -> do
          suffix <- Text.unpack . encodeBase64Url <$> randomBytes 8
          renameFile path (path <> ".corrupt-" <> suffix)
          pure True

waitForStop :: DaemonFile -> Int -> IO ()
waitForStop _ 0 = ioError (userError "Gremlin web daemon did not stop")
waitForStop state attempts = do
  alive <- daemonAlive state
  if not alive then pure () else threadDelay 50000 >> waitForStop state (attempts - 1)

ensureDaemon :: Repository -> Identity -> Int -> IO DaemonFile
ensureDaemon repo identity requestedPort = do
  path <- daemonStatePath
  createPrivateDirectory (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    current <- readDaemonFile
    alive <- maybe (pure False) daemonAlive current
    case (current, alive) of
      (Just state, True) -> do
        when (requestedPort /= 0 && requestedPort /= daemonPort state) $
          ioError (userError ("Gremlin web daemon already uses port " <> show (daemonPort state) <>
            "; stop it before selecting a different port"))
        pure state
      _ -> do
        removeIfPresent path
        spawnDaemon repo identity requestedPort
        waitForDaemon 60

spawnDaemon :: Repository -> Identity -> Int -> IO ()
spawnDaemon repo identity port = do
  executable <- getExecutablePath
  environment <- getEnvironment
  let childEnvironment = ("GREMLIN_SERVE_DAEMON", "1") :
        filter ((/= "GREMLIN_SERVE_DAEMON") . fst) environment
      arguments =
        [ "--repo", repositoryRoot repo
        , "--identity", identityPath identity
        , "serve", "--port", show port, "--no-open"
        ]
      config = (proc executable arguments)
        { env = Just childEnvironment
        , std_in = NoStream
        , std_out = NoStream
        , std_err = NoStream
        , create_group = True
        , new_session = True
        }
  void (createProcess config)

waitForDaemon :: Int -> IO DaemonFile
waitForDaemon 0 = ioError (userError "Gremlin web daemon did not start")
waitForDaemon attempts = do
  threadDelay 100000
  current <- readDaemonFile
  alive <- maybe (pure False) daemonAlive current
  case (current, alive) of
    (Just state, True) -> pure state
    _ -> waitForDaemon (attempts - 1)

requireDaemon :: IO DaemonFile
requireDaemon = do
  current <- readDaemonFile
  alive <- maybe (pure False) daemonAlive current
  case (current, alive) of
    (Just state, True) -> pure state
    _ -> ioError (userError "Gremlin web daemon is not running")

daemonAlive :: DaemonFile -> IO Bool
daemonAlive state = do
  result <- try (controlRequest state methodGet "/control/status" "")
  pure $ case result of Right () -> True; Left (_ :: IOException) -> False

registerRepository :: DaemonFile -> Repository -> Identity -> IO ()
registerRepository state repo identity = controlRequest state methodPost "/control/add"
  (LBS.toStrict (encode (AddRequest (repositoryRoot repo) (identityPath identity))))

controlRequest :: DaemonFile -> Method -> BS.ByteString -> BS.ByteString -> IO ()
controlRequest state method path body = do
  verifyDaemon state
  response <- httpExchange (daemonPort state) (method <> " " <> path <>
    " HTTP/1.1\r\nHost: 127.0.0.1:" <> BS8.pack (show (daemonPort state)) <>
    "\r\nAuthorization: Bearer " <> Text.encodeUtf8 (daemonControlToken state) <>
    "\r\nContent-Type: application/json\r\nContent-Length: " <>
    BS8.pack (show (BS.length body)) <> "\r\nConnection: close\r\n\r\n" <> body)
  unless (successfulResponse response) $
    ioError (userError ("Gremlin web daemon rejected the request: " <>
      BS8.unpack (BS.takeWhile (/= 13) response)))

verifyDaemon :: DaemonFile -> IO ()
verifyDaemon state = do
  nonce <- encodeBase64Url <$> randomBytes 32
  response <- httpExchange (daemonPort state)
    ("GET /control/challenge?nonce=" <> Text.encodeUtf8 nonce <>
      " HTTP/1.1\r\nHost: 127.0.0.1:" <> BS8.pack (show (daemonPort state)) <>
      "\r\nConnection: close\r\n\r\n")
  unless (successfulResponse response) $
    ioError (userError "process on the recorded Gremlin port did not answer the authenticated challenge")
  let (_, separated) = BS.breakSubstring "\r\n\r\n" response
      body = BS.drop 4 separated
  ChallengeResponse echoed proof <- either (ioError . userError) pure (decodeJsonStrict body)
  expected <- daemonChallengeProof (daemonControlToken state) nonce
  unless (echoed == nonce && constantTimeEquals (Text.encodeUtf8 expected) (Text.encodeUtf8 proof)) $
    ioError (userError "process on the recorded Gremlin port is not the Gremlin daemon")

daemonChallengeProof :: Text -> Text -> IO Text
daemonChallengeProof token nonce = encodeBase64Url <$> hmacSha256 (Text.encodeUtf8 token)
  ("gremlin/web-daemon/challenge/v1\NUL" <> Text.encodeUtf8 nonce)

successfulResponse :: BS.ByteString -> Bool
successfulResponse response = "HTTP/1.1 2" `BS.isPrefixOf` response

httpExchange :: Int -> BS.ByteString -> IO BS.ByteString
httpExchange port request = do
  result <- timeout 2000000 (Socket.withSocketsDo $ do
    socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    let close = Socket.close socket
    (do
      Socket.connect socket (Socket.SockAddrInet (fromIntegral port)
        (Socket.tupleToHostAddress (127, 0, 0, 1)))
      SocketBS.sendAll socket request
      receiveAll socket) `finally` close)
  maybe (ioError (userError "timed out communicating with the Gremlin web daemon")) pure result

receiveAll :: Socket.Socket -> IO BS.ByteString
receiveAll socket = go 0 []
 where
  go total chunks = do
    chunk <- SocketBS.recv socket 4096
    let next = total + BS.length chunk
    when (next > 131072) (ioError (userError "Gremlin web daemon response exceeds 128 KiB"))
    if BS.null chunk then pure (BS.concat (reverse chunks)) else go next (chunk : chunks)

runDaemon :: Repository -> Identity -> Int -> WebValidation -> WebValidationRevision ->
  WebMutation -> IO ()
runDaemon initialRepo initialIdentity requestedPort validate validationRevision mutate = do
  browserToken <- encodeBase64Url <$> randomBytes 32
  controlToken <- encodeBase64Url <$> randomBytes 32
  csrfToken <- encodeBase64Url <$> randomBytes 32
  initial <- watchedRepo validate validationRevision initialRepo initialIdentity
  registry <- newMVar (Map.singleton (watchedId initial) initial)
  revisionRef <- newIORef (Revisions "starting" Map.empty)
  now <- getCurrentTime
  presence <- newMVar (Presence 0 now)
  shutdown <- newMVar (pure ())
  (port, socket) <- if requestedPort == 0 then openFreePort else openLoopbackPort requestedPort
  let daemonFile = DaemonFile port controlToken browserToken
  writeDaemonFile daemonFile
  _ <- forkIO (revisionWatcher registry revisionRef)
  let configured = setHost "127.0.0.1" (setPort port
        (setGracefulShutdownTimeout (Just 3)
          (setInstallShutdownHandler (\close -> do
            modifyMVar_ shutdown (const (pure close))
            void (forkIO (idleMonitor presence close))) defaultSettings)))
  runSettingsSocket configured socket
    (application registry browserToken controlToken csrfToken revisionRef presence shutdown
      validate validationRevision mutate)
    `finally` cleanupDaemonFile daemonFile

watchedRepo :: WebValidation -> WebValidationRevision -> Repository -> Identity -> IO WatchedRepo
watchedRepo validate validationRevision repo identity =
  withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Shared $ \_ -> do
    context <- loadTrust repo identity
    -- Opening the live state now rejects inaccessible or corrupt registrations.
    validate repo context
    validationKey <- validationRevision repo context
    refs <- listRefTips repo "refs/gremlin/"
    withLiveStateDatabase repo context (\_ _ -> pure ())
    verified <- newMVar (VerifiedLiveState refs validationKey context)
    leaseCache <- newLeaseCache
    files <- newRepositoryWatch
    pure WatchedRepo
      { watchedId = trustStateRepository (trustContextState context)
      , watchedRepository = repo
      , watchedIdentity = identity
      , watchedValidation = validate
      , watchedValidationRevision = validationRevision
      , watchedVerifiedState = verified
      , watchedLeaseCache = leaseCache
      , watchedFiles = files
      }

application :: MVar (Map.Map Text WatchedRepo) -> Text -> Text -> Text -> IORef Revisions ->
  MVar Presence -> MVar (IO ()) -> WebValidation -> WebValidationRevision -> WebMutation -> Application
application registry token controlToken csrfToken revisionRef presence shutdown validate validationRevision mutate request respond
  | not (validHost request) = respond (plain status400 "Invalid Host header.")
  | rawPathInfo request == "/control/challenge" && requestMethod request == methodGet =
      case queryText "nonce" request of
        Nothing -> respond (plain status400 "Challenge nonce is required.")
        Just nonce -> do
          proof <- daemonChallengeProof controlToken nonce
          respond (jsonResponse status200 (object ["nonce" .= nonce, "proof" .= proof]))
  | "/control/" `BS.isPrefixOf` rawPathInfo request =
      controlApplication registry controlToken presence shutdown validate validationRevision request respond
  | rawPathInfo request == "/auth" = case lookup "token" (queryString request) of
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
  | not (authenticated token request) = respond (plain status401
      "Authenticate using the URL printed by gremlin serve.")
  | rawPathInfo request == "/select" && requestMethod request == methodGet = do
      repos <- readMVar registry
      case queryText "repo" request >>= (`Map.lookup` repos) of
        Just selected -> respond $ responseLBS status303
          [(hLocation, "/?repo=" <> Text.encodeUtf8 (urlComponent (watchedId selected))),
           (hSetCookie, selectionCookie (watchedId selected))] ""
        Nothing -> respond (plain status404 "Unknown repository.")
  | rawPathInfo request == "/events" && requestMethod request == methodGet =
      liveEvents revisionRef presence request >>= respond
  | rawPathInfo request == "/live.js" = respond liveScript
  | rawPathInfo request == "/theme.js" = respond themeScript
  | rawPathInfo request == "/assets/gremlin-icon.png" = respond (png gremlinIcon)
  | rawPathInfo request == "/assets/pagella-regular.woff2" = respond (font pagellaRegular)
  | rawPathInfo request == "/assets/pagella-bold.woff2" = respond (font pagellaBold)
  | rawPathInfo request == "/assets/pagella-italic.woff2" = respond (font pagellaItalic)
  | otherwise = do
      repos <- readMVar registry
      case selectedRepository request repos of
        Nothing -> noRepositoriesPage revisionRef (Map.elems repos) >>= respond
        Just selected -> repositoryApplication selected (Map.elems repos) csrfToken revisionRef mutate request respond

controlApplication :: MVar (Map.Map Text WatchedRepo) -> Text -> MVar Presence ->
  MVar (IO ()) -> WebValidation -> WebValidationRevision -> Application
controlApplication registry token presence shutdown validate validationRevision request respond
  | not (authorizedControl token request) = respond (plain status403 "Invalid daemon control token.")
  | requestMethod request == methodGet && rawPathInfo request == "/control/status" = do
      repos <- Map.elems <$> readMVar registry
      Presence browserCount _ <- readMVar presence
      respond (jsonResponse status200 (object
        [ "browser_count" .= browserCount
        , "repositories" .= map (repositoryRoot . watchedRepository) repos
        ]))
  | requestMethod request == methodPost && rawPathInfo request == "/control/add" = do
      decoded <- decodeRequestBody request
      case decoded of
        Left message -> respond (plain status400 (Text.encodeUtf8 message))
        Right (AddRequest root identityPathValue) -> do
          repo <- discoverRepository (Just root)
          identity <- loadIdentity identityPathValue
          watched <- watchedRepo validate validationRevision repo identity
          modifyMVar_ registry (pure . Map.insert (watchedId watched) watched)
          touchIdle presence
          respond (plain status204 "")
  | requestMethod request == methodPost && rawPathInfo request == "/control/remove" = do
      decoded <- decodeRequestBody request
      case decoded of
        Left message -> respond (plain status400 (Text.encodeUtf8 message))
        Right (RemoveRequest root) -> do
          canonicalRoot <- canonicalizePath root
          removed <- modifyMVar registry $ \repos -> do
            let kept = Map.filter ((/= canonicalRoot) . repositoryRoot . watchedRepository) repos
            pure (kept, Map.size kept /= Map.size repos)
          when removed (touchIdle presence)
          respond (plain status204 "")
  | requestMethod request == methodPost && rawPathInfo request == "/control/stop" = do
      received <- respond (plain status202 "stopping")
      close <- readMVar shutdown
      void (forkIO (threadDelay 50000 >> close))
      pure received
  | otherwise = respond (plain status404 "Unknown daemon control operation.")

authorizedControl :: Text -> Request -> Bool
authorizedControl expected request = case lookup hAuthorization (requestHeaders request) of
  Just header -> case BS.stripPrefix "Bearer " header of
    Just supplied -> constantTimeEquals (Text.encodeUtf8 expected) supplied
    Nothing -> False
  Nothing -> False

decodeRequestBody :: FromJSON a => Request -> IO (Either Text a)
decodeRequestBody request = do
  body <- strictRequestBody request
  if LBS.length body > 65536
    then pure (Left "Request body exceeds 64 KiB.")
    else pure (either (Left . Text.pack) Right (eitherDecodeStrict' (LBS.toStrict body)))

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

repositoryApplication :: WatchedRepo -> [WatchedRepo] -> Text -> IORef Revisions ->
  WebMutation -> Application
repositoryApplication selected repos csrfToken revisionRef mutate request respond
  | requestMethod request == methodPost && rawPathInfo request == "/issues" = do
      if not (validOrigin request)
        then respond (plain status403 "Invalid form origin.")
        else do
          result <- createIssueWebMutation selected csrfToken mutate request
          case result of
            Left failure -> withLiveState selected (\_ refs database leases markdown ->
              newIssuePage repos csrfToken repo database leases refs markdown revisionRef selectedId (Just failure)) >>= respond
            Right identifier -> respond $ responseLBS status303
              [(hLocation, Text.encodeUtf8 ("/issue/" <> identifier <> "?repo=" <> urlComponent selectedId))] ""
  | requestMethod request == methodPost && "/issue/" `BS.isPrefixOf` rawPathInfo request = do
      if not (validOrigin request)
        then respond (plain status403 "Invalid form origin.")
        else do
          result <- issueWebMutation selected csrfToken mutate request
          case result of
            Left failure -> withLiveState selected (\_ refs database leases markdown ->
              issuePage repos csrfToken repo database leases refs markdown revisionRef selectedId
                (decodeRoutePath 7 request) (Just failure)) >>= respond
            Right (identifier, returnTo) ->
              let dest = case returnTo of
                    Just "/decisions" -> "/decisions?repo=" <> urlComponent selectedId
                    _ -> "/issue/" <> identifier <> "?repo=" <> urlComponent selectedId
              in respond $ responseLBS status303 [(hLocation, Text.encodeUtf8 dest)] ""
  | requestMethod request /= methodGet = respond (plain status405 "Method not allowed.")
  | rawPathInfo request == "/new" =
      withLiveState selected (\_ refs database leases markdown ->
        newIssuePage repos csrfToken repo database leases refs markdown revisionRef selectedId Nothing) >>= respond
  | rawPathInfo request == "/decisions" =
      withLiveState selected (\_ refs database leases markdown ->
        decisionsPage repos csrfToken repo database leases refs markdown revisionRef selectedId) >>= respond
  | rawPathInfo request == "/health" =
      withLiveState selected (\_ refs database leases markdown ->
        healthPage repos repo database leases refs markdown revisionRef selectedId) >>= respond
  | rawPathInfo request == "/repo" =
      withLiveState selected (\context refs database leases markdown ->
        repoPage repos repo context refs database leases markdown revisionRef selectedId) >>= respond
  | rawPathInfo request == "/docs" =
      withLiveState selected (\_ refs database leases markdown ->
        documentsPage repos repo database leases refs markdown revisionRef selectedId request) >>= respond
  | rawPathInfo request == "/file" =
      withLiveState selected (\_ refs database leases markdown ->
        repositoryDocumentPage repos repo database leases refs markdown revisionRef selectedId (queryText "path" request)) >>= respond
  | rawPathInfo request == "/" = withLiveState selected (\_ refs database leases markdown ->
      dashboard repos repo database leases refs markdown revisionRef selectedId request) >>= respond
  | "/issue/" `BS.isPrefixOf` rawPathInfo request =
      withLiveState selected (\_ refs database leases markdown ->
        issuePage repos csrfToken repo database leases refs markdown revisionRef selectedId
          (decodeRoutePath 7 request) Nothing) >>= respond
  | "/doc/" `BS.isPrefixOf` rawPathInfo request =
      withLiveState selected (\_ refs database leases markdown ->
        documentPage repos repo database leases refs markdown revisionRef selectedId (decodeRoutePath 5 request)) >>= respond
  | otherwise = withLiveState selected (\_ refs database leases markdown ->
      notFoundPage repos repo database leases refs markdown revisionRef selectedId) >>= respond
 where
  repo = watchedRepository selected
  selectedId = watchedId selected
  decodeRoutePath prefix = Text.decodeUtf8 . BS.drop prefix . rawPathInfo

validOrigin :: Request -> Bool
validOrigin request = case (lookup hOrigin (requestHeaders request), requestHeaderHost request) of
  (Just origin, Just host) -> origin == "http://" <> host
  _ -> False

formField :: BS.ByteString -> Query -> Maybe Text
formField name values = do
  bytes <- joinMaybe (lookup name values)
  either (const Nothing) Just (Text.decodeUtf8' bytes)
 where
  joinMaybe (Just (Just value)) = Just value
  joinMaybe _ = Nothing

parseWebTags :: Text -> [Text]
parseWebTags raw =
  nub (filter (not . Text.null) (map (Text.toLower . Text.strip) (Text.split (\c -> c == ',' || isSpace c) raw)))

createIssueWebMutation :: WatchedRepo -> Text -> WebMutation -> Request ->
  IO (Either (Status, FormFailure) Text)
createIssueWebMutation selected csrfToken mutate request = do
  body <- strictRequestBody request
  let fields = parseQuery (LBS.toStrict body)
      issueTitle = Text.strip (fromMaybe "" (formField "title" fields))
      issueBody = Text.strip (fromMaybe "" (formField "body" fields))
      rawStatus = Text.strip (fromMaybe "ready" (formField "status" fields))
      rawTags = Text.strip (fromMaybe "" (formField "tags" fields))
      suppliedCsrf = formField "csrf" fields
      failure status message = pure (Left (status, FormFailure
        { failureAction = "create"
        , failureActionId = ""
        , failureBody = issueBody
        , failureTitle = Just issueTitle
        , failureStatus = Just rawStatus
        , failureTags = Just rawTags
        , failureMessage = message
        }))
  if LBS.length body > 65536
    then failure status413 "Issue submissions are limited to 64 KiB."
    else if maybe True (not . constantTimeEquals (Text.encodeUtf8 csrfToken) . Text.encodeUtf8) suppliedCsrf
      then failure status403 "This form was out of date. Your text is kept below; submit it again."
      else if Text.null issueTitle
        then failure status422 "Enter a title for the issue."
        else if rawStatus `notElem` ["backlog", "ready", "in_progress", "blocked"]
          then failure status422 "Initial status must be backlog, ready, in_progress, or blocked."
          else do
            identifier <- newEntityId
            now <- timestamp
            state <- webRepositoryState (watchedRepository selected)
            let tags = parseWebTags rawTags
                payloadFields =
                  [ "operation" .= ("issue.add" :: Text)
                  , "id" .= identifier
                  , "title" .= issueTitle
                  , "body" .= issueBody
                  , "tags" .= tags
                  , "anchors" .= webIssueAnchors issueBody
                  , "created_at" .= now
                  , "repository_state" .= state
                  ] <> if rawStatus == "backlog"
                         then []
                         else ["schema" .= (2 :: Int), "status" .= rawStatus]
            applied <- try (mutate (watchedRepository selected) (watchedIdentity selected) (object payloadFields))
            case applied of
              Right () -> pure (Right identifier)
              Left (problem :: IOException) -> failure status409 (Text.pack (if isUserError problem
                then ioeGetErrorString problem else show problem))

issueWebMutation :: WatchedRepo -> Text -> WebMutation -> Request ->
  IO (Either (Status, FormFailure) (Text, Maybe Text))
issueWebMutation selected csrfToken mutate request = do
  body <- strictRequestBody request
  let fields = parseQuery (LBS.toStrict body)
      identifier = Text.decodeUtf8 (BS.drop 7 (rawPathInfo request))
      commentBody = Text.strip (fromMaybe "" (formField "body" fields))
      action = formField "action" fields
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
        , failureMessage = message
        }))
      outdated = "This page was out of date. Your text is kept below; submit it again."
      runPayload payload = do
        applied <- try (mutate (watchedRepository selected) (watchedIdentity selected) payload)
        case applied of
          Right () -> pure (Right (identifier, returnTo))
          Left (problem :: IOException) -> failure status409 (Text.pack (if isUserError problem
            then ioeGetErrorString problem else show problem))
  if LBS.length body > 65536
    then failure status413 "Responses are limited to 64 KiB."
    else if maybe True (not . constantTimeEquals (Text.encodeUtf8 csrfToken) . Text.encodeUtf8) suppliedCsrf
      then failure status403 outdated
      else do
        issueState <- withLiveState selected $ \_ _ database leases _ -> do
          rows <- query database
            "SELECT revision,status,archived_at,removed_at FROM issues WHERE id=?" [SqlText identifier]
          anchorRows <- query database
            "SELECT path,snippet FROM issue_anchors WHERE issue_id=? AND predicate='absent'" [SqlText identifier]
          let claimed = any ((== identifier) . leaseIssue) leases
          pure $ case rows of
            [[SqlText revision, SqlText currentStatus, archivedAt, removedAt]] ->
              Just (revision, currentStatus, archivedAt, removedAt, claimed, anchorRows)
            _ -> Nothing
        case issueState of
          Nothing -> failure status404 "This issue no longer exists."
          Just (_, _, _, removedAt, _, _)
            | removedAt /= SqlNull ->
                failure status409 "Removed issues cannot be changed in the browser."
          Just (baseRevision, currentStatus, archivedAt, _, claimed, anchorRows) -> do
            let isArchived = archivedAt /= SqlNull
            now <- timestamp
            case action of
              Just "unarchive" ->
                if not isArchived
                  then pure (Right (identifier, returnTo))
                  else runPayload (object
                    [ "operation" .= ("issue.unarchive" :: Text)
                    , "id" .= identifier
                    , "base_revision" .= baseRevision
                    , "updated_at" .= now
                    ])
              _ | isArchived ->
                  failure status409 "Archived or removed issues cannot be changed in the browser."
              Just "comment" ->
                if Text.null commentBody
                  then failure status422 "Write a response before submitting."
                  else if not (validActionId actionId)
                    then failure status400 outdated
                    else runPayload (object
                      [ "operation" .= ("issue.comment" :: Text), "id" .= identifier
                      , "comment_id" .= actionId, "body" .= commentBody
                      , "origin" .= ("user" :: Text), "created_at" .= now
                      ])
              Just "reject" ->
                if Text.null commentBody
                  then failure status422 "Write a response before submitting."
                  else if not (validActionId actionId)
                    then failure status400 outdated
                    else runPayload (object
                      [ "operation" .= ("issue.reject" :: Text), "id" .= identifier
                      , "comment_id" .= actionId, "body" .= commentBody
                      , "origin" .= ("user" :: Text), "base_revision" .= baseRevision
                      , "updated_at" .= now
                      ])
              Just "answer" ->
                if Text.null commentBody
                  then failure status422 "Write your answer before marking ready."
                  else if not (validActionId actionId)
                    then failure status400 outdated
                    else do
                      let commentPayload = object
                            [ "operation" .= ("issue.comment" :: Text), "id" .= identifier
                            , "comment_id" .= actionId, "body" .= commentBody
                            , "origin" .= ("user" :: Text), "created_at" .= now
                            ]
                          editPayload = object
                            [ "operation" .= ("issue.edit" :: Text), "id" .= identifier
                            , "title" .= (Nothing :: Maybe Text)
                            , "body" .= (Nothing :: Maybe Text)
                            , "anchors" .= (Nothing :: Maybe [Value])
                            , "status" .= ("ready" :: Text)
                            , "base_revision" .= baseRevision
                            , "updated_at" .= now
                            ]
                      appliedComment <- try (mutate (watchedRepository selected) (watchedIdentity selected) commentPayload)
                      case appliedComment of
                        Left (problem :: IOException) -> failure status409 (Text.pack (if isUserError problem
                          then ioeGetErrorString problem else show problem))
                        Right () -> runPayload editPayload
              Just "status" ->
                case Text.strip <$> formField "status" fields of
                  Just nextStatus | nextStatus `elem` ["backlog", "ready", "in_progress", "blocked", "cancelled"] ->
                    if nextStatus == currentStatus
                      then pure (Right (identifier, returnTo))
                      else runPayload (object
                        [ "operation" .= ("issue.edit" :: Text), "id" .= identifier
                        , "title" .= (Nothing :: Maybe Text)
                        , "body" .= (Nothing :: Maybe Text)
                        , "anchors" .= (Nothing :: Maybe [Value])
                        , "status" .= nextStatus
                        , "base_revision" .= baseRevision
                        , "updated_at" .= now
                        ])
                  _ -> failure status422 "Unsupported status transition."
              Just "edit" ->
                let nextTitle = Text.strip (fromMaybe "" (formField "title" fields))
                    nextBody = Text.strip (fromMaybe "" (formField "body" fields))
                in if Text.null nextTitle
                    then failure status422 "Title cannot be empty."
                    else runPayload (object
                      [ "operation" .= ("issue.edit" :: Text), "id" .= identifier
                      , "title" .= nextTitle
                      , "body" .= nextBody
                      , "anchors" .= webIssueAnchors nextBody
                      , "status" .= (Nothing :: Maybe Text)
                      , "base_revision" .= baseRevision
                      , "updated_at" .= now
                      ])
              Just "resolve" -> do
                failures <- checkWebAnchors (watchedRepository selected) anchorRows
                let forceResolve = formField "force" fields == Just "1"
                    reason = mfilter (not . Text.null) (Text.strip <$> formField "reason" fields)
                if not (null failures) && not forceResolve
                  then failure status409 ("Source snippets still exist: " <> Text.intercalate ", " failures <>
                    ". Update the source or force resolve with a reason.")
                  else if forceResolve && maybe True Text.null reason
                    then failure status422 "Provide a reason when force-resolving with failing source anchors."
                    else runPayload (object
                      [ "operation" .= ("issue.resolve" :: Text), "id" .= identifier
                      , "base_revision" .= baseRevision, "updated_at" .= now
                      , "force" .= forceResolve, "reason" .= reason
                      , "failed_anchors" .= failures
                      ])
              Just "reopen" ->
                runPayload (object
                  [ "operation" .= ("issue.reopen" :: Text), "id" .= identifier
                  , "base_revision" .= baseRevision, "updated_at" .= now
                  ])
              Just "archive" ->
                if currentStatus `notElem` ["done", "cancelled"]
                  then failure status409 "Only done or cancelled issues can be archived."
                  else if claimed
                    then failure status409 "Claimed issues cannot be archived."
                    else runPayload (object
                      [ "operation" .= ("issue.archive" :: Text), "id" .= identifier
                      , "base_revision" .= baseRevision, "updated_at" .= now
                      ])
              Just "tag_add" ->
                let tags = parseWebTags (fromMaybe "" (formField "tags" fields))
                in if null tags
                    then failure status422 "Enter at least one tag to add."
                    else runPayload (object
                      [ "operation" .= ("issue.tag" :: Text), "id" .= identifier
                      , "add" .= True, "tags" .= tags
                      , "base_revision" .= baseRevision, "updated_at" .= now
                      ])
              Just "tag_remove" ->
                let tags = parseWebTags (fromMaybe "" (formField "tag" fields))
                in if null tags
                    then failure status422 "Missing tag name."
                    else runPayload (object
                      [ "operation" .= ("issue.tag" :: Text), "id" .= identifier
                      , "add" .= False, "tags" .= tags
                      , "base_revision" .= baseRevision, "updated_at" .= now
                      ])
              _ -> failure status400 "This form was not recognized. Your text is kept below."

webRepositoryState :: Repository -> IO Value
webRepositoryState repo = do
  branch <- optionalGit ["symbolic-ref", "--short", "-q", "HEAD"]
  commit <- optionalGit ["rev-parse", "--verify", "HEAD"]
  dirty <- not . Text.null . Text.strip <$>
    gitText repo ["status", "--porcelain=v1", "--untracked-files=normal"]
  pure (object
    [ "format" .= (1 :: Int)
    , "branch" .= branch
    , "commit" .= commit
    , "worktree_dirty" .= dirty
    ])
 where
  optionalGit arguments = do
    result <- try (Text.strip <$> gitText repo arguments) :: IO (Either IOException Text)
    pure $ case result of
      Right value | not (Text.null value) -> Just value
      _ -> Nothing

webIssueAnchors :: Text -> [Value]
webIssueAnchors body =
  [ object ["path" .= path, "snippet" .= snippet, "predicate" .= ("absent" :: Text)]
  | (path, snippet) <- pairs
  ]
 where
  pairs = if null paragraphPairs then wholeBodyPair else paragraphPairs
  paragraphPairs =
    [ (path, snippet)
    | paragraph <- Text.splitOn "\n\n" body
    , Just path <- [markdownTarget paragraph]
    , Just snippet <- [passageSnippet paragraph]
    ]
  wholeBodyPair = case (markdownTarget body, passageSnippet body) of
    (Just path, Just snippet) -> [(path, snippet)]
    _ -> []
  markdownTarget paragraph = do
    let (_, afterOpen) = Text.breakOn "](" paragraph
    if Text.null afterOpen then Nothing else do
      let target = Text.takeWhile (/= ')') (Text.drop 2 afterOpen)
      if Text.null target || any (`Text.isPrefixOf` target) ["http://", "https://", "gremlin:/"]
        then Nothing else Just target
  passageSnippet paragraph = between "Passage: “" "”" paragraph <|> between "Passage: \"" "\"" paragraph
  between begin end textValue =
    let (_, found) = Text.breakOn begin textValue
        remainder = Text.drop (Text.length begin) found
        (result, closing) = Text.breakOn end remainder
    in if Text.null found || Text.null result || Text.null closing then Nothing else Just result

checkWebAnchors :: Repository -> [[SqlValue]] -> IO [Text]
checkWebAnchors repo rows = fmap concat (traverse check rows)
 where
  check [SqlText referencedPath, SqlText snippet] = do
    present <- isAnchorSnippetPresent repo referencedPath snippet
    pure [referencedPath | present]
  check _ = pure []

isAnchorSnippetPresent :: Repository -> Text -> Text -> IO Bool
isAnchorSnippetPresent repo referencedPath snippet = do
  let rawPath = stripAnchorLine (Text.takeWhile (/= '#') referencedPath)
      parts = Text.splitOn "/" (Text.replace "\\" "/" rawPath)
  if Text.null rawPath || "/" `Text.isPrefixOf` rawPath || "\\" `Text.isPrefixOf` rawPath ||
      any (`elem` ["", ".", ".."]) parts
    then pure False
    else do
      let absolute = repositoryRoot repo </> Text.unpack rawPath
      exists <- doesFileExist absolute
      if not exists
        then pure False
        else do
          root <- canonicalizePath (repositoryRoot repo)
          resolved <- canonicalizePath absolute
          let relative = makeRelative root resolved
          if isAbsolute relative || ".." `elem` Text.splitOn "/" (Text.replace "\\" "/" (Text.pack relative))
            then pure False
            else do
              result <- tryIOError (TextIO.readFile absolute)
              pure (either (const False) (snippet `Text.isInfixOf`) result)
 where
  stripAnchorLine value = case Text.breakOnEnd ":" value of
    ("", _) -> value
    (prefix, suffix)
      | not (Text.null suffix) && Text.all isDigit suffix -> Text.dropEnd 1 prefix
      | otherwise -> value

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

touchIdle :: MVar Presence -> IO ()
touchIdle presence = do
  now <- getCurrentTime
  modifyMVar_ presence $ \(Presence count _) -> pure (Presence count now)

idleMonitor :: MVar Presence -> IO () -> IO ()
idleMonitor presence close = loop
 where
  loop = do
    threadDelay 30000000
    now <- getCurrentTime
    Presence count lastDetached <- readMVar presence
    if count == 0 && diffUTCTime now lastDetached >= 900 then close else loop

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
    result <- tryIOError (browserRevision watched)
    pure (either (const "unavailable") id result)
  publish repos revisions = do
    let registryDescription = Text.intercalate "\NUL"
          [identifier <> "=" <> Text.pack (repositoryRoot (watchedRepository repo))
          | (identifier, repo) <- Map.toAscList repos]
    registryRevision <- encodeBase64Url <$> sha256 (Text.encodeUtf8 registryDescription)
    writeIORef revisionRef (Revisions registryRevision revisions)

pageRevision :: IORef Revisions -> Maybe Text -> IO Text
pageRevision revisionRef selected = do
  Revisions registry repositories <- readIORef revisionRef
  pure (registry <> maybe "" (\identifier -> ":" <> Map.findWithDefault "unavailable" identifier repositories) selected)

daemonStatePath :: IO FilePath
daemonStatePath = do
  home <- gremlinHomeDirectory
  pure (home </> ".gremlin" </> "serve" </> "daemon.json")

readDaemonFile :: IO (Maybe DaemonFile)
readDaemonFile = do
  path <- daemonStatePath
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    Just <$> either (ioError . userError) pure (decodeJsonStrict bytes)

writeDaemonFile :: DaemonFile -> IO ()
writeDaemonFile state = do
  path <- daemonStatePath
  createPrivateDirectory (takeDirectory path)
  suffix <- Text.unpack . encodeBase64Url <$> randomBytes 8
  let temporary = path <> ".tmp-" <> suffix
  BS.writeFile temporary (LBS.toStrict (encode state))
  setPrivateFile temporary
  renameFile temporary path

cleanupDaemonFile :: DaemonFile -> IO ()
cleanupDaemonFile state = do
  current <- readDaemonFile
  when (current == Just state) (daemonStatePath >>= removeIfPresent)

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = doesFileExist path >>= \exists -> when exists (removeFile path)

createPrivateDirectory :: FilePath -> IO ()
createPrivateDirectory path = do
  createDirectoryIfMissing True path
#ifndef mingw32_HOST_OS
  setFileMode path 0o700
#endif

setPrivateFile :: FilePath -> IO ()
#ifdef mingw32_HOST_OS
setPrivateFile _ = pure ()
#else
setPrivateFile path = setFileMode path 0o600
#endif

browserUrl :: DaemonFile -> Maybe Text -> String
browserUrl state selected = "http://127.0.0.1:" <> show (daemonPort state) <>
  "/auth?token=" <> Text.unpack (daemonBrowserToken state) <>
  maybe "" (\identifier -> "&repo=" <> Text.unpack (urlComponent identifier)) selected

openBrowserWithFallback :: String -> IO ()
openBrowserWithFallback url = do
  opened <- tryIOError (openBrowser url)
  case opened of
    Right () -> pure ()
    Left failure -> hPutStrLn stderr
      ("gremlin: unable to open the browser automatically: " <> show failure <>
       "\nOpen this URL manually: " <> url)

timestamp :: IO Text
timestamp = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime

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
  (issues, finalTotal, finalPage, finalStatusCounts, filterNotice) <- case tagExprResult of
    Just (Left err) -> pure ([], 0, 1, [], Just err)
    Just (Right expr) -> do
      rows <- query database
        ("SELECT id,title,body,status,updated_at " <> scope <> " ORDER BY " <> statusOrderSql <> ",updated_at DESC,id")
        filterParameters
      let matched = filter (rowMatchesTagExpr tagMap expr) rows
          ordered = orderIssues (filterSort filters) unblocksMap matched
          matchedTotal = length ordered
          pNum = min requestedPage (max 1 ((matchedTotal + issueLimit - 1) `div` issueLimit))
          sliced = take issueLimit (drop ((pNum - 1) * issueLimit) ordered)
          counts = countRowStatuses ordered
      pure (sliced, matchedTotal, pNum, counts, Nothing)
    Nothing -> case filterSort filters of
      SortByImpact -> do
        rows <- query database
          ("SELECT id,title,body,status,updated_at " <> scope <> " ORDER BY " <> statusOrderSql <> ",updated_at DESC,id")
          filterParameters
        let ordered = orderIssues SortByImpact unblocksMap rows
            matchedTotal = length ordered
            pNum = min requestedPage (max 1 ((matchedTotal + issueLimit - 1) `div` issueLimit))
            sliced = take issueLimit (drop ((pNum - 1) * issueLimit) ordered)
            counts = countRowStatuses ordered
        pure (sliced, matchedTotal, pNum, counts, Nothing)
      SortByUpdated -> do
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
requestFilters request = IssueFilters (parameter "tag") (parameter "q") sortMode
 where
  parameter name = mfilter (not . Text.null) (Text.strip <$> queryText name request)
  sortMode = case parameter "sort" of
    Just "impact" -> SortByImpact
    _ -> SortByUpdated

noFilters :: IssueFilters
noFilters = IssueFilters Nothing Nothing SortByUpdated

filtered :: IssueFilters -> Bool
filtered filters = isJust (filterTag filters) || isJust (filterQuery filters)

filterQualifier :: IssueFilters -> Text
filterQualifier IssueFilters {..} =
  maybe "" (\tag -> " tagged “" <> tag <> "”") filterTag <>
  maybe "" (\needle -> " matching “" <> needle <> "”") filterQuery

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
  | otherwise = "<p class='result-summary'>" <> count <>
      (if filtered filters
        then " · <a href='" <> escape (issuesHref issueView noFilters) <> "'>Clear filters</a>"
        else "") <> "</p>"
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

issuePage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Text -> Maybe (Status, FormFailure) -> IO Response
issuePage repos csrfToken repo database leases refs markdown revisionRef repositoryId identifier failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  commentAction <- encodeBase64Url <$> randomBytes 16
  rejectAction <- encodeBase64Url <$> randomBytes 16
  answerAction <- encodeBase64Url <$> randomBytes 16
  rows <- query database
    "SELECT id,title,body,status,created_at,updated_at,creation_branch,creation_commit,creation_dirty,archived_at,removed_at,removal_reason,removal_actor,removal_agent_id FROM issues WHERE id=?"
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
      present <- if predName == "absent" then isAnchorSnippetPresent repo p s else pure False
      pure (p, s, predName, present)
    _ -> pure ("", "", "", False)) anchors
  let claims = filter ((== identifier) . leaseIssue) leases
      pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      failingAnchorCount = length [() | (_, _, "absent", True) <- anchorStatuses]
  workspace <- loadWorkspace database leases refs markdown noFilters
  let render status title = html status . page revision repositoryId title repos repo workspace NavRecord
  pure $ case rows of
    [[SqlText issueId, _, _, _, _, _, _, _, _, _, SqlText removedAt,
      SqlText reason, SqlText actor, agentId]] ->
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
      SqlNull, _, _, _]] ->
        let archived = archivedAt /= SqlNull
            whyHtml = if archived || status `elem` ["done", "cancelled"]
              then ""
              else maybe "" (whyPanel workspace) (explainWhy (workspaceConfig workspace) (workspaceHealthGraph workspace) issueId)
            unblocksCount = Map.findWithDefault 0 issueId (workspaceUnblocks workspace)
            unblocksBadge = if unblocksCount > 0
              then "<span class='status status-impact'>Unblocks " <> tshow unblocksCount <> "</span>"
              else ""
        in render pageStatus title $
          breadcrumb "/" "Open work" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue</p><h1>" <>
          escape title <> "</h1></div><div class='record-status'>" <> statusBadge status <> unblocksBadge <>
          (if archived then "<span class='status status-archived'>Archived</span>" else "") <> "</div>" <>
          editableTagRow csrfToken archived tags <>
          "<p class='record-meta'><code>" <> escape issueId <> "</code><span>Created " <>
          timeElement displayTimestamp created <> "</span><span>Updated " <>
          timeElement displayTimestamp updated <> "</span>" <> renderRepositoryState branch commit dirty <>
          "</p>" <> claimSummary claims <> "</header>" <>
          whyHtml <>
          "<article class='markdown paper'>" <> renderWorkspaceMarkdownAt 1 workspace Nothing body <> "</article>" <>
          triageSection csrfToken answerAction title body status archived (not (null claims)) failingAnchorCount formFailure <>
          relationSection outgoing incoming <>
          (if null anchors then "" else detailSection "Source anchors" (anchorStatusList anchorStatuses)) <>
          commentSection workspace comments <>
          issueActions csrfToken commentAction rejectAction status archived formFailure
    _ -> render status404 "Issue not found" $
      breadcrumb "/" "Open work" <>
      emptyState False "Issue not found"
        ("No issue with ID <code>" <> escape identifier <> "</code> exists in this repository.") <>
      maybe "" unsentResponse formFailure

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
        "<input id='new-issue-tags' type='text' name='tags' value='" <> escape initialTags <>
        "' placeholder='e.g. bug, ui, decision'></div></div>" <>
        "<div class='form-field'><label for='new-issue-body'>Description (Markdown)</label>" <>
        "<textarea id='new-issue-body' name='body' maxlength='65536' placeholder='Context, acceptance criteria, or links to files…'>\n" <>
        escape initialBody <> "</textarea></div>" <>
        "<div class='form-actions'><button type='submit' class='btn-primary'>Create issue</button>" <>
        "<a class='btn-secondary' href='/'>Cancel</a></div></form></section>"
  pure (html pageStatus (page revision repositoryId "New issue" repos repo workspace NavRecord content))

decisionsPage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
decisionsPage repos csrfToken repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let waiting = sortOn (\w -> (Down (length (waitingIssues w)), Down (Map.findWithDefault 0 (waitingDecisionId w) (workspaceUnblocks workspace)), waitingDecisionTitle w))
        (reportWaitingOnUser (workspaceHealthReport workspace))
      totalBlocked = summaryIssuesWaitingOnUser (reportSummary (workspaceHealthReport workspace))
  bodyRows <- query database "SELECT id,body,status,updated_at FROM issues WHERE removed_at IS NULL" []
  let issueInfo = Map.fromList
        [(iid, (body, st, upd)) | [SqlText iid, SqlText body, SqlText st, SqlText upd] <- bodyRows]
  cards <- traverse (renderDecisionCard workspace csrfToken issueInfo) waiting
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
  renderDecisionCard workspace csrf issueInfo WaitingOnUser {..} = do
    actionId <- encodeBase64Url <$> randomBytes 16
    let (body, st, upd) = Map.findWithDefault ("", "blocked", "") waitingDecisionId issueInfo
        unblocks = Map.findWithDefault (length waitingIssues) waitingDecisionId (workspaceUnblocks workspace)
        waitingLinks = foldMap (\wid ->
          let wTitle = Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)
              (_, wStatus, _) = Map.findWithDefault ("", "ready", "") wid issueInfo
          in "<li><a href='/issue/" <> escape wid <> "'>" <> statusBadge wStatus <> "<span>" <>
             escape wTitle <> "</span><code>" <> escape (Text.take 8 wid) <> "</code></a></li>") waitingIssues
    pure $
      "<article class='decision-card' data-live-key='decision:" <> escape waitingDecisionId <> "'>" <>
      "<header class='decision-header'><div class='decision-heading'>" <> statusBadge st <>
      "<span class='status status-impact'>Unblocks " <> tshow unblocks <> "</span>" <>
      "<h2><a href='/issue/" <> escape waitingDecisionId <> "'>" <> escape waitingDecisionTitle <> "</a></h2></div>" <>
      "<div class='decision-meta'><code>" <> escape (Text.take 8 waitingDecisionId) <> "</code>" <>
      (if Text.null upd then "" else timeElement displayDate upd) <> "</div></header>" <>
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
      "<a class='btn-secondary' href='/issue/" <> escape waitingDecisionId <> "'>Open full issue</a></div></form></article>"

healthPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
healthPage repos repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let report = workspaceHealthReport workspace
      summary = reportSummary report
      graph = workspaceHealthGraph workspace
      findings = sortOn (\f -> (severityRank (findingSeverity f), findingCode f, findingRoot f)) (reportFindings report)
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
        (if null findings
          then emptyState True "Dependency graph is healthy"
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
  renderFinding workspace HealthFinding {..} =
    let sevCls = case findingSeverity of
          SeverityError -> "sev-error"
          SeverityWarning -> "sev-warn"
        rootLink = case Map.lookup findingRoot (workspaceIssueTitles workspace) of
          Just t -> "<a class='finding-root' href='/issue/" <> escape findingRoot <> "'><strong>" <>
            escape t <> "</strong> <code>" <> escape (Text.take 8 findingRoot) <> "</code></a>"
          Nothing -> case findingRootTitle of
            Just t -> "<span class='finding-root'><strong>" <> escape t <> "</strong> <code>" <> escape (Text.take 8 findingRoot) <> "</code></span>"
            Nothing -> "<span class='finding-root'><code>" <> escape findingRoot <> "</code></span>"
        waitingHtml = if null findingWaiting then "" else
          "<div class='finding-waiting'><span>Affected tasks:</span> " <>
          Text.intercalate " · " (map (\wid ->
            "<a href='/issue/" <> escape wid <> "'>" <>
            escape (Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)) <> "</a>") findingWaiting) <>
          "</div>"
        hintHtml = maybe "" (\h -> "<p class='finding-hint'><strong>Hint:</strong> " <> escape h <> "</p>") findingHint
    in "<article class='finding-card " <> sevCls <> "'><header><span class='sev-badge " <> sevCls <> "'>" <>
       escape (severityText findingSeverity) <> "</span><code class='finding-code'>" <> escape findingCode <>
       "</code></header>" <> rootLink <> "<p class='finding-message'>" <> escape findingMessage <> "</p>" <>
       waitingHtml <> hintHtml <> "</article>"

repoPage :: [WatchedRepo] -> Repository -> TrustContext -> [(Text, Text)] -> Database -> [Lease] -> [Text] -> IORef Revisions -> Text -> IO Response
repoPage repos repo context refs database leases markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  configEntries <- loadConfigEntries database
  let state = trustContextState context
      proto = trustStateProtocol state
      members = sortOn (\m -> (roleSort (trustMemberRole m), trustMemberFingerprint m))
        (Map.elems (trustStateMembers state))
      visibilityText = case trustStateVisibility state of
        Private -> "Private (encrypted SQLCipher cache + XChaCha20-Poly1305 refs)"
        Public -> "Public (signed plaintext refs)"
      countPrefix prefix = length (filter ((prefix `Text.isPrefixOf`) . fst) refs)
      memberRow TrustMember {..} =
        "<tr><td><code>" <> escape trustMemberFingerprint <> "</code></td><td><span class='status " <>
        (if trustMemberRole == RoleAdmin then "status-in-progress" else "status-backlog") <> "'>" <>
        (if trustMemberRole == RoleAdmin then "Admin" else "Member") <> "</span></td><td><code>" <>
        escape (Text.take 24 trustMemberPublicKey) <> "…</code></td></tr>"
      configRow ConfigEntry {..} =
        "<tr><td><code>" <> escape configEntryKey <> "</code></td><td><code>" <>
        escape (Text.decodeUtf8 (LBS.toStrict (encode configEntryValue))) <> "</code></td><td><code>" <>
        escape (Text.decodeUtf8 (LBS.toStrict (encode configEntryDefault))) <> "</code></td><td>" <>
        (if configEntryOverridden then "<span class='status status-blocked'>Overridden</span>"
          else "<span class='status status-backlog'>Default</span>") <> "</td></tr>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Repository &amp; trust</h1></div>" <>
        "<section class='detail-section repo-overview'><h2>Trust &amp; protocol</h2><dl class='kv-grid'>" <>
        kv "Repository ID" ("<code>" <> escape (trustStateRepository state) <> "</code>") <>
        kv "Checkout path" ("<code>" <> escape (Text.pack (repositoryRoot repo)) <> "</code>") <>
        kv "Visibility" (escape visibilityText) <>
        kv "Trust epoch" (tshow (trustStateEpoch state)) <>
        kv "Roles enforced" (if trustStateRolesEnabled state then "Yes" else "No") <>
        kv "Protocol" ("Gen " <> tshow (protocolGeneration proto) <> " (min reader " <>
          tshow (protocolMinimumReader proto) <> ", min writer " <> tshow (protocolMinimumWriter proto) <> ")") <>
        "</dl></section>" <>
        "<section class='detail-section'><h2>Git ref inventory</h2><div class='health-summary'>" <>
        refStat (countPrefix "refs/gremlin/events/") "Replica event logs" <>
        refStat (countPrefix "refs/gremlin/trust/") "Trust refs" <>
        refStat (countPrefix "refs/gremlin/leases/") "Lease refs" <>
        refStat (countPrefix "refs/gremlin/secrets/") "Encrypted secrets" <>
        refStat (countPrefix "refs/gremlin/snapshots/") "Snapshots" <>
        "</div></section>" <>
        "<section class='detail-section'><h2>Trusted identities<b>" <> tshow (length members) <>
        "</b></h2><div class='table-scroll'><table class='data-table'><thead><tr><th>Fingerprint</th><th>Role</th><th>Ed25519 public key</th></tr></thead><tbody>" <>
        foldMap memberRow members <> "</tbody></table></div></section>" <>
        "<section class='detail-section'><h2>Repository configuration<b>" <> tshow (length configEntries) <>
        "</b></h2><div class='table-scroll'><table class='data-table'><thead><tr><th>Key</th><th>Effective</th><th>Default</th><th>Source</th></tr></thead><tbody>" <>
        foldMap configRow configEntries <> "</tbody></table></div></section>"
  pure (html status200 (page revision repositoryId "Repository & trust" repos repo workspace NavRepo content))
 where
  roleSort RoleAdmin = 0 :: Int
  roleSort RoleMember = 1
  kv label val = "<div><dt>" <> label <> "</dt><dd>" <> val <> "</dd></div>"
  refStat count label =
    "<div class='health-metric'><strong>" <> tshow count <> "</strong><span>" <> label <> "</span></div>"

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
        "<ul class='why-reasons'>" <> foldMap (\r -> "<li>" <> escape r <> "</li>") whyReasons <> "</ul>") <>
      (if null whyUnsatisfiedDeps then "" else
        "<div class='why-deps'><h3>Unsatisfied prerequisites <b>" <> tshow (length whyUnsatisfiedDeps) <> "</b></h3><ul>" <>
        foldMap depItem whyUnsatisfiedDeps <> "</ul></div>") <>
      (if null whySelfFindings then "" else
        "<div class='why-findings'><h3>Health findings</h3><ul>" <>
        foldMap (\f -> "<li><code>" <> escape (findingCode f) <> "</code> " <> escape (findingMessage f) <> "</li>") whySelfFindings <>
        "</ul></div>") <>
      "</section>"
 where
  depItem WhyDependency {..} =
    let titleText = fromMaybe (Map.findWithDefault (Text.take 8 whyDepId) whyDepId (workspaceIssueTitles workspace)) whyDepTitle
        statusHtml = maybe "" statusBadge whyDepStatus
        claimHtml = maybe "" (\l -> " <span class='card-chip chip-claim'><span class='claim-dot'></span>" <> escape (leaseAgentId l) <> "</span>") whyDepClaim
        waitingNote = if null whyDepWaitingOnUser then "" else " <span class='card-chip chip-warn'>Waiting on user</span>"
    in "<li><a href='/issue/" <> escape whyDepId <> "'>" <> statusHtml <> "<span>" <> escape titleText <>
       "</span></a>" <> claimHtml <> waitingNote <> "</li>"

editableTagRow :: Text -> Bool -> [[SqlValue]] -> Text
editableTagRow csrf archived rows =
  "<div class='tag-row record-tags'>" <>
  foldMap renderTag rows <>
  (if archived then "" else
    "<form method='post' class='inline-tag-add' data-live-key='tag-add-form'>" <>
    hiddenField "csrf" csrf <> hiddenField "action" "tag_add" <>
    "<label class='visually-hidden' for='inline-tag-input'>Add tag</label>" <>
    "<input id='inline-tag-input' type='text' name='tags' placeholder='+ tag' autocomplete='off' size='8'>" <>
    "<button type='submit' aria-label='Add tag'>Add</button></form>") <>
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

triageSection :: Text -> Text -> Text -> Text -> Text -> Bool -> Bool -> Int -> Maybe FormFailure -> Text
triageSection csrf answerAction title body status archived claimed failingAnchors failure
  | archived =
      "<section class='detail-section triage-section' data-live-key='triage-section'><h2>Triage</h2>" <>
      maybe "" failureNotice (mfilter ((== "unarchive") . failureAction) failure) <>
      "<div class='triage-bar'><form method='post'>" <> hiddenField "csrf" csrf <>
      hiddenField "action" "unarchive" <>
      "<button type='submit' class='btn-secondary'>Unarchive issue</button></form></div></section>"
  | otherwise =
      "<section class='detail-section triage-section' data-live-key='triage-section'><h2>Triage</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["status", "resolve", "reopen", "archive", "tag_add", "tag_remove"]) failure) <>
      (if status == "blocked"
        then "<div class='answer-callout'>" <>
          maybe "" failureNotice (mfilter ((== "answer") . failureAction) failure) <>
          "<form method='post' class='answer-form' data-live-key='answer-form'>" <>
          hiddenField "csrf" csrf <> hiddenField "action_id" (actionId "answer" answerAction) <>
          hiddenField "action" "answer" <>
          "<label for='answer-body'>Answer &amp; unblock (records a user comment and marks Ready)</label>" <>
          "<textarea id='answer-body' name='body' required maxlength='65536' placeholder='Record your decision or guidance to unblock this issue…'>" <>
          draft "answer" <> "</textarea>" <>
          "<button type='submit' class='btn-primary'>Answer &amp; mark ready</button></form></div>"
        else "") <>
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
  actionId action fresh = case failure of
    Just FormFailure {..} | failureAction == action && validActionId failureActionId -> failureActionId
    _ -> fresh
  draft action = case failure of
    Just FormFailure {..} | failureAction == action -> "\n" <> escape failureBody
    _ -> ""

anchorStatusList :: [(Text, Text, Text, Bool)] -> Text
anchorStatusList rows = "<div class='anchor-list'>" <> foldMap anchor rows <> "</div>"
 where
  anchor (path, snippet, predicate, stillPresent) =
    let pill = if predicate == "absent"
          then if stillPresent
            then "<span class='anchor-state anchor-fail'>● Still present</span>"
            else "<span class='anchor-state anchor-ok'>✓ Absent (satisfied)</span>"
          else "<span>must be " <> escape predicate <> "</span>"
    in "<article><header><code>" <> escape path <> "</code>" <> pill <> "</header><pre>" <>
       escape snippet <> "</pre></article>"

documentPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
documentPage repos repo database leases refs markdown revisionRef repositoryId identifier = do
  revision <- pageRevision revisionRef (Just repositoryId)
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE id=?"
    [SqlText identifier]
  workspace <- loadWorkspace database leases refs markdown noFilters
  let render status title = html status . page revision repositoryId title repos repo workspace NavDocuments
  pure $ case rows of
    [[SqlText _, SqlText path, SqlText title, SqlText content, SqlText updated]] ->
      let displayTitle = if Text.null title then lastPathPart path else title
      in render status200 displayTitle $
          breadcrumb "/docs" "Documents" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Project memory</p><h1>" <>
          escape displayTitle <> "</h1></div><p class='record-meta'><code>" <> escape path <>
          "</code><span>Updated " <> timeElement displayTimestamp updated <> "</span></p></header>" <>
          "<article class='markdown paper'>" <> renderWorkspaceMarkdownAt 1 workspace (Just path) content <>
          "</article>"
    _ -> render status404 "Document not found" $
      breadcrumb "/docs" "Documents" <>
      emptyState False "Document not found" "It may have been removed or moved to another path."

repositoryDocumentPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> IO Response
repositoryDocumentPage repos repo database leases refs markdown revisionRef repositoryId requestedPath = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let render status title = html status . page revision repositoryId title repos repo workspace NavDocuments
      missing status heading message = render status heading $
        breadcrumb "/docs" "Documents" <> emptyState False heading message
  case requestedPath of
    Just path | path `elem` workspaceRepositoryMarkdown workspace -> do
      result <- readRepositoryMarkdown repo path
      pure $ case result of
        Right content -> render status200 (lastPathPart path) $
          breadcrumb "/docs" "Documents" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Repository file</p><h1>" <>
          escape (lastPathPart path) <> "</h1></div><p class='record-meta'><code>" <> escape path <>
          "</code></p></header><article class='markdown paper'>" <>
          renderWorkspaceMarkdownAt 1 workspace (Just path) content <> "</article>"
        Left message -> missing status422 "File cannot be shown" (escape message)
    _ -> pure (missing status404 "File not found"
      "Only tracked or unignored Markdown files in this checkout can be shown.")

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
        "<section class='document-section'><div class='section-heading'><h2>" <> heading <>
        "</h2><span>" <> tshow (length rows) <> "</span></div><p class='section-note'>" <> note <>
        "</p>" <> documentTree route rows <> "</section>"
      title = "Documents" <> maybe "" (\value -> " matching “" <> value <> "”") needle
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>" <> escape title <> "</h1></div>" <>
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
      claims = filter ((`Map.member` issueTitles) . leaseIssue) leases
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
            ]
          openC = length [() | i <- matchingIssues, not (healthIssueArchived i), healthIssueStatus i `notElem` ["done", "cancelled"]]
          totalC = length [() | i <- matchingIssues, not (healthIssueArchived i)]
          archC = length [() | i <- matchingIssues, healthIssueArchived i]
          backC = length [() | i <- matchingIssues, not (healthIssueArchived i), healthIssueStatus i == "backlog"]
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
  (exitCode, output, _) <- readProcessWithExitCode "git"
    ["-C", repositoryRoot repo, "ls-files", "--cached", "--others", "--exclude-standard", "-z"] ""
  case exitCode of
    ExitFailure _ -> pure []
    ExitSuccess -> filterM available
      (filter validRepositoryMarkdown (Text.splitOn "\0" (Text.pack output)))
 where
  available path = do
    safeRepositoryMarkdownPath repo path

validRepositoryMarkdown :: Text -> Bool
validRepositoryMarkdown path =
  let parts = Text.splitOn "/" path
      extension = Text.toLower (Text.pack (takeExtension (Text.unpack path)))
  in not (Text.null path) && not (isAbsolute (Text.unpack path)) &&
    all (\part -> not (Text.null part) && part /= "." && part /= "..") parts &&
    ".git" `notElem` parts && ".gremlin" `notElem` parts &&
    extension `elem` [".md", ".markdown", ".mdown", ".mkd"]

readRepositoryMarkdown :: Repository -> Text -> IO (Either Text Text)
readRepositoryMarkdown repo path = do
  let fullPath = repositoryRoot repo </> Text.unpack path
  safe <- safeRepositoryMarkdownPath repo path
  if not safe then pure (Left "Repository Markdown path escapes the repository.") else do
    result <- tryIOError $ withBinaryFile fullPath ReadMode $ \handle -> do
      size <- hFileSize handle
      when (size > maxMarkdownBytes) $ ioError
        (userError "Repository Markdown files larger than 2 MiB are not rendered.")
      bytes <- BS.hGet handle (fromIntegral size)
      either (const (ioError (userError "Repository Markdown must be UTF-8."))) pure
        (Text.decodeUtf8' bytes)
    pure (either (Left . Text.pack . show) Right result)
 where
  maxMarkdownBytes = 2 * 1024 * 1024

safeRepositoryMarkdownPath :: Repository -> Text -> IO Bool
safeRepositoryMarkdownPath repo path
  | not (validRepositoryMarkdown path) = pure False
  | otherwise = do
      let candidate = repositoryRoot repo </> Text.unpack path
      exists <- doesFileExist candidate
      if not exists then pure False else do
        let components = drop 1 (scanl (</>) (repositoryRoot repo)
              (map Text.unpack (Text.splitOn "/" path)))
        symbolic <- or <$> mapM pathIsSymbolicLink components
        root <- canonicalizePath (repositoryRoot repo)
        resolved <- canonicalizePath candidate
        let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
            parts = Text.splitOn "/" relative
        pure (not symbolic && not (isAbsolute (Text.unpack relative)) &&
          not (".." `elem` parts) && ".git" `notElem` parts && ".gremlin" `notElem` parts)

page :: Text -> Text -> Text -> [WatchedRepo] -> Repository -> Workspace -> NavLocation -> Text -> Text
page revision repositoryId title repos repo workspace location content =
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>" <>
  escape title <> " · Gremlin</title><link rel='icon' href='/assets/gremlin-icon.png?v=2'>" <>
  "<script src='/theme.js'></script><style>" <> styles <>
  "</style><script src='/live.js' data-revision='" <> escape revision <>
  "' data-repository='" <> escape repositoryId <>
  "' defer></script></head><body><a class='skip-link' href='#main'>Skip to workspace</a>" <>
  -- The narrow-screen navigation drawer works without JavaScript via the checkbox,
  -- while live.js wires the accessible button in topbar.
  "<input type='checkbox' id='nav-toggle' class='nav-toggle' aria-hidden='true' tabindex='-1'>" <>
  topbar repos repo <> "<div class='app-layout'>" <>
  sidebar workspace location <> "<main id='main' class='workspace'>" <> content <>
  "</main></div>" <> keyboardHelpDialog <> "</body></html>"

keyboardHelpDialog :: Text
keyboardHelpDialog =
  "<div class='kbd-modal' id='kbd-modal' role='dialog' aria-modal='true' aria-labelledby='kbd-modal-title' hidden>" <>
  "<div class='kbd-modal-card'><header><h2 id='kbd-modal-title'>Keyboard shortcuts</h2>" <>
  "<button type='button' class='kbd-close' aria-label='Close keyboard shortcuts'>×</button></header>" <>
  "<dl class='kbd-list'>" <>
  "<div><dt><kbd>/</kbd></dt><dd>Focus filter input</dd></div>" <>
  "<div><dt><kbd>j</kbd> / <kbd>k</kbd></dt><dd>Move selection down / up in issue list</dd></div>" <>
  "<div><dt><kbd>Enter</kbd></dt><dd>Open selected issue</dd></div>" <>
  "<div><dt><kbd>n</kbd></dt><dd>Create a new issue</dd></div>" <>
  "<div><dt><kbd>c</kbd></dt><dd>Focus comment box on an issue</dd></div>" <>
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
  "<button class='kbd-help-btn' type='button' aria-label='Keyboard shortcuts' title='Keyboard shortcuts (?)'>?</button>" <>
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
        let contested = claimState allLeases lease /= "active"
            cls = if contested then "card-chip chip-contested" else "card-chip chip-claim"
        in "<span class='" <> cls <> "'><span class='claim-dot'></span>" <> escape (leaseAgentId lease) <>
           (if contested then " · " <> escape (claimState allLeases lease) else "") <> "</span>") issueLeases
      blockerCount = Map.findWithDefault 0 identifier (workspaceBlockerCounts workspace)
      blockerChip = if blockerCount > 0 && status `notElem` ["done", "cancelled"]
        then "<span class='card-chip chip-blocked'>Blocked by " <> tshow blockerCount <> "</span>"
        else ""
      unblocksCount = Map.findWithDefault 0 identifier (workspaceUnblocks workspace)
      impactChip = if unblocksCount > 0
        then "<span class='card-chip chip-impact'>Unblocks " <> tshow unblocksCount <> "</span>"
        else ""
      commentCount = Map.findWithDefault 0 identifier (workspaceCommentCounts workspace)
      commentChip = if commentCount > 0
        then "<span class='card-chip chip-comments'>" <> tshow commentCount <>
             (if commentCount == 1 then " comment" else " comments") <> "</span>"
        else ""
      signals = claimChips <> blockerChip <> impactChip <> commentChip
      tagHtml = foldMap tagPill sortedTags
      footerHtml = if Text.null signals && Text.null tagHtml then "" else
        "<div class='tag-row'>" <> signals <> tagHtml <> "</div>"
  in "<article class='issue-card' data-live-key='issue:" <> escape identifier <> "'><div class='issue-card-main'>" <>
     "<div class='issue-card-heading'>" <> statusBadge status <> "<h3><a href='/issue/" <> escape identifier <>
     "'>" <> escape title <> "</a></h3></div><p>" <> escape (summarize (markdownPlainText body)) <>
     "</p>" <> footerHtml <> "</div><div class='issue-card-meta'><code>" <> escape (Text.take 8 identifier) <> "</code>" <>
     timeElement displayDate updated <> "</div></article>"
issueCard _ _ _ = ""

summarize :: Text -> Text
summarize compact =
  let prefix = Text.take 220 compact
      wholeWords = Text.stripEnd (Text.dropWhileEnd (/= ' ') prefix)
      clipped = if Text.null wholeWords then prefix else wholeWords
  in if Text.length compact > 220 then clipped <> "…" else compact

-- Card summaries show the words, not the Markdown syntax: render, then drop
-- the tags. The renderer escapes every literal '<', so each one starts a tag.
markdownPlainText :: Text -> Text
markdownPlainText = Text.unwords . Text.words . unescapeHtml . stripTags . renderMarkdown
 where
  stripTags value = case Text.breakOn "<" value of
    (before, rest)
      | Text.null rest -> before
      | otherwise ->
          let (tag, after) = Text.breakOn ">" rest
              name = Text.takeWhile isAlphaNum (Text.dropWhile (== '/') (Text.drop 1 tag))
              separator = if name `elem` ["a", "code", "del", "em", "span", "strong"] then "" else " "
          in before <> separator <> stripTags (Text.drop 1 after)
  unescapeHtml = Text.replace "&amp;" "&" . Text.replace "&#39;" "'" . Text.replace "&quot;" "\"" .
    Text.replace "&gt;" ">" . Text.replace "&lt;" "<"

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

claimSummary :: [Lease] -> Text
claimSummary [] = ""
claimSummary claims = "<ul class='record-claims'>" <> foldMap claim claims <> "</ul>"
 where
  claim lease = "<li><span class='claim-dot'></span>Claimed by <strong>" <> escape (leaseAgentId lease) <>
    "</strong> until " <> escape (formatUtc timestampFormat (leaseExpiresAt lease)) <>
    claimStateLabel claims lease <> "</li>"

renderRepositoryState :: SqlValue -> SqlValue -> SqlValue -> Text
renderRepositoryState branch commit dirty
  | null parts = ""
  | otherwise = "<span>Source " <> Text.intercalate " · " parts <> "</span>"
 where
  parts =
    (case branch of SqlText value -> ["branch " <> escape value]; _ -> []) <>
    (case commit of SqlText value -> ["commit <code>" <> escape (Text.take 12 value) <> "</code>"]; _ -> []) <>
    (case dirty of
      SqlInteger 0 -> ["clean worktree"]
      SqlInteger _ -> ["work in progress present"]
      _ -> [])

-- Comments come first; rejection is a deliberate, collapsed secondary action.
issueActions :: Text -> Text -> Text -> Text -> Bool -> Maybe FormFailure -> Text
issueActions csrf commentAction rejectAction status archived failure
  | archived = "<section class='issue-actions' data-live-key='issue-actions'><h2>Archived issue</h2>" <>
      "<p>Unarchive this issue above before adding responses.</p>" <>
      maybe "" unsentResponse (mfilter (\f -> failureAction f `elem` ["comment", "reject"]) failure) <> "</section>"
  | otherwise =
      "<section class='issue-actions' data-live-key='issue-actions'><h2>Respond</h2>" <>
      maybe "" failureNotice (mfilter ((== "comment") . failureAction) failure) <>
      "<form method='post' data-live-key='comment-form'>" <> hiddenField "csrf" csrf <>
      hiddenField "action_id" (actionId "comment" commentAction) <> hiddenField "action" "comment" <>
      "<label for='comment-body'>Add a comment</label>" <>
      "<textarea id='comment-body' name='body' required maxlength='65536' placeholder='Add context, a decision, or feedback…'>" <>
      draft "comment" <> "</textarea><button type='submit'>Add comment</button></form>" <>
      (if terminal then maybe "" unsentResponse (mfilter ((== "reject") . failureAction) failure) else
        "<details class='reject-disclosure' data-live-key='reject-disclosure'" <>
        (if failedAction == Just "reject" then " open" else "") <> "><summary>Reject this issue…</summary>" <>
        maybe "" failureNotice (mfilter ((== "reject") . failureAction) failure) <>
        "<form method='post' class='reject-form' data-live-key='reject-form'>" <> hiddenField "csrf" csrf <>
        hiddenField "action_id" (actionId "reject" rejectAction) <> hiddenField "action" "reject" <>
        "<label for='reject-body'>Why should this issue not be pursued?</label>" <>
        "<textarea id='reject-body' name='body' required maxlength='65536' placeholder='Rejecting records this explanation and cancels the issue.'>" <>
        draft "reject" <> "</textarea><button type='submit'>Reject issue</button></form></details>") <>
      "</section>"
 where
  terminal = status `elem` ["done", "cancelled"]
  failedAction = failureAction <$> failure
  -- Reusing the failed action ID keeps a retried submission idempotent.
  actionId action fresh = case failure of
    Just FormFailure {..} | failureAction == action && validActionId failureActionId -> failureActionId
    _ -> fresh
  -- The parser drops one newline after <textarea>; it protects a leading one.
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
  "active" -> ""
  state -> " · " <> escape state

commentSection :: Workspace -> [[SqlValue]] -> Text
commentSection workspace rows =
  "<section class='detail-section comments' data-live-key='comments'><h2>Comments" <>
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
-- title and status instead of a bare identifier.
relationSection :: [[SqlValue]] -> [[SqlValue]] -> Text
relationSection outgoing incoming
  | null entries = ""
  | otherwise = "<section class='detail-section relations'><h2>Relations</h2><dl class='relation-groups'>" <>
      foldMap relationGroup (groupBy (\(left, _, _) (right, _, _) -> fst left == fst right) entries) <>
      "</dl></section>"
 where
  entries = sortOn (\((rank, _), _, (_, title, status)) -> (rank, statusRank status, title))
    ([entry True row | row <- outgoing] <> [entry False row | row <- incoming] >>= maybe [] pure)
  entry outgoingDirection = \case
    [SqlText kind, SqlText other, SqlText title, SqlText status] ->
      Just (relationLabel outgoingDirection kind, other, (other, title, status))
    _ -> Nothing
  relationGroup [] = ""
  relationGroup members@(((_, label), _, _) : _) =
    "<div><dt>" <> escape label <> "<b>" <> tshow (length members) <> "</b></dt><dd><ul>" <>
    foldMap relation members <> "</ul></dd></div>"
  relation (_, _, (other, title, status)) =
    "<li><a href='/issue/" <> escape other <> "'>" <>
    (if Text.null status then "" else statusBadge status) <>
    "<span>" <> escape (if Text.null title then "Unknown issue" else title) <> "</span><code>" <>
    escape (Text.take 8 other) <> "</code></a></li>"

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

documentTree :: Text -> [[SqlValue]] -> Text
documentTree _ [] = "<p class='empty compact'>No documents yet.</p>"
documentTree route rows = "<nav class='document-tree' aria-label='Document tree'>" <>
  renderTree route (foldl insertRow emptyTree rows) <> "</nav>"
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

renderTree :: Text -> DocumentTree -> Text
renderTree route = renderAt ""
 where
  renderAt prefix (DocumentTree _ children) =
    "<ul>" <> foldMap (uncurry (renderNode prefix)) (Map.toAscList children) <> "</ul>"
  renderNode prefix name (DocumentTree leaf nested)
    | Map.null nested = "<li class='file'>" <> maybe (escape name) (leafLink name) leaf <> "</li>"
    | otherwise = "<li class='folder' data-live-key='folder:" <> escape (route <> prefix <> name) <> "'><details open><summary>" <> escape name <> "</summary>" <>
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

renderMarkdown :: Text -> Text
renderMarkdown = renderMarkdownWith defaultMarkdownLink

type MarkdownLinkResolver = Text -> Maybe Text

data MarkdownFence = MarkdownFence !Char !Int !Text

data MarkdownListKind = UnorderedList | OrderedList
  deriving stock (Eq)

data MarkdownListMarker = MarkdownListMarker
  { listKind :: !MarkdownListKind
  , listIndent :: !Int
  , listContentIndent :: !Int
  , listStart :: !Int
  , listBody :: !Text
  }

data TableAlignment = AlignDefault | AlignLeft | AlignCenter | AlignRight

renderWorkspaceMarkdownAt :: Int -> Workspace -> Maybe Text -> Text -> Text
renderWorkspaceMarkdownAt headingOffset workspace basePath =
  renderMarkdownWithOffset headingOffset (workspaceMarkdownLink workspace basePath)

renderMarkdownWith :: MarkdownLinkResolver -> Text -> Text
renderMarkdownWith = renderMarkdownWithOffset 0

renderMarkdownWithOffset :: Int -> MarkdownLinkResolver -> Text -> Text
renderMarkdownWithOffset headingOffset resolve input = LazyText.toStrict . Builder.toLazyText $
  renderBlocks headingOffset resolve (Text.lines input)

renderBlocks :: Int -> MarkdownLinkResolver -> [Text] -> Builder.Builder
renderBlocks _ _ [] = mempty
renderBlocks offset resolve (line : rest)
  | Text.null (Text.strip line) = renderBlocks offset resolve rest
  | Just fence <- markdownFence line =
      let (codeLines, remaining) = break (closesFence fence) rest
          afterFence = case remaining of [] -> []; _ : more -> more
          MarkdownFence _ _ info = fence
          language = Text.takeWhile (not . isSpace) (Text.strip info)
          languageAttr = if Text.null language then mempty else
            textBuilder " data-language='" <> escapedBuilder language <> textBuilder "'"
      in textBuilder "<pre><code" <> languageAttr <> textBuilder ">" <>
         escapedBuilder (Text.intercalate "\n" codeLines) <>
         textBuilder "</code></pre>" <> renderBlocks offset resolve afterFence
  | Just (level, heading) <- markdownHeading line =
      headingBuilder resolve (min 6 (level + offset)) heading <> renderBlocks offset resolve rest
  | next : more <- rest
  , not (startsBlock line)
  , Just level <- markdownSetext next =
      headingBuilder resolve (min 6 (level + offset)) (Text.strip line) <> renderBlocks offset resolve more
  | delimiter : more <- rest
  , Just headings <- markdownTableRow line
  , Just alignments <- markdownTableDelimiter delimiter
  , length headings == length alignments =
      let (bodyLines, remaining) = span (maybe False (const True) . markdownTableRow) more
          bodyRows = [cells | Just cells <- map markdownTableRow bodyLines]
      in renderTable resolve headings alignments bodyRows <> renderBlocks offset resolve remaining
  | isRule line = textBuilder "<hr>" <> renderBlocks offset resolve rest
  | isBlockquote line =
      let (quoted, remaining) = span isBlockquote (line : rest)
      in textBuilder "<blockquote>" <> renderBlocks offset resolve (map unquoteLine quoted) <>
         textBuilder "</blockquote>" <> renderBlocks offset resolve remaining
  | Just marker <- markdownListMarker line
  , listIndent marker <= 3 =
      let (items, remaining) = collectListItems marker rest
      in renderList offset resolve marker items <> renderBlocks offset resolve remaining
  | isIndentedCode line =
      let (codeLines, remaining) = span
            (\candidate -> Text.null (Text.strip candidate) || isIndentedCode candidate)
            (line : rest)
      in textBuilder "<pre><code>" <>
         escapedBuilder (Text.intercalate "\n" (map dropCodeIndent codeLines)) <>
         textBuilder "</code></pre>" <> renderBlocks offset resolve remaining
  | otherwise =
      let (paragraph, remaining) = span (not . startsBlock) (line : rest)
      in textBuilder "<p>" <> renderInlineBuilder resolve True (paragraphText paragraph) <>
         textBuilder "</p>" <> renderBlocks offset resolve remaining

headingBuilder :: MarkdownLinkResolver -> Int -> Text -> Builder.Builder
headingBuilder resolve level heading =
  let tag = tshow level
      identifier = headingIdentifier heading
  in textBuilder "<h" <> textBuilder tag <> textBuilder " id='" <>
     escapedBuilder identifier <> textBuilder "'>" <>
     renderInlineBuilder resolve True heading <> textBuilder "</h" <> textBuilder tag <>
     textBuilder ">"

-- CommonMark line endings: a plain newline is a soft break, rendered as
-- whitespace. Two trailing spaces become the equivalent backslash hard break,
-- which the inline renderer emits as <br>. A paragraph's last line has none.
paragraphText :: [Text] -> Text
paragraphText lines' = Text.intercalate "\n" (zipWith paragraphLine [1 :: Int ..] lines')
 where
  count = length lines'
  paragraphLine index line
    | index < count && "  " `Text.isSuffixOf` line = Text.strip line <> "\\"
    | otherwise = Text.strip line

markdownTableDelimiter :: Text -> Maybe [TableAlignment]
markdownTableDelimiter line = do
  cells <- markdownTableRow line
  traverse tableAlignment cells

tableAlignment :: Text -> Maybe TableAlignment
tableAlignment cell =
  let stripped = Text.strip cell
      left = ":" `Text.isPrefixOf` stripped
      right = ":" `Text.isSuffixOf` stripped
      withoutLeft = if left then Text.drop 1 stripped else stripped
      hyphens = if right then Text.dropEnd 1 withoutLeft else withoutLeft
  in if Text.length hyphens >= 3 && Text.all (== '-') hyphens
      then Just $ case (left, right) of
        (True, True) -> AlignCenter
        (True, False) -> AlignLeft
        (False, True) -> AlignRight
        (False, False) -> AlignDefault
      else Nothing

markdownTableRow :: Text -> Maybe [Text]
markdownTableRow raw =
  let (foundPipe, rawCells) = splitCells False [] [] 0 (Text.unpack (Text.strip raw))
      cells = trimOuterCells (map (Text.strip . Text.pack . reverse) (reverse rawCells))
  in if foundPipe && not (null cells) then Just cells else Nothing
 where
  splitCells found completed current _ [] = (found, current : completed)
  splitCells found completed current codeTicks ('\\' : character : remaining) =
    splitCells found completed (character : '\\' : current) codeTicks remaining
  splitCells found completed current codeTicks ('`' : remaining) =
    let (moreTicks, afterTicks) = span (== '`') remaining
        count = 1 + length moreTicks
        nextCodeTicks
          | codeTicks == 0 = count
          | codeTicks == count = 0
          | otherwise = codeTicks
    in splitCells found completed (replicate count '`' <> current) nextCodeTicks afterTicks
  splitCells _ completed current 0 ('|' : remaining) =
    splitCells True (current : completed) [] 0 remaining
  splitCells found completed current codeTicks (character : remaining) =
    splitCells found completed (character : current) codeTicks remaining
  trimOuterCells cells =
    let withoutLeading = case cells of
          first : remaining | Text.null first -> remaining
          _ -> cells
    in case reverse withoutLeading of
        lastCell : remaining | Text.null lastCell -> reverse remaining
        _ -> withoutLeading

renderTable :: MarkdownLinkResolver -> [Text] -> [TableAlignment] -> [[Text]] -> Builder.Builder
renderTable resolve headings alignments rows =
  textBuilder "<div class='table-scroll'><table><thead><tr>" <>
  foldMap (uncurry (renderTableCell resolve "th")) (zip alignments headings) <>
  textBuilder "</tr></thead>" <>
  (if null rows then mempty else textBuilder "<tbody>" <>
    foldMap renderRow rows <> textBuilder "</tbody>") <>
  textBuilder "</table></div>"
 where
  columnCount = length headings
  renderRow cells = textBuilder "<tr>" <>
    foldMap (uncurry (renderTableCell resolve "td"))
      (zip alignments (take columnCount (cells <> repeat ""))) <>
    textBuilder "</tr>"

renderTableCell :: MarkdownLinkResolver -> Text -> TableAlignment -> Text -> Builder.Builder
renderTableCell resolve element alignment content =
  textBuilder "<" <> textBuilder element <> alignmentClass alignment <> textBuilder ">" <>
  renderInlineBuilder resolve (Text.isInfixOf "](" content) content <>
  textBuilder "</" <> textBuilder element <> textBuilder ">"

alignmentClass :: TableAlignment -> Builder.Builder
alignmentClass alignment = case alignment of
  AlignDefault -> mempty
  AlignLeft -> textBuilder " class='align-left'"
  AlignCenter -> textBuilder " class='align-center'"
  AlignRight -> textBuilder " class='align-right'"

markdownFence :: Text -> Maybe MarkdownFence
markdownFence line = case Text.uncons stripped of
  Just (marker, _) | indent <= 3 && marker `elem` ['`', '~'] ->
    let marks = Text.takeWhile (== marker) stripped
        count = Text.length marks
        info = Text.drop count stripped
    in if count >= 3 && (marker /= '`' || not (Text.any (== '`') info))
        then Just (MarkdownFence marker count info) else Nothing
  _ -> Nothing
 where
  indent = leadingSpaces line
  stripped = Text.drop indent line

closesFence :: MarkdownFence -> Text -> Bool
closesFence (MarkdownFence marker count _) line =
  let indent = leadingSpaces line
      stripped = Text.drop indent line
      marks = Text.takeWhile (== marker) stripped
  in indent <= 3 && Text.length marks >= count &&
    Text.all isSpace (Text.drop (Text.length marks) stripped)

markdownHeading :: Text -> Maybe (Int, Text)
markdownHeading line =
  let indent = leadingSpaces line
      stripped = Text.drop indent line
      marks = Text.takeWhile (== '#') stripped
      remainder = Text.drop (Text.length marks) stripped
      level = Text.length marks
      heading = trimClosingHeadingMarks (Text.strip remainder)
  in if indent <= 3 && level >= 1 && level <= 6 &&
      (Text.null remainder || maybe False isSpace (fst <$> Text.uncons remainder))
      then Just (level, heading) else Nothing

trimClosingHeadingMarks :: Text -> Text
trimClosingHeadingMarks value =
  let stripped = Text.stripEnd value
      withoutMarks = Text.dropWhileEnd (== '#') stripped
  in if Text.length withoutMarks < Text.length stripped &&
      maybe False isSpace (snd <$> Text.unsnoc withoutMarks)
      then Text.stripEnd withoutMarks else stripped

markdownSetext :: Text -> Maybe Int
markdownSetext line =
  let stripped = Text.strip line
  in if not (Text.null stripped) && Text.all (== '=') stripped then Just 1
     else if Text.length stripped >= 2 && Text.all (== '-') stripped then Just 2
     else Nothing

startsBlock :: Text -> Bool
startsBlock line = Text.null (Text.strip line) ||
  maybe False (const True) (markdownFence line) ||
  maybe False (const True) (markdownHeading line) || isRule line || isBullet line ||
  isOrdered line || isBlockquote line || isIndentedCode line

isRule :: Text -> Bool
isRule line = Text.strip line `elem` ["---", "***", "___"]

isBullet :: Text -> Bool
isBullet line = maybe False ((== UnorderedList) . listKind) (markdownListMarker line)

isOrdered :: Text -> Bool
isOrdered line = maybe False ((== OrderedList) . listKind) (markdownListMarker line)

markdownListMarker :: Text -> Maybe MarkdownListMarker
markdownListMarker line =
  let indent = leadingSpaces line
      stripped = Text.drop indent line
      markerBody kind markerWidth start body = Just MarkdownListMarker
        { listKind = kind
        , listIndent = indent
        , listContentIndent = indent + markerWidth
        , listStart = start
        , listBody = Text.dropWhile isSpace body
        }
  in case Text.uncons stripped of
      Just (marker, afterMarker) | marker `elem` ['-', '*', '+'] &&
        (Text.null afterMarker || maybe False isSpace (fst <$> Text.uncons afterMarker)) ->
          markerBody UnorderedList 2 1 afterMarker
      _ ->
        let digits = Text.takeWhile isDigit stripped
            suffix = Text.drop (Text.length digits) stripped
        in case Text.uncons suffix of
            Just (delimiter, afterDelimiter)
              | not (Text.null digits)
              , Text.length digits <= 9
              , delimiter `elem` ['.', ')']
              , Text.null afterDelimiter || maybe False isSpace (fst <$> Text.uncons afterDelimiter)
              -> markerBody OrderedList (Text.length digits + 2)
                   (read (Text.unpack digits)) afterDelimiter
            _ -> Nothing

collectListItems :: MarkdownListMarker -> [Text] -> ([[Text]], [Text])
collectListItems first = go [listBody first] (listContentIndent first) []
 where
  kind = listKind first
  baseIndent = listIndent first
  go current _ completed [] = (reverse (reverse current : completed), [])
  go current contentIndent completed remaining@(line : rest) =
    case markdownListMarker line of
      Just marker | listIndent marker == baseIndent && listKind marker == kind ->
        go [listBody marker] (listContentIndent marker) (reverse current : completed) rest
      Just marker | listIndent marker <= baseIndent ->
        (reverse (reverse current : completed), remaining)
      _ | Text.null (Text.strip line) -> go ("" : current) contentIndent completed rest
        | leadingSpaces line >= contentIndent ->
            go (Text.drop contentIndent line : current) contentIndent completed rest
        | otherwise -> (reverse (reverse current : completed), remaining)

renderList :: Int -> MarkdownLinkResolver -> MarkdownListMarker -> [[Text]] -> Builder.Builder
renderList offset resolve marker items =
  let (opening, closing) = case listKind marker of
        UnorderedList -> (textBuilder "<ul>", textBuilder "</ul>")
        OrderedList ->
          let startAttr = if listStart marker == 1 then mempty else
                textBuilder " start='" <> textBuilder (tshow (listStart marker)) <> textBuilder "'"
          in (textBuilder "<ol" <> startAttr <> textBuilder ">", textBuilder "</ol>")
  in opening <> foldMap (renderListItem offset resolve) items <> closing

renderListItem :: Int -> MarkdownLinkResolver -> [Text] -> Builder.Builder
renderListItem offset resolve rawLines =
  let lines' = dropTrailingBlank rawLines
      contents = case lines' of
        [one] -> renderTaskOrInline resolve one
        _ -> renderBlocks offset resolve lines'
  in textBuilder "<li>" <> contents <> textBuilder "</li>"

renderTaskOrInline :: MarkdownLinkResolver -> Text -> Builder.Builder
renderTaskOrInline resolve line = case Text.stripPrefix "[ ] " line of
  Just body -> checkboxBuilder False <> renderInlineBuilder resolve True body
  Nothing -> case Text.stripPrefix "[x] " (Text.toLower line) of
    Just lowerBody ->
      let originalBody = Text.drop (Text.length line - Text.length lowerBody) line
      in checkboxBuilder True <> renderInlineBuilder resolve True originalBody
    Nothing -> renderInlineBuilder resolve True line
 where
  checkboxBuilder checked = textBuilder (if checked
    then "<input type='checkbox' disabled checked> "
    else "<input type='checkbox' disabled> ")

dropTrailingBlank :: [Text] -> [Text]
dropTrailingBlank = reverse . dropWhile (Text.null . Text.strip) . reverse

isBlockquote :: Text -> Bool
isBlockquote line = leadingSpaces line <= 3 &&
  ">" `Text.isPrefixOf` Text.drop (leadingSpaces line) line

unquoteLine :: Text -> Text
unquoteLine line =
  let afterMarker = Text.drop 1 (Text.drop (leadingSpaces line) line)
  in fromMaybe afterMarker (Text.stripPrefix " " afterMarker)

isIndentedCode :: Text -> Bool
isIndentedCode line = Text.isPrefixOf "    " line || Text.isPrefixOf "\t" line

dropCodeIndent :: Text -> Text
dropCodeIndent line = fromMaybe (Text.drop 4 line) (Text.stripPrefix "\t" line)

leadingSpaces :: Text -> Int
leadingSpaces = Text.length . Text.takeWhile (== ' ')

headingIdentifier :: Text -> Text
headingIdentifier heading =
  let step (pendingDash, reversed) character
        | isAlphaNum character =
            (False, character : if pendingDash && not (null reversed) then '-' : reversed else reversed)
        | isSpace character || character == '-' = (not (null reversed), reversed)
        | otherwise = (pendingDash, reversed)
      (_, reversedIdentifier) = Text.foldl' step (False, []) (Text.toCaseFold heading)
      identifier = Text.pack (reverse reversedIdentifier)
  in if Text.null identifier then "section" else identifier

renderInlineBuilder :: MarkdownLinkResolver -> Bool -> Text -> Builder.Builder
renderInlineBuilder resolve linksPossible = renderInlineWith resolve linksPossible True

renderInlineWith :: MarkdownLinkResolver -> Bool -> Bool -> Text -> Builder.Builder
renderInlineWith _ _ _ value | Text.null value = mempty
renderInlineWith resolve linksPossible autolinksPossible value
  | Just rest <- Text.stripPrefix "\\" value = case Text.uncons rest of
      Just ('\n', after) -> textBuilder "<br>\n" <> continue linksPossible autolinksPossible after
      Just (character, after) | character `elem` markdownEscapes ->
        escapedBuilder (Text.singleton character) <>
        continue linksPossible autolinksPossible after
      _ -> escapedBuilder "\\" <> continue linksPossible autolinksPossible rest
  | Just (ticks, rest) <- takeDelimiterRun '`' value =
      case findClosingRun '`' (Text.length ticks) rest of
        Just (inside, after) -> textBuilder "<code>" <>
          escapedBuilder (normalizeCodeSpan inside) <> textBuilder "</code>" <>
          continue linksPossible autolinksPossible after
        Nothing -> escapedBuilder ticks <> continue linksPossible autolinksPossible rest
  | Just rest <- Text.stripPrefix "**" value =
      renderDelimited resolve linksPossible autolinksPossible "**" "strong" rest
  | Just rest <- Text.stripPrefix "~~" value =
      renderDelimited resolve linksPossible autolinksPossible "~~" "del" rest
  | Just rest <- Text.stripPrefix "*" value =
      renderDelimited resolve linksPossible autolinksPossible "*" "em" rest
  | linksPossible, Just rest <- Text.stripPrefix "![" value =
      case parseMarkdownLink rest of
        Just (label, target, after) -> renderImage resolve label target <>
          continue (Text.isInfixOf "](" after) autolinksPossible after
        Nothing -> escapedBuilder "![" <> continue False autolinksPossible rest
  | linksPossible, Just rest <- Text.stripPrefix "[" value =
      case parseMarkdownLink rest of
        Just (label, target, after) -> renderLink resolve label target <>
          continue (Text.isInfixOf "](" after) autolinksPossible after
        Nothing -> escapedBuilder "[" <> continue False autolinksPossible rest
  | autolinksPossible, Just rest <- Text.stripPrefix "<" value
  , isExternalLink rest = case Text.breakOn ">" rest of
      (target, after) | not (Text.null after) ->
        externalLink target (escapedBuilder target) <>
        continue linksPossible autolinksPossible (Text.drop 1 after)
      -- There is no closing angle anywhere in this suffix. Do not rescan it
      -- for every later candidate, including malformed <http:// fragments.
      _ -> escapedBuilder "<" <> continue linksPossible False rest
  | Just rest <- Text.stripPrefix "\n" value =
      textBuilder "\n" <> continue linksPossible autolinksPossible rest
  | otherwise =
      let specials = if linksPossible then "\\`*~![<\n" else "\\`*~<\n"
          (plainText, remainder) = Text.span (`notElem` (specials :: String)) value
      in if Text.null plainText
          then escapedBuilder (Text.take 1 value) <>
            continue linksPossible autolinksPossible (Text.drop 1 value)
          else escapedBuilder plainText <> continue linksPossible autolinksPossible remainder
 where
  continue = renderInlineWith resolve
  markdownEscapes = "\\`*{}[]()#+-.!_>~|" :: String

renderDelimited :: MarkdownLinkResolver -> Bool -> Bool -> Text -> Text -> Text -> Builder.Builder
renderDelimited resolve linksPossible autolinksPossible delimiter element rest =
  case breakOnUnescaped delimiter rest of
    Just (inside, after) -> textBuilder "<" <> textBuilder element <> textBuilder ">" <>
      renderInlineWith resolve (Text.isInfixOf "](" inside) autolinksPossible inside <>
      textBuilder "</" <> textBuilder element <> textBuilder ">" <>
      renderInlineWith resolve linksPossible autolinksPossible after
    Nothing -> escapedBuilder delimiter <> renderInlineWith resolve linksPossible autolinksPossible rest

takeDelimiterRun :: Char -> Text -> Maybe (Text, Text)
takeDelimiterRun marker value =
  let delimiter = Text.takeWhile (== marker) value
  in if Text.null delimiter then Nothing else
    Just (delimiter, Text.drop (Text.length delimiter) value)

findClosingRun :: Char -> Int -> Text -> Maybe (Text, Text)
findClosingRun marker expected = go []
 where
  go chunks value =
    let (plainChunk, atMarker) = Text.break (== marker) value
    in if Text.null atMarker then Nothing else
      let markerRun = Text.takeWhile (== marker) atMarker
          after = Text.drop (Text.length markerRun) atMarker
      in if Text.length markerRun == expected
          then Just (Text.concat (reverse (plainChunk : chunks)), after)
          else go (markerRun : plainChunk : chunks) after

breakOnUnescaped :: Text -> Text -> Maybe (Text, Text)
breakOnUnescaped delimiter = go []
 where
  go chunks value =
    let (before, match) = Text.breakOn delimiter value
    in if Text.null match then Nothing
       else if odd (Text.length (Text.takeWhileEnd (== '\\') before))
        then go (delimiter : before : chunks) (Text.drop (Text.length delimiter) match)
        else Just (Text.concat (reverse (before : chunks)),
          Text.drop (Text.length delimiter) match)

normalizeCodeSpan :: Text -> Text
normalizeCodeSpan value =
  let oneLine = Text.map (\character -> if character == '\n' then ' ' else character) value
  in if Text.length oneLine >= 2 && Text.head oneLine == ' ' && Text.last oneLine == ' ' &&
      Text.any (/= ' ') oneLine then Text.dropEnd 1 (Text.drop 1 oneLine) else oneLine

parseMarkdownLink :: Text -> Maybe (Text, Text, Text)
parseMarkdownLink value = do
  (label, afterLabel) <- breakOnUnescaped "](" value
  (rawTarget, after) <- takeBalancedTarget afterLabel
  destination <- markdownDestination rawTarget
  pure (label, destination, after)

takeBalancedTarget :: Text -> Maybe (Text, Text)
takeBalancedTarget = go (1 :: Int) []
 where
  go _ _ value | Text.null value = Nothing
  go depth chunks value =
    let (ordinary, special) = Text.break (`elem` ("\\()" :: String)) value
        nextChunks = if Text.null ordinary then chunks else ordinary : chunks
    in case Text.uncons special of
    Just ('\\', afterSlash) -> case Text.uncons afterSlash of
      Just (escapedCharacter, after) ->
        go depth (Text.singleton escapedCharacter : nextChunks) after
      Nothing -> Nothing
    Just ('(', after) -> go (depth + 1) ("(" : nextChunks) after
    Just (')', after) | depth == 1 -> Just (Text.concat (reverse nextChunks), after)
    Just (')', after) -> go (depth - 1) (")" : nextChunks) after
    Just (character, after) -> go depth (Text.singleton character : nextChunks) after
    Nothing -> Nothing

markdownDestination :: Text -> Maybe Text
markdownDestination raw =
  let stripped = Text.strip raw
  in case Text.stripPrefix "<" stripped of
      Just angle -> case Text.breakOn ">" angle of
        (destination, suffix) | not (Text.null suffix) &&
          Text.all isSpace (Text.drop 1 suffix) -> Just destination
        _ -> Nothing
      Nothing ->
        let destination = Text.takeWhile (not . isSpace) stripped
        in if Text.null destination then Nothing else Just destination

renderLink :: MarkdownLinkResolver -> Text -> Text -> Builder.Builder
renderLink resolve label target
  | isExternalLink target = externalLink target labelHtml
  | Just href <- resolve target = textBuilder "<a href='" <> escapedBuilder href <>
      textBuilder "'>" <> labelHtml <> textBuilder "</a>"
  | otherwise = textBuilder "<span class='source-link'>" <> labelHtml <>
      (if Text.strip label == target then mempty else
        textBuilder " <code>" <> escapedBuilder target <> textBuilder "</code>") <>
      textBuilder "</span>"
 where
  labelHtml = renderInlineBuilder resolve (Text.isInfixOf "](" label) label

renderImage :: MarkdownLinkResolver -> Text -> Text -> Builder.Builder
renderImage resolve label target
  | supportedDataImage target = textBuilder "<img src='" <> escapedBuilder target <>
      textBuilder "' alt='" <> escapedBuilder label <>
      textBuilder "' loading='lazy' decoding='async'>"
  | isExternalLink target = textBuilder "<span class='image-reference'>Image: " <>
      externalLink target (escapedBuilder displayLabel) <> textBuilder "</span>"
  | Just href <- resolve target = textBuilder "<span class='image-reference'>Image: " <>
      textBuilder "<a href='" <> escapedBuilder href <> textBuilder "'>" <>
      escapedBuilder displayLabel <> textBuilder "</a></span>"
  | otherwise = textBuilder "<span class='image-reference'>Image: " <>
      escapedBuilder displayLabel <> textBuilder "</span>"
 where
  displayLabel = if Text.null (Text.strip label) then "image" else Text.strip label

supportedDataImage :: Text -> Bool
supportedDataImage target = Text.length target <= 4 * 1024 * 1024 &&
  any (`Text.isPrefixOf` foldedPrefix)
    [ "data:image/png;base64,"
    , "data:image/jpeg;base64,"
    , "data:image/gif;base64,"
    , "data:image/webp;base64,"
    , "data:image/avif;base64,"
    ]
 where
  foldedPrefix = Text.toCaseFold (Text.take 32 target)

externalLink :: Text -> Builder.Builder -> Builder.Builder
externalLink target labelHtml = textBuilder "<a href='" <> escapedBuilder target <>
  textBuilder "' rel='noreferrer' target='_blank'>" <> labelHtml <> textBuilder "</a>"

isExternalLink :: Text -> Bool
isExternalLink target = any (`Text.isPrefixOf` foldedPrefix)
  ["https://", "http://"]
 where
  foldedPrefix = Text.toCaseFold (Text.take 8 target)

defaultMarkdownLink :: MarkdownLinkResolver
defaultMarkdownLink target =
  let (rawPath, fragment) = splitLinkFragment target
  in if Text.null rawPath
      then if Text.null fragment then Nothing else Just (fragmentHref fragment)
      else case normalizePortablePath rawPath of
        Just path | isMarkdownPath path -> Just
          ("/file?path=" <> urlComponent path <> fragmentHref fragment)
        _ -> Nothing

workspaceMarkdownLink :: Workspace -> Maybe Text -> MarkdownLinkResolver
workspaceMarkdownLink workspace basePath target =
  let (rawPath, fragment) = splitLinkFragment target
      documents = [(identifier, path) |
        [SqlText identifier, SqlText path, _] <- workspaceDocuments workspace]
      directDocument = listToMaybe [identifier | (identifier, path) <- documents,
        rawPath == identifier || rawPath == path]
      resolvedPath = resolveMarkdownPath basePath rawPath
      resolvedDocument = resolvedPath >>= \path ->
        listToMaybe [identifier | (identifier, documentPath) <- documents, path == documentPath]
      repositoryPath = resolvedPath >>= \path ->
        if path `elem` workspaceRepositoryMarkdown workspace then Just path else Nothing
      suffix = fragmentHref fragment
  in if Text.null rawPath && not (Text.null fragment) then Just suffix
     else case directDocument `orElse` resolvedDocument of
      Just identifier -> Just ("/doc/" <> urlComponent identifier <> suffix)
      Nothing -> case repositoryPath of
        Just path -> Just ("/file?path=" <> urlComponent path <> suffix)
        Nothing -> defaultMarkdownLink target

resolveMarkdownPath :: Maybe Text -> Text -> Maybe Text
resolveMarkdownPath _ rawPath | "gremlin:/" `Text.isPrefixOf` rawPath = do
  path <- normalizePortablePath (Text.drop 9 rawPath)
  pure ("gremlin:/" <> path)
resolveMarkdownPath basePath rawPath = do
  let baseDirectory = case basePath of
        Nothing -> ""
        Just base -> Text.intercalate "/" (dropLast (Text.splitOn "/" base))
      namespaced = maybe False ("gremlin:/" `Text.isPrefixOf`) basePath
      baseWithoutScheme = fromMaybe baseDirectory (Text.stripPrefix "gremlin:/" baseDirectory)
      combined = if Text.null baseWithoutScheme then rawPath else baseWithoutScheme <> "/" <> rawPath
  path <- normalizePortablePath combined
  pure (if namespaced then "gremlin:/" <> path else path)
 where
  dropLast [] = []
  dropLast values = init values

normalizePortablePath :: Text -> Maybe Text
normalizePortablePath path
  | Text.null path = Nothing
  | "/" `Text.isPrefixOf` path || "\\" `Text.isPrefixOf` path = Nothing
  | Text.any (== '\\') path = Nothing
  | isWindowsDrive path = Nothing
  | otherwise = Text.intercalate "/" . reverse <$> foldParts [] (Text.splitOn "/" path)
 where
  foldParts parts [] = Just parts
  foldParts parts (part : remaining)
    | Text.null part || part == "." = foldParts parts remaining
    | part == ".." = case parts of
        [] -> Nothing
        _ : parent -> foldParts parent remaining
    | otherwise = foldParts (part : parts) remaining
  isWindowsDrive value = case Text.unpack (Text.take 2 value) of
    [letter, ':'] -> isAlphaNum letter
    _ -> False

splitLinkFragment :: Text -> (Text, Text)
splitLinkFragment target = case Text.breakOn "#" target of
  (path, fragment) -> (path, Text.drop 1 fragment)

fragmentHref :: Text -> Text
fragmentHref fragment = if Text.null fragment then "" else "#" <> urlComponent fragment

isMarkdownPath :: Text -> Bool
isMarkdownPath path = Text.toLower (Text.pack (takeExtension (Text.unpack path)))
  `elem` [".md", ".markdown", ".mdown", ".mkd"]

textBuilder :: Text -> Builder.Builder
textBuilder = Builder.fromText

escapedBuilder :: Text -> Builder.Builder
escapedBuilder = Builder.fromText . escape

orElse :: Maybe a -> Maybe a -> Maybe a
orElse left@(Just _) _ = left
orElse Nothing right = right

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
          validationKey <- watchedValidationRevision watched repo (verifiedContext cached)
          if validationKey == verifiedValidationRevision cached
            then pure (cached, verifiedContext cached)
            else do
              watchedValidation watched repo (verifiedContext cached)
              validatedKey <- watchedValidationRevision watched repo (verifiedContext cached)
              let updated = cached {verifiedValidationRevision = validatedKey}
              pure (updated, verifiedContext updated)
        else do
          loaded <- loadTrust repo identity
          watchedValidation watched repo loaded
          validationKey <- watchedValidationRevision watched repo loaded
          let updated = VerifiedLiveState refs validationKey loaded
          pure (updated, loaded)
    withLiveStateDatabase repo context $ \_ database -> do
      leases <- activeLeasesCached (watchedLeaseCache watched) repo context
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

queryText :: BS.ByteString -> Request -> Maybe Text
queryText name request = do
  encoded <- lookup name (queryString request)
  bytes <- encoded
  either (const Nothing) Just (Text.decodeUtf8' bytes)

liveScript :: Response
liveScript = javascript status200
  (Text.decodeUtf8 liveJavascript)

themeScript :: Response
themeScript = javascript status200 (Text.decodeUtf8 themeJavascript)

styles :: Text
styles = Text.unlines
  [ ".live-indicator .live-label{width:auto;height:auto;border-radius:0;background:none;box-shadow:none}.live-indicator[data-state='reconnecting']>span:first-child{background:var(--amber)}.retained-draft{color:var(--muted);font-size:.8rem}.issue-actions button:disabled{opacity:.5;cursor:not-allowed}.visually-hidden{position:absolute;width:1px;height:1px;overflow:hidden;clip-path:inset(50%);white-space:nowrap}.live-changed{outline:3px solid transparent;outline-offset:2px;animation:live-changed 2.4s ease-out}@keyframes live-changed{from{outline-color:color-mix(in srgb,var(--amber) 70%,transparent)}}@media(prefers-reduced-motion:reduce){.live-changed{animation:none}}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-regular.woff2?v=3') format('woff2');font-style:normal;font-weight:400;font-display:swap}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-bold.woff2?v=3') format('woff2');font-style:normal;font-weight:700;font-display:swap}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-italic.woff2?v=3') format('woff2');font-style:italic;font-weight:400;font-display:swap}"
  , ":root,:root[data-theme='light']{color-scheme:light;--paper:#f6f1e7;--paper-deep:#eee6d7;--surface:#fffdf8;--ink:#231f20;--muted:#6d655f;--faint:#736c65;--rule:#d7cdbc;--accent:#8f2d24;--accent-soft:#ead7d0;--focus:#126b83;--green:#2e6a4f;--amber:#8b5b12;--blue:#315d83;--topbar-fill:color-mix(in srgb,var(--paper) 92%,transparent);--mark-fill:var(--accent);--mark-ink:#fff;--mark-shadow:none;--live-halo:#45a06f22;--nav-hover:var(--surface);--tag-active-border:var(--accent);--tag-active-bg:var(--accent-soft);--tag-active-ink:var(--accent);--selected-shadow:0 1px 2px #30180d18;--card-shadow:0 2px 10px #49311a08;--card-hover-border:#b9aa93;--card-hover-shadow:0 7px 24px #49311a10;--tag-hover-bg:var(--accent-soft);--tag-hover-ink:var(--accent);--status-progress-bg:#dce8f2;--status-progress-ink:var(--blue);--status-ready-bg:#dfece3;--status-ready-ink:var(--green);--status-blocked-bg:#f3e4c9;--status-blocked-ink:var(--amber);--status-backlog-bg:#e8e3dc;--status-backlog-ink:var(--muted);--status-done-bg:#e1e7df;--status-done-ink:#4f6553;--status-cancelled-bg:#eee1df;--status-cancelled-ink:#80544d;--empty-bg:#dfece3;--empty-ink:var(--green);--quote-rule:var(--accent);--sans:Inter,'Helvetica Neue',Arial,sans-serif;--serif:'Pagella',Palatino,'Book Antiqua',Georgia,serif;--mono:'SFMono-Regular',Consolas,'Liberation Mono',monospace}"
  , "*{box-sizing:border-box}html{background:var(--paper);scroll-behavior:smooth}body{margin:0;color:var(--ink);font:16px/1.5 var(--sans);text-rendering:optimizeLegibility}a{color:inherit}.skip-link{position:fixed;z-index:100;left:1rem;top:.5rem;transform:translateY(-160%);background:var(--ink);color:var(--paper);padding:.6rem 1rem}.skip-link:focus{transform:none}:focus-visible{outline:3px solid var(--focus);outline-offset:3px}"
  , ".topbar{position:sticky;top:0;z-index:20;height:68px;display:grid;grid-template-columns:280px minmax(0,1fr) auto;align-items:center;gap:1.5rem;padding:0 1.5rem;border-bottom:1px solid var(--rule);background:var(--topbar-fill);backdrop-filter:blur(16px)}.brand{display:flex;align-items:center;gap:.7rem;text-decoration:none}.brand-mark{display:grid;place-items:center;width:44px;height:44px;background:transparent}.brand-mark img{display:block;width:44px;height:44px;object-fit:contain}.brand strong,.brand small{display:block}.brand strong{font:700 1rem var(--serif);letter-spacing:.01em}.brand small{max-width:190px;color:var(--muted);font-size:.75rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.repo-path{margin:0;color:var(--muted);font:12px var(--mono);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.topbar-actions{display:flex;align-items:center;gap:.65rem}.theme-toggle,.kbd-help-btn{display:grid;place-items:center;width:30px;height:30px;padding:0;border:1px solid var(--rule);border-radius:50%;background:var(--surface);color:var(--muted);font:700 .88rem/1 var(--sans);cursor:pointer}.theme-toggle{font-size:1rem;font-weight:400}.theme-toggle:hover,.kbd-help-btn:hover{border-color:var(--amber);color:var(--amber)}.live-indicator{display:flex;align-items:center;gap:.45rem;margin:0;color:var(--muted);font-size:.78rem}.live-indicator span{width:8px;height:8px;border-radius:50%;background:var(--green);box-shadow:0 0 0 4px var(--live-halo)}.nav-toggle,.nav-toggle-btn{display:none}"
  , ".app-layout{display:grid;grid-template-columns:280px minmax(0,1fr);min-height:calc(100vh - 68px)}.sidebar{position:sticky;top:68px;align-self:start;height:calc(100vh - 68px);overflow:auto;padding:1.35rem 1rem 3rem 1.5rem;border-right:1px solid var(--rule);background:var(--paper-deep)}.workspace{min-width:0;width:min(1100px,100%);margin:0 auto;padding:clamp(1.5rem,4vw,4rem)}"
  , ".primary-nav{display:grid;gap:.2rem}.nav-link{display:flex;justify-content:space-between;align-items:center;padding:.55rem .7rem;border-radius:7px;text-decoration:none;font-weight:650;font-size:.94rem}.nav-link:hover{background:var(--nav-hover)}.nav-link[aria-current='page']{background:var(--surface);box-shadow:inset 3px 0 var(--accent),var(--card-shadow)}.nav-link b,.side-heading span{min-width:1.65rem;padding:.1rem .4rem;border:1px solid var(--rule);border-radius:999px;background:var(--surface);text-align:center;font-size:.75rem}.nav-link b.nav-badge-warn{border-color:color-mix(in srgb,var(--status-blocked-ink) 45%,transparent);background:var(--status-blocked-bg);color:var(--status-blocked-ink)}.nav-link b.nav-badge-error{border-color:color-mix(in srgb,var(--status-cancelled-ink) 45%,transparent);background:var(--status-cancelled-bg);color:var(--status-cancelled-ink)}.nav-link b.nav-badge-ok{border-color:color-mix(in srgb,var(--status-ready-ink) 40%,transparent);background:var(--status-ready-bg);color:var(--status-ready-ink)}.side-section{margin-top:1.75rem}.side-heading{display:flex;align-items:center;justify-content:space-between;margin-bottom:.65rem}.side-heading h2{margin:0;color:var(--muted);font-size:.75rem;letter-spacing:.11em;text-transform:uppercase}.side-heading a{color:var(--accent);font-size:.75rem}.tag-cloud{display:flex;flex-wrap:wrap;gap:.38rem}.tag-filter{display:inline-flex;gap:.4rem;align-items:center;padding:.28rem .5rem;border:1px solid var(--rule);border-radius:5px;background:color-mix(in srgb,var(--surface) 55%,transparent);text-decoration:none;font-size:.8rem}.tag-filter b{color:var(--muted);font-size:.75rem}.tag-filter:hover,.tag-filter.selected{border-color:var(--tag-active-border);background:var(--tag-active-bg);color:var(--tag-active-ink)}.more-tags{margin-top:.6rem}.more-tags summary{width:max-content;cursor:pointer;color:var(--muted);font-size:.8rem;font-weight:650}.more-tags summary:hover{color:var(--accent)}.more-tags summary b{font-weight:500}.more-tags .tag-cloud{margin-top:.55rem}"
  , ".document-section{margin-top:2rem}.section-heading{display:flex;align-items:center;gap:.6rem}.section-heading h2{margin:0;font:700 1.35rem var(--serif)}.section-heading span{min-width:1.65rem;padding:.1rem .45rem;border:1px solid var(--rule);border-radius:999px;background:var(--surface);text-align:center;font-size:.75rem}.section-note{margin:.25rem 0 .9rem;color:var(--muted);font-size:.85rem}.document-tree{padding:.75rem 1rem;border:1px solid var(--rule);border-radius:10px;background:var(--surface)}.document-tree ul{list-style:none;margin:0;padding:0 0 0 1rem}.document-tree>ul{padding:0}.document-tree li{margin:.1rem 0}.document-tree summary{cursor:pointer;padding:.25rem 0;color:var(--muted);font-size:.85rem;font-weight:650}.document-tree summary::marker{color:var(--faint)}.document-tree a{display:flex;flex-wrap:wrap;align-items:baseline;gap:.1rem .55rem;padding:.3rem .45rem;border-radius:5px;color:var(--ink);text-decoration:none;font-size:.95rem;overflow-wrap:anywhere}.document-tree li.file>a::before{content:'▤';color:var(--faint);font-size:.82rem}.document-tree a code{color:var(--muted);font:.75rem var(--mono)}.document-tree a:hover{color:var(--accent);background:var(--nav-hover)}.claim-list{list-style:none;margin:0;padding:0}.claim-list li{display:flex;gap:.5rem;align-items:flex-start;margin:.65rem 0}.claim-list a{min-width:0;text-decoration:none}.claim-list strong,.claim-list small{display:block;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}.claim-list strong{font-size:.8rem}.claim-list a:hover strong{color:var(--accent)}.claim-list small{color:var(--muted);font-size:.75rem}.claim-dot{flex:0 0 auto;width:7px;height:7px;margin-top:.35rem;border-radius:50%;background:var(--green)}"
  , ".workspace-heading{margin-bottom:1.25rem}.workspace-heading-row{display:flex;flex-wrap:wrap;align-items:flex-end;justify-content:space-between;gap:1rem}.eyebrow{margin:0 0 .45rem;color:var(--accent);font-size:.75rem;font-weight:750;letter-spacing:.12em;text-transform:uppercase}.workspace-heading h1,.record-header h1{margin:0;font:700 clamp(2rem,4vw,3.25rem)/1.02 var(--serif);letter-spacing:-.035em;text-wrap:balance;overflow-wrap:anywhere}.filter-toolbar{display:flex;flex-wrap:wrap;align-items:center;gap:.65rem;margin-bottom:1rem}.filter-toolbar .list-filter{flex:1 1 18rem;margin-bottom:0}.list-filter{display:flex;gap:.5rem;margin-bottom:1rem}.list-filter input{flex:1;min-width:0;padding:.6rem .8rem;border:1px solid var(--rule);border-radius:8px;background:var(--surface);color:var(--ink);font:1rem var(--sans)}.list-filter input:focus{border-color:var(--focus)}.list-filter button{padding:.55rem .9rem;border:1px solid var(--rule);border-radius:8px;background:var(--paper-deep);color:var(--ink);font:650 .85rem var(--sans);cursor:pointer}.list-filter button:hover{border-color:var(--card-hover-border)}.sort-toggle{display:inline-flex;border:1px solid var(--rule);border-radius:8px;overflow:hidden;background:var(--surface)}.sort-toggle a{padding:.52rem .75rem;color:var(--muted);text-decoration:none;font-size:.82rem;font-weight:650}.sort-toggle a+a{border-left:1px solid var(--rule)}.sort-toggle a:hover{color:var(--ink);background:var(--nav-hover)}.sort-toggle a[aria-current='true']{background:var(--paper-deep);color:var(--ink);box-shadow:inset 0 -2px var(--accent)}.filter-error{margin-bottom:1rem}.result-summary{margin:-.25rem 0 1rem;color:var(--muted);font-size:.85rem}.result-summary a,.empty-state a{color:var(--accent)}.status-summary{display:grid;grid-template-columns:repeat(auto-fit,minmax(8.5rem,1fr));margin-bottom:.5rem;border-block:1px solid var(--rule)}.status-summary a{display:flex;align-items:baseline;gap:.55rem;padding:.75rem 1rem;border-right:1px solid var(--rule);text-decoration:none}.status-summary a:last-child{border-right:0}.status-summary a:hover{background:var(--nav-hover)}.status-summary strong{font:700 1.55rem var(--serif)}.status-summary span{display:flex;align-items:center;gap:.4rem;color:var(--muted);font-size:.8rem}"
  , ".btn-primary,.btn-secondary,.btn-resolve,.btn-resolve-warn{display:inline-flex;align-items:center;gap:.35rem;padding:.48rem .85rem;border-radius:7px;font:700 .84rem var(--sans);text-decoration:none;cursor:pointer;white-space:nowrap}.btn-primary{border:1px solid var(--accent);background:var(--accent);color:#fff}.btn-primary:hover{filter:brightness(1.08)}.btn-secondary{border:1px solid var(--rule);background:var(--surface);color:var(--ink)}.btn-secondary:hover{border-color:var(--card-hover-border);background:var(--nav-hover)}.btn-resolve{border:1px solid color-mix(in srgb,var(--status-ready-ink) 55%,transparent);background:var(--status-ready-bg);color:var(--status-ready-ink)}.btn-resolve:hover{filter:brightness(1.06)}.btn-resolve-warn{border:1px solid color-mix(in srgb,var(--status-blocked-ink) 50%,transparent);background:var(--status-blocked-bg);color:var(--status-blocked-ink);list-style:none}.btn-resolve-warn::-webkit-details-marker{display:none}"
  , ".status-group{margin-top:1.75rem;scroll-margin-top:84px}.status-group h2{display:flex;align-items:center;gap:.5rem;margin:0 0 .7rem;font:700 1rem var(--sans)}.status-group h2 b,.detail-section>h2 b,.relation-groups dt b,.decision-waiting h3 b,.why-deps h3 b{min-width:1.6rem;padding:.05rem .45rem;border:1px solid var(--rule);border-radius:999px;background:var(--surface);color:var(--muted);text-align:center;font-size:.75rem;font-weight:650;letter-spacing:0;text-transform:none}.status-dot{display:inline-block;flex:0 0 auto;width:9px;height:9px;border-radius:50%}.status-dot.status-in-progress{background:var(--status-progress-ink)}.status-dot.status-ready{background:var(--status-ready-ink)}.status-dot.status-blocked{background:var(--status-blocked-ink)}.status-dot.status-backlog{background:var(--status-backlog-ink)}.status-dot.status-done{background:var(--status-done-ink)}.status-dot.status-cancelled,.status-dot.status-unknown{background:var(--status-cancelled-ink)}.issue-list{display:grid;gap:.7rem}.issue-card{position:relative;display:grid;grid-template-columns:minmax(0,1fr) auto;gap:1rem;padding:1.1rem 1.2rem;border:1px solid var(--rule);border-radius:10px;background:var(--surface);box-shadow:var(--card-shadow)}.issue-card:hover,.issue-card.kbd-focus{border-color:var(--card-hover-border);box-shadow:var(--card-hover-shadow)}.issue-card.kbd-focus{outline:2px solid var(--focus);outline-offset:2px}.issue-card-heading{display:flex;align-items:baseline;gap:.65rem}.issue-card h3{margin:0;font:700 1.25rem/1.2 var(--serif);overflow-wrap:anywhere}.issue-card h3 a{text-decoration:none}.issue-card h3 a::after{content:'';position:absolute;inset:0;border-radius:10px}.issue-card h3 a:focus-visible{outline:none}.issue-card:has(h3 a:focus-visible){outline:3px solid var(--focus);outline-offset:3px}.issue-card:hover h3 a{color:var(--accent)}.issue-card p{max-width:76ch;margin:.45rem 0 .7rem;color:var(--muted);font:1rem/1.45 var(--serif);overflow-wrap:anywhere}.issue-card p:empty{display:none}.issue-card-meta{display:flex;flex-direction:column;align-items:end;justify-content:space-between;gap:.5rem;color:var(--faint);font-size:.75rem;white-space:nowrap}.issue-card-meta code{font-family:var(--mono)}.tag-row{display:flex;flex-wrap:wrap;align-items:center;gap:.35rem}.tag-pill{position:relative;z-index:1;padding:.17rem .5rem;border-radius:999px;background:var(--paper-deep);color:var(--muted);text-decoration:none;font-size:.75rem}.tag-pill:hover{background:var(--tag-hover-bg);color:var(--tag-hover-ink)}.card-chip{position:relative;z-index:1;display:inline-flex;align-items:center;gap:.32rem;padding:.15rem .5rem;border-radius:999px;font-size:.73rem;font-weight:650}.card-chip .claim-dot{margin:0;width:6px;height:6px}.chip-claim{background:var(--status-ready-bg);color:var(--status-ready-ink)}.chip-contested{background:var(--status-cancelled-bg);color:var(--status-cancelled-ink)}.chip-contested .claim-dot{background:var(--status-cancelled-ink)}.chip-blocked,.chip-warn{background:var(--status-blocked-bg);color:var(--status-blocked-ink)}.chip-impact{background:var(--status-progress-bg);color:var(--status-progress-ink)}.chip-comments{border:1px solid var(--rule);background:transparent;color:var(--muted);font-weight:500}.status{display:inline-flex;align-items:center;flex:0 0 auto;width:max-content;padding:.12rem .45rem;border-radius:4px;font-size:.75rem;font-weight:700;letter-spacing:.01em;white-space:nowrap}.status-in-progress{background:var(--status-progress-bg);color:var(--status-progress-ink)}.status-ready{background:var(--status-ready-bg);color:var(--status-ready-ink)}.status-blocked{background:var(--status-blocked-bg);color:var(--status-blocked-ink)}.status-backlog{background:var(--status-backlog-bg);color:var(--status-backlog-ink)}.status-done{background:var(--status-done-bg);color:var(--status-done-ink)}.status-cancelled{background:var(--status-cancelled-bg);color:var(--status-cancelled-ink)}.status-archived{background:var(--paper-deep);color:var(--muted)}.status-impact{background:var(--status-progress-bg);color:var(--status-progress-ink)}"
  , ".breadcrumb{margin-bottom:2rem}.breadcrumb a{color:var(--muted);text-decoration:none;font-size:.85rem}.breadcrumb a:hover{color:var(--accent)}.record-header{display:grid;grid-template-columns:minmax(0,1fr) auto;align-items:start;gap:.75rem 1rem;margin-bottom:1.5rem}.record-title{min-width:0}.record-header h1{font-size:clamp(2rem,4vw,3rem)}.record-status{display:flex;flex-wrap:wrap;justify-content:end;gap:.35rem;margin-top:.3rem}.record-tags,.record-meta,.record-claims{grid-column:1/-1}.record-meta{display:flex;flex-wrap:wrap;gap:.3rem 1.1rem;margin:0;color:var(--muted);font-size:.85rem}.record-meta code{font:.8rem var(--mono);overflow-wrap:anywhere}.record-claims{list-style:none;margin:0;padding:0;font-size:.85rem}.record-claims li{display:flex;flex-wrap:wrap;align-items:center;gap:.15rem .45rem;margin:.2rem 0}.record-claims .claim-dot{margin:0}.tag-pill-group{display:inline-flex;align-items:center;border-radius:999px;background:var(--paper-deep)}.tag-pill-group .tag-pill{background:transparent;padding-right:.25rem}.tag-remove-form{display:inline-flex;margin:0}.tag-remove-btn{display:inline-grid;place-items:center;width:1.25rem;height:1.25rem;margin-right:.15rem;padding:0;border:0;border-radius:50%;background:transparent;color:var(--muted);font-size:.85rem;line-height:1;cursor:pointer}.tag-remove-btn:hover{background:var(--accent-soft);color:var(--accent)}.inline-tag-add{display:inline-flex;align-items:center;gap:.25rem}.inline-tag-add input{width:7.5rem;padding:.18rem .45rem;border:1px dashed var(--rule);border-radius:999px;background:transparent;color:var(--ink);font-size:.75rem}.inline-tag-add input:focus{border-style:solid;border-color:var(--focus);background:var(--surface)}.inline-tag-add button{padding:.18rem .5rem;border:1px solid var(--rule);border-radius:999px;background:var(--surface);color:var(--muted);font-size:.73rem;font-weight:650;cursor:pointer}.inline-tag-add button:hover{border-color:var(--accent);color:var(--accent)}.paper{padding:clamp(1.4rem,3.5vw,3rem);border:1px solid var(--rule);border-radius:11px;background:var(--surface);box-shadow:0 12px 40px #49311a0b}.detail-section{margin-top:1rem;padding:1.1rem 1.2rem;border:1px solid var(--rule);border-radius:9px;background:color-mix(in srgb,var(--surface) 72%,transparent)}.detail-section>h2{display:flex;align-items:center;gap:.5rem;margin:0 0 .85rem;color:var(--muted);font-size:.75rem;letter-spacing:.1em;text-transform:uppercase}.relation-groups{margin:0}.relation-groups>div+div{margin-top:.9rem}.relation-groups dt{display:flex;align-items:center;gap:.45rem;margin-bottom:.35rem;font-size:.85rem;font-weight:700}.relation-groups dd{margin:0}.relation-groups ul{list-style:none;margin:0;padding:0}.relation-groups a{display:flex;align-items:baseline;gap:.6rem;padding:.35rem .45rem;border-radius:6px;text-decoration:none}.relation-groups a:hover{background:var(--nav-hover)}.relation-groups a span:not(.status){flex:1;min-width:0;font:1rem/1.35 var(--serif);overflow-wrap:anywhere}.relation-groups a:hover span:not(.status){color:var(--accent)}.relation-groups code{color:var(--faint);font:.75rem var(--mono)}"
  , ".why-panel{margin-bottom:1rem;padding:.85rem 1.1rem;border:1px solid var(--rule);border-radius:9px}.why-ready{display:flex;align-items:center;gap:.65rem;border-color:color-mix(in srgb,var(--status-ready-ink) 35%,transparent);background:color-mix(in srgb,var(--status-ready-bg) 55%,var(--surface))}.why-ready .why-icon{display:grid;place-items:center;width:24px;height:24px;border-radius:50%;background:var(--status-ready-bg);color:var(--status-ready-ink);font-weight:700}.why-ready strong{display:block;font-size:.88rem;color:var(--status-ready-ink)}.why-ready span{color:var(--muted);font-size:.82rem}.why-blocked{border-color:color-mix(in srgb,var(--status-blocked-ink) 40%,transparent);background:color-mix(in srgb,var(--status-blocked-bg) 35%,var(--surface))}.why-blocked h2{margin:0 0 .45rem;font-size:.82rem;letter-spacing:.08em;text-transform:uppercase;color:var(--status-blocked-ink)}.why-reasons{margin:0;padding-left:1.2rem;font-size:.9rem}.why-deps,.why-findings{margin-top:.7rem;padding-top:.65rem;border-top:1px solid color-mix(in srgb,var(--rule) 70%,transparent)}.why-deps h3,.why-findings h3{display:flex;align-items:center;gap:.45rem;margin:0 0 .4rem;font-size:.8rem;color:var(--muted)}.why-deps ul,.why-findings ul{list-style:none;margin:0;padding:0;display:grid;gap:.35rem}.why-deps li{display:flex;flex-wrap:wrap;align-items:center;gap:.45rem;font-size:.88rem}.why-deps a{display:inline-flex;align-items:center;gap:.45rem;text-decoration:none}.why-deps a:hover span:not(.status){color:var(--accent)}.why-findings li{font-size:.85rem}.why-findings code{font:.78rem var(--mono);color:var(--status-blocked-ink)}"
  , ".triage-section{display:grid;gap:.85rem}.triage-bar{display:flex;flex-wrap:wrap;align-items:center;gap:.5rem}.triage-bar form{margin:0}.triage-note{color:var(--muted);font-size:.82rem}.answer-callout{padding:.9rem 1rem;border:1px solid color-mix(in srgb,var(--status-blocked-ink) 45%,transparent);border-radius:8px;background:color-mix(in srgb,var(--status-blocked-bg) 28%,var(--surface))}.answer-form{display:grid;gap:.55rem}.answer-form label,.edit-issue-form label,.create-issue-form label,.decision-answer-form label,.force-resolve-form label{font-weight:700;font-size:.85rem}.answer-form textarea,.edit-issue-form textarea,.create-issue-form textarea,.decision-answer-form textarea{width:100%;min-height:6rem;resize:vertical;padding:.7rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface);color:var(--ink);font:1rem/1.45 var(--serif)}.edit-issue-form input[type=text],.create-issue-form input[type=text],.create-issue-form select,.force-resolve-form input[type=text]{width:100%;padding:.58rem .75rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface);color:var(--ink);font:.95rem var(--sans)}.edit-disclosure{padding-top:.75rem;border-top:1px solid var(--rule)}.edit-disclosure summary{width:max-content;cursor:pointer;color:var(--muted);font-size:.85rem;font-weight:650}.edit-disclosure summary:hover{color:var(--accent)}.edit-issue-form,.force-resolve-form{display:grid;gap:.55rem;margin-top:.75rem}.force-resolve-disclosure{width:100%}.force-resolve-form button,.edit-issue-form button,.answer-form button{justify-self:start}.create-issue-panel{max-width:48rem}.create-issue-form{display:grid;gap:1rem}.form-field{display:grid;gap:.35rem}.form-row{display:grid;grid-template-columns:repeat(auto-fit,minmax(12rem,1fr));gap:1rem}.form-actions{display:flex;flex-wrap:wrap;align-items:center;gap:.65rem}"
  , ".decision-list,.finding-list{display:grid;gap:1rem}.decision-card{display:grid;gap:.9rem;padding:1.25rem;border:1px solid var(--rule);border-radius:10px;background:var(--surface);box-shadow:var(--card-shadow)}.decision-header{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:flex-start;gap:.65rem}.decision-heading{display:flex;flex-wrap:wrap;align-items:center;gap:.5rem}.decision-heading h2{margin:0;font:700 1.35rem/1.2 var(--serif)}.decision-heading h2 a{text-decoration:none}.decision-heading h2 a:hover{color:var(--accent)}.decision-meta{display:flex;gap:.65rem;color:var(--faint);font-size:.78rem}.decision-meta code{font-family:var(--mono)}.decision-body{padding:.75rem .95rem;border-radius:7px;background:var(--paper-deep);font-size:.95rem}.decision-waiting h3{display:flex;align-items:center;gap:.45rem;margin:0 0 .45rem;color:var(--muted);font-size:.78rem;letter-spacing:.08em;text-transform:uppercase}.decision-waiting ul{list-style:none;margin:0;padding:0;display:grid;gap:.3rem}.decision-waiting a{display:flex;align-items:center;gap:.55rem;padding:.3rem .45rem;border-radius:6px;text-decoration:none}.decision-waiting a:hover{background:var(--nav-hover)}.decision-waiting a span:not(.status){flex:1;font:.95rem var(--serif)}.decision-waiting code{color:var(--faint);font:.75rem var(--mono)}.decision-answer-form{display:grid;gap:.55rem;padding-top:.8rem;border-top:1px solid var(--rule)}"
  , ".health-summary{display:grid;grid-template-columns:repeat(auto-fit,minmax(10rem,1fr));gap:.75rem;margin-bottom:1.5rem}.health-metric{display:grid;gap:.2rem;padding:.9rem 1rem;border:1px solid var(--rule);border-radius:9px;background:var(--surface);text-decoration:none}.health-metric strong{font:700 1.75rem/1.05 var(--serif)}.health-metric span{color:var(--muted);font-size:.8rem}.health-metric.metric-error{border-color:color-mix(in srgb,var(--status-cancelled-ink) 50%,transparent);background:color-mix(in srgb,var(--status-cancelled-bg) 35%,var(--surface))}.health-metric.metric-error strong{color:var(--status-cancelled-ink)}.health-metric.metric-warn{border-color:color-mix(in srgb,var(--status-blocked-ink) 50%,transparent);background:color-mix(in srgb,var(--status-blocked-bg) 35%,var(--surface))}.health-metric.metric-warn strong{color:var(--status-blocked-ink)}.finding-card{display:grid;gap:.5rem;padding:1rem 1.15rem;border:1px solid var(--rule);border-left:4px solid var(--rule);border-radius:9px;background:var(--surface)}.finding-card.sev-error{border-left-color:var(--status-cancelled-ink)}.finding-card.sev-warn{border-left-color:var(--status-blocked-ink)}.finding-card header{display:flex;align-items:center;gap:.55rem}.sev-badge{padding:.1rem .45rem;border-radius:4px;font-size:.72rem;font-weight:700;text-transform:uppercase;letter-spacing:.04em}.sev-badge.sev-error{background:var(--status-cancelled-bg);color:var(--status-cancelled-ink)}.sev-badge.sev-warn{background:var(--status-blocked-bg);color:var(--status-blocked-ink)}.finding-code{color:var(--muted);font:.8rem var(--mono)}.finding-root{text-decoration:none;font:700 1.1rem var(--serif)}.finding-root:hover strong{color:var(--accent)}.finding-root code{color:var(--faint);font:.76rem var(--mono);font-weight:400}.finding-message{margin:0;color:var(--ink);font-size:.94rem}.finding-waiting{font-size:.84rem;color:var(--muted)}.finding-waiting a{color:var(--accent)}.finding-hint{margin:0;padding:.5rem .7rem;border-radius:6px;background:var(--paper-deep);color:var(--muted);font-size:.84rem}"
  , ".kv-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(16rem,1fr));gap:.75rem 1.25rem;margin:0}.kv-grid dt{color:var(--muted);font-size:.76rem;text-transform:uppercase;letter-spacing:.08em}.kv-grid dd{margin:.2rem 0 0;font-size:.92rem;overflow-wrap:anywhere}.kv-grid code{font:.82rem var(--mono)}.data-table{width:100%;border-collapse:collapse;background:var(--surface);font:.84rem/1.45 var(--sans)}.data-table th,.data-table td{padding:.55rem .7rem;border-bottom:1px solid var(--rule);text-align:left;vertical-align:top}.data-table th{background:var(--paper-deep);font-weight:700}.data-table tbody tr:last-child td{border-bottom:0}.data-table code{font:.78rem var(--mono)}"
  , ".anchor-state{font-weight:700;font-size:.75rem}.anchor-ok{color:var(--status-ready-ink)}.anchor-fail{color:var(--status-blocked-ink)}"
  , ".kbd-modal{position:fixed;inset:0;z-index:120;display:grid;place-items:center;padding:1rem;background:color-mix(in srgb,#000 55%,transparent);backdrop-filter:blur(4px)}.kbd-modal[hidden]{display:none}.kbd-modal-card{width:min(420px,100%);padding:1.25rem;border:1px solid var(--rule);border-radius:11px;background:var(--surface);box-shadow:0 20px 60px #0006}.kbd-modal-card header{display:flex;align-items:center;justify-content:space-between;margin-bottom:.85rem}.kbd-modal-card h2{margin:0;font:700 1.25rem var(--serif)}.kbd-close{width:28px;height:28px;border:1px solid var(--rule);border-radius:50%;background:transparent;color:var(--muted);font-size:1.1rem;cursor:pointer}.kbd-close:hover{border-color:var(--accent);color:var(--accent)}.kbd-list{display:grid;gap:.5rem;margin:0}.kbd-list div{display:flex;align-items:center;justify-content:space-between;gap:1rem;padding:.3rem 0;border-bottom:1px solid color-mix(in srgb,var(--rule) 55%,transparent)}.kbd-list div:last-child{border-bottom:0}.kbd-list dd{margin:0;color:var(--muted);font-size:.88rem}.kbd-list kbd{display:inline-block;min-width:1.6rem;padding:.12rem .4rem;border:1px solid var(--rule);border-radius:4px;background:var(--paper-deep);text-align:center;font:.78rem var(--mono)}"
  , ".markdown{font:1.08rem/1.72 var(--serif);overflow-wrap:anywhere}.markdown>:is(p,ul,ol,blockquote,h1,h2,h3,h4,h5,h6){max-width:72ch}.markdown>*:first-child{margin-top:0}.markdown>*:last-child{margin-bottom:0}.markdown h1,.markdown h2,.markdown h3,.markdown h4{font-family:var(--sans);line-height:1.16;letter-spacing:-.025em;scroll-margin-top:90px}.markdown h1{font-size:2rem}.markdown h2{margin:2.2rem 0 .8rem;padding-top:.4rem;border-top:1px solid var(--rule);font-size:1.48rem}.markdown h3{margin:1.7rem 0 .6rem;font-size:1.16rem}.markdown p{margin:.85rem 0}.markdown ul,.markdown ol{padding-left:1.35rem}.markdown li{margin:.3rem 0}.markdown blockquote{margin:1.3rem 0;padding:.1rem 0 .1rem 1.1rem;border-left:3px solid var(--quote-rule);color:var(--muted)}.markdown pre{overflow:auto;margin:1.15rem 0;padding:1rem 1.1rem;border:1px solid var(--rule);border-radius:7px;background:var(--paper-deep);font:13px/1.55 var(--mono);tab-size:2}.markdown code{font:.82em var(--mono)}.markdown p code,.markdown li code{padding:.08em .28em;border:1px solid var(--rule);border-radius:3px;background:var(--paper-deep)}.markdown a{color:var(--accent);text-underline-offset:.14em}.markdown hr{margin:2rem 0;border:0;border-top:1px solid var(--rule)}.markdown img{display:block;max-width:100%;height:auto;margin:1rem auto;border-radius:6px}.markdown .image-reference{color:var(--muted);font-style:italic}.table-scroll{max-width:100%;overflow-x:auto;margin:1.25rem 0;border:1px solid var(--rule);border-radius:7px}.markdown table{width:100%;border-collapse:collapse;overflow-wrap:normal;background:var(--surface);font:.82rem/1.45 var(--sans)}.markdown th,.markdown td{min-width:7rem;padding:.58rem .7rem;border-right:1px solid var(--rule);border-bottom:1px solid var(--rule);text-align:left;vertical-align:top}.markdown th:last-child,.markdown td:last-child{border-right:0}.markdown tbody tr:last-child td{border-bottom:0}.markdown th{background:var(--paper-deep);font-weight:750}.markdown .align-center{text-align:center}.markdown .align-right{text-align:right}.source-link{display:inline-flex;align-items:baseline;gap:.3rem;padding:.05rem .38rem;border:1px solid var(--rule);border-radius:4px;background:var(--paper-deep);font-size:.88em}.source-link code{padding:0;border:0;background:transparent;color:var(--muted)}.comment-list{display:grid;gap:.65rem}.comment{padding:.85rem 1rem;border-left:3px solid var(--rule);background:var(--surface)}.comment .markdown{font-size:.95rem}.comment header{display:flex;flex-wrap:wrap;align-items:baseline;gap:.2rem .75rem;margin-bottom:.35rem}.comment header strong{font:700 .8rem var(--mono)}.comment header time{color:var(--muted);font-size:.8rem}.anchor-list{display:grid;gap:.7rem}.anchor-list article{padding:.8rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface)}.anchor-list header{display:flex;flex-wrap:wrap;justify-content:space-between;gap:.5rem 1rem;color:var(--muted);font-size:.75rem}.anchor-list pre{overflow:auto;white-space:pre-wrap;font:12px/1.45 var(--mono)}"
  , ".empty{margin:.5rem 0;color:var(--muted);font:italic .95rem var(--serif)}.empty.compact{font-size:.8rem}.empty-state{display:grid;place-items:center;padding:4rem 1rem;border:1px dashed var(--rule);border-radius:10px;text-align:center}.empty-state span{display:grid;place-items:center;width:42px;height:42px;border-radius:50%;background:var(--empty-bg);color:var(--empty-ink);font-size:1.2rem}.empty-state h2{margin:.8rem 0 .2rem;font:700 1.4rem var(--serif)}.empty-state p{margin:0;color:var(--muted)}.empty-state code{font:.85em var(--mono)}"
  , ".repo-switcher{position:relative;justify-self:start;min-width:0;max-width:100%}.repo-switcher summary{display:grid;grid-template-columns:auto minmax(0,1fr) auto;column-gap:.55rem;align-items:baseline;cursor:pointer;list-style:none}.repo-switcher summary::-webkit-details-marker{display:none}.repo-switcher summary::after{content:'▾';grid-column:3;grid-row:1/3;align-self:center;color:var(--muted);font-size:.8rem}.repo-switcher[open] summary::after{content:'▴'}.repo-switcher summary:hover strong{color:var(--accent)}.repo-switcher summary>span{grid-row:1/3;color:var(--faint);font-size:.75rem;letter-spacing:.08em;text-transform:uppercase}.repo-switcher summary>strong{font:700 .86rem var(--serif)}.repo-switcher summary>small{overflow:hidden;color:var(--muted);font:12px var(--mono);text-overflow:ellipsis;white-space:nowrap}.repo-switcher nav{position:absolute;z-index:50;top:calc(100% + .7rem);left:0;display:grid;width:min(560px,85vw);padding:.45rem;border:1px solid var(--rule);border-radius:9px;background:var(--surface);box-shadow:0 14px 45px #08050555}.repo-switcher nav a{display:grid;padding:.55rem .65rem;border-radius:6px;text-decoration:none}.repo-switcher nav a:hover{background:var(--paper-deep)}.repo-switcher nav a[aria-current='page']{background:var(--paper-deep);box-shadow:inset 3px 0 var(--accent)}.repo-switcher nav strong{font:.9rem var(--serif)}.repo-switcher nav small{overflow:hidden;color:var(--muted);font:12px var(--mono);text-overflow:ellipsis;white-space:nowrap}"
  , ".issue-actions{display:grid;gap:1rem;margin-top:1rem;padding:1.2rem;border:1px solid var(--rule);border-radius:9px;background:var(--paper-deep)}.issue-actions>h2{margin:0;color:var(--muted);font-size:.75rem;letter-spacing:.1em;text-transform:uppercase}.issue-actions>p{margin:0}.issue-actions form{display:grid;gap:.55rem}.issue-actions label{font-weight:700;font-size:.85rem}.issue-actions textarea{width:100%;min-height:7rem;resize:vertical;padding:.75rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface);color:var(--ink);font:1rem/1.45 var(--serif)}.issue-actions textarea:focus{border-color:var(--focus)}.issue-actions button{justify-self:start;padding:.48rem .8rem;border:1px solid var(--accent);border-radius:6px;background:var(--accent);color:#fff;font-weight:700;cursor:pointer}.issue-actions .reject-form button{border-color:var(--rule);background:var(--surface);color:var(--accent)}.issue-actions .reject-form button:hover{border-color:var(--accent);background:var(--accent-soft)}.reject-disclosure{padding-top:.9rem;border-top:1px solid var(--rule)}.reject-disclosure summary{width:max-content;cursor:pointer;color:var(--muted);font-size:.85rem;font-weight:650}.reject-disclosure summary:hover{color:var(--accent)}.reject-disclosure[open] summary{margin-bottom:.75rem}.reject-disclosure .form-error{margin-bottom:.75rem}.form-error{margin:0;padding:.65rem .8rem;border:1px solid var(--accent);border-radius:7px;background:var(--accent-soft);color:var(--ink);font-size:.9rem}.unsent-label{display:block;margin-top:.75rem;font-weight:700;font-size:.85rem}.unsent-response{width:100%;min-height:6rem;margin-top:.4rem;padding:.75rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface);color:var(--ink);font:1rem/1.45 var(--serif)}.empty-daemon{display:grid;place-items:center;min-height:100vh;padding:2rem;text-align:center}.empty-daemon img{width:96px}.empty-daemon h1{margin:.6rem 0 0;font:700 2.2rem var(--serif)}.empty-daemon p{max-width:50ch;margin:.3rem;color:var(--muted)}"
  , ":root[data-theme='dark']{color-scheme:dark;--paper:#151719;--paper-deep:#1b1e20;--surface:#24282b;--ink:#f1ede4;--muted:#bbb7ae;--faint:#aaa69d;--rule:#3c4246;--accent:#d55348;--accent-soft:#472522;--focus:#dfb657;--green:#58b99b;--amber:#d6aa50;--blue:#7db8e8;--topbar-fill:color-mix(in srgb,var(--paper) 90%,transparent);--mark-fill:linear-gradient(145deg,#b72f2c,var(--accent));--mark-ink:#fff2d2;--mark-shadow:inset 0 0 0 1px #f0c86742,0 3px 14px #08050566;--live-halo:color-mix(in srgb,var(--green) 20%,transparent);--nav-hover:color-mix(in srgb,var(--surface) 78%,var(--paper));--tag-active-border:var(--amber);--tag-active-bg:color-mix(in srgb,var(--amber) 14%,var(--surface));--tag-active-ink:#f0cc74;--selected-shadow:inset 0 -2px var(--accent),0 1px 5px #08050566;--card-shadow:0 3px 16px #08050533;--card-hover-border:#646a6e;--card-hover-shadow:0 10px 30px #08050566;--tag-hover-bg:color-mix(in srgb,var(--accent) 20%,var(--surface));--tag-hover-ink:#f08d7e;--status-progress-bg:#1e3348;--status-progress-ink:#7db8e8;--status-ready-bg:#1d3a30;--status-ready-ink:#6cd1a8;--status-blocked-bg:#44361d;--status-blocked-ink:#e2bb66;--status-backlog-bg:#303438;--status-backlog-ink:#c7c3ba;--status-done-bg:#272e2c;--status-done-ink:#9aa8a0;--status-cancelled-bg:#472725;--status-cancelled-ink:#e88c82;--empty-bg:#1d3a30;--empty-ink:#6cd1a8;--quote-rule:var(--amber)}"
  , "@media(prefers-color-scheme:dark){:root:not([data-theme='light']){color-scheme:dark;--paper:#151719;--paper-deep:#1b1e20;--surface:#24282b;--ink:#f1ede4;--muted:#bbb7ae;--faint:#aaa69d;--rule:#3c4246;--accent:#d55348;--accent-soft:#472522;--focus:#dfb657;--green:#58b99b;--amber:#d6aa50;--blue:#7db8e8;--topbar-fill:color-mix(in srgb,var(--paper) 90%,transparent);--mark-fill:linear-gradient(145deg,#b72f2c,var(--accent));--mark-ink:#fff2d2;--mark-shadow:inset 0 0 0 1px #f0c86742,0 3px 14px #08050566;--live-halo:color-mix(in srgb,var(--green) 20%,transparent);--nav-hover:color-mix(in srgb,var(--surface) 78%,var(--paper));--tag-active-border:var(--amber);--tag-active-bg:color-mix(in srgb,var(--amber) 14%,var(--surface));--tag-active-ink:#f0cc74;--selected-shadow:inset 0 -2px var(--accent),0 1px 5px #08050566;--card-shadow:0 3px 16px #08050533;--card-hover-border:#646a6e;--card-hover-shadow:0 10px 30px #08050566;--tag-hover-bg:color-mix(in srgb,var(--accent) 20%,var(--surface));--tag-hover-ink:#f08d7e;--status-progress-bg:#1e3348;--status-progress-ink:#7db8e8;--status-ready-bg:#1d3a30;--status-ready-ink:#6cd1a8;--status-blocked-bg:#44361d;--status-blocked-ink:#e2bb66;--status-backlog-bg:#303438;--status-backlog-ink:#c7c3ba;--status-done-bg:#272e2c;--status-done-ink:#9aa8a0;--status-cancelled-bg:#472725;--status-cancelled-ink:#e88c82;--empty-bg:#1d3a30;--empty-ink:#6cd1a8;--quote-rule:var(--amber)}}"
  , ":root[data-theme='dark'] .theme-toggle,:root[data-theme='dark'] .kbd-help-btn{color:#dcd6ca}@media(prefers-color-scheme:dark){:root:not([data-theme='light']) .theme-toggle,:root:not([data-theme='light']) .kbd-help-btn{color:#dcd6ca}}"
  , "@media(max-width:800px){.topbar{grid-template-columns:auto minmax(0,1fr) auto;gap:.75rem;padding:0 1rem}.brand small{display:none}.repo-switcher summary{grid-template-columns:minmax(0,1fr) auto}.repo-switcher summary::after{grid-column:2;grid-row:1}.repo-switcher summary>span,.repo-switcher summary>small{display:none}.repo-switcher summary>strong{overflow:hidden;text-overflow:ellipsis;white-space:nowrap}.repo-switcher nav{position:fixed;top:68px;right:.75rem;left:.75rem;width:auto}.nav-toggle{display:none}.nav-toggle-btn{display:flex;align-items:center;gap:.35rem;padding:.35rem .6rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface);color:var(--ink);font:650 .85rem var(--sans);cursor:pointer}.nav-toggle-btn[aria-expanded='true']{border-color:var(--accent);color:var(--accent)}.kbd-help-btn{display:none}.app-layout{display:block}.sidebar{display:none;position:static;height:auto;padding:1rem;border-right:0;border-bottom:1px solid var(--rule)}body.nav-open .sidebar,.nav-toggle:checked~.app-layout .sidebar{display:block}.side-section{margin-top:1.25rem}.workspace{padding:1.25rem 1rem 3rem}.status-summary{display:flex;flex-wrap:wrap;gap:.4rem;border:0}.status-summary a,.status-summary a:last-child{padding:.35rem .6rem;border:1px solid var(--rule);border-radius:8px;background:var(--surface)}.status-summary strong{font-size:1.1rem}.issue-card{grid-template-columns:minmax(0,1fr);gap:.6rem}.issue-card-heading{flex-direction:column;align-items:start;gap:.4rem}.issue-card-meta{flex-direction:row;justify-content:space-between}.relation-groups code{display:none}.record-header{grid-template-columns:minmax(0,1fr)}.record-status{grid-row:2;justify-content:start;margin:0}.live-indicator{font-size:0}.live-indicator span{margin-right:.2rem}}@media(max-width:480px){.brand>span:last-child{display:none}}"
  ]

escape :: Text -> Text
escape = Text.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '\"' -> "&quot;"
  '\'' -> "&#39;"
  character -> Text.singleton character

urlComponent :: Text -> Text
urlComponent = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8

tshow :: Show a => a -> Text
tshow = Text.pack . show

statusClass :: Text -> Text
statusClass status = case status of
  "backlog" -> "backlog"
  "ready" -> "ready"
  "in_progress" -> "in-progress"
  "blocked" -> "blocked"
  "done" -> "done"
  "cancelled" -> "cancelled"
  _ -> "unknown"

validHost :: Request -> Bool
validHost request = case requestHeaderHost request of
  Nothing -> False
  Just host -> any (`BS8.isPrefixOf` host) ["127.0.0.1:", "localhost:", "[::1]:"] ||
    host `elem` ["127.0.0.1", "localhost", "[::1]"]

authenticated :: Text -> Request -> Bool
authenticated token request = maybe False (constantTimeEquals (Text.encodeUtf8 token)) tokenCookie
 where
  tokenCookie = do
    header <- lookup hCookie (requestHeaders request)
    let prefix = Text.encodeUtf8 (cookieName token) <> "="
    value <- find (prefix `BS.isPrefixOf`) (map stripSpace (BS8.split ';' header))
    pure (BS.drop (BS.length prefix) value)
  stripSpace = BS8.dropWhile (== ' ')

constantTimeEquals :: BS.ByteString -> BS.ByteString -> Bool
constantTimeEquals expected actual = BS.length expected == BS.length actual &&
  foldl' (.|.) 0 (BS.zipWith xor expected actual) == 0

cookie :: Text -> BS.ByteString
cookie token = Text.encodeUtf8 (cookieName token) <> "=" <> Text.encodeUtf8 token <>
  "; HttpOnly; SameSite=Strict; Path=/"

cookieName :: Text -> Text
cookieName token = "gremlin_token_" <> Text.take 12 token

securityHeaders :: ResponseHeaders
securityHeaders =
  [ ("Content-Security-Policy", "default-src 'none'; style-src 'unsafe-inline'; script-src 'self'; connect-src 'self'; font-src 'self'; img-src 'self' data:; base-uri 'none'; form-action 'self'; frame-ancestors 'none'")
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

openBrowser :: String -> IO ()
openBrowser url = case os of
  "darwin" -> callProcess "open" [url]
  "linux" -> callProcess "xdg-open" [url]
  "mingw32" -> callProcess "cmd" ["/c", "start", "", url]
  _ -> pure ()

openLoopbackPort :: Int -> IO (Int, Socket.Socket)
openLoopbackPort port = Socket.withSocketsDo $ do
  socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  Socket.setSocketOption socket Socket.ReuseAddr 1
  Socket.bind socket (Socket.SockAddrInet (fromIntegral port)
    (Socket.tupleToHostAddress (127, 0, 0, 1)))
  Socket.listen socket Socket.maxListenQueue
  actual <- Socket.getSocketName socket
  let actualPort = case actual of
        Socket.SockAddrInet bound _ -> fromIntegral bound
        _ -> port
  pure (actualPort, socket)
