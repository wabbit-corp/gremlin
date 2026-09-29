{-# LANGUAGE CPP #-}

module Gremlin.Web
  ( serveGremlin
  , removeGremlinRepository
  , unregisterGremlinRepositoryIfRunning
  , stopGremlinDaemon
  , repairGremlinDaemonState
  , renderMarkdown
  ) where

import Control.Concurrent (MVar, forkIO, modifyMVar, modifyMVar_, newMVar, readMVar,
  threadDelay)
import Control.Exception (IOException, bracket_, finally, throwIO, try)
import Control.Monad (filterM, forever, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecodeStrict', encode, object,
  withObject, (.:), (.=))
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSBuilder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime)
import Gremlin.Crypto (hmacSha256, randomBytes, sha256)
import Gremlin.Database
import Gremlin.Event (decodeJsonStrict, rejectUnknownFields)
import Gremlin.Identity (Identity (..), encodeBase64Url, loadIdentity)
import Gremlin.Lease (Lease (..), LeaseCache, activeLeasesCached, claimState, newLeaseCache)
import Gremlin.Projection (ensureProjection)
import Gremlin.Repository (Repository (..), discoverRepository, listRefTips)
import Gremlin.Trust (TrustContext, TrustState (..), deriveDatabaseKey, loadTrust,
  trustContextState, trustStateVisibility)
import Gremlin.Types (VisibilityMode (..))
import Gremlin.Watch
import Gremlin.WebAssets (gremlinIcon, pagellaBold, pagellaItalic, pagellaRegular)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist,
  getHomeDirectory, getModificationTime, pathIsSymbolicLink, removeFile, renameFile)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (Exclusive, Shared), withFileLock)
import qualified System.FSNotify as FS
import System.FilePath ((</>), isAbsolute, makeRelative, takeDirectory, takeExtension,
  takeFileName)
import System.Info (os)
import System.IO (IOMode (ReadMode), hFileSize, hPutStrLn, stderr, withBinaryFile)
import System.IO.Error (tryIOError)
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

data IssueView = OpenIssues | CurrentIssues | ArchivedIssues
  deriving stock (Eq)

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
            headers = [(hLocation, "/"), (hSetCookie, cookie token)] <>
              maybe [] (\identifier -> [(hSetCookie, selectionCookie identifier)]) selectedId
        respond $ responseLBS status303 headers ""
      _ -> respond (plain status403 "Invalid or expired browser token.")
  | not (authenticated token request) = respond (plain status401
      "Authenticate using the URL printed by gremlin serve.")
  | rawPathInfo request == "/select" && requestMethod request == methodGet = do
      repos <- readMVar registry
      case queryText "repo" request >>= (`Map.lookup` repos) of
        Just selected -> respond $ responseLBS status303
          [(hLocation, "/"), (hSetCookie, selectionCookie (watchedId selected))] ""
        Nothing -> respond (plain status404 "Unknown repository.")
  | rawPathInfo request == "/events" && requestMethod request == methodGet =
      liveEvents revisionRef presence request >>= respond
  | rawPathInfo request == "/live.js" = respond liveScript
  | rawPathInfo request == "/assets/gremlin-icon.png" = respond (png gremlinIcon)
  | rawPathInfo request == "/assets/pagella-regular.woff2" = respond (font pagellaRegular)
  | rawPathInfo request == "/assets/pagella-bold.woff2" = respond (font pagellaBold)
  | rawPathInfo request == "/assets/pagella-italic.woff2" = respond (font pagellaItalic)
  | otherwise = do
      repos <- readMVar registry
      case selectedRepository request repos of
        Nothing -> noRepositoriesPage revisionRef >>= respond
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
selectedRepository request repos =
  (selectionFromCookie request >>= (`Map.lookup` repos)) `orElse` listToMaybe (Map.elems repos)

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
  | requestMethod request == methodPost && "/issue/" `BS.isPrefixOf` rawPathInfo request = do
      if not (validOrigin request)
        then respond (plain status403 "Invalid form origin.")
        else do
          result <- issueWebMutation selected csrfToken mutate request
          case result of
            Left (status, message) -> respond (plain status (Text.encodeUtf8 message))
            Right identifier -> respond $ responseLBS status303
              [(hLocation, Text.encodeUtf8 ("/issue/" <> identifier))] ""
  | requestMethod request /= methodGet = respond (plain status405 "Method not allowed.")
  | rawPathInfo request == "/file" =
      withLiveState selected (\database leases markdown ->
        repositoryDocumentPage repos repo database leases markdown revisionRef selectedId (queryText "path" request)) >>= respond
  | rawPathInfo request == "/" = withLiveState selected (\database leases markdown ->
      dashboard repos repo database leases markdown revisionRef selectedId request) >>= respond
  | "/issue/" `BS.isPrefixOf` rawPathInfo request =
      withLiveState selected (\database leases markdown ->
        issuePage repos csrfToken repo database leases markdown revisionRef selectedId (decodeRoutePath 7 request)) >>= respond
  | "/doc/" `BS.isPrefixOf` rawPathInfo request =
      withLiveState selected (\database leases markdown ->
        documentPage repos repo database leases markdown revisionRef selectedId (decodeRoutePath 5 request)) >>= respond
  | otherwise = respond (plain status404 "Not found.")
 where
  repo = watchedRepository selected
  selectedId = watchedId selected
  decodeRoutePath prefix = Text.decodeUtf8 . BS.drop prefix . rawPathInfo

validOrigin :: Request -> Bool
validOrigin request = case (lookup hOrigin (requestHeaders request), requestHeaderHost request) of
  (Just origin, Just host) -> origin == "http://" <> host
  _ -> False

issueWebMutation :: WatchedRepo -> Text -> WebMutation -> Request ->
  IO (Either (Status, Text) Text)
issueWebMutation selected csrfToken mutate request = do
  body <- strictRequestBody request
  if LBS.length body > 65536
    then pure (Left (status413, "Comment exceeds 64 KiB."))
    else do
      let fields = parseQuery (LBS.toStrict body)
          identifier = Text.decodeUtf8 (BS.drop 7 (rawPathInfo request))
          commentBody = Text.strip (fromMaybe "" (field "body" fields))
          action = field "action" fields
          actionId = Text.strip (fromMaybe "" (field "action_id" fields))
          suppliedCsrf = field "csrf" fields
      if maybe True (not . constantTimeEquals (Text.encodeUtf8 csrfToken) . Text.encodeUtf8) suppliedCsrf
        then pure (Left (status403, "Invalid CSRF token."))
        else if Text.null commentBody
        then pure (Left (status422, "A comment is required."))
        else if not (validActionId actionId)
        then pure (Left (status400, "Invalid or missing browser action ID."))
        else do
          issueState <- withLiveState selected $ \database _ _ -> do
            rows <- query database
              "SELECT revision,archived_at,removed_at FROM issues WHERE id=?" [SqlText identifier]
            pure $ case rows of
              [[SqlText revision, archivedAt, removedAt]] -> Just (revision, archivedAt, removedAt)
              _ -> Nothing
          case issueState of
            Nothing -> pure (Left (status404, "Unknown issue."))
            Just (_, archivedAt, removedAt)
              | archivedAt /= SqlNull || removedAt /= SqlNull ->
                  pure (Left (status409, "Archived or removed issues cannot be changed in the browser."))
            Just (baseRevision, _, _) -> do
              now <- timestamp
              let event = case action of
                    Just "comment" -> Right (object
                      [ "operation" .= ("issue.comment" :: Text), "id" .= identifier
                      , "comment_id" .= actionId, "body" .= commentBody
                      , "origin" .= ("user" :: Text), "created_at" .= now
                      ])
                    Just "reject" -> Right (object
                      [ "operation" .= ("issue.reject" :: Text), "id" .= identifier
                      , "comment_id" .= actionId, "body" .= commentBody
                      , "origin" .= ("user" :: Text), "base_revision" .= baseRevision
                      , "updated_at" .= now
                      ])
                    _ -> Left (status400, "Unknown issue action.")
              case event of
                Left failure -> pure (Left failure)
                Right payload -> do
                  applied <- try (mutate (watchedRepository selected) (watchedIdentity selected) payload)
                  pure $ case applied of
                    Right () -> Right identifier
                    Left (failure :: IOException) -> Left (status409, Text.pack (show failure))
 where
  field name values = do
    bytes <- joinMaybe (lookup name values)
    either (const Nothing) Just (Text.decodeUtf8' bytes)
  joinMaybe (Just (Just value)) = Just value
  joinMaybe _ = Nothing
  validActionId value = Text.length value == 22 && Text.all (\character ->
    character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] ||
    character `elem` ['0' .. '9'] || character == '-' || character == '_') value

noRepositoriesPage :: IORef Revisions -> IO Response
noRepositoriesPage revisionRef = do
  revision <- pageRevision revisionRef Nothing
  pure $ html status200 $ "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
    "<meta name='viewport' content='width=device-width,initial-scale=1'><title>Gremlin</title><style>" <>
    styles <> "</style><script src='/live.js' data-revision='" <> escape revision <> "' data-repository='" <>
    "' defer></script></head><body><main class='empty-daemon'><img src='/assets/gremlin-icon.png' alt=''>" <>
    "<h1>No repositories watched</h1><p>Run <code>gremlin serve</code> in a repository to add it.</p>" <>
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
  home <- getHomeDirectory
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

dashboard :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
dashboard repos repo database leases markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  let selectedTag = queryText "tag" request
      issueView = case queryText "view" request of
        Just "all" -> CurrentIssues
        Just "archived" -> ArchivedIssues
        _ -> OpenIssues
      viewCode = case issueView of
        OpenIssues -> 0 :: Int
        CurrentIssues -> 1
        ArchivedIssues -> 2
  issues <- query database
    ("SELECT id,title,body,status,updated_at FROM issues WHERE removed_at IS NULL AND " <>
     "((?=0 AND archived_at IS NULL AND status NOT IN ('done','cancelled')) OR " <>
     "(?=1 AND archived_at IS NULL) OR (?=2 AND archived_at IS NOT NULL)) " <>
     "AND (? IS NULL OR EXISTS (SELECT 1 FROM issue_tags t WHERE t.issue_id=issues.id AND t.tag=?)) " <>
     "ORDER BY CASE status WHEN 'in_progress' THEN 0 WHEN 'blocked' THEN 1 WHEN 'ready' THEN 2 WHEN 'backlog' THEN 3 ELSE 4 END,updated_at DESC,id LIMIT 300")
    [ SqlInteger (fromIntegral viewCode), SqlInteger (fromIntegral viewCode)
    , SqlInteger (fromIntegral viewCode)
    , maybe SqlNull SqlText selectedTag
    , maybe SqlNull SqlText selectedTag
    ]
  issueTags <- query database "SELECT issue_id,tag FROM issue_tags ORDER BY tag" []
  workspace <- loadWorkspace database leases markdown
  let heading = case issueView of
        OpenIssues -> "Open work"
        CurrentIssues -> "All issues"
        ArchivedIssues -> "Archived issues"
      qualifier = maybe "" (\tag -> " tagged “" <> tag <> "”") selectedTag
      emptyText = maybe ("No " <> Text.toLower heading <> ".")
        (\tag -> "No " <> Text.toLower heading <> " tagged “" <> tag <> "”.") selectedTag
      content =
        "<div class='workspace-heading'><div><p class='eyebrow'>Repository workspace</p><h1>" <>
        escape (heading <> qualifier) <> "</h1></div>" <> viewTabs issueView selectedTag <> "</div>" <>
        summaryStrip workspace <>
        (if null issues then emptyState emptyText else issueCards issueTags issues)
  pure (html status200 (page revision repositoryId heading repos repo workspace selectedTag content))

issuePage :: [WatchedRepo] -> Text -> Repository -> Database -> [Lease] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
issuePage repos csrfToken repo database leases markdown revisionRef repositoryId identifier = do
  revision <- pageRevision revisionRef (Just repositoryId)
  commentAction <- encodeBase64Url <$> randomBytes 16
  rejectAction <- encodeBase64Url <$> randomBytes 16
  rows <- query database
    "SELECT id,title,body,status,created_at,updated_at,creation_branch,creation_commit,creation_dirty,archived_at,removed_at,removal_reason,removal_actor,removal_agent_id FROM issues WHERE id=?"
    [SqlText identifier]
  tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag"
    [SqlText identifier]
  comments <- query database
    "SELECT body,actor,agent_id,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id"
    [SqlText identifier]
  outgoing <- query database
    "SELECT kind,target_id FROM issue_relations WHERE source_id=? ORDER BY kind,target_id"
    [SqlText identifier]
  incoming <- query database
    "SELECT kind,source_id FROM issue_relations WHERE target_id=? ORDER BY kind,source_id"
    [SqlText identifier]
  anchors <- query database
    "SELECT path,snippet,predicate FROM issue_anchors WHERE issue_id=? ORDER BY path,snippet"
    [SqlText identifier]
  let claims = filter ((== identifier) . leaseIssue) leases
  workspace <- loadWorkspace database leases markdown
  pure $ case rows of
    [[SqlText issueId, _, _, _, _, _, _, _, _, _, SqlText removedAt,
      SqlText reason, SqlText actor, agentId]] -> html status200
        (page revision repositoryId "Removed issue" repos repo workspace Nothing $
          breadcrumb "/" "Issues" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue tombstone</p><h1>Removed issue</h1></div>" <>
          "<span class='status status-cancelled'>removed</span><p class='record-id'><code>" <>
          escape issueId <> "</code></p></header>" <>
          "<article class='markdown paper'><p>" <> escape reason <> "</p></article>" <>
          "<p class='record-meta'>Removed " <> escape removedAt <> " · Actor " <> escape actor <>
          (case agentId of SqlText value -> " · Agent " <> escape value; _ -> "") <> "</p>")
    [[SqlText issueId, SqlText title, SqlText body, SqlText status,
      SqlText created, SqlText updated, branch, commit, dirty, archivedAt,
      SqlNull, _, _, _]] -> html status200
        (page revision repositoryId title repos repo workspace Nothing $
          breadcrumb "/" "Issues" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue</p><h1>" <>
          escape title <> "</h1></div><span class='status status-" <> statusClass status <> "'>" <>
          escape status <> (if archivedAt == SqlNull then "" else " · archived") <> "</span>" <>
          tagLinks tags <> "<p class='record-id'><code>" <>
          escape issueId <> "</code></p></header>" <>
          "<article class='markdown paper'>" <> renderWorkspaceMarkdown workspace Nothing body <> "</article>" <>
          issueActions csrfToken commentAction rejectAction status (archivedAt /= SqlNull) <>
          recordGrid workspace claims comments outgoing incoming anchors <>
          "<p class='record-meta'>Created " <> escape created <> " · Updated " <> escape updated <>
          renderRepositoryState branch commit dirty <> "</p>")
    _ -> plain status404 "Unknown issue."

documentPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
documentPage repos repo database leases markdown revisionRef repositoryId identifier = do
  revision <- pageRevision revisionRef (Just repositoryId)
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE id=?"
    [SqlText identifier]
  workspace <- loadWorkspace database leases markdown
  pure $ case rows of
    [[SqlText _, SqlText path, SqlText title, SqlText content, SqlText updated]] ->
      let displayTitle = if Text.null title then lastPathPart path else title
      in html status200 (page revision repositoryId displayTitle repos repo workspace Nothing $
          breadcrumb "/" "Project memory" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Document</p><h1>" <>
          escape displayTitle <> "</h1><p class='document-path'>" <> escape path <>
          "</p></div></header><article class='markdown paper'>" <>
          renderWorkspaceMarkdown workspace (Just path) content <>
          "</article><p class='record-meta'>Updated " <> escape updated <> "</p>")
    _ -> plain status404 "Unknown document."

repositoryDocumentPage :: [WatchedRepo] -> Repository -> Database -> [Lease] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> IO Response
repositoryDocumentPage repos repo database leases markdown revisionRef repositoryId requestedPath = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases markdown
  case requestedPath of
    Just path | path `elem` workspaceRepositoryMarkdown workspace -> do
      result <- readRepositoryMarkdown repo path
      pure $ case result of
        Right content -> html status200 (page revision repositoryId (lastPathPart path) repos repo workspace Nothing $
          breadcrumb "/" "Repository Markdown" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Repository file</p><h1>" <>
          escape (lastPathPart path) <> "</h1><p class='document-path'>" <> escape path <>
          "</p></div></header><article class='markdown paper'>" <>
          renderWorkspaceMarkdown workspace (Just path) content <>
          "</article>")
        Left message -> plain status422 (Text.encodeUtf8 message)
    _ -> pure (plain status404 "Unknown repository Markdown file.")

data Workspace = Workspace
  { workspaceDocuments :: ![[SqlValue]]
  , workspaceRepositoryMarkdown :: ![Text]
  , workspaceTagCounts :: ![[SqlValue]]
  , workspaceClaims :: ![Lease]
  , workspaceOpenIssues :: !Int
  , workspaceTotalIssues :: !Int
  , workspaceArchivedIssues :: !Int
  }

loadWorkspace :: Database -> [Lease] -> [Text] -> IO Workspace
loadWorkspace database leases repositoryMarkdown = do
  documents <- query database
    "SELECT id,path,COALESCE(title,'') FROM documents ORDER BY path" []
  tagCounts <- query database
    "SELECT t.tag,COUNT(*) FROM issue_tags t JOIN issues i ON i.id=t.issue_id WHERE i.removed_at IS NULL AND i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') GROUP BY t.tag ORDER BY COUNT(*) DESC,t.tag" []
  activeIssueRows <- query database "SELECT id FROM issues WHERE removed_at IS NULL" []
  let activeIssueIds = Set.fromList [identifier | [SqlText identifier] <- activeIssueRows]
      claims = filter ((`Set.member` activeIssueIds) . leaseIssue) leases
  counts <- query database
    ("SELECT SUM(CASE WHEN archived_at IS NULL AND status NOT IN ('done','cancelled') THEN 1 ELSE 0 END)," <>
     "SUM(CASE WHEN archived_at IS NULL THEN 1 ELSE 0 END)," <>
     "SUM(CASE WHEN archived_at IS NOT NULL THEN 1 ELSE 0 END) FROM issues WHERE removed_at IS NULL") []
  let (openCount, totalCount, archivedCount) = case counts of
        [[openValue, totalValue, archivedValue]] ->
          (sqlCount openValue, sqlCount totalValue, sqlCount archivedValue)
        _ -> (0, 0, 0)
  pure Workspace
    { workspaceDocuments = documents
    , workspaceRepositoryMarkdown = repositoryMarkdown
    , workspaceTagCounts = tagCounts
    , workspaceClaims = claims
    , workspaceOpenIssues = openCount
    , workspaceTotalIssues = totalCount
    , workspaceArchivedIssues = archivedCount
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

page :: Text -> Text -> Text -> [WatchedRepo] -> Repository -> Workspace -> Maybe Text -> Text -> Text
page revision repositoryId title repos repo workspace selectedTag content =
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>" <>
  escape title <> " · Gremlin</title><link rel='icon' href='/assets/gremlin-icon.png?v=2'>" <>
  "<style>" <> styles <>
  "</style><script src='/live.js' data-revision='" <> escape revision <>
  "' data-repository='" <> escape repositoryId <>
  "' defer></script></head><body><a class='skip-link' href='#main'>Skip to workspace</a>" <>
  topbar repos repo <> "<div class='app-layout'>" <>
  sidebar workspace selectedTag <> "<main id='main' class='workspace'>" <> content <>
  "</main></div></body></html>"

topbar :: [WatchedRepo] -> Repository -> Text
topbar repos repo =
  "<header class='topbar'><a class='brand' href='/'><span class='brand-mark'>" <>
  "<img src='/assets/gremlin-icon.png?v=2' alt=''></span>" <>
  "<span><strong>Gremlin</strong><small>" <> escape repoName <> "</small></span></a>" <>
  repositorySwitcher repos repo <>
  "<div class='topbar-actions'><button class='theme-toggle' type='button' " <>
  "aria-label='Use dark theme' title='Use dark theme'>☾</button>" <>
  "<p class='live-indicator'><span></span> Local live view</p></div></header>"
 where
  repoName = Text.pack (takeFileName (repositoryRoot repo))

repositorySwitcher :: [WatchedRepo] -> Repository -> Text
repositorySwitcher repos current =
  "<details class='repo-switcher'><summary><span>Repository</span><strong>" <>
  escape currentName <> "</strong><small>" <> escape (Text.pack (repositoryRoot current)) <>
  "</small></summary><nav>" <> foldMap repositoryLink repos <> "</nav></details>"
 where
  currentName = Text.pack (takeFileName (repositoryRoot current))
  repositoryLink watched =
    let watchedRepoValue = watchedRepository watched
        selected = repositoryRoot watchedRepoValue == repositoryRoot current
        name = Text.pack (takeFileName (repositoryRoot watchedRepoValue))
    in "<a" <> (if selected then " aria-current='page'" else "") <>
      " href='/select?repo=" <> urlComponent (watchedId watched) <> "'><strong>" <>
      escape name <> "</strong><small>" <> escape (Text.pack (repositoryRoot watchedRepoValue)) <>
      "</small></a>"

sidebar :: Workspace -> Maybe Text -> Text
sidebar workspace selectedTag =
  "<aside class='sidebar' aria-label='Repository navigation'>" <>
  "<nav class='primary-nav'><a class='nav-link' href='/'><span>Open work</span><b>" <>
  tshow (workspaceOpenIssues workspace) <> "</b></a>" <>
  "<a class='nav-link' href='/?view=all'><span>All issues</span><b>" <>
  tshow (workspaceTotalIssues workspace) <> "</b></a>" <>
  "<a class='nav-link' href='/?view=archived'><span>Archived</span><b>" <>
  tshow (workspaceArchivedIssues workspace) <> "</b></a></nav>" <>
  "<section class='side-section'><div class='side-heading'><h2>Work by tag</h2>" <>
  maybe "" (const "<a href='/'>clear</a>") selectedTag <> "</div>" <>
  tagCloud (workspaceTagCounts workspace) selectedTag <> "</section>" <>
  "<section class='side-section documents'><div class='side-heading'><h2>Project memory</h2><span>" <>
  tshow (length (workspaceDocuments workspace)) <> "</span></div>" <>
  documentTree "/doc/" (workspaceDocuments workspace) <> "</section>" <>
  "<section class='side-section documents'><div class='side-heading'><h2>Repository Markdown</h2><span>" <>
  tshow (length (workspaceRepositoryMarkdown workspace)) <> "</span></div>" <>
  documentTree "/file?path=" (repositoryMarkdownRows (workspaceRepositoryMarkdown workspace)) <>
  "</section>" <>
  "<section class='side-section claims'><div class='side-heading'><h2>Active claims</h2><span>" <>
  tshow (length (workspaceClaims workspace)) <> "</span></div>" <>
  compactClaims (workspaceClaims workspace) <> "</section></aside>"

summaryStrip :: Workspace -> Text
summaryStrip workspace =
  "<section class='summary-strip' aria-label='Repository summary'>" <>
  metric (workspaceOpenIssues workspace) "open issues" <>
  metric (length (workspaceClaims workspace)) "active claims" <>
  metric (length (workspaceDocuments workspace) + length (workspaceRepositoryMarkdown workspace))
    "documents" <> "</section>"
 where
  metric value label = "<div><strong>" <> tshow value <> "</strong><span>" <> label <> "</span></div>"

viewTabs :: IssueView -> Maybe Text -> Text
viewTabs selectedView selectedTag = "<nav class='view-tabs' aria-label='Issue view'>" <>
  tab (selectedView == OpenIssues) (withTag "/") "Open" <>
  tab (selectedView == CurrentIssues) (withTag "/?view=all") "All" <>
  tab (selectedView == ArchivedIssues) (withTag "/?view=archived") "Archived" <> "</nav>"
 where
  withTag base = case selectedTag of
    Nothing -> base
    Just tag -> base <> (if "?" `Text.isInfixOf` base then "&tag=" else "?tag=") <> urlComponent tag
  tab active href label = "<a" <> (if active then " aria-current='page'" else "") <>
    " href='" <> href <> "'>" <> label <> "</a>"

issueCards :: [[SqlValue]] -> [[SqlValue]] -> Text
issueCards tagRows rows = "<section class='issue-list'>" <> foldMap issueCard rows <> "</section>"
 where
  byIssue = Map.fromListWith (<>)
    [(identifier, [tag]) | [SqlText identifier, SqlText tag] <- tagRows]
  issueCard [SqlText identifier, SqlText title, SqlText body, SqlText status, SqlText updated] =
    "<article class='issue-card'><div class='issue-card-main'><div class='issue-card-heading'>" <>
    "<span class='status status-" <> statusClass status <> "'>" <> escape status <> "</span>" <>
    "<a href='/issue/" <> escape identifier <> "'><h2>" <> escape title <> "</h2></a></div>" <>
    "<p>" <> escape (summarize body) <> "</p><div class='tag-row'>" <>
    foldMap tagPill (Map.findWithDefault [] identifier byIssue) <> "</div></div>" <>
    "<div class='issue-card-meta'><code>" <> escape (Text.take 8 identifier) <>
    "</code><time>" <> escape (shortDate updated) <> "</time></div></article>"
  issueCard _ = ""
  summarize body =
    let compact = Text.unwords (Text.words body)
        prefix = Text.take 220 compact
        wholeWords = Text.stripEnd (Text.dropWhileEnd (/= ' ') prefix)
        clipped = if Text.null wholeWords then prefix else wholeWords
    in if Text.length compact > 220 then clipped <> "…" else compact

tagCloud :: [[SqlValue]] -> Maybe Text -> Text
tagCloud [] _ = "<p class='empty compact'>No tags on open work.</p>"
tagCloud rows selected = "<div class='tag-cloud'>" <> foldMap tag rows <> "</div>"
 where
  tag [SqlText name, SqlInteger count] = "<a class='tag-filter" <>
    (if selected == Just name then " selected" else "") <> "' href='/?tag=" <>
    urlComponent name <> "'><span>" <> escape name <> "</span><b>" <> tshow count <> "</b></a>"
  tag _ = ""

tagLinks :: [[SqlValue]] -> Text
tagLinks [] = ""
tagLinks rows = "<div class='tag-row record-tags'>" <>
  foldMap (\case [SqlText tag] -> tagPill tag; _ -> "") rows <> "</div>"

tagPill :: Text -> Text
tagPill tag = "<a class='tag-pill' href='/?tag=" <> urlComponent tag <> "'>" <> escape tag <> "</a>"

compactClaims :: [Lease] -> Text
compactClaims [] = "<p class='empty compact'>Nothing claimed right now.</p>"
compactClaims leases = "<ul class='claim-list'>" <> foldMap claim leases <> "</ul>"
 where
  claim lease = "<li><span class='claim-dot'></span><a href='/issue/" <> escape (leaseIssue lease) <>
    "'><strong>" <> escape (leaseAgentId lease) <> "</strong><small>" <>
    escape (Text.take 8 (leaseIssue lease)) <> " · until " <>
    escape (timePart (Text.pack (show (leaseExpiresAt lease)))) <>
    claimStateLabel leases lease <> "</small></a></li>"

recordGrid :: Workspace -> [Lease] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> Text
recordGrid workspace claims comments outgoing incoming anchors =
  "<div class='record-grid'>" <>
  detailSection "Active claims" (claimDetails claims) <>
  detailSection "Relations" (relationList outgoing incoming) <> "</div>" <>
  detailSection "Comments" (commentList workspace comments) <>
  detailSection "Source anchors" (anchorList anchors)

renderRepositoryState :: SqlValue -> SqlValue -> SqlValue -> Text
renderRepositoryState branch commit dirty
  | null parts = ""
  | otherwise = " · Source " <> Text.intercalate " · " parts
 where
  parts =
    (case branch of SqlText value -> ["branch " <> escape value]; _ -> []) <>
    (case commit of SqlText value -> ["commit <code>" <> escape (Text.take 12 value) <> "</code>"]; _ -> []) <>
    (case dirty of
      SqlInteger 0 -> ["clean worktree"]
      SqlInteger _ -> ["work in progress present"]
      _ -> [])

issueActions :: Text -> Text -> Text -> Text -> Bool -> Text
issueActions csrf commentAction rejectAction status archived
  | archived = "<section class='issue-actions'><h2>Archived issue</h2><p>Unarchive this issue from the CLI before adding responses.</p></section>"
  | otherwise =
      "<section class='issue-actions'><h2>Respond as user</h2>" <>
      "<form method='post'><input type='hidden' name='csrf' value='" <> escape csrf <>
      "'><input type='hidden' name='action_id' value='" <> escape commentAction <>
      "'><input type='hidden' name='action' value='comment'><label for='comment-body'>Comment</label>" <>
      "<textarea id='comment-body' name='body' required maxlength='65536' placeholder='Add context, a decision, or feedback…'></textarea>" <>
      "<button type='submit'>Add comment</button></form>" <>
      if status `elem` ["done", "cancelled"] then "</section>" else
        "<form method='post' class='reject-form'><input type='hidden' name='csrf' value='" <> escape csrf <>
        "'><input type='hidden' name='action_id' value='" <> escape rejectAction <>
        "'><input type='hidden' name='action' value='reject'><label for='reject-body'>Reject issue</label>" <>
        "<textarea id='reject-body' name='body' required maxlength='65536' placeholder='Explain why this issue should not be pursued…'></textarea>" <>
        "<button type='submit'>Reject issue</button></form></section>"

detailSection :: Text -> Text -> Text
detailSection title content = "<section class='detail-section'><h2>" <> escape title <> "</h2>" <> content <> "</section>"

claimDetails :: [Lease] -> Text
claimDetails [] = "<p class='empty'>No active claim.</p>"
claimDetails leases = "<ul class='detail-list'>" <> foldMap claim leases <> "</ul>"
 where
  claim lease = "<li><strong>" <> escape (leaseAgentId lease) <> "</strong><span>Expires " <>
    escape (Text.pack (show (leaseExpiresAt lease))) <>
    claimStateLabel leases lease <> "</span></li>"

claimStateLabel :: [Lease] -> Lease -> Text
claimStateLabel leases lease = case claimState leases lease of
  "active" -> ""
  state -> " · " <> escape state

commentList :: Workspace -> [[SqlValue]] -> Text
commentList _ [] = "<p class='empty'>No comments yet.</p>"
commentList workspace rows = "<div class='comment-list'>" <> foldMap comment rows <> "</div>"
 where
  comment [SqlText body, SqlText actor, agentId, SqlText created] =
    "<article class='comment'><div class='markdown'>" <>
    renderWorkspaceMarkdown workspace Nothing body <>
    "</div><footer><code>" <> escape (displayActor actor agentId) <> "</code><time>" <>
    escape created <> "</time></footer></article>"
  comment _ = ""
  displayActor actor agentId
    | actor == "user" = "user"
    | SqlText agent <- agentId = agent
    | otherwise = Text.take 18 actor <> "…"

relationList :: [[SqlValue]] -> [[SqlValue]] -> Text
relationList outgoing incoming
  | null outgoing && null incoming = "<p class='empty'>No relations.</p>"
  | otherwise = "<ul class='detail-list'>" <> foldMap (relation "Outgoing") outgoing <>
      foldMap (relation "Incoming") incoming <> "</ul>"
 where
  relation direction [SqlText kind, SqlText other] = "<li><span>" <> direction <> " · " <>
    escape kind <> "</span><a href='/issue/" <> escape other <> "'><code>" <>
    escape (Text.take 10 other) <> "…</code></a></li>"
  relation _ _ = ""

anchorList :: [[SqlValue]] -> Text
anchorList [] = "<p class='empty'>No source anchors.</p>"
anchorList rows = "<div class='anchor-list'>" <> foldMap anchor rows <> "</div>"
 where
  anchor [SqlText path, SqlText snippet, SqlText predicate] =
    "<article><header><code>" <> escape path <> "</code><span>must be " <>
    escape predicate <> "</span></header><pre>" <> escape snippet <> "</pre></article>"
  anchor _ = ""

breadcrumb :: Text -> Text -> Text
breadcrumb href label = "<nav class='breadcrumb'><a href='" <> href <> "'>← " <> escape label <> "</a></nav>"

emptyState :: Text -> Text
emptyState message = "<section class='empty-state'><span>✓</span><h2>Clear for now</h2><p>" <>
  escape message <> "</p></section>"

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
renderTree route (DocumentTree _ children) =
  "<ul>" <> foldMap (uncurry renderNode) (Map.toAscList children) <> "</ul>"
 where
  renderNode name (DocumentTree leaf nested)
    | Map.null nested = "<li class='file'>" <> maybe (escape name) (leafLink name) leaf <> "</li>"
    | otherwise = "<li class='folder'><details open><summary>" <> escape name <> "</summary>" <>
        maybe "" (\value -> "<div class='folder-index'>" <> leafLink name value <> "</div>") leaf <>
        renderTree route (DocumentTree Nothing nested) <> "</details></li>"
  leafLink name (DocumentLeaf identifier title) = "<a href='" <> route <> urlComponent identifier <> "' title='" <>
    escape title <> "'>" <> escape name <> "</a>"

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

renderWorkspaceMarkdown :: Workspace -> Maybe Text -> Text -> Text
renderWorkspaceMarkdown workspace basePath =
  renderMarkdownWith (workspaceMarkdownLink workspace basePath)

renderMarkdownWith :: MarkdownLinkResolver -> Text -> Text
renderMarkdownWith resolve input = LazyText.toStrict . Builder.toLazyText $
  renderBlocks resolve (Text.lines input)

renderBlocks :: MarkdownLinkResolver -> [Text] -> Builder.Builder
renderBlocks _ [] = mempty
renderBlocks resolve (line : rest)
  | Text.null (Text.strip line) = renderBlocks resolve rest
  | Just fence <- markdownFence line =
      let (codeLines, remaining) = break (closesFence fence) rest
          afterFence = case remaining of [] -> []; _ : more -> more
          MarkdownFence _ _ info = fence
          language = Text.takeWhile (not . isSpace) (Text.strip info)
          languageAttr = if Text.null language then mempty else
            textBuilder " data-language='" <> escapedBuilder language <> textBuilder "'"
      in textBuilder "<pre><code" <> languageAttr <> textBuilder ">" <>
         escapedBuilder (Text.intercalate "\n" codeLines) <>
         textBuilder "</code></pre>" <> renderBlocks resolve afterFence
  | Just (level, heading) <- markdownHeading line =
      headingBuilder resolve level heading <> renderBlocks resolve rest
  | next : more <- rest
  , not (startsBlock line)
  , Just level <- markdownSetext next =
      headingBuilder resolve level (Text.strip line) <> renderBlocks resolve more
  | delimiter : more <- rest
  , Just headings <- markdownTableRow line
  , Just alignments <- markdownTableDelimiter delimiter
  , length headings == length alignments =
      let (bodyLines, remaining) = span (maybe False (const True) . markdownTableRow) more
          bodyRows = [cells | Just cells <- map markdownTableRow bodyLines]
      in renderTable resolve headings alignments bodyRows <> renderBlocks resolve remaining
  | isRule line = textBuilder "<hr>" <> renderBlocks resolve rest
  | isBlockquote line =
      let (quoted, remaining) = span isBlockquote (line : rest)
      in textBuilder "<blockquote>" <> renderBlocks resolve (map unquoteLine quoted) <>
         textBuilder "</blockquote>" <> renderBlocks resolve remaining
  | Just marker <- markdownListMarker line
  , listIndent marker <= 3 =
      let (items, remaining) = collectListItems marker rest
      in renderList resolve marker items <> renderBlocks resolve remaining
  | isIndentedCode line =
      let (codeLines, remaining) = span
            (\candidate -> Text.null (Text.strip candidate) || isIndentedCode candidate)
            (line : rest)
      in textBuilder "<pre><code>" <>
         escapedBuilder (Text.intercalate "\n" (map dropCodeIndent codeLines)) <>
         textBuilder "</code></pre>" <> renderBlocks resolve remaining
  | otherwise =
      let (paragraph, remaining) = span (not . startsBlock) (line : rest)
      in textBuilder "<p>" <> renderInlineBuilder resolve True
           (Text.intercalate "\n" (map paragraphLine paragraph)) <>
         textBuilder "</p>" <> renderBlocks resolve remaining

headingBuilder :: MarkdownLinkResolver -> Int -> Text -> Builder.Builder
headingBuilder resolve level heading =
  let tag = tshow level
      identifier = headingIdentifier heading
  in textBuilder "<h" <> textBuilder tag <> textBuilder " id='" <>
     escapedBuilder identifier <> textBuilder "'>" <>
     renderInlineBuilder resolve True heading <> textBuilder "</h" <> textBuilder tag <>
     textBuilder ">"

paragraphLine :: Text -> Text
paragraphLine line =
  let stripped = Text.strip line
  in fromMaybe stripped (Text.stripSuffix "\\" stripped)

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

renderList :: MarkdownLinkResolver -> MarkdownListMarker -> [[Text]] -> Builder.Builder
renderList resolve marker items =
  let (opening, closing) = case listKind marker of
        UnorderedList -> (textBuilder "<ul>", textBuilder "</ul>")
        OrderedList ->
          let startAttr = if listStart marker == 1 then mempty else
                textBuilder " start='" <> textBuilder (tshow (listStart marker)) <> textBuilder "'"
          in (textBuilder "<ol" <> startAttr <> textBuilder ">", textBuilder "</ol>")
  in opening <> foldMap (renderListItem resolve) items <> closing

renderListItem :: MarkdownLinkResolver -> [Text] -> Builder.Builder
renderListItem resolve rawLines =
  let lines' = dropTrailingBlank rawLines
      contents = case lines' of
        [one] -> renderTaskOrInline resolve one
        _ -> renderBlocks resolve lines'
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
      textBuilder "<br>\n" <> continue linksPossible autolinksPossible rest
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

withLiveState :: WatchedRepo -> (Database -> [Lease] -> [Text] -> IO a) -> IO a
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
      action database leases markdown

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
    _ <- write (BSBuilder.byteString "event: change\ndata: " <>
      BSBuilder.byteString (Text.encodeUtf8 revision) <> BSBuilder.byteString "\n\n")
    _ <- flush
    pure ()

requestedRevision :: Request -> Maybe Text
requestedRevision request = do
  encoded <- lookup "since" (queryString request)
  bytes <- encoded
  either (const Nothing) Just (Text.decodeUtf8' bytes)

queryText :: BS.ByteString -> Request -> Maybe Text
queryText name request = do
  encoded <- lookup name (queryString request)
  bytes <- encoded
  either (const Nothing) Just (Text.decodeUtf8' bytes)

liveScript :: Response
liveScript = javascript status200
  "(()=>{const root=document.documentElement;const button=document.querySelector('.theme-toggle');const stored=localStorage.getItem('gremlin-theme');if(stored==='light'||stored==='dark')root.dataset.theme=stored;const dark=()=>root.dataset.theme?root.dataset.theme==='dark':matchMedia('(prefers-color-scheme:dark)').matches;const sync=()=>{if(!button)return;const isDark=dark();button.textContent=isDark?'☀':'☾';const label=isDark?'Use light theme':'Use dark theme';button.setAttribute('aria-label',label);button.title=label;};if(button)button.addEventListener('click',()=>{const next=dark()?'light':'dark';root.dataset.theme=next;localStorage.setItem('gremlin-theme',next);sync();});sync();const node=document.querySelector('script[data-revision]');if(!node)return;const params=new URLSearchParams({since:node.dataset.revision});if(node.dataset.repository)params.set('repo',node.dataset.repository);const source=new EventSource('/events?'+params);source.addEventListener('change',()=>{source.close();window.location.reload();});})();"

styles :: Text
styles = Text.unlines
  [ "@font-face{font-family:'Pagella';src:url('/assets/pagella-regular.woff2?v=3') format('woff2');font-style:normal;font-weight:400;font-display:swap}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-bold.woff2?v=3') format('woff2');font-style:normal;font-weight:700;font-display:swap}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-italic.woff2?v=3') format('woff2');font-style:italic;font-weight:400;font-display:swap}"
  , ":root,:root[data-theme='light']{color-scheme:light;--paper:#f6f1e7;--paper-deep:#eee6d7;--surface:#fffdf8;--ink:#231f20;--muted:#6d655f;--faint:#948b82;--rule:#d7cdbc;--accent:#8f2d24;--accent-soft:#ead7d0;--focus:#126b83;--green:#2e6a4f;--amber:#8b5b12;--blue:#315d83;--topbar-fill:color-mix(in srgb,var(--paper) 92%,transparent);--mark-fill:var(--accent);--mark-ink:#fff;--mark-shadow:none;--live-halo:#45a06f22;--nav-hover:var(--surface);--tag-active-border:var(--accent);--tag-active-bg:var(--accent-soft);--tag-active-ink:var(--accent);--selected-shadow:0 1px 2px #30180d18;--card-shadow:0 2px 10px #49311a08;--card-hover-border:#b9aa93;--card-hover-shadow:0 7px 24px #49311a10;--tag-hover-bg:var(--accent-soft);--tag-hover-ink:var(--accent);--status-progress-bg:#dce8f2;--status-progress-ink:var(--blue);--status-ready-bg:#dfece3;--status-ready-ink:var(--green);--status-blocked-bg:#f3e4c9;--status-blocked-ink:var(--amber);--status-backlog-bg:#e8e3dc;--status-backlog-ink:var(--muted);--status-done-bg:#e1e7df;--status-done-ink:#4f6553;--status-cancelled-bg:#eee1df;--status-cancelled-ink:#80544d;--empty-bg:#dfece3;--empty-ink:var(--green);--quote-rule:var(--accent);--sans:Inter,'Helvetica Neue',Arial,sans-serif;--serif:'Pagella',Palatino,'Book Antiqua',Georgia,serif;--mono:'SFMono-Regular',Consolas,'Liberation Mono',monospace}"
  , "*{box-sizing:border-box}html{background:var(--paper);scroll-behavior:smooth}body{margin:0;color:var(--ink);font:16px/1.5 var(--sans);text-rendering:optimizeLegibility}a{color:inherit}.skip-link{position:fixed;z-index:100;left:1rem;top:.5rem;transform:translateY(-160%);background:var(--ink);color:var(--paper);padding:.6rem 1rem}.skip-link:focus{transform:none}:focus-visible{outline:3px solid var(--focus);outline-offset:3px}"
  , ".topbar{position:sticky;top:0;z-index:20;height:68px;display:grid;grid-template-columns:280px minmax(0,1fr) auto;align-items:center;gap:1.5rem;padding:0 1.5rem;border-bottom:1px solid var(--rule);background:var(--topbar-fill);backdrop-filter:blur(16px)}.brand{display:flex;align-items:center;gap:.7rem;text-decoration:none}.brand-mark{display:grid;place-items:center;width:44px;height:44px;background:transparent}.brand-mark img{display:block;width:44px;height:44px;object-fit:contain}.brand strong,.brand small{display:block}.brand strong{font:700 1rem var(--serif);letter-spacing:.01em}.brand small{max-width:190px;color:var(--muted);font-size:.72rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.repo-path{margin:0;color:var(--muted);font:12px var(--mono);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.topbar-actions{display:flex;align-items:center;gap:.8rem}.theme-toggle{display:grid;place-items:center;width:30px;height:30px;padding:0;border:1px solid var(--rule);border-radius:50%;background:var(--surface);color:var(--muted);font:1rem/1 var(--sans);cursor:pointer}.theme-toggle:hover{border-color:var(--amber);color:var(--amber)}.live-indicator{display:flex;align-items:center;gap:.45rem;margin:0;color:var(--muted);font-size:.78rem}.live-indicator span{width:8px;height:8px;border-radius:50%;background:var(--green);box-shadow:0 0 0 4px var(--live-halo)}"
  , ".app-layout{display:grid;grid-template-columns:280px minmax(0,1fr);min-height:calc(100vh - 68px)}.sidebar{position:sticky;top:68px;align-self:start;height:calc(100vh - 68px);overflow:auto;padding:1.35rem 1rem 3rem 1.5rem;border-right:1px solid var(--rule);background:var(--paper-deep)}.workspace{min-width:0;width:min(1100px,100%);margin:0 auto;padding:clamp(1.5rem,4vw,4rem)}"
  , ".primary-nav{display:grid;gap:.25rem}.nav-link{display:flex;justify-content:space-between;align-items:center;padding:.6rem .7rem;border-radius:7px;text-decoration:none;font-weight:650}.nav-link:hover{background:var(--nav-hover)}.nav-link b,.side-heading span{min-width:1.65rem;padding:.1rem .4rem;border:1px solid var(--rule);border-radius:999px;background:var(--surface);text-align:center;font-size:.7rem}.side-section{margin-top:1.75rem}.side-heading{display:flex;align-items:center;justify-content:space-between;margin-bottom:.65rem}.side-heading h2{margin:0;color:var(--muted);font-size:.7rem;letter-spacing:.11em;text-transform:uppercase}.side-heading a{color:var(--accent);font-size:.72rem}.tag-cloud{display:flex;flex-wrap:wrap;gap:.38rem}.tag-filter{display:inline-flex;gap:.4rem;align-items:center;padding:.28rem .48rem;border:1px solid var(--rule);border-radius:5px;background:color-mix(in srgb,var(--surface) 55%,transparent);text-decoration:none;font-size:.75rem}.tag-filter b{color:var(--muted);font-size:.65rem}.tag-filter:hover,.tag-filter.selected{border-color:var(--tag-active-border);background:var(--tag-active-bg);color:var(--tag-active-ink)}"
  , ".document-tree ul{list-style:none;margin:0;padding:0 0 0 .65rem}.document-tree>ul{padding:0}.document-tree li{margin:.18rem 0}.document-tree summary{cursor:pointer;color:var(--muted);font-size:.78rem;font-weight:650}.document-tree summary::marker{color:var(--faint)}.document-tree a{display:block;padding:.22rem .35rem;color:var(--ink);text-decoration:none;font-size:.78rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.document-tree a:hover{color:var(--accent);background:var(--nav-hover)}.folder-index{padding-left:.55rem}.file{padding-left:.3rem}.claim-list,.detail-list{list-style:none;margin:0;padding:0}.claim-list li{display:flex;gap:.5rem;align-items:flex-start;margin:.65rem 0}.claim-list a{text-decoration:none;min-width:0}.claim-list strong,.claim-list small{display:block}.claim-list strong{font-size:.76rem}.claim-list small{color:var(--muted);font:10px var(--mono);white-space:nowrap}.claim-dot{flex:0 0 auto;width:7px;height:7px;margin-top:.35rem;border-radius:50%;background:var(--green)}"
  , ".workspace-heading{display:flex;justify-content:space-between;align-items:end;gap:1rem;margin-bottom:1.5rem}.eyebrow{margin:0 0 .45rem;color:var(--accent);font-size:.69rem;font-weight:750;letter-spacing:.12em;text-transform:uppercase}.workspace-heading h1,.record-header h1{margin:0;font:700 clamp(2rem,4vw,3.25rem)/1.02 var(--serif);letter-spacing:-.035em;text-wrap:balance}.view-tabs{display:flex;padding:.2rem;border:1px solid var(--rule);border-radius:8px;background:var(--paper-deep)}.view-tabs a{padding:.4rem .75rem;border-radius:5px;text-decoration:none;font-size:.8rem}.view-tabs a[aria-current='page']{background:var(--surface);box-shadow:var(--selected-shadow);font-weight:700}.summary-strip{display:grid;grid-template-columns:repeat(3,1fr);margin-bottom:1.5rem;border-block:1px solid var(--rule)}.summary-strip div{display:flex;align-items:baseline;gap:.55rem;padding:.8rem 1rem;border-right:1px solid var(--rule)}.summary-strip div:last-child{border:0}.summary-strip strong{font:700 1.55rem var(--serif)}.summary-strip span{color:var(--muted);font-size:.75rem;text-transform:uppercase;letter-spacing:.06em}"
  , ".issue-list{display:grid;gap:.7rem}.issue-card{display:grid;grid-template-columns:minmax(0,1fr) auto;gap:1rem;padding:1.1rem 1.2rem;border:1px solid var(--rule);border-radius:10px;background:var(--surface);box-shadow:var(--card-shadow)}.issue-card:hover{border-color:var(--card-hover-border);box-shadow:var(--card-hover-shadow)}.issue-card-heading{display:flex;align-items:baseline;gap:.65rem}.issue-card-heading a{text-decoration:none}.issue-card h2{margin:0;font:700 1.25rem/1.2 var(--serif)}.issue-card p{max-width:76ch;margin:.45rem 0 .7rem;color:var(--muted);font:1rem/1.45 var(--serif)}.issue-card-meta{display:flex;flex-direction:column;align-items:end;justify-content:space-between;color:var(--faint);font-size:.7rem}.issue-card-meta code{font-family:var(--mono)}.tag-row{display:flex;flex-wrap:wrap;gap:.35rem}.tag-pill{padding:.17rem .45rem;border-radius:999px;background:var(--paper-deep);color:var(--muted);text-decoration:none;font-size:.68rem}.tag-pill:hover{background:var(--tag-hover-bg);color:var(--tag-hover-ink)}.status{display:inline-flex;align-items:center;width:max-content;padding:.14rem .42rem;border-radius:4px;font-size:.62rem;font-weight:750;letter-spacing:.055em;text-transform:uppercase}.status-in-progress{background:var(--status-progress-bg);color:var(--status-progress-ink)}.status-ready{background:var(--status-ready-bg);color:var(--status-ready-ink)}.status-blocked{background:var(--status-blocked-bg);color:var(--status-blocked-ink)}.status-backlog{background:var(--status-backlog-bg);color:var(--status-backlog-ink)}.status-done{background:var(--status-done-bg);color:var(--status-done-ink)}.status-cancelled{background:var(--status-cancelled-bg);color:var(--status-cancelled-ink)}"
  , ".breadcrumb{margin-bottom:2rem}.breadcrumb a{color:var(--muted);text-decoration:none;font-size:.8rem}.breadcrumb a:hover{color:var(--accent)}.record-header{display:grid;grid-template-columns:minmax(0,1fr) auto;align-items:start;gap:.75rem 1rem;margin-bottom:1.5rem}.record-title{min-width:0}.record-header h1{font-size:clamp(2rem,4vw,3rem)}.record-header>.status{margin-top:.3rem}.record-id,.document-path{grid-column:1/-1;margin:.1rem 0 0;color:var(--muted);font:12px var(--mono)}.record-tags{grid-column:1/-1}.paper{padding:clamp(1.4rem,3.5vw,3rem);border:1px solid var(--rule);border-radius:11px;background:var(--surface);box-shadow:0 12px 40px #49311a0b}.record-grid{display:grid;grid-template-columns:1fr 1fr;gap:1rem}.detail-section{margin-top:1rem;padding:1.1rem 1.2rem;border:1px solid var(--rule);border-radius:9px;background:color-mix(in srgb,var(--surface) 72%,transparent)}.detail-section>h2{margin:0 0 .85rem;color:var(--muted);font-size:.72rem;letter-spacing:.1em;text-transform:uppercase}.detail-list li{display:flex;justify-content:space-between;gap:1rem;margin:.45rem 0;font-size:.78rem}.detail-list span{color:var(--muted)}.record-meta{margin:1.2rem 0;color:var(--muted);font-size:.72rem}"
  , ".markdown{font:1.08rem/1.72 var(--serif)}.markdown>*:first-child{margin-top:0}.markdown>*:last-child{margin-bottom:0}.markdown h1,.markdown h2,.markdown h3,.markdown h4{font-family:var(--sans);line-height:1.16;letter-spacing:-.025em;scroll-margin-top:90px}.markdown h1{font-size:2rem}.markdown h2{margin:2.2rem 0 .8rem;padding-top:.4rem;border-top:1px solid var(--rule);font-size:1.48rem}.markdown h3{margin:1.7rem 0 .6rem;font-size:1.16rem}.markdown p{margin:.85rem 0}.markdown ul,.markdown ol{padding-left:1.35rem}.markdown li{margin:.3rem 0}.markdown blockquote{margin:1.3rem 0;padding:.1rem 0 .1rem 1.1rem;border-left:3px solid var(--quote-rule);color:var(--muted)}.markdown pre{overflow:auto;margin:1.15rem 0;padding:1rem 1.1rem;border:1px solid var(--rule);border-radius:7px;background:var(--paper-deep);font:13px/1.55 var(--mono);tab-size:2}.markdown code{font:.82em var(--mono)}.markdown p code,.markdown li code{padding:.08em .28em;border:1px solid var(--rule);border-radius:3px;background:var(--paper-deep)}.markdown a{color:var(--accent);text-underline-offset:.14em}.markdown hr{margin:2rem 0;border:0;border-top:1px solid var(--rule)}.markdown img{display:block;max-width:100%;height:auto;margin:1rem auto;border-radius:6px}.markdown .image-reference{color:var(--muted);font-style:italic}.table-scroll{max-width:100%;overflow-x:auto;margin:1.25rem 0;border:1px solid var(--rule);border-radius:7px}.markdown table{width:100%;border-collapse:collapse;background:var(--surface);font:.82rem/1.45 var(--sans)}.markdown th,.markdown td{min-width:7rem;padding:.58rem .7rem;border-right:1px solid var(--rule);border-bottom:1px solid var(--rule);text-align:left;vertical-align:top}.markdown th:last-child,.markdown td:last-child{border-right:0}.markdown tbody tr:last-child td{border-bottom:0}.markdown th{background:var(--paper-deep);font-weight:750}.markdown .align-center{text-align:center}.markdown .align-right{text-align:right}.source-link{border-bottom:1px dotted var(--rule)}.source-link code{color:var(--muted)}.comment-list{display:grid;gap:.65rem}.comment{padding:.85rem 1rem;border-left:3px solid var(--rule);background:var(--surface)}.comment .markdown{font-size:.95rem}.comment footer{display:flex;justify-content:space-between;gap:1rem;margin-top:.65rem;color:var(--faint);font-size:.68rem}.comment footer code{font-family:var(--mono)}.anchor-list{display:grid;gap:.7rem}.anchor-list article{padding:.8rem;border:1px solid var(--rule);background:var(--surface)}.anchor-list header{display:flex;justify-content:space-between;gap:1rem;color:var(--muted);font-size:.7rem}.anchor-list pre{overflow:auto;white-space:pre-wrap;font:12px/1.45 var(--mono)}"
  , ".empty{margin:.5rem 0;color:var(--muted);font:italic .95rem var(--serif)}.empty.compact{font-size:.8rem}.empty-state{display:grid;place-items:center;padding:4rem 1rem;border:1px dashed var(--rule);border-radius:10px;text-align:center}.empty-state span{display:grid;place-items:center;width:42px;height:42px;border-radius:50%;background:var(--empty-bg);color:var(--empty-ink);font-size:1.2rem}.empty-state h2{margin:.8rem 0 .2rem;font:700 1.4rem var(--serif)}.empty-state p{margin:0;color:var(--muted)}"
  , ".repo-switcher{position:relative;min-width:0}.repo-switcher summary{display:grid;grid-template-columns:auto minmax(0,1fr);column-gap:.55rem;align-items:baseline;cursor:pointer;list-style:none}.repo-switcher summary::-webkit-details-marker{display:none}.repo-switcher summary>span{grid-row:1/3;color:var(--faint);font-size:.62rem;letter-spacing:.08em;text-transform:uppercase}.repo-switcher summary>strong{font:700 .86rem var(--serif)}.repo-switcher summary>small{overflow:hidden;color:var(--muted);font:10px var(--mono);text-overflow:ellipsis;white-space:nowrap}.repo-switcher nav{position:absolute;z-index:50;top:calc(100% + .7rem);left:0;display:grid;width:min(520px,70vw);padding:.45rem;border:1px solid var(--rule);border-radius:9px;background:var(--surface);box-shadow:0 14px 45px #08050555}.repo-switcher nav a{display:grid;padding:.55rem .65rem;border-radius:6px;text-decoration:none}.repo-switcher nav a:hover,.repo-switcher nav a[aria-current='page']{background:var(--paper-deep)}.repo-switcher nav strong{font:.9rem var(--serif)}.repo-switcher nav small{overflow:hidden;color:var(--muted);font:10px var(--mono);text-overflow:ellipsis;white-space:nowrap}"
  , ".issue-actions{display:grid;grid-template-columns:1fr 1fr;gap:1rem;margin-top:1rem;padding:1.2rem;border:1px solid var(--rule);border-radius:9px;background:var(--paper-deep)}.issue-actions>h2{grid-column:1/-1;margin:0;color:var(--muted);font-size:.72rem;letter-spacing:.1em;text-transform:uppercase}.issue-actions form{display:grid;gap:.55rem}.issue-actions label{font-weight:700;font-size:.8rem}.issue-actions textarea{width:100%;min-height:7rem;resize:vertical;padding:.75rem;border:1px solid var(--rule);border-radius:7px;background:var(--surface);color:var(--ink);font:1rem/1.45 var(--serif)}.issue-actions textarea:focus{border-color:var(--focus)}.issue-actions button{justify-self:start;padding:.48rem .8rem;border:1px solid var(--accent);border-radius:6px;background:var(--accent);color:#fff;font-weight:700;cursor:pointer}.issue-actions .reject-form button{border-color:var(--rule);background:var(--surface);color:var(--accent)}.issue-actions .reject-form button:hover{border-color:var(--accent);background:var(--accent-soft)}.empty-daemon{display:grid;place-items:center;min-height:100vh;padding:2rem;text-align:center}.empty-daemon img{width:96px}.empty-daemon h1{margin:.6rem 0 0;font:700 2.2rem var(--serif)}.empty-daemon p{max-width:50ch;margin:.3rem;color:var(--muted)}"
  , ":root[data-theme='dark']{color-scheme:dark;--paper:#151719;--paper-deep:#1b1e20;--surface:#24282b;--ink:#f1ede4;--muted:#bbb7ae;--faint:#8e8b84;--rule:#3c4246;--accent:#d55348;--accent-soft:#472522;--focus:#dfb657;--green:#58b99b;--amber:#d6aa50;--blue:#55aaa3;--topbar-fill:color-mix(in srgb,var(--paper) 90%,transparent);--mark-fill:linear-gradient(145deg,#b72f2c,var(--accent));--mark-ink:#fff2d2;--mark-shadow:inset 0 0 0 1px #f0c86742,0 3px 14px #08050566;--live-halo:color-mix(in srgb,var(--green) 20%,transparent);--nav-hover:color-mix(in srgb,var(--surface) 78%,var(--paper));--tag-active-border:var(--amber);--tag-active-bg:color-mix(in srgb,var(--amber) 14%,var(--surface));--tag-active-ink:#f0cc74;--selected-shadow:inset 0 -2px var(--accent),0 1px 5px #08050566;--card-shadow:0 3px 16px #08050533;--card-hover-border:#646a6e;--card-hover-shadow:0 10px 30px #08050566;--tag-hover-bg:color-mix(in srgb,var(--accent) 20%,var(--surface));--tag-hover-ink:#f08d7e;--status-progress-bg:#213b3b;--status-progress-ink:#83d5cd;--status-ready-bg:#203b32;--status-ready-ink:#7ed0b3;--status-blocked-bg:#44361d;--status-blocked-ink:#e2bb66;--status-backlog-bg:#303438;--status-backlog-ink:#c7c3ba;--status-done-bg:#273a32;--status-done-ink:#7dc5a9;--status-cancelled-bg:#472725;--status-cancelled-ink:#e88c82;--empty-bg:#203b32;--empty-ink:#7ed0b3;--quote-rule:var(--amber)}"
  , "@media(prefers-color-scheme:dark){:root:not([data-theme='light']){color-scheme:dark;--paper:#151719;--paper-deep:#1b1e20;--surface:#24282b;--ink:#f1ede4;--muted:#bbb7ae;--faint:#8e8b84;--rule:#3c4246;--accent:#d55348;--accent-soft:#472522;--focus:#dfb657;--green:#58b99b;--amber:#d6aa50;--blue:#55aaa3;--topbar-fill:color-mix(in srgb,var(--paper) 90%,transparent);--mark-fill:linear-gradient(145deg,#b72f2c,var(--accent));--mark-ink:#fff2d2;--mark-shadow:inset 0 0 0 1px #f0c86742,0 3px 14px #08050566;--live-halo:color-mix(in srgb,var(--green) 20%,transparent);--nav-hover:color-mix(in srgb,var(--surface) 78%,var(--paper));--tag-active-border:var(--amber);--tag-active-bg:color-mix(in srgb,var(--amber) 14%,var(--surface));--tag-active-ink:#f0cc74;--selected-shadow:inset 0 -2px var(--accent),0 1px 5px #08050566;--card-shadow:0 3px 16px #08050533;--card-hover-border:#646a6e;--card-hover-shadow:0 10px 30px #08050566;--tag-hover-bg:color-mix(in srgb,var(--accent) 20%,var(--surface));--tag-hover-ink:#f08d7e;--status-progress-bg:#213b3b;--status-progress-ink:#83d5cd;--status-ready-bg:#203b32;--status-ready-ink:#7ed0b3;--status-blocked-bg:#44361d;--status-blocked-ink:#e2bb66;--status-backlog-bg:#303438;--status-backlog-ink:#c7c3ba;--status-done-bg:#273a32;--status-done-ink:#7dc5a9;--status-cancelled-bg:#472725;--status-cancelled-ink:#e88c82;--empty-bg:#203b32;--empty-ink:#7ed0b3;--quote-rule:var(--amber)}}"
  , ":root,:root[data-theme='light']{--faint:#736c65}:root[data-theme='dark']{--faint:#aaa69d}@media(prefers-color-scheme:dark){:root:not([data-theme='light']){--faint:#aaa69d}}"
  , "@media(max-width:800px){.topbar{grid-template-columns:1fr auto auto;padding:0 1rem}.brand small{display:none}.repo-switcher summary>span,.repo-switcher summary>small{display:none}.repo-switcher nav{right:0;left:auto;width:min(420px,90vw)}.app-layout{display:block}.sidebar{position:relative;top:auto;width:auto;height:auto;max-height:48vh;padding:1rem;border-right:0;border-bottom:1px solid var(--rule)}.side-section{margin-top:1rem}.workspace{padding:1.25rem 1rem 3rem}.workspace-heading{align-items:start;flex-direction:column}.summary-strip div{padding:.65rem .45rem;flex-direction:column;gap:0}.issue-card{grid-template-columns:1fr}.issue-card-meta{flex-direction:row}.record-grid,.issue-actions{grid-template-columns:1fr}.record-header{grid-template-columns:1fr}.record-header>.status{grid-row:2}.live-indicator{font-size:0}.live-indicator span{margin-right:.2rem}}"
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

shortDate :: Text -> Text
shortDate = Text.take 10

timePart :: Text -> Text
timePart value = case Text.words value of
  _date : time : _ -> Text.take 5 time <> " UTC"
  _ -> value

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
  , ("Referrer-Policy", "no-referrer")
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
