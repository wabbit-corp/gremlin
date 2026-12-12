{-# LANGUAGE CPP #-}

module Gremlin.Web.Daemon
  ( DaemonFile (..)
  , ChallengeResponse (..)
  , AddRequest (..)
  , RemoveRequest (..)
  , DaemonHttpResponse (..)
  , DaemonControlError (..)
  , Presence (..)
  , Revisions (..)
  , RevisionTracker (..)
  , parseHttpResponse
  , daemonStatePath
  , daemonStatePathWithEnv
  , readDaemonFile
  , readDaemonFileWithEnv
  , writeDaemonFile
  , writeDaemonFileWithEnv
  , cleanupDaemonFile
  , cleanupDaemonFileWithEnv
  , removeIfPresent
  , createPrivateDirectory
  , setPrivateFile
  , daemonChallengeProof
  , constantTimeEquals
  , validHost
  , authenticated
  , cookie
  , cookieName
  , browserUrl
  , openBrowser
  , openBrowserWithFallback
  , openLoopbackPort
  , touchIdle
  , idleMonitor
  , pageRevision
  , httpExchange
  , verifyDaemon
  , controlRequest
  , daemonAlive
  , requireDaemon
  , waitForStop
  , waitForDaemon
  , spawnDaemon
  , ensureDaemon
  , registerRepository
  , removeGremlinRepository
  , unregisterGremlinRepositoryIfRunning
  , stopGremlinDaemon
  , repairGremlinDaemonState
  , repairGremlinDaemonStateWithEnv
  ) where

import Control.Concurrent (MVar, modifyMVar_, readMVar, threadDelay)
import Control.Exception (Exception, Handler (..), IOException, catches, finally, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), encode, object, withObject, (.:), (.=))
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, readIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Gremlin.Crypto (hmacSha256, randomBytes)
import Gremlin.Event (decodeJsonStrict, rejectUnknownFields)
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv)
import Gremlin.Identity (Identity, encodeBase64Url, identityPath)
import Gremlin.Repository (Repository (..))
import Gremlin.Types (ErrorCode (..), throwGremlinError)
import Gremlin.Watch (RepositoryWatch)
import Network.HTTP.Types (Method, hCookie, methodGet, methodPost, urlEncode)
import Network.Wai (Request, requestHeaderHost, requestHeaders)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.Environment (getEnvironment, getExecutablePath)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>), takeDirectory)
import System.Info (os)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)
import System.Process (CreateProcess (..), StdStream (NoStream), callProcess, createProcess, proc)
import System.Timeout (timeout)
import Text.Read (readMaybe)
#ifndef mingw32_HOST_OS
import System.Posix.Files (setFileMode)
#endif

data DaemonFile = DaemonFile
  { daemonPort :: !Int
  , daemonControlToken :: !Text
  , daemonBrowserToken :: !Text
  }
  deriving stock (Eq)

instance ToJSON DaemonFile where
  toJSON DaemonFile {..} = object
    [ "version" .= (1 :: Int)
    , "port" .= daemonPort
    , "control_token" .= daemonControlToken
    , "browser_token" .= daemonBrowserToken
    ]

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

-- | Parsed loopback HTTP/1.1 daemon response, retiring raw status-line
-- substring scraping.
data DaemonHttpResponse = DaemonHttpResponse
  { dhrStatusCode :: !Int
  , dhrStatusLine :: !BS.ByteString
  , dhrBody :: !BS.ByteString
  }
  deriving stock (Eq, Show)

data DaemonControlError
  = DaemonHttpRejected !Int !BS.ByteString
  | DaemonProtocolError !Text
  deriving stock (Eq, Show)

instance Exception DaemonControlError

data Presence = Presence !Int !UTCTime

data Revisions = Revisions !Text !(Map.Map Text Text)

data RevisionTracker = RevisionTracker
  { trackerFiles :: !RepositoryWatch
  , trackerStop :: IO ()
  , trackerNative :: !Bool
  , trackerToken :: !Text
  , trackerDigest :: !Text
  }

parseHttpResponse :: BS.ByteString -> Either Text DaemonHttpResponse
parseHttpResponse raw =
  let statusLine = BS.takeWhile (/= 13) raw
      (_, separated) = BS.breakSubstring "\r\n\r\n" raw
      body = if BS.null separated then BS.empty else BS.drop 4 separated
  in case BS8.words statusLine of
       (proto : codeBytes : _)
         | "HTTP/1." `BS.isPrefixOf` proto
         , Just code <- readMaybe (BS8.unpack codeBytes) ->
             Right (DaemonHttpResponse code statusLine body)
       _ -> Left ("malformed HTTP response from Gremlin web daemon: " <> Text.pack (BS8.unpack statusLine))

daemonStatePath :: IO FilePath
daemonStatePath = daemonStatePathWithEnv defaultHostEnv

daemonStatePathWithEnv :: HostEnv -> IO FilePath
daemonStatePathWithEnv env = do
  home <- hostHomeDir env
  pure (home </> ".gremlin" </> "serve" </> "daemon.json")

readDaemonFile :: IO (Maybe DaemonFile)
readDaemonFile = readDaemonFileWithEnv defaultHostEnv

readDaemonFileWithEnv :: HostEnv -> IO (Maybe DaemonFile)
readDaemonFileWithEnv env = do
  path <- daemonStatePathWithEnv env
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    Just <$> either (throwIO . DaemonProtocolError . Text.pack) pure (decodeJsonStrict bytes)

writeDaemonFile :: DaemonFile -> IO ()
writeDaemonFile = writeDaemonFileWithEnv defaultHostEnv

writeDaemonFileWithEnv :: HostEnv -> DaemonFile -> IO ()
writeDaemonFileWithEnv env state = do
  path <- daemonStatePathWithEnv env
  createPrivateDirectory (takeDirectory path)
  suffix <- Text.unpack . encodeBase64Url <$> hostRandomBytes env 8
  let temporary = path <> ".tmp-" <> suffix
  BS.writeFile temporary (LBS.toStrict (encode state))
  setPrivateFile temporary
  renameFile temporary path

cleanupDaemonFile :: DaemonFile -> IO ()
cleanupDaemonFile = cleanupDaemonFileWithEnv defaultHostEnv

cleanupDaemonFileWithEnv :: HostEnv -> DaemonFile -> IO ()
cleanupDaemonFileWithEnv env state = do
  current <- readDaemonFileWithEnv env
  when (current == Just state) (daemonStatePathWithEnv env >>= removeIfPresent)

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

daemonChallengeProof :: Text -> Text -> IO Text
daemonChallengeProof token nonce = encodeBase64Url <$> hmacSha256 (Text.encodeUtf8 token)
  ("gremlin/web-daemon/challenge/v1\NUL" <> Text.encodeUtf8 nonce)

constantTimeEquals :: BS.ByteString -> BS.ByteString -> Bool
constantTimeEquals expected actual = BS.length expected == BS.length actual &&
  foldl' (.|.) 0 (BS.zipWith xor expected actual) == 0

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

cookie :: Text -> BS.ByteString
cookie token = Text.encodeUtf8 (cookieName token) <> "=" <> Text.encodeUtf8 token <>
  "; HttpOnly; SameSite=Strict; Path=/"

cookieName :: Text -> Text
cookieName token = "gremlin_token_" <> Text.take 12 token

browserUrl :: DaemonFile -> Maybe Text -> String
browserUrl state selected = "http://127.0.0.1:" <> show (daemonPort state) <>
  "/auth?token=" <> Text.unpack (daemonBrowserToken state) <>
  maybe "" (\identifier -> "&repo=" <> BS8.unpack (urlEncode True (Text.encodeUtf8 identifier))) selected

openBrowser :: String -> IO ()
openBrowser url = case os of
  "darwin" -> callProcess "open" [url]
  "linux" -> callProcess "xdg-open" [url]
  "mingw32" -> callProcess "cmd" ["/c", "start", "", url]
  _ -> pure ()

openBrowserWithFallback :: String -> IO ()
openBrowserWithFallback url = do
  opened <- tryIOError (openBrowser url)
  case opened of
    Right () -> pure ()
    Left failure -> hPutStrLn stderr
      ("gremlin: unable to open the browser automatically: " <> show failure <>
       "\nOpen this URL manually: " <> url)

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

pageRevision :: IORef Revisions -> Maybe Text -> IO Text
pageRevision revisionRef selected = do
  Revisions registry repositories <- readIORef revisionRef
  pure (registry <> maybe "" (\identifier -> ":" <> Map.findWithDefault "unavailable" identifier repositories) selected)

httpExchange :: Int -> BS.ByteString -> IO DaemonHttpResponse
httpExchange port request = do
  result <- timeout 2000000 (Socket.withSocketsDo $ do
    socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    let close = Socket.close socket
    (do
      Socket.connect socket (Socket.SockAddrInet (fromIntegral port)
        (Socket.tupleToHostAddress (127, 0, 0, 1)))
      SocketBS.sendAll socket request
      receiveAll socket) `finally` close)
  raw <- maybe (throwIO (DaemonProtocolError "timed out communicating with the Gremlin web daemon")) pure result
  either (throwIO . DaemonProtocolError) pure (parseHttpResponse raw)

receiveAll :: Socket.Socket -> IO BS.ByteString
receiveAll socket = go 0 []
 where
  go total chunks = do
    chunk <- SocketBS.recv socket 4096
    let next = total + BS.length chunk
    when (next > 131072) (throwIO (DaemonProtocolError "Gremlin web daemon response exceeds 128 KiB"))
    if BS.null chunk then pure (BS.concat (reverse chunks)) else go next (chunk : chunks)

verifyDaemon :: DaemonFile -> IO ()
verifyDaemon state = do
  nonce <- encodeBase64Url <$> randomBytes 32
  resp <- httpExchange (daemonPort state)
    ("GET /control/challenge?nonce=" <> Text.encodeUtf8 nonce <>
      " HTTP/1.1\r\nHost: 127.0.0.1:" <> BS8.pack (show (daemonPort state)) <>
      "\r\nConnection: close\r\n\r\n")
  unless (dhrStatusCode resp >= 200 && dhrStatusCode resp < 300) $
    throwIO (DaemonProtocolError "process on the recorded Gremlin port did not answer the authenticated challenge")
  ChallengeResponse echoed proof <-
    either (throwIO . DaemonProtocolError . Text.pack) pure (decodeJsonStrict (dhrBody resp))
  expected <- daemonChallengeProof (daemonControlToken state) nonce
  unless (echoed == nonce && constantTimeEquals (Text.encodeUtf8 expected) (Text.encodeUtf8 proof)) $
    throwIO (DaemonProtocolError "process on the recorded Gremlin port is not the Gremlin daemon")

controlRequest :: DaemonFile -> Method -> BS.ByteString -> BS.ByteString -> IO ()
controlRequest state method path body = do
  verifyDaemon state
  resp <- httpExchange (daemonPort state) (method <> " " <> path <>
    " HTTP/1.1\r\nHost: 127.0.0.1:" <> BS8.pack (show (daemonPort state)) <>
    "\r\nAuthorization: Bearer " <> Text.encodeUtf8 (daemonControlToken state) <>
    "\r\nContent-Type: application/json\r\nContent-Length: " <>
    BS8.pack (show (BS.length body)) <> "\r\nConnection: close\r\n\r\n" <> body)
  unless (dhrStatusCode resp >= 200 && dhrStatusCode resp < 300) $
    throwIO (DaemonHttpRejected (dhrStatusCode resp) (dhrStatusLine resp))

daemonAlive :: DaemonFile -> IO Bool
daemonAlive state =
  (controlRequest state methodGet "/control/status" "" >> pure True) `catches`
    [ Handler (\(_ :: DaemonControlError) -> pure False)
    , Handler (\(_ :: IOException) -> pure False)
    ]

requireDaemon :: IO DaemonFile
requireDaemon = do
  current <- readDaemonFile
  alive <- maybe (pure False) daemonAlive current
  case (current, alive) of
    (Just state, True) -> pure state
    _ -> throwGremlinError ErrInternal "Gremlin web daemon is not running"

waitForStop :: DaemonFile -> Int -> IO ()
waitForStop _ 0 = throwGremlinError ErrBusy "Gremlin web daemon did not stop"
waitForStop state attempts = do
  alive <- daemonAlive state
  if not alive then pure () else threadDelay 50000 >> waitForStop state (attempts - 1)

waitForDaemon :: Int -> IO DaemonFile
waitForDaemon 0 = throwGremlinError ErrBusy "Gremlin web daemon did not start"
waitForDaemon attempts = do
  threadDelay 100000
  current <- readDaemonFile
  alive <- maybe (pure False) daemonAlive current
  case (current, alive) of
    (Just state, True) -> pure state
    _ -> waitForDaemon (attempts - 1)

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
          throwGremlinError ErrConflict ("Gremlin web daemon already uses port " <> Text.pack (show (daemonPort state)) <>
            "; stop it before selecting a different port")
        pure state
      _ -> do
        removeIfPresent path
        spawnDaemon repo identity requestedPort
        waitForDaemon 60

registerRepository :: DaemonFile -> Repository -> Identity -> IO ()
registerRepository state repo identity = controlRequest state methodPost "/control/add"
  (LBS.toStrict (encode (AddRequest (repositoryRoot repo) (identityPath identity))))

removeGremlinRepository :: Repository -> IO ()
removeGremlinRepository repo = do
  state <- requireDaemon
  controlRequest state methodPost "/control/remove"
    (LBS.toStrict (encode (object ["root" .= repositoryRoot repo])))
  putStrLn ("Gremlin stopped watching " <> repositoryRoot repo)

-- | Idempotent deinit hook: absence or a typed 404 from an older daemon are
-- both harmless; any other HTTP/transport error propagates honestly.
unregisterGremlinRepositoryIfRunning :: Repository -> IO Bool
unregisterGremlinRepositoryIfRunning repo = do
  stateResult <- (Right <$> readDaemonFile) `catches`
    [ Handler (\(_ :: DaemonControlError) -> pure (Left ()))
    , Handler (\(_ :: IOException) -> pure (Left ()))
    ]
  case stateResult of
    Left () -> pure False
    Right Nothing -> pure False
    Right (Just state) -> do
      alive <- daemonAlive state
      if not alive then pure False else do
        result <- try (controlRequest state methodPost "/control/remove"
          (LBS.toStrict (encode (object ["root" .= repositoryRoot repo]))))
        case result of
          Right () -> pure True
          Left (DaemonHttpRejected 404 _) -> pure False
          Left err -> throwIO err

stopGremlinDaemon :: IO ()
stopGremlinDaemon = do
  state <- requireDaemon
  controlRequest state methodPost "/control/stop" ""
  waitForStop state 60
  putStrLn "Gremlin web daemon stopped."

repairGremlinDaemonState :: IO Bool
repairGremlinDaemonState = repairGremlinDaemonStateWithEnv defaultHostEnv

repairGremlinDaemonStateWithEnv :: HostEnv -> IO Bool
repairGremlinDaemonStateWithEnv env = do
  path <- daemonStatePathWithEnv env
  createPrivateDirectory (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    exists <- doesFileExist path
    if not exists then pure False else do
      result <- (Right <$> readDaemonFileWithEnv env) `catches`
        [ Handler (\(_ :: DaemonControlError) -> pure (Left ()))
        , Handler (\(_ :: IOException) -> pure (Left ()))
        ]
      case result of
        Right _ -> pure False
        Left () -> do
          suffix <- Text.unpack . encodeBase64Url <$> hostRandomBytes env 8
          renameFile path (path <> ".corrupt-" <> suffix)
          pure True
