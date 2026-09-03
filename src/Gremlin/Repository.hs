module Gremlin.Repository
  ( Repository (..)
  , EventNamespace (..)
  , discoverRepository
  , ensureRuntimeLayout
  , ensureReplica
  , gitText
  , gitTextInput
  , listRefTips
  , readEvents
  , writeEventCommit
  , readRefDocuments
  , writeRefDocument
  , syncPullRefs
  , syncPushRefs
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, unless, when)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory)
import System.IO (hClose)
import System.Process
  ( CreateProcess (..)
  , StdStream (CreatePipe)
  , createProcess
  , proc
  , waitForProcess
  )

data Repository = Repository
  { repositoryRoot :: !FilePath
  , repositoryGitDir :: !FilePath
  , repositoryCommonGitDir :: !FilePath
  , repositoryRuntimeDir :: !FilePath
  , repositoryReplicaId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data EventNamespace = DataEvents | TrustEvents
  deriving stock (Eq, Show)

namespaceText :: EventNamespace -> Text
namespaceText DataEvents = "data"
namespaceText TrustEvents = "trust"

discoverRepository :: Maybe FilePath -> IO Repository
discoverRepository requested = do
  resolved <- maybe (canonicalizePath ".") canonicalizePath requested
  isDirectory <- doesDirectoryExist resolved
  let start = if isDirectory then resolved else takeDirectory resolved
  rootText <- rawGit start ["rev-parse", "--show-toplevel"] Nothing
  let root = Text.unpack (Text.strip rootText)
  gitDirText <- rawGit root ["rev-parse", "--absolute-git-dir"] Nothing
  commonText <- rawGit root ["rev-parse", "--git-common-dir"] Nothing
  gitDir <- canonicalizePath (resolve root (Text.unpack (Text.strip gitDirText)))
  commonDir <- canonicalizePath (resolve root (Text.unpack (Text.strip commonText)))
  let runtime = root </> ".gremlin"
      replicaFile = commonDir </> "gremlin" </> "replica-id"
  hasReplica <- doesFileExist replicaFile
  replica <- if hasReplica
    then Just . Text.strip . Text.pack <$> readFile replicaFile
    else pure Nothing
  pure Repository
    { repositoryRoot = root
    , repositoryGitDir = gitDir
    , repositoryCommonGitDir = commonDir
    , repositoryRuntimeDir = runtime
    , repositoryReplicaId = replica
    }
 where
  resolve root value
    | isAbsolute value = normalise value
    | otherwise = normalise (root </> value)

ensureRuntimeLayout :: Repository -> IO ()
ensureRuntimeLayout Repository {..} = do
  createDirectoryIfMissing True repositoryRuntimeDir
  createDirectoryIfMissing True (repositoryCommonGitDir </> "gremlin")
  let excludePath = repositoryCommonGitDir </> "info" </> "exclude"
  createDirectoryIfMissing True (repositoryCommonGitDir </> "info")
  exists <- doesFileExist excludePath
  old <- if exists then readFile excludePath else pure ""
  unless (any (`elem` [".gremlin/", "/.gremlin/"]) (lines old)) $
    appendFile excludePath (linePrefix old <> ".gremlin/\n")
 where
  linePrefix "" = ""
  linePrefix value = if last value == '\n' then "" else "\n"

ensureReplica :: Repository -> Text -> IO Repository
ensureReplica repo@Repository {repositoryReplicaId = Just _} _ = pure repo
ensureReplica repo@Repository {..} replicaId = do
  ensureRuntimeLayout repo
  let path = repositoryCommonGitDir </> "gremlin" </> "replica-id"
  result <- try (writeFileExclusive path (Text.unpack replicaId <> "\n"))
  case result of
    Right () -> pure repo {repositoryReplicaId = Just replicaId}
    Left (_ :: IOException) -> do
      existing <- Text.strip . Text.pack <$> readFile path
      pure repo {repositoryReplicaId = Just existing}

writeFileExclusive :: FilePath -> String -> IO ()
writeFileExclusive path content = do
  exists <- doesFileExist path
  when exists (ioError (userError "replica file already exists"))
  writeFile path content

gitText :: Repository -> [String] -> IO Text
gitText repo args = rawGit (repositoryRoot repo) args Nothing

gitTextInput :: Repository -> [String] -> BS.ByteString -> IO Text
gitTextInput repo args input = rawGit (repositoryRoot repo) args (Just input)

rawGit :: FilePath -> [String] -> Maybe BS.ByteString -> IO Text
rawGit cwd args input = do
  let config = (proc "git" args)
        { cwd = Just cwd
        , std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  (Just stdinHandle, Just stdoutHandle, Just stderrHandle, processHandle) <- createProcess config
  maybe (pure ()) (BS.hPut stdinHandle) input
  hClose stdinHandle
  output <- BS.hGetContents stdoutHandle
  errors <- BS.hGetContents stderrHandle
  status <- waitForProcess processHandle
  case status of
    ExitSuccess -> pure (Text.decodeUtf8 output)
    ExitFailure _ -> ioError (userError (Text.unpack (Text.strip (Text.decodeUtf8 errors))))

listRefTips :: Repository -> Text -> IO [(Text, Text)]
listRefTips repo prefix = do
  output <- gitText repo
    [ "for-each-ref"
    , "--format=%(refname)%09%(objectname)"
    , Text.unpack prefix
    ]
  pure $ catMaybes (fmap parseLine (Text.lines output))
 where
  parseLine line = case Text.breakOn "\t" line of
    (refName, objectName)
      | not (Text.null refName) && not (Text.null objectName) ->
          Just (refName, Text.drop 1 objectName)
    _ -> Nothing

readEvents :: Repository -> EventNamespace -> IO [(Text, BS.ByteString)]
readEvents repo namespace = do
  output <- gitText repo
    [ "rev-list"
    , "--reverse"
    , "--topo-order"
    , "--glob=refs/gremlin/" <> Text.unpack (namespaceText namespace) <> "/*"
    ]
  forM (filter (not . Text.null) (Text.lines output)) $ \oid -> do
    body <- gitText repo ["show", Text.unpack oid <> ":event.json"]
    pure (oid, Text.encodeUtf8 body)

writeEventCommit :: Repository -> EventNamespace -> BS.ByteString -> IO Text
writeEventCommit Repository {repositoryReplicaId = Nothing} _ _ =
  ioError (userError "Gremlin replica is not initialized")
writeEventCommit repo@Repository {repositoryReplicaId = Just replicaId} namespace body = do
  tips <- fmap snd <$> listRefTips repo ("refs/gremlin/" <> namespaceText namespace <> "/")
  commit <- createDocumentCommit repo tips body
  let refName = "refs/gremlin/" <> namespaceText namespace <> "/" <> replicaId
  current <- lookup refName <$> listRefTips repo refName
  case current of
    Nothing -> do
      _ <- gitText repo ["update-ref", Text.unpack refName, Text.unpack commit]
      pure commit
    Just oldOid -> do
      _ <- gitText repo
        ["update-ref", Text.unpack refName, Text.unpack commit, Text.unpack oldOid]
      pure commit

readRefDocuments :: Repository -> Text -> IO [(Text, Text, BS.ByteString)]
readRefDocuments repo prefix = do
  refs <- listRefTips repo prefix
  forM refs $ \(refName, oid) -> do
    body <- gitText repo ["show", Text.unpack oid <> ":event.json"]
    pure (refName, oid, Text.encodeUtf8 body)

writeRefDocument :: Repository -> Text -> BS.ByteString -> IO Text
writeRefDocument repo refName body = do
  current <- lookup refName <$> listRefTips repo refName
  commit <- createDocumentCommit repo (maybe [] pure current) body
  case current of
    Nothing -> gitText repo ["update-ref", Text.unpack refName, Text.unpack commit] >> pure commit
    Just oldOid -> gitText repo
      ["update-ref", Text.unpack refName, Text.unpack commit, Text.unpack oldOid] >> pure commit

createDocumentCommit :: Repository -> [Text] -> BS.ByteString -> IO Text
createDocumentCommit repo parents body = do
  blob <- Text.strip <$> gitTextInput repo ["hash-object", "-w", "--stdin"] body
  tree <- Text.strip <$> gitTextInput repo ["mktree"]
    (Text.encodeUtf8 ("100644 blob " <> blob <> "\tevent.json\n"))
  let parentArgs = concatMap (\parent -> ["-p", Text.unpack parent]) parents
  Text.strip <$> gitTextInput repo
    (["-c", "user.name=gremlin", "-c", "user.email=gremlin@localhost", "commit-tree", Text.unpack tree]
      <> parentArgs)
    "gremlin event\n"

syncPullRefs :: Repository -> Text -> IO Int
syncPullRefs repo remote = do
  let safeRemote = safeRefPart remote
      destination = "refs/gremlin-remotes/" <> safeRemote <> "/*"
      refspec = "+refs/gremlin/*:" <> destination
  _ <- gitText repo ["fetch", "--no-tags", Text.unpack remote, Text.unpack refspec]
  remoteRefs <- listRefTips repo ("refs/gremlin-remotes/" <> safeRemote <> "/")
  results <- forM remoteRefs $ \(remoteRef, remoteOid) -> do
    let suffix = Text.drop (Text.length ("refs/gremlin-remotes/" <> safeRemote <> "/")) remoteRef
        localRef = "refs/gremlin/" <> suffix
    local <- lookup localRef <$> listRefTips repo localRef
    case local of
      Nothing -> gitText repo ["update-ref", Text.unpack localRef, Text.unpack remoteOid] >> pure True
      Just localOid | localOid == remoteOid -> pure False
      Just localOid -> do
        remoteAhead <- isAncestor repo localOid remoteOid
        localAhead <- isAncestor repo remoteOid localOid
        if remoteAhead
          then gitText repo
            ["update-ref", Text.unpack localRef, Text.unpack remoteOid, Text.unpack localOid] >> pure True
          else if localAhead
            then pure False
            else ioError (userError ("divergent Gremlin replica ref: " <> Text.unpack localRef))
  pure (length (filter id results))

syncPushRefs :: Repository -> Text -> IO Int
syncPushRefs repo remote = do
  refs <- listRefTips repo "refs/gremlin/"
  let publishable = filter (not . ("refs/gremlin/remotes/" `Text.isPrefixOf`) . fst) refs
      specs = fmap (\(refName, _) -> Text.unpack refName <> ":" <> Text.unpack refName) publishable
  unless (null specs) $ do
    _ <- gitText repo (["push", "--atomic", Text.unpack remote] <> specs)
    pure ()
  pure (length publishable)

isAncestor :: Repository -> Text -> Text -> IO Bool
isAncestor repo old new = do
  let config = (proc "git" ["merge-base", "--is-ancestor", Text.unpack old, Text.unpack new])
        { cwd = Just (repositoryRoot repo)
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  (_, Just stdoutHandle, Just stderrHandle, processHandle) <- createProcess config
  _ <- BS.hGetContents stdoutHandle
  _ <- BS.hGetContents stderrHandle
  waitForProcess processHandle >>= \case
    ExitSuccess -> pure True
    ExitFailure 1 -> pure False
    ExitFailure _ -> ioError (userError "git merge-base failed")

safeRefPart :: Text -> Text
safeRefPart = Text.map (\char -> if isAlphaNum char || char `elem` ("._-" :: String) then char else '-')
