{-# LANGUAGE CPP #-}

module Gremlin.Repository
  ( Repository (..)
  , ReplicaId
  , mkReplicaId
  , replicaIdText
  , WritableRepository
  , writableRepository
  , writableReplicaId
  , asWritableRepository
  , requireWritableRepository
  , EventNamespace (..)
  , RefMergeOrder (..)
  , discoverRepository
  , ensureRuntimeLayout
  , ensureReplica
  , replaceReplica
  , validReplicaId
  , isInternalEventCommit
  , gitBytes
  , gitText
  , gitTextInput
  , listRefTips
  , readEvents
  , readEventsBetween
  , writeEventCommit
  , readRefDocuments
  , readRefDocumentsAt
  , writeRefDocument
  , writeParentlessRefDocument
  , commitDescendsFrom
  , syncPullRefs
  , syncPullRefsWith
  , syncPushRefs
  , updateRefsAtomically
  ) where

import Control.Exception (Handler (..), IOException, catches, finally)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, unless, void, when)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isHexDigit)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import Gremlin.Types (ErrorCode (..), GremlinError, throwGremlinError)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , removeFile
  , renameFile
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory)
import System.IO (hClose)
#ifndef mingw32_HOST_OS
import Control.Exception (bracketOnError)
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (WriteOnly)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  )
import System.IO (hPutStr)
#endif
import System.Process
  ( CreateProcess (..)
  , StdStream (CreatePipe)
  , createProcess
  , proc
  , readProcessWithExitCode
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

newtype ReplicaId = ReplicaId { replicaIdText :: Text }
  deriving stock (Eq, Ord, Show)

mkReplicaId :: Text -> Either Text ReplicaId
mkReplicaId value
  | validReplicaId value = Right (ReplicaId value)
  | otherwise = Left "invalid Gremlin replica ID"

-- | Phase-indexed witness proving that a 'Repository' has a validated local
-- 'ReplicaId' and may append signed commits to @refs/gremlin/{data,trust}/@.
data WritableRepository = WritableRepository
  { writableRepository :: !Repository
  , writableReplicaId :: !ReplicaId
  }
  deriving stock (Eq, Show)

asWritableRepository :: Repository -> ReplicaId -> WritableRepository
asWritableRepository repo rid =
  WritableRepository (repo { repositoryReplicaId = Just (replicaIdText rid) }) rid

requireWritableRepository :: Repository -> IO WritableRepository
requireWritableRepository repo = case repositoryReplicaId repo of
  Nothing -> throwGremlinError ErrNotInitialized "Gremlin replica is not initialized"
  Just raw -> case mkReplicaId raw of
    Left _ -> throwGremlinError ErrValidation "invalid Gremlin replica ID; run `gremlin doctor --repair`"
    Right rid -> pure (WritableRepository repo rid)

data EventNamespace = DataEvents | TrustEvents
  deriving stock (Eq, Show)

data RefMergeOrder
  = KeepLocal
  | TakeRemote
  | DivergentRef
  deriving stock (Eq, Show)

internalCommitEmail, internalCommitSubject :: Text
internalCommitEmail = "gremlin@localhost"
internalCommitSubject = "gremlin event"

isInternalEventCommit :: Text -> Text -> Bool
isInternalEventCommit email subject =
  email == internalCommitEmail && subject == internalCommitSubject

namespaceText :: EventNamespace -> Text
namespaceText DataEvents = "data"
namespaceText TrustEvents = "trust"

discoverRepository :: Maybe FilePath -> IO Repository
discoverRepository requested = do
  resolved <- maybe (canonicalizePath ".") canonicalizePath requested
  isDirectory <- doesDirectoryExist resolved
  let start = if isDirectory then resolved else takeDirectory resolved
  rootResult <- (Right <$> rawGit start ["rev-parse", "--show-toplevel"] Nothing) `catches`
    [ Handler (\(_ :: GremlinError) -> pure (Left ()))
    , Handler (\(_ :: IOException) -> pure (Left ()))
    ]
  rootText <- case rootResult of
    Right value -> pure value
    Left () ->
      throwGremlinError ErrNotRepository
        "not a Git repository; run Gremlin inside one, pass --repo PATH, or set GREMLIN_REPO"
  root <- canonicalizePath (normalise (Text.unpack (Text.strip rootText)))
  gitDirText <- rawGit root ["rev-parse", "--absolute-git-dir"] Nothing
  commonText <- rawGit root ["rev-parse", "--git-common-dir"] Nothing
  gitDir <- canonicalizePath (resolve root (Text.unpack (Text.strip gitDirText)))
  commonDir <- canonicalizePath (resolve root (Text.unpack (Text.strip commonText)))
  let runtime = root </> ".gremlin"
      replicaFile = commonDir </> "gremlin" </> "replica-id"
  hasReplica <- doesFileExist replicaFile
  replica <- if hasReplica
    then Just . Text.strip <$> TextIO.readFile replicaFile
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
  old <- if exists then TextIO.readFile excludePath else pure ""
  unless (any ((`elem` [".gremlin/", "/.gremlin/"]) . Text.stripEnd) (Text.lines old)) $
    TextIO.appendFile excludePath (linePrefix old <> ".gremlin/\n")
 where
  linePrefix "" = ""
  linePrefix value = if Text.last value == '\n' then "" else "\n"

ensureReplica :: Repository -> Text -> IO WritableRepository
ensureReplica repo@Repository {repositoryReplicaId = Just existing} _ =
  case mkReplicaId existing of
    Right rid -> pure (WritableRepository repo rid)
    Left _ -> throwGremlinError ErrValidation "invalid Gremlin replica ID; run `gremlin doctor --repair`"
ensureReplica repo@Repository {..} replicaId = do
  rid <- either (throwGremlinError ErrValidation) pure (mkReplicaId replicaId)
  ensureRuntimeLayout repo
  let path = repositoryCommonGitDir </> "gremlin" </> "replica-id"
  result <- (Right <$> writeFileExclusive path (Text.unpack replicaId <> "\n")) `catches`
    [ Handler (\(_ :: GremlinError) -> pure (Left ()))
    , Handler (\(_ :: IOException) -> pure (Left ()))
    ]
  case result of
    Right () -> pure (asWritableRepository repo rid)
    Left () -> do
      existing <- Text.strip <$> TextIO.readFile path
      existingRid <- either (const (throwGremlinError ErrValidation "invalid Gremlin replica ID; run `gremlin doctor --repair`"))
        pure (mkReplicaId existing)
      pure (asWritableRepository repo existingRid)

replaceReplica :: Repository -> Text -> IO WritableRepository
replaceReplica repo@Repository {..} replicaId = do
  rid <- either (throwGremlinError ErrValidation) pure (mkReplicaId replicaId)
  ensureRuntimeLayout repo
  let path = repositoryCommonGitDir </> "gremlin" </> "replica-id"
      temporary = path <> "." <> Text.unpack replicaId <> ".tmp"
  writeFile temporary (Text.unpack replicaId <> "\n")
  renameFile temporary path `finally` do
    exists <- doesFileExist temporary
    when exists (removeFile temporary)
  pure (asWritableRepository repo rid)

validReplicaId :: Text -> Bool
validReplicaId value = not (Text.null value) && Text.length value <= 64 && Text.all safe value
 where
  safe character = isAsciiLower character || isAsciiUpper character || isDigit character ||
    character == '-' || character == '_'

writeFileExclusive :: FilePath -> String -> IO ()
#ifdef mingw32_HOST_OS
writeFileExclusive path content = do
  exists <- doesFileExist path
  when exists (throwGremlinError ErrConflict "replica file already exists")
  writeFile path content
#else
writeFileExclusive path content =
  bracketOnError
    (openFd path WriteOnly defaultFileFlags {creat = Just 0o644, exclusive = True})
    closeFd
    (\fd -> do
      handle <- fdToHandle fd
      hPutStr handle content `finally` hClose handle)
#endif

gitBytes :: Repository -> [String] -> IO BS.ByteString
gitBytes repo args = rawGitBytes (repositoryRoot repo) args Nothing

gitText :: Repository -> [String] -> IO Text
gitText repo args = rawGit (repositoryRoot repo) args Nothing

gitTextInput :: Repository -> [String] -> BS.ByteString -> IO Text
gitTextInput repo args input = rawGit (repositoryRoot repo) args (Just input)

rawGit :: FilePath -> [String] -> Maybe BS.ByteString -> IO Text
rawGit cwd args input = Text.replace "\r\n" "\n" . Text.decodeUtf8 <$> rawGitBytes cwd args input

rawGitBytes :: FilePath -> [String] -> Maybe BS.ByteString -> IO BS.ByteString
rawGitBytes cwd args input = do
  let config = (proc "git" args)
        { cwd = Just cwd
        , std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  (Just stdinHandle, Just stdoutHandle, Just stderrHandle, processHandle) <- createProcess config
  outputResult <- newEmptyMVar
  errorResult <- newEmptyMVar
  _ <- forkIO (BS.hGetContents stdoutHandle >>= putMVar outputResult)
  _ <- forkIO (BS.hGetContents stderrHandle >>= putMVar errorResult)
  -- Batch commands can produce output while still consuming input. Drain both
  -- output pipes first so neither process can fill a pipe and wait forever.
  maybe (pure ()) (BS.hPut stdinHandle) input
  hClose stdinHandle
  output <- takeMVar outputResult
  errors <- takeMVar errorResult
  status <- waitForProcess processHandle
  case status of
    ExitSuccess -> pure output
    ExitFailure _ -> throwGremlinError ErrInternal (Text.strip (Text.decodeUtf8 errors))

listRefTips :: Repository -> Text -> IO [(Text, Text)]
listRefTips repo prefix = do
  output <- gitText repo
    [ "for-each-ref"
    , "--format=%(refname)%09%(objectname)"
    , Text.unpack prefix
    ]
  traverse parseLine (Text.lines output)
 where
  parseLine line = case Text.breakOn "\t" line of
    (refName, rest)
      | not (Text.null refName)
      , Just ('\t', objectName) <- Text.uncons rest
      , validObjectId objectName ->
          pure (refName, objectName)
    _ -> throwGremlinError ErrValidation ("malformed git for-each-ref line: " <> line)

readEvents :: Repository -> EventNamespace -> IO [(Text, BS.ByteString)]
readEvents repo namespace = do
  tips <- listRefTips repo ("refs/gremlin/" <> namespaceText namespace <> "/")
  readEventsBetween repo (map snd tips) []

-- Read the part of an immutable commit graph reachable from the supplied tips
-- but not from the supplied exclusions.  Callers snapshot refs first so a
-- concurrent ref movement cannot change the history being read underneath
-- them.
readEventsBetween :: Repository -> [Text] -> [Text] -> IO [(Text, BS.ByteString)]
readEventsBetween _ [] _ = pure []
readEventsBetween repo included excluded = do
  unless (all validObjectId (included <> excluded)) $
    throwGremlinError ErrValidation "invalid Git object ID in a Gremlin history snapshot"
  let exclusions = if null excluded then [] else "--not" : map Text.unpack excluded
  output <- gitText repo
    (["rev-list", "--reverse", "--topo-order"] <>
      map Text.unpack included <> exclusions <> ["--"])
  let oids = filter (not . Text.null) (Text.lines output)
  bodies <- readObjectBodies repo (map (<> ":event.json") oids)
  pure (zip oids bodies)

writeEventCommit :: WritableRepository -> EventNamespace -> BS.ByteString -> IO Text
writeEventCommit wrepo namespace body = do
  let repo = writableRepository wrepo
      replicaId = replicaIdText (writableReplicaId wrepo)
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
  readRefDocumentsAt repo refs

readRefDocumentsAt :: Repository -> [(Text, Text)] -> IO [(Text, Text, BS.ByteString)]
readRefDocumentsAt repo refs = do
  bodies <- readObjectBodies repo [oid <> ":event.json" | (_, oid) <- refs]
  pure [(refName, oid, body) | ((refName, oid), body) <- zip refs bodies]

commitDescendsFrom :: Repository -> Text -> Text -> IO Bool
commitDescendsFrom repo ancestor descendant = do
  unless (validObjectId ancestor && validObjectId descendant) $
    throwGremlinError ErrValidation "invalid Git object ID in a Gremlin history snapshot"
  if ancestor == descendant
    then pure True
    else do
      (status, _output, errors) <- readProcessWithExitCode "git"
        ["-C", repositoryRoot repo, "merge-base", "--is-ancestor",
         Text.unpack ancestor, Text.unpack descendant] ""
      case status of
        ExitSuccess -> pure True
        ExitFailure 1 -> pure False
        ExitFailure _ -> throwGremlinError ErrInternal (Text.strip (Text.pack errors))

validObjectId :: Text -> Bool
validObjectId value = Text.length value `elem` [40, 64] && Text.all isHexDigit value

readObjectBodies :: Repository -> [Text] -> IO [BS.ByteString]
readObjectBodies _ [] = pure []
readObjectBodies repo objects = do
  output <- rawGitBytes (repositoryRoot repo) ["cat-file", "--batch"]
    (Just (Text.encodeUtf8 (Text.unlines objects)))
  either (throwGremlinError ErrInternal . Text.pack) pure (parseBatchObjects (length objects) output)

parseBatchObjects :: Int -> BS.ByteString -> Either String [BS.ByteString]
parseBatchObjects expected = go expected []
 where
  go 0 bodies remaining
    | BS.null remaining = Right (reverse bodies)
    | otherwise = Left "git cat-file returned trailing data"
  go count bodies remaining = do
    let (header, afterHeaderMarker) = BS8.break (== '\n') remaining
    whenEither (BS.null afterHeaderMarker) "git cat-file returned an incomplete header"
    size <- case BS8.words header of
      [_objectId, "blob", sizeText] -> case BS8.readInt sizeText of
        Just (value, suffix) | value >= 0 && BS.null suffix -> Right value
        _ -> Left "git cat-file returned an invalid object size"
      _ -> Left ("git cat-file could not read an event object: " <> BS8.unpack header)
    let afterHeader = BS.drop 1 afterHeaderMarker
    whenEither (BS.length afterHeader < size + 1) "git cat-file returned a truncated object"
    let (body, afterBody) = BS.splitAt size afterHeader
    whenEither (BS.take 1 afterBody /= "\n") "git cat-file omitted an object separator"
    go (count - 1) (body : bodies) (BS.drop 1 afterBody)
  whenEither condition message = if condition then Left message else Right ()

writeRefDocument :: Repository -> Text -> BS.ByteString -> IO Text
writeRefDocument repo refName body = do
  current <- lookup refName <$> listRefTips repo refName
  commit <- createDocumentCommit repo (maybe [] pure current) body
  case current of
    Nothing -> gitText repo ["update-ref", Text.unpack refName, Text.unpack commit] >> pure commit
    Just oldOid -> gitText repo
      ["update-ref", Text.unpack refName, Text.unpack commit, Text.unpack oldOid] >> pure commit

-- | Write a single parentless snapshot commit and CAS-advance the ref to it.
-- Used for ephemeral advisory leases so repeated renewals do not accumulate
-- permanent commit chains in Git object storage.
writeParentlessRefDocument :: Repository -> Text -> BS.ByteString -> IO Text
writeParentlessRefDocument repo refName body = do
  current <- lookup refName <$> listRefTips repo refName
  commit <- createDocumentCommit repo [] body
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
    ([ "-c", "user.name=gremlin"
     , "-c", "user.email=" <> Text.unpack internalCommitEmail
     , "commit-tree", Text.unpack tree
     ] <> parentArgs)
    (Text.encodeUtf8 (internalCommitSubject <> "\n"))

syncPullRefs :: Repository -> Text -> IO Int
syncPullRefs = syncPullRefsWith (\_ _ _ -> pure DivergentRef)

syncPullRefsWith
  :: (Text -> BS.ByteString -> BS.ByteString -> IO RefMergeOrder)
  -> Repository
  -> Text
  -> IO Int
syncPullRefsWith resolveSnapshot repo remote = do
  let incomingPrefix = "refs/gremlin-incoming/"
      destination = incomingPrefix <> "*"
      refspec = "+refs/gremlin/*:" <> destination
      cleanup = listRefTips repo incomingPrefix >>= mapM_ (\(refName, oid) ->
        void (gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack oid]))
  (do
    cleanup
    _ <- gitText repo ["fetch", "--no-tags", "--prune", Text.unpack remote, Text.unpack refspec]
    remoteRefs <- listRefTips repo incomingPrefix
    results <- forM remoteRefs $ \(remoteRef, remoteOid) -> do
      let suffix = Text.drop (Text.length incomingPrefix) remoteRef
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
              else if "refs/gremlin/leases/" `Text.isPrefixOf` localRef
                then do
                  bodies <- readObjectBodies repo [localOid <> ":event.json", remoteOid <> ":event.json"]
                  case bodies of
                    [localBytes, remoteBytes] -> do
                      order <- resolveSnapshot localRef localBytes remoteBytes
                      case order of
                        TakeRemote -> gitText repo
                          ["update-ref", Text.unpack localRef, Text.unpack remoteOid, Text.unpack localOid] >> pure True
                        KeepLocal -> pure False
                        DivergentRef -> throwGremlinError ErrConflict ("divergent Gremlin lease ref: " <> localRef)
                    _ -> throwGremlinError ErrInternal ("failed to read lease snapshot objects for " <> localRef)
                else throwGremlinError ErrConflict ("divergent Gremlin replica ref: " <> localRef)
    pure (length (filter id results))) `finally` cleanup

syncPushRefs :: Repository -> Text -> IO Int
syncPushRefs repo remote = do
  refs <- listRefTips repo "refs/gremlin/"
  let publishable = filter (isPublishableGremlinRef . fst) refs
      toRefspec (refName, _)
        | "refs/gremlin/leases/" `Text.isPrefixOf` refName =
            "+" <> Text.unpack refName <> ":" <> Text.unpack refName
        | otherwise =
            Text.unpack refName <> ":" <> Text.unpack refName
      specs = fmap toRefspec publishable
  unless (null specs) $ do
    _ <- gitText repo (["push", "--atomic", Text.unpack remote] <> specs)
    pure ()
  pure (length publishable)
 where
  isPublishableGremlinRef refName =
    any (`Text.isPrefixOf` refName)
      [ "refs/gremlin/trust/"
      , "refs/gremlin/data/"
      , "refs/gremlin/leases/"
      ]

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
    ExitFailure _ -> throwGremlinError ErrInternal "git merge-base failed"

updateRefsAtomically :: Repository -> [(Text, Text)] -> [(Text, Text)] -> IO Int
updateRefsAtomically repo originals desired = do
  let originalMap = Map.fromList originals
      desiredMap = Map.fromList desired
      changes =
        [ (refName, oid, Map.lookup refName originalMap)
        | (refName, oid) <- desired
        , Map.lookup refName originalMap /= Just oid
        ]
      deletions =
        [ (refName, oid)
        | (refName, oid) <- originals
        , Map.notMember refName desiredMap
        ]
      command (refName, oid, Nothing) = "create " <> refName <> " " <> oid
      command (refName, oid, Just oldOid) =
        "update " <> refName <> " " <> oid <> " " <> oldOid
      deleteCommand (refName, oldOid) = "delete " <> refName <> " " <> oldOid
      commands = map command changes <> map deleteCommand deletions
  unless (null commands) $ void (gitTextInput repo ["update-ref", "--stdin"]
    (Text.encodeUtf8 (Text.unlines (["start"] <> commands <> ["prepare", "commit"]))))
  pure (length commands)
