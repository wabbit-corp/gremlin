module Gremlin.Anchor
  ( RollbackAnchor (..)
  , GovernancePending (..)
  , tryGremlinOrIO
  , removeIfPresent
  , databasePath
  , cacheLockPath
  , writerLockPath
  , projectionKey
  , withRepositoryLockMode
  , ensureLocalReplica
  , restoreRefs
  , ensureUsableCache
  , withUsableCache
  , rebuildCacheAtomically
  , removeProjection
  , anchorPath
  , anchorPathWithEnv
  , readAnchor
  , readAnchorWithEnv
  , readAnchorAt
  , validateAnchor
  , validateAnchorWithEnv
  , rollbackAnchorRevision
  , rollbackAnchorRevisionWithEnv
  , writeAnchor
  , writeAnchorWithEnv
  , writeAnchorWithReason
  , writeAnchorWithReasonWithEnv
  , replaceAnchor
  , replaceAnchorWithEnv
  , repairRollbackAnchor
  , repairRollbackAnchorWithEnv
  , governanceHeadPath
  , governanceHeadPathWithEnv
  , governancePendingPath
  , writeGovernancePendingAt
  , ensureNoGovernancePending
  , validateGovernanceHead
  , validateGovernanceForWrite
  , validateGovernanceForWriteWithEnv
  , writeGovernanceHeadAt
  , advanceGovernanceHead
  , advanceGovernanceHeadWithEnv
  , repairGovernanceCheckpoint
  , repairGovernanceCheckpointWithEnv
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Handler (..), IOException, bracket, catches, finally, onException, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.IORef (newIORef, readIORef, writeIORef)
import Gremlin.Crypto (sha256)
import Gremlin.Database (Database, DatabaseError (..), withDatabase)
import Gremlin.Event
  ( canonicalJson
  , decodeJsonStrict
  , decodeSignedDocument
  , rejectUnknownFields
  , unverifiedDocumentId
  )
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv)
import Gremlin.Identity (encodeBase64Url)
import Gremlin.Projection (ensureProjection, newEntityId, rebuildProjection)
import Gremlin.Projection.Schema (initializeSchema)
import Gremlin.Repository
  ( EventNamespace (DataEvents)
  , Repository (..)
  , WritableRepository
  , commitDescendsFrom
  , ensureReplica
  , ensureRuntimeLayout
  , gitText
  , listRefTips
  , readEvents
  , readRefDocuments
  , readRefDocumentsAt
  , replaceReplica
  , requireWritableRepository
  , validReplicaId
  )
import Gremlin.Trust
  ( TrustContext
  , deriveDatabaseKey
  , trustContextState
  , trustContextStates
  , trustStateId
  , trustStateRepository
  , trustStateVisibility
  )
import Gremlin.Types (ErrorCode (..), GremlinError (..), VisibilityMode (..), throwGremlinError)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FileLock (SharedExclusive (Exclusive, Shared), tryLockFile, unlockFile, withFileLock)
import System.FilePath ((</>), takeDirectory)

data RollbackAnchor = RollbackAnchor
  { rollbackAnchorTrust :: !Text
  , rollbackAnchorData :: ![Text]
  , rollbackAnchorReason :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data RollbackReachability = RollbackReachability
  { rollbackReachabilityAnchor :: !Text
  , rollbackReachabilityEvents :: ![(Text, Text)]
  }

data GovernancePending = GovernancePending
  { governancePendingBase :: !Text
  , governancePendingClone :: !FilePath
  }
  deriving stock (Eq, Show)

tryGremlinOrIO :: IO a -> IO (Either (Either GremlinError IOException) a)
tryGremlinOrIO action =
  (Right <$> action) `catches`
    [ Handler (\(err :: GremlinError) -> pure (Left (Left err)))
    , Handler (\(err :: IOException) -> pure (Left (Right err)))
    ]

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = doesFileExist path >>= \exists -> when exists (removeFile path)

databasePath :: Repository -> FilePath
databasePath repo = repositoryRuntimeDir repo </> "db.sqlite3"

cacheLockPath :: Repository -> FilePath
cacheLockPath repo = repositoryCommonGitDir repo </> "gremlin" </> "cache.lock"

writerLockPath :: Repository -> FilePath
writerLockPath repo = repositoryCommonGitDir repo </> "gremlin" </> "writer.lock"

projectionKey :: TrustContext -> IO (Maybe BS.ByteString)
projectionKey context = case trustStateVisibility (trustContextState context) of
  Private -> Just <$> deriveDatabaseKey context
  Public -> pure Nothing

withRepositoryLockMode
  :: Int
  -> SharedExclusive
  -> Repository
  -> (Repository -> IO a)
  -> IO a
withRepositoryLockMode timeoutSeconds mode repo action = do
  ensureRuntimeLayout repo
  let path = writerLockPath repo
      attempts = max 1 (timeoutSeconds * 10)
      acquire 0 = throwGremlinError ErrBusy "timed out waiting for Gremlin writer lock"
      acquire remaining = tryLockFile path mode >>= maybe
        (threadDelay 100000 >> acquire (remaining - 1)) pure
  bracket (acquire attempts) unlockFile (const (action repo))

ensureLocalReplica :: Repository -> IO WritableRepository
ensureLocalReplica repo@Repository {repositoryReplicaId = Just replica}
  | validReplicaId replica = requireWritableRepository repo
  | otherwise = newEntityId >>= replaceReplica repo
ensureLocalReplica repo = newEntityId >>= ensureReplica repo

restoreRefs :: Repository -> [(Text, Text)] -> IO ()
restoreRefs repo originals = do
  current <- listRefTips repo "refs/gremlin/"
  let originalMap = Map.fromList originals
  forM_ current $ \(refName, currentOid) -> case Map.lookup refName originalMap of
    Nothing -> void (gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack currentOid])
    Just originalOid -> when (originalOid /= currentOid) $
      void (gitText repo ["update-ref", Text.unpack refName, Text.unpack originalOid, Text.unpack currentOid])
  forM_ originals $ \(refName, originalOid) -> unless (refName `elem` map fst current) $
    void (gitText repo ["update-ref", Text.unpack refName, Text.unpack originalOid])

ensureUsableCache :: Repository -> TrustContext -> IO ()
ensureUsableCache repo context = withUsableCache repo context (const (pure ()))

-- Authenticate and prepare the cache on the same connection used by the
-- command. Only failures before entering the command may rebuild and retry;
-- an action (or close) failure must never replay a mutation.
withUsableCache :: Repository -> TrustContext -> (Database -> IO a) -> IO a
withUsableCache repo context action = do
  ensureRuntimeLayout repo
  exists <- doesFileExist (databasePath repo)
  unless exists (void (rebuildCacheAtomically repo context))
  key <- projectionKey context
  enteredAction <- newIORef False
  let openAndUse = withFileLock (cacheLockPath repo) Shared $ \_ ->
        withDatabase (databasePath repo) key $ \database -> do
          initializeSchema database
          void (ensureProjection repo context database)
          writeIORef enteredAction True
          action database
      attemptOpen =
        (Right <$> openAndUse) `catches`
          [ Handler (\(err :: DatabaseError) -> pure (Left (CacheDatabaseError err)))
          , Handler (\(err :: GremlinError) -> pure (Left (CacheGremlinError err)))
          , Handler (\(err :: IOException) -> pure (Left (CacheIOError err)))
          ]
      rethrow = \case
        CacheDatabaseError err -> throwIO err
        CacheGremlinError err -> throwIO err
        CacheIOError err -> throwIO err
      shouldRebuild = \case
        CacheDatabaseError (DatabaseBusy _) -> False
        CacheDatabaseError _ -> True
        CacheGremlinError GremlinError {gremlinErrorCode = ErrBusy} -> False
        CacheGremlinError GremlinError {gremlinErrorCode = ErrTrust} -> False
        CacheGremlinError _ -> True
        CacheIOError _ -> True
  result <- attemptOpen
  case result of
    Right value -> pure value
    Left failure -> do
      entered <- readIORef enteredAction
      if entered || not (shouldRebuild failure)
        then rethrow failure
        else do
          void (rebuildCacheAtomically repo context)
          openAndUse

data CacheOpenError
  = CacheDatabaseError !DatabaseError
  | CacheGremlinError !GremlinError
  | CacheIOError !IOException

rebuildCacheAtomically :: Repository -> TrustContext -> IO Int
rebuildCacheAtomically repo context = do
  ensureRuntimeLayout repo
  withFileLock (cacheLockPath repo) Exclusive $ \_ -> do
    suffix <- Text.unpack <$> newEntityId
    let target = databasePath repo
        temporary = target <> ".rebuild-" <> suffix
        previous = target <> ".previous-" <> suffix
        cleanup = forM_ [temporary, temporary <> "-wal", temporary <> "-shm"] removeIfPresent
    key <- projectionKey context
    count <- (withDatabase temporary key $ \database -> do
        initializeSchema database
        rebuildProjection repo context database) `onException` cleanup
    targetExists <- doesFileExist target
    (do
      forM_ [target <> "-wal", target <> "-shm"] removeIfPresent
      when targetExists (renameFile target previous)
      renameFile temporary target
      removeIfPresent previous) `onException` do
        removeIfPresent target
        previousExists <- doesFileExist previous
        when previousExists (renameFile previous target)
        cleanup
    cleanup
    pure count

removeProjection :: Repository -> IO ()
removeProjection repo = forM_ [databasePath repo, databasePath repo <> "-wal", databasePath repo <> "-shm"] $ \path ->
  doesFileExist path >>= \exists -> when exists (removeFile path)

-- ---------------------------------------------------------------------------
-- Governance checkpoints
-- ---------------------------------------------------------------------------

governanceHeadPath :: TrustContext -> IO FilePath
governanceHeadPath = governanceHeadPathWithEnv defaultHostEnv

governanceHeadPathWithEnv :: HostEnv -> TrustContext -> IO FilePath
governanceHeadPathWithEnv hostEnv context = do
  home <- hostHomeDir hostEnv
  pure (home </> ".gremlin" </> "repos" </>
    Text.unpack (trustStateRepository (trustContextState context)) </> "governance-head")

governancePendingPath :: FilePath -> FilePath
governancePendingPath path = path <> ".pending"

readGovernancePendingAt :: FilePath -> IO (Maybe GovernancePending)
readGovernancePendingAt headPath = do
  let path = governancePendingPath headPath
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeJsonStrict bytes :: Either String Value)
    either (throwGremlinError ErrTrust . Text.pack) pure (AesonTypes.parseEither
      (withObject "pending governance transition" $ \fields -> do
        rejectUnknownFields "pending governance transition" ["format", "base", "clone"] fields
        format <- fields .: "format"
        unless (format == (1 :: Int)) (fail "unsupported pending-governance format")
        Just <$> (GovernancePending <$> fields .: "base" <*> fields .: "clone")) value)

writeGovernancePendingAt :: FilePath -> Repository -> TrustContext -> IO ()
writeGovernancePendingAt headPath repo context = do
  suffix <- newEntityId
  let path = governancePendingPath headPath
      temporary = path <> "." <> Text.unpack suffix <> ".tmp"
      body = LBS.toStrict (Aeson.encode (object
        [ "format" .= (1 :: Int)
        , "base" .= trustStateId (trustContextState context)
        , "clone" .= repositoryCommonGitDir repo
        ]))
  BS.writeFile temporary body
  renameFile temporary path `finally` removeIfPresent temporary

ensureNoGovernancePending :: FilePath -> IO ()
ensureNoGovernancePending path = readGovernancePendingAt path >>= \case
  Nothing -> pure ()
  Just pending -> throwGremlinError ErrTrust
    ("an interrupted governance transition must be repaired from " <>
      Text.pack (governancePendingClone pending) <> " before changing trust")

readGovernanceHeadAt :: FilePath -> IO (Maybe Text)
readGovernanceHeadAt path = do
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (throwGremlinError ErrTrust . Text.pack . show) (pure . Text.strip) (Text.decodeUtf8' bytes)
    if not (validDocumentId value)
      then throwGremlinError ErrTrust "local governance checkpoint is malformed; run `gremlin doctor --repair`"
      else pure (Just value)
 where
  validDocumentId value = case Text.stripPrefix "sha256:" value of
    Just digest -> Text.length digest == 43 && Text.all (\character ->
      character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] ||
      character `elem` ['0' .. '9'] || character == '-' || character == '_') digest
    Nothing -> False

validateGovernanceHead :: FilePath -> TrustContext -> IO ()
validateGovernanceHead path context = readGovernanceHeadAt path >>= \case
  Nothing -> pure ()
  Just checkpoint -> unless (Map.member checkpoint (trustContextStates context)) $
    throwGremlinError ErrTrust
      "this clone is behind the local governance checkpoint; synchronize it before writing"

validateGovernanceForWrite :: TrustContext -> IO ()
validateGovernanceForWrite = validateGovernanceForWriteWithEnv defaultHostEnv

validateGovernanceForWriteWithEnv :: HostEnv -> TrustContext -> IO ()
validateGovernanceForWriteWithEnv hostEnv context = do
  path <- governanceHeadPathWithEnv hostEnv context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Shared $ \_ -> do
    ensureNoGovernancePending path
    validateGovernanceHead path context

writeGovernanceHeadAt :: FilePath -> TrustContext -> IO ()
writeGovernanceHeadAt path context = do
  suffix <- newEntityId
  let temporary = path <> "." <> Text.unpack suffix <> ".tmp"
  BS.writeFile temporary (Text.encodeUtf8 (trustStateId (trustContextState context) <> "\n"))
  renameFile temporary path `finally` removeIfPresent temporary

advanceGovernanceHead :: Repository -> TrustContext -> IO ()
advanceGovernanceHead = advanceGovernanceHeadWithEnv defaultHostEnv

advanceGovernanceHeadWithEnv :: HostEnv -> Repository -> TrustContext -> IO ()
advanceGovernanceHeadWithEnv hostEnv _repo context = do
  path <- governanceHeadPathWithEnv hostEnv context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    ensureNoGovernancePending path
    validateGovernanceHead path context
    writeGovernanceHeadAt path context

repairGovernanceCheckpoint :: Repository -> TrustContext -> IO [Text]
repairGovernanceCheckpoint = repairGovernanceCheckpointWithEnv defaultHostEnv

repairGovernanceCheckpointWithEnv :: HostEnv -> Repository -> TrustContext -> IO [Text]
repairGovernanceCheckpointWithEnv hostEnv repo context = do
  path <- governanceHeadPathWithEnv hostEnv context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    pendingResult <- tryGremlinOrIO (readGovernancePendingAt path)
    pendingRepairs <- case pendingResult of
      Right Nothing -> pure []
      Right (Just pending) -> do
        unless (governancePendingClone pending == repositoryCommonGitDir repo) $
          throwGremlinError ErrTrust ("an interrupted governance transition belongs to " <>
            Text.pack (governancePendingClone pending) <> "; run `gremlin doctor --repair` in that clone")
        unless (Map.member (governancePendingBase pending) (trustContextStates context)) $
          throwGremlinError ErrTrust "the interrupted governance transition has an unknown base state"
        removeIfPresent (governancePendingPath path)
        pure ["governance-transition-recovered"]
      Left _ -> do
        quarantineLocalFile (governancePendingPath path)
        pure ["governance-transition-quarantined"]
    result <- tryGremlinOrIO (readGovernanceHeadAt path)
    checkpointRepairs <- case result of
      Right Nothing -> writeGovernanceHeadAt path context >> pure ["governance-checkpoint-created"]
      Right (Just checkpoint) -> do
        unless (Map.member checkpoint (trustContextStates context)) $
          throwGremlinError ErrTrust
            "this clone is behind the local governance checkpoint; synchronize before repairing it"
        if checkpoint == trustStateId (trustContextState context)
          then pure []
          else writeGovernanceHeadAt path context >> pure ["governance-checkpoint-advanced"]
      Left _ -> do
        quarantineLocalFile path
        writeGovernanceHeadAt path context
        pure ["governance-checkpoint-quarantined"]
    pure (pendingRepairs <> checkpointRepairs)

-- ---------------------------------------------------------------------------
-- Clone-local rollback anchor
-- ---------------------------------------------------------------------------

anchorPath :: Repository -> TrustContext -> IO FilePath
anchorPath = anchorPathWithEnv defaultHostEnv

anchorPathWithEnv :: HostEnv -> Repository -> TrustContext -> IO FilePath
anchorPathWithEnv hostEnv repo context = do
  home <- hostHomeDir hostEnv
  cloneId <- encodeBase64Url <$> sha256 (Text.encodeUtf8 (Text.pack (repositoryCommonGitDir repo)))
  pure (home </> ".gremlin" </> "repos" </>
    Text.unpack (trustStateRepository (trustContextState context)) </> "clones" </>
    Text.unpack cloneId </> "anchor.json")

readAnchor :: Repository -> TrustContext -> IO (Maybe RollbackAnchor)
readAnchor = readAnchorWithEnv defaultHostEnv

readAnchorWithEnv :: HostEnv -> Repository -> TrustContext -> IO (Maybe RollbackAnchor)
readAnchorWithEnv hostEnv repo context = do
  path <- anchorPathWithEnv hostEnv repo context
  readAnchorAt context path

readAnchorAt :: TrustContext -> FilePath -> IO (Maybe RollbackAnchor)
readAnchorAt context path = do
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeJsonStrict bytes :: Either String Value)
    either (throwGremlinError ErrTrust . Text.pack) pure (AesonTypes.parseEither
      (withObject "rollback anchor" $ \fields -> do
        rejectUnknownFields "rollback anchor" ["format", "repository", "trust", "data_frontier", "reason"] fields
        format <- fields .: "format"
        unless (format == (2 :: Int)) (fail "unsupported rollback-anchor format")
        repository <- fields .: "repository"
        unless (repository == trustStateRepository (trustContextState context))
          (fail "rollback anchor belongs to another repository")
        Just <$> (RollbackAnchor <$> fields .: "trust" <*> fields .: "data_frontier" <*> fields .:? "reason")) value)

validateAnchor :: Repository -> TrustContext -> IO ()
validateAnchor = validateAnchorWithEnv defaultHostEnv

validateAnchorWithEnv :: HostEnv -> Repository -> TrustContext -> IO ()
validateAnchorWithEnv hostEnv repo context = readAnchorWithEnv hostEnv repo context >>= \case
  Nothing -> pure ()
  Just anchored -> validateAnchorValue hostEnv repo context anchored

rollbackAnchorRevision :: Repository -> TrustContext -> IO Text
rollbackAnchorRevision = rollbackAnchorRevisionWithEnv defaultHostEnv

rollbackAnchorRevisionWithEnv :: HostEnv -> Repository -> TrustContext -> IO Text
rollbackAnchorRevisionWithEnv hostEnv repo context = readAnchorWithEnv hostEnv repo context >>= \case
  Nothing -> pure "missing"
  Just anchored -> rollbackAnchorDigest context anchored

rollbackAnchorDigest :: TrustContext -> RollbackAnchor -> IO Text
rollbackAnchorDigest context anchored = encodeBase64Url <$> sha256 (canonicalJson (object
    [ "repository" .= trustStateRepository (trustContextState context)
    , "trust" .= rollbackAnchorTrust anchored
    , "data_frontier" .= rollbackAnchorData anchored
    , "reason" .= rollbackAnchorReason anchored
    ]))

validateAnchorValue :: HostEnv -> Repository -> TrustContext -> RollbackAnchor -> IO ()
validateAnchorValue hostEnv repo context anchored = do
  unless (Map.member (rollbackAnchorTrust anchored) (trustContextStates context)) $
    throwGremlinError ErrTrust
      "trust history is older than the local rollback anchor; inspect with `gremlin admin anchor show` and explicitly accept only if expected"
  cached <- validateReachabilityCache hostEnv repo context anchored
  unless cached (validateAnchorByHistory hostEnv repo context anchored)

writeAnchor :: Repository -> TrustContext -> IO ()
writeAnchor = writeAnchorWithEnv defaultHostEnv

writeAnchorWithEnv :: HostEnv -> Repository -> TrustContext -> IO ()
writeAnchorWithEnv hostEnv repo context = writeAnchorWithReasonWithEnv hostEnv repo context Nothing

writeAnchorWithReason :: Repository -> TrustContext -> Maybe Text -> IO ()
writeAnchorWithReason = writeAnchorWithReasonWithEnv defaultHostEnv

writeAnchorWithReasonWithEnv :: HostEnv -> Repository -> TrustContext -> Maybe Text -> IO ()
writeAnchorWithReasonWithEnv hostEnv repo context reason = do
  path <- anchorPathWithEnv hostEnv repo context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    current <- readAnchorAt context path
    forM_ current (validateAnchorValue hostEnv repo context)
    writeAnchorAt repo context path reason

replaceAnchor :: Repository -> TrustContext -> Maybe RollbackAnchor -> Maybe Text -> IO ()
replaceAnchor = replaceAnchorWithEnv defaultHostEnv

replaceAnchorWithEnv :: HostEnv -> Repository -> TrustContext -> Maybe RollbackAnchor -> Maybe Text -> IO ()
replaceAnchorWithEnv hostEnv repo context expected reason = do
  path <- anchorPathWithEnv hostEnv repo context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    current <- readAnchorAt context path
    unless (current == expected) $
      throwGremlinError ErrConflict "rollback anchor changed; inspect `gremlin admin anchor show` and retry"
    writeAnchorAt repo context path reason

repairRollbackAnchor :: Repository -> TrustContext -> IO [Text]
repairRollbackAnchor = repairRollbackAnchorWithEnv defaultHostEnv

repairRollbackAnchorWithEnv :: HostEnv -> Repository -> TrustContext -> IO [Text]
repairRollbackAnchorWithEnv hostEnv repo context = do
  path <- anchorPathWithEnv hostEnv repo context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    result <- tryGremlinOrIO (readAnchorAt context path)
    case result of
      Right Nothing -> writeAnchorAt repo context path (Just "recovered missing local checkpoint") >>
        pure ["rollback-anchor-created"]
      Right (Just anchor) -> validateAnchorValue hostEnv repo context anchor >> pure []
      Left _ -> do
        quarantineLocalFile path
        writeAnchorAt repo context path (Just "explicitly recovered corrupt local checkpoint")
        pure ["rollback-anchor-quarantined"]

writeAnchorAt :: Repository -> TrustContext -> FilePath -> Maybe Text -> IO ()
writeAnchorAt repo context path reason = do
  suffix <- newEntityId
  frontier <- currentDataFrontier repo
  let temporary = path <> "." <> Text.unpack suffix <> ".tmp"
      state = trustContextState context
      body = LBS.toStrict (Aeson.encode (object
        ["format" .= (2 :: Int), "repository" .= trustStateRepository state,
         "trust" .= trustStateId state, "data_frontier" .= map fst frontier, "reason" .= reason]))
  BS.writeFile temporary body
  let anchored = RollbackAnchor (trustStateId state) (map fst frontier) reason
  digest <- rollbackAnchorDigest context anchored
  writeReachabilityCache path (RollbackReachability digest frontier)
  renameFile temporary path `finally` removeIfPresent temporary

currentDataFrontier :: Repository -> IO [(Text, Text)]
currentDataFrontier repo = do
  documents <- readRefDocuments repo "refs/gremlin/data/"
  traverse location documents
 where
  location (_refName, objectId, value) = (, objectId) <$> documentId value
  documentId bytes = either (throwGremlinError ErrTrust . Text.pack) unverifiedDocumentId (decodeSignedDocument bytes)

currentDataEvents :: Repository -> IO [(Text, Text)]
currentDataEvents repo = readEvents repo DataEvents >>= traverse location
 where
  location (objectId, bytes) = (, objectId) <$> documentId bytes
  documentId bytes = either (throwGremlinError ErrTrust . Text.pack) unverifiedDocumentId (decodeSignedDocument bytes)

validateReachabilityCache :: HostEnv -> Repository -> TrustContext -> RollbackAnchor -> IO Bool
validateReachabilityCache hostEnv repo context anchored = do
  path <- anchorPathWithEnv hostEnv repo context
  expected <- rollbackAnchorDigest context anchored
  readReachabilityCache path >>= \case
    Just cache
      | rollbackReachabilityAnchor cache == expected
      , map fst (rollbackReachabilityEvents cache) == rollbackAnchorData anchored -> do
          checked <- tryGremlinOrIO (verifyReachabilityCache repo cache)
          pure (either (const False) id checked)
    _ -> pure False

verifyReachabilityCache :: Repository -> RollbackReachability -> IO Bool
verifyReachabilityCache repo cache = do
  let locations = rollbackReachabilityEvents cache
  stored <- readRefDocumentsAt repo [(eventId, objectId) | (eventId, objectId) <- locations]
  identifiers <- traverse (\(eventId, _objectId, bytes) -> do
    document <- either (throwGremlinError ErrTrust . Text.pack) pure (decodeSignedDocument bytes)
    actual <- unverifiedDocumentId document
    pure (eventId == actual)) stored
  if not (and identifiers) then pure False else do
    currentTips <- map snd <$> listRefTips repo "refs/gremlin/data/"
    and <$> traverse (\(_eventId, anchoredObject) ->
      anyMIO (commitDescendsFrom repo anchoredObject) currentTips) locations

validateAnchorByHistory :: HostEnv -> Repository -> TrustContext -> RollbackAnchor -> IO ()
validateAnchorByHistory hostEnv repo context anchored = do
  reachable <- currentDataEvents repo
  let byIdentifier = Map.fromList reachable
      locations = traverse (\eventId -> (eventId,) <$> Map.lookup eventId byIdentifier)
        (rollbackAnchorData anchored)
  case locations of
    Nothing -> rollbackFailure
    Just found -> do
      path <- anchorPathWithEnv hostEnv repo context
      digest <- rollbackAnchorDigest context anchored
      writeReachabilityCache path (RollbackReachability digest found)

rollbackFailure :: IO a
rollbackFailure = throwGremlinError ErrTrust
  "data history is older than the local rollback anchor; inspect with `gremlin admin anchor show` and explicitly accept only if expected"

readReachabilityCache :: FilePath -> IO (Maybe RollbackReachability)
readReachabilityCache anchor = do
  let path = anchor <> ".reachability.json"
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
    pure $ case bytesResult of
      Left _ -> Nothing
      Right bytes ->
        let parsed = do
              value <- decodeJsonStrict bytes :: Either String Value
              AesonTypes.parseEither
                (withObject "rollback reachability cache" $ \fields -> do
                  rejectUnknownFields "rollback reachability cache" ["format", "anchor", "events"] fields
                  format <- fields .: "format"
                  unless (format == (1 :: Int)) (fail "unsupported rollback reachability cache")
                  RollbackReachability <$> fields .: "anchor" <*> fields .: "events")
                value
        in either (const Nothing) Just parsed

writeReachabilityCache :: FilePath -> RollbackReachability -> IO ()
writeReachabilityCache anchor cache = do
  suffix <- newEntityId
  let path = anchor <> ".reachability.json"
      temporary = path <> "." <> Text.unpack suffix <> ".tmp"
      body = LBS.toStrict (Aeson.encode (object
        [ "format" .= (1 :: Int)
        , "anchor" .= rollbackReachabilityAnchor cache
        , "events" .= rollbackReachabilityEvents cache
        ]))
  BS.writeFile temporary body
  renameFile temporary path `finally` removeIfPresent temporary

quarantineLocalFile :: FilePath -> IO ()
quarantineLocalFile path = do
  exists <- doesFileExist path
  when exists $ do
    suffix <- Text.unpack <$> newEntityId
    renameFile path (path <> ".corrupt-" <> suffix)

anyMIO :: (a -> IO Bool) -> [a] -> IO Bool
anyMIO _ [] = pure False
anyMIO predicate (value : rest) = predicate value >>= \case
  True -> pure True
  False -> anyMIO predicate rest
