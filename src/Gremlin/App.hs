module Gremlin.App
  ( runGremlin
  ) where

import Control.Concurrent (threadDelay)
import Control.Applicative ((<|>))
import Control.Exception (Exception, IOException, bracket, catch, finally, onException, throwIO, try)
import Control.Monad (filterM, forM_, unless, void, when)
import Data.Aeson (FromJSON (..), Value, object, withObject, (.:), (.:?), (.!=), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as AesonKeyMap
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, diffUTCTime, formatTime,
  getCurrentTime, parseTimeM)
import Gremlin.Config
import Gremlin.Crypto
  ( AssociatedData (..)
  , aeadDecrypt
  , aeadEncrypt
  , aeadNonceBytes
  , generateAeadNonce
  , mkAeadNonce
  , sha256
  )
import Gremlin.CLI (gremlinCommand)
import Gremlin.CLI.Types
import Gremlin.Database
import Gremlin.Event (canonicalJson, decodeJsonStrict, decodeSignedDocument, signedDocumentId)
import Gremlin.Health
import Gremlin.Identity
import Gremlin.Lease
import Gremlin.Projection
import Gremlin.Projection.Schema (initializeSchema)
import Gremlin.Repository
import Gremlin.TagExpression (combinedTagExpression)
import Gremlin.Trust
import Gremlin.TUI (TuiBackend (..), initialQuery, readTuiIssues, readTuiDetail, requireTerminal, runTui)
import Gremlin.Types
import Gremlin.Web (removeGremlinRepository, repairGremlinDaemonState, serveGremlin,
  stopGremlinDaemon, unregisterGremlinRepositoryIfRunning)
import System.Directory
  ( createDirectoryIfMissing
  , canonicalizePath
  , createDirectory
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , getModificationTime
  , getTemporaryDirectory
  , listDirectory
  , pathIsSymbolicLink
  , removePathForcibly
  , removeFile
  , renameFile
  )
import System.FileLock (SharedExclusive (Exclusive, Shared), tryLockFile, unlockFile, withFileLock)
import System.FilePath ((</>), isAbsolute, makeRelative, normalise, takeDirectory)
import qualified System.FilePath.Posix as PosixPath
import qualified System.FilePath.Windows as WindowsPath
import System.IO (hIsTerminalDevice, stderr, stdin)
import System.IO.Error (ioeGetErrorString)
import System.Process (callProcess)
import Text.Read (readMaybe)
import Wabbit.CLI
  ( CommandAliasSchema (..)
  , CommandSchema (..)
  , CompletionArtifact (..)
  , CompletionRenderMode (StaticCompletions)
  , CompletionShell (..)
  , commandSchema
  , completionArtifact
  , renderHelpAt
  )

data AppEnv = AppEnv
  { envOptions :: !GlobalOptions
  , envFormat :: !(IORef MessageFormat)
  }

data BatchSpec = BatchSpec ![BatchIssue] ![BatchRelation]
data BatchIssue = BatchIssue !Text !Text !Text !(Maybe Text) ![Text]
data BatchRelation = BatchRelation !Text !Text !Text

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

data DeinitMarker = DeinitMarker
  { deinitRepositoryId :: !Text
  , deinitRepositoryRoot :: !FilePath
  , deinitCommonGitDir :: !FilePath
  }
  deriving stock (Eq, Show)

data DeinitPlan = DeinitPlan
  { deinitPlanRefs :: ![(Text, Text)]
  , deinitPlanRefLogs :: ![FilePath]
  , deinitPlanWorktreeCaches :: ![FilePath]
  , deinitPlanCommonState :: !FilePath
  , deinitPlanUserState :: !FilePath
  , deinitPlanExclude :: !FilePath
  }

data DoctorFailure = DoctorFailure
  deriving stock (Show)

instance Exception DoctorFailure

data HealthCheckFailure = HealthCheckFailure
  deriving stock (Show)

instance Exception HealthCheckFailure

data HealthRefused = HealthRefused ![HealthFinding]
  deriving stock (Show)

instance Exception HealthRefused

instance FromJSON BatchSpec where
  parseJSON = withObject "Gremlin issue batch" $ \value -> do
    rejectUnknownFields "batch" ["version", "issues", "relations"] value
    version <- value .: "version"
    unless (version == (1 :: Int)) (fail "batch version must be 1")
    BatchSpec <$> value .: "issues" <*> value .:? "relations" .!= []

instance FromJSON BatchIssue where
  parseJSON = withObject "batch issue" $ \value -> do
    rejectUnknownFields "batch issue" ["name", "title", "body", "status", "tags"] value
    BatchIssue <$> value .: "name" <*> value .: "title" <*> value .:? "body" .!= ""
      <*> value .:? "status" <*> value .:? "tags" .!= []

instance FromJSON BatchRelation where
  parseJSON = withObject "batch relation" $ \value -> do
    rejectUnknownFields "batch relation" ["source", "kind", "target"] value
    BatchRelation <$> value .: "source" <*> value .: "kind" <*> value .: "target"

instance FromJSON DeinitMarker where
  parseJSON = withObject "Gremlin deinitialization marker" $ \value -> do
    rejectUnknownFields "deinitialization marker"
      ["format", "repository_id", "repository_root", "common_git_dir"] value
    format <- value .: "format"
    unless (format == (1 :: Int)) (fail "unsupported deinitialization marker format")
    repositoryId <- value .: "repository_id"
    unless (validDeinitRepositoryId repositoryId)
      (fail "deinitialization marker contains an invalid repository ID")
    DeinitMarker repositoryId <$> value .: "repository_root" <*> value .: "common_git_dir"

validDeinitRepositoryId :: Text -> Bool
validDeinitRepositoryId value = Text.length value == 22 && Text.all valid value
 where
  valid character = character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] ||
    character `elem` ['0' .. '9'] || character == '-' || character == '_'

rejectUnknownFields :: String -> [Text] -> Aeson.Object -> AesonTypes.Parser ()
rejectUnknownFields label allowed value = do
  let unknown = filter (`notElem` allowed) (map AesonKey.toText (AesonKeyMap.keys value))
  unless (null unknown) (fail (label <> " contains unknown fields: " <> Text.unpack (Text.intercalate ", " unknown)))

runGremlin :: GremlinRequest -> IO Int
runGremlin (GremlinRequest options command) = do
  formatRef <- newIORef (fromMaybe Human (globalMessageFormat options))
  let env = AppEnv options formatRef
      handle failure = emitError env failure >> pure (exitCodeFor failure)
      handleRefused (HealthRefused findings) = emitHealthRefused env findings >> pure 6
  ((((dispatch env command >> pure 0)
    `catch` \(_ :: DoctorFailure) -> pure 5)
    `catch` \(_ :: HealthCheckFailure) -> pure 1)
    `catch` handleRefused)
    `catch` \(ioFailure :: IOException) ->
      handle (classifyFailure (Text.pack (ioeGetErrorString ioFailure)))
    `catch` \(gremlinFailure :: GremlinError) -> handle gremlinFailure

classifyFailure :: Text -> GremlinError
classifyFailure message = GremlinError code message hint
 where
  lower = Text.toLower message
  has needle = needle `Text.isInfixOf` lower
  compoundIssue = has "body appears to contain multiple issues"
  code
    | any has ["timed out waiting", "database is locked", "database table is locked", "resource busy"] = ErrBusy
    | has "not a git repository" = ErrNotRepository
    | has "not initialized" = ErrNotInitialized
    | any has ["issue is already claimed", "no ready issue is available"] = ErrClaimUnavailable
    | has "claim is contested" = ErrClaimContested
    | any has ["conflict", "divergent", "forked", "cycle"] = ErrConflict
    | any has ["trust", "governance", "administrator", "signature", "decrypt", "epoch", "rollback anchor", "authentication failed"] = ErrTrust
    | compoundIssue = ErrValidation
    | any has ["invalid", "unsafe", "required", "requires", "unknown", "ambiguous", "must", "cannot", "outside", "already exists", "snippets still exist", "disabled"] = ErrValidation
    | otherwise = ErrInternal
  hint
    | compoundIssue = Just "Split independent concerns with `gremlin issue batch`, or use --allow-compound --reason TEXT for one intentionally structured issue."
    | otherwise = case code of
        ErrNotInitialized -> Just "Run `gremlin init` here, or pull an established Gremlin workspace."
        ErrNotRepository -> Just "Run Gremlin inside a Git repository, pass --repo PATH, or set GREMLIN_REPO."
        ErrBusy -> Just "Retry after the current local writer finishes, or increase --lock-timeout."
        ErrClaimUnavailable -> Just "Choose another result from `gremlin issue ready`, or omit ISSUE from `gremlin issue claim` to select available work atomically."
        ErrClaimContested -> Just "Inspect `gremlin status`; only the deterministic winning claimant should continue this issue."
        ErrTrust -> Just "Run `gremlin doctor` and inspect the trust or rollback state before changing it."
        ErrConflict -> Just "Inspect `gremlin doctor` and the affected records before reconciling concurrent work."
        ErrValidation -> Just "Correct the indicated input and retry; no canonical mutation was kept."
        ErrNotFound -> Just "Inspect `gremlin status` or `gremlin grep` to locate the target record."
        ErrFeatureDisabled -> Just "Inspect `gremlin config list` to enable the requested feature."
        ErrInternal -> Just "Run `gremlin doctor`; the canonical refs remain the source of truth."

exitCodeFor :: GremlinError -> Int
exitCodeFor = errorCodeExitCode . gremlinErrorCode

dispatch :: AppEnv -> GremlinCommand -> IO ()
dispatch env command = do
  when (globalHistorical (envOptions env) && commandMutates command) $
    ioError (userError "--historical is read-only and cannot be used with this command")
  dispatchCommand env command

dispatchCommand :: AppEnv -> GremlinCommand -> IO ()
dispatchCommand env = \case
  Init public roles -> runInit env public roles
  Status -> withContext env $ \repo identity context database -> do
    events <- ensureProjection repo context database
    (leases, totalLeaseRefs) <- activeLeasesWithCount repo (trustVerificationView context)
    cfg <- loadRepoConfig database
    let bloat = leaseBloatFinding cfg (HealthGraph Map.empty totalLeaseRefs (length leases))
        warnings = maybe [] pure bloat
    conflictRows <- query database "SELECT COUNT(*) FROM conflicts" []
    let conflicts = case conflictRows of [[SqlInteger count]] -> count; _ -> 0
    emitWithWarnings env (object
      [ "repository" .= repositoryRoot repo
      , "repository_id" .= trustStateRepository (trustContextState context)
      , "identity" .= publicIdentityFingerprint (identityPublic identity)
      , "visibility" .= case trustStateVisibility (trustContextState context) of
          Private -> ("private" :: Text)
          Public -> "public"
      , "epoch" .= trustStateEpoch (trustContextState context)
      , "protocol" .= trustStateProtocol (trustContextState context)
      , "events" .= events
      , "active_claims" .= length leases
      , "lease_refs" .= totalLeaseRefs
      , "conflicts" .= conflicts
      , "claims" .= map (leaseJsonWith leases) leases
      ]) warnings
  Doctor True True -> ioError (userError "doctor --pre-commit and --repair cannot be combined")
  Doctor _ True -> runDoctorRepair env
  Doctor preCommit False -> withContext env $ \repo _ context database -> do
    count <- if preCommit
      then ensureProjection repo context database
      else rebuildProjection repo context database
    (leases, totalLeaseRefs) <- activeLeasesWithCount repo (trustVerificationView context)
    cfg <- loadRepoConfig database
    let bloat = leaseBloatFinding cfg (HealthGraph Map.empty totalLeaseRefs (length leases))
        warnings = maybe [] pure bloat
    conflicts <- query database "SELECT event_id,entity_type,entity_id,operation,detail FROM conflicts ORDER BY event_id" []
    stagedRuntime <- if preCommit
      then filter (not . Text.null) . Text.lines <$>
        gitText repo ["diff", "--cached", "--name-only", "--", ".gremlin"]
      else pure []
    let replicaValid = maybe False validReplicaId (repositoryReplicaId repo)
    emitWithWarnings env (object
      [ "ok" .= (null conflicts && null stagedRuntime && replicaValid)
      , "mode" .= if preCommit then ("pre-commit" :: Text) else "full"
      , "events_verified" .= count
      , "replica_id_valid" .= replicaValid
      , "lease_refs" .= totalLeaseRefs
      , "conflicts" .= rowsJson ["event_id","entity_type","entity_id","operation","detail"] conflicts
      , "staged_runtime_files" .= stagedRuntime
      ]) warnings
    when (not (null conflicts && null stagedRuntime && replicaValid)) (throwIO DoctorFailure)
  Cache CacheRebuild -> withRepositoryLock env $ \repo -> do
    identity <- selectedIdentity (envOptions env)
    context <- loadTrust repo identity
    unless (globalHistorical (envOptions env)) (validateAnchor repo context)
    count <- rebuildCacheAtomically repo context
    emit env (object ["rebuilt" .= True, "events" .= count])
  Config configCommand -> runConfig env configCommand
  Sync syncCommand -> runSync env syncCommand
  Grep terms entityType tagFilterValue archives limit -> withContext env $ \_ _ _context database -> do
    results <- search database terms entityType tagFilterValue Nothing archives limit
    emitRows env ["type", "id", "title", "snippet"] results
  Serve ServeStop port noOpen -> do
    validateServeControlOptions port noOpen
    stopGremlinDaemon
  Serve ServeRemove port noOpen -> do
    validateServeControlOptions port noOpen
    discoverRepository (globalRepo (envOptions env)) >>= removeGremlinRepository
  Serve ServeAdd port noOpen -> do
    repo <- discoverRepository (globalRepo (envOptions env))
    trustRefs <- listRefTips repo "refs/gremlin/trust/"
    when (null trustRefs) $
      ioError (userError "Gremlin is not initialized; run `gremlin init` or `gremlin sync pull`")
    identity <- selectedIdentity (envOptions env)
    context <- loadTrust repo identity
    unless (globalHistorical (envOptions env)) (validateAnchor repo context)
    ensureUsableCache repo context
    serveGremlin repo identity (trustStateRepository (trustContextState context))
      port noOpen validateAnchor rollbackAnchorRevision
      (webMutation (envOptions env))
  Tui searchText tags status archives -> do
    requireTerminal
    repo <- withContext env (\repository _ _ _ -> pure repository)
    let backend = TuiBackend
          { backendIssues = \queryValue -> withContext env (\_ _ _ database -> readTuiIssues database queryValue)
          , backendDetail = \identifier -> withContext env (\_ _ _ database -> readTuiDetail database identifier)
          , backendRevision = listRefTips repo "refs/gremlin/"
          }
    runTui (Text.pack (repositoryRoot repo)) (initialQuery searchText tags status archives) backend
  Issue issueCommand -> runIssue env issueCommand
  Tag tagCommand -> runTag env tagCommand
  Doc docCommand -> runDoc env docCommand
  Review reviewCommand -> runReview env reviewCommand
  Secret secretCommand -> runSecret env secretCommand
  Export format output -> runExport env format output
  Backup backup -> runBackup env backup
  Admin admin -> runAdmin env admin
  Version -> TextIO.putStrLn "gremlin 0.3.1.0"
  Help path -> either (ioError . userError . show) TextIO.putStrLn (renderHelpAt gremlinCommand path)
  Completions shellName -> do
    shell <- case shellName of
      "bash" -> pure Bash
      "fish" -> pure Fish
      "zsh" -> pure Zsh
      _ -> ioError (userError "shell must be bash, fish, or zsh")
    artifact <- either (ioError . userError . show) pure
      (completionArtifact shell StaticCompletions "gremlin" gremlinCommand)
    TextIO.putStr (artifactContent artifact)
  Schema path -> do
    schema <- either (ioError . userError . Text.unpack) pure
      (resolveCommandSchema path (commandSchema gremlinCommand))
    BS.putStr (LBS.toStrict (Aeson.encode schema))
    TextIO.putStrLn ""

commandMutates :: GremlinCommand -> Bool
commandMutates = \case
  Init {} -> True
  Doctor _ repair -> repair
  Cache {} -> True
  Config command -> case command of
    ConfigList -> False
    ConfigGet {} -> False
    _ -> True
  Sync {} -> True
  Issue command -> issueCommandMutates command
  Tag command -> case command of
    TagList {} -> False
    _ -> True
  Doc command -> docCommandMutates command
  Review command -> reviewCommandMutates command
  Secret command -> case command of
    SecretSet {} -> True
    SecretRemove {} -> True
    _ -> False
  Backup (BackupRestore _) -> True
  Admin command -> case command of
    AdminList -> False
    AdminShow {} -> False
    AdminDeinit dryRun _ -> not dryRun
    AdminAnchorShow -> False
    _ -> True
  _ -> False

issueCommandMutates :: IssueCommand -> Bool
issueCommandMutates = \case
  IssueList {} -> False
  IssueReady {} -> False
  IssueShow {} -> False
  IssueLint {} -> False
  IssueHealth {} -> False
  IssueWhy {} -> False
  IssueGrep {} -> False
  IssueArchive _ _ _ _ dryRun -> not dryRun
  _ -> True

docCommandMutates :: DocCommand -> Bool
docCommandMutates = \case
  DocList {} -> False
  DocShow {} -> False
  _ -> True

reviewCommandMutates :: ReviewCommand -> Bool
reviewCommandMutates = \case
  ReviewList {} -> False
  ReviewShow {} -> False
  _ -> True

runInit :: AppEnv -> Bool -> Bool -> IO ()
runInit env public roles = withRepositoryLock env $ \repo0 -> do
  let options = envOptions env
  ensureRuntimeLayout repo0
  existing <- listRefTips repo0 "refs/gremlin/trust/"
  identity <- selectedIdentity options
  if not (null existing) then do
    repo <- ensureLocalReplica repo0
    context <- loadTrust repo identity
    validateAnchor repo context
    ensureUsableCache repo context
    advanceGovernanceHead repo context
    writeAnchor repo context
    emit env (object ["initialized" .= True, "resumed" .= True,
      "repository_id" .= trustStateRepository (trustContextState context),
      "replica_id" .= repositoryReplicaId repo])
  else do
    originalRefs <- listRefTips repo0 "refs/gremlin/"
    let hadReplica = isJust (repositoryReplicaId repo0)
        rollback = do
          restoreRefs repo0 originalRefs
          removeProjection repo0
          unless hadReplica $ removeIfPresent
            (repositoryCommonGitDir repo0 </> "gremlin" </> "replica-id")
    (do
      replica <- newEntityId
      repo <- ensureReplica repo0 replica
      context <- initializeTrust repo identity (if public then Public else Private) roles
      void (rebuildCacheAtomically repo context)
      advanceGovernanceHead repo context
      writeAnchor repo context
      emit env (object
        [ "initialized" .= True
        , "resumed" .= False
        , "repository_id" .= trustStateRepository (trustContextState context)
        , "replica_id" .= replica
        , "visibility" .= if public then ("public" :: Text) else "private"
        ])) `onException` rollback

runDoctorRepair :: AppEnv -> IO ()
runDoctorRepair env = withRepositoryLock env $ \repo0 -> do
  let options = envOptions env
  when (globalHistorical options) $
    ioError (userError "doctor --repair cannot be used with --historical")
  trustRefs <- listRefTips repo0 "refs/gremlin/trust/"
  when (null trustRefs) $
    ioError (userError "Gremlin is not initialized; there is no canonical state to repair from")
  replicaWasValid <- pure (maybe False validReplicaId (repositoryReplicaId repo0))
  repo <- ensureLocalReplica repo0
  staleRefLocks <- cleanupStaleRefLocks repo
  staging <- listRefTips repo "refs/gremlin-staging/"
  forM_ staging $ \(refName, oid) ->
    void (gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack oid])
  cacheDebris <- cleanupCacheDebris repo
  identity <- selectedIdentity options
  context <- loadTrust repo identity
  anchorRepairs <- repairRollbackAnchor repo context
  governanceRepairs <- repairGovernanceCheckpoint repo context
  daemonRepaired <- repairGremlinDaemonState
  count <- rebuildCacheAtomically repo context
  _ <- activeLeases repo (trustVerificationView context)
  key <- projectionKey context
  conflicts <- withFileLock (cacheLockPath repo) Shared $ \_ ->
    withDatabase (databasePath repo) key $ \database -> do
      initializeSchema database
      query database
        "SELECT event_id,entity_type,entity_id,operation,detail FROM conflicts ORDER BY event_id" []
  let repairs =
        (if replicaWasValid then [] else ["replica-id"] :: [Text]) <>
        (if null staleRefLocks then [] else ["stale-ref-locks"]) <>
        (if null staging then [] else ["staging-refs"]) <>
        (if null cacheDebris then [] else ["cache-debris"]) <>
        anchorRepairs <> governanceRepairs <>
        (if daemonRepaired then ["daemon-state"] else [])
  emit env (object
    [ "ok" .= null conflicts
    , "mode" .= ("repair" :: Text)
    , "events_verified" .= count
    , "repairs" .= repairs
    , "removed_staging_refs" .= length staging
    , "removed_ref_locks" .= staleRefLocks
    , "removed_cache_files" .= cacheDebris
    , "conflicts" .= rowsJson ["event_id","entity_type","entity_id","operation","detail"] conflicts
    ])
  unless (null conflicts) (throwIO DoctorFailure)

cleanupCacheDebris :: Repository -> IO [FilePath]
cleanupCacheDebris repo = do
  let directory = repositoryRuntimeDir repo
  exists <- doesDirectoryExist directory
  if not exists then pure [] else do
    entries <- listDirectory directory
    let stale name = any (`Text.isPrefixOf` Text.pack name)
          ["db.sqlite3.rebuild-", "db.sqlite3.previous-"]
        paths = [directory </> name | name <- entries, stale name]
    forM_ paths removeIfPresent
    pure paths

cleanupStaleRefLocks :: Repository -> IO [FilePath]
cleanupStaleRefLocks repo = do
  now <- getCurrentTime
  let root = repositoryCommonGitDir repo </> "refs" </> "gremlin"
      visit path = do
        directory <- doesDirectoryExist path
        if directory
          then listDirectory path >>= fmap concat . mapM (visit . (path </>))
          else if ".lock" `Text.isSuffixOf` Text.pack path
            then do
              modified <- getModificationTime path
              if diffUTCTime now modified >= 300
                then removeFile path >> pure [path]
                else pure []
            else pure []
  exists <- doesDirectoryExist root
  if exists then visit root else pure []

repairRollbackAnchor :: Repository -> TrustContext -> IO [Text]
repairRollbackAnchor repo context = do
  path <- anchorPath repo context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    result <- try (readAnchorAt context path)
    case result of
      Right Nothing -> writeAnchorAt repo context path (Just "recovered missing local checkpoint") >>
        pure ["rollback-anchor-created"]
      Right (Just anchor) -> validateAnchorValue repo context anchor >> pure []
      Left (_ :: IOException) -> do
        quarantineLocalFile path
        writeAnchorAt repo context path (Just "explicitly recovered corrupt local checkpoint")
        pure ["rollback-anchor-quarantined"]

repairGovernanceCheckpoint :: Repository -> TrustContext -> IO [Text]
repairGovernanceCheckpoint repo context = do
  path <- governanceHeadPath context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    pendingResult <- try (readGovernancePendingAt path)
    pendingRepairs <- case pendingResult of
      Right Nothing -> pure []
      Right (Just pending) -> do
        unless (governancePendingClone pending == repositoryCommonGitDir repo) $
          ioError (userError ("an interrupted governance transition belongs to " <>
            governancePendingClone pending <> "; run `gremlin doctor --repair` in that clone"))
        unless (Map.member (governancePendingBase pending) (trustContextStates context)) $
          ioError (userError "the interrupted governance transition has an unknown base state")
        removeIfPresent (governancePendingPath path)
        pure ["governance-transition-recovered"]
      Left (_ :: IOException) -> do
        quarantineLocalFile (governancePendingPath path)
        pure ["governance-transition-quarantined"]
    result <- try (readGovernanceHeadAt path)
    checkpointRepairs <- case result of
      Right Nothing -> writeGovernanceHeadAt path context >> pure ["governance-checkpoint-created"]
      Right (Just checkpoint) -> do
        unless (Map.member checkpoint (trustContextStates context)) $
          ioError (userError
            "this clone is behind the local governance checkpoint; synchronize before repairing it")
        if checkpoint == trustStateId (trustContextState context)
          then pure []
          else writeGovernanceHeadAt path context >> pure ["governance-checkpoint-advanced"]
      Left (_ :: IOException) -> do
        quarantineLocalFile path
        writeGovernanceHeadAt path context
        pure ["governance-checkpoint-quarantined"]
    pure (pendingRepairs <> checkpointRepairs)

quarantineLocalFile :: FilePath -> IO ()
quarantineLocalFile path = do
  exists <- doesFileExist path
  when exists $ do
    suffix <- Text.unpack <$> newEntityId
    renameFile path (path <> ".corrupt-" <> suffix)

runConfig :: AppEnv -> ConfigCommand -> IO ()
runConfig env command = case command of
  ConfigList -> withContext env $ \repo _ context database -> do
    refresh repo context database
    entries <- loadConfigEntries database
    fmt <- readIORef (envFormat env)
    case fmt of
      Json -> emit env (Aeson.toJSON (map configEntryJson entries))
      JsonLines -> forM_ entries (emit env . configEntryJson)
      _ -> forM_ entries $ \entry ->
        TextIO.putStrLn $ Text.intercalate "\t"
          [ configKeyText (configEntryKey entry)
          , Text.decodeUtf8 (canonicalJson (configEntryValue entry))
          , if configEntryOverridden entry then "overridden" else "default"
          ]
  ConfigGet rawKey -> withContext env $ \repo _ context database -> do
    refresh repo context database
    key <- either (ioError . userError . Text.unpack) pure (parseConfigKey rawKey)
    entries <- loadConfigEntries database
    entry <- maybe (ioError (userError ("unknown config key: " <> Text.unpack rawKey))) pure
      (find ((== key) . configEntryKey) entries)
    emit env (configEntryJson entry)
  ConfigSet rawKey rawValue -> withMutationIdentity env $ \repo identity context database -> do
    authorizeAdmin context identity
    key <- either (ioError . userError . Text.unpack) pure (parseConfigKey rawKey)
    let keyVersion = currentKeyVersion key
        keyName = configKeyText key
    parsedVal <- either (ioError . userError . Text.unpack) pure (parseConfigCliValue key rawValue)
    currentCfg <- loadRepoConfig database
    _ <- either (ioError . userError . Text.unpack) pure
      (applyConfigSetting key keyVersion parsedVal currentCfg >>= validateConfigCombination)
    baseRevision <- loadSettingRevision database key
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId (envOptions env)) repo identity context database (object
      [ "operation" .= ("config.set" :: Text)
      , "key" .= keyName
      , "key_version" .= keyVersion
      , "reset" .= False
      , "value" .= parsedVal
      , "base_revision" .= baseRevision
      , "updated_at" .= now
      ])
    emit env (object
      [ "key" .= keyName
      , "key_version" .= keyVersion
      , "value" .= parsedVal
      , "overridden" .= True
      ])
  ConfigUnset rawKey -> withMutationIdentity env $ \repo identity context database -> do
    authorizeAdmin context identity
    key <- either (ioError . userError . Text.unpack) pure (parseConfigKey rawKey)
    let keyVersion = currentKeyVersion key
        keyName = configKeyText key
    currentCfg <- loadRepoConfig database
    let defaultVal = configKeyDefaultJson key
    _ <- either (ioError . userError . Text.unpack) pure
      (applyConfigSetting key keyVersion defaultVal currentCfg >>= validateConfigCombination)
    baseRevision <- loadSettingRevision database key
    if isNothing baseRevision
      then emit env (object
        [ "key" .= keyName
        , "key_version" .= keyVersion
        , "value" .= defaultVal
        , "reset" .= True
        , "changed" .= False
        ])
      else do
        now <- timestamp
        _ <- appendAndRefresh (globalAgentId (envOptions env)) repo identity context database (object
          [ "operation" .= ("config.set" :: Text)
          , "key" .= keyName
          , "key_version" .= keyVersion
          , "reset" .= True
          , "value" .= Aeson.Null
          , "base_revision" .= baseRevision
          , "updated_at" .= now
          ])
        emit env (object
          [ "key" .= keyName
          , "key_version" .= keyVersion
          , "value" .= defaultVal
          , "reset" .= True
          , "changed" .= True
          ])
 where
  configEntryJson ConfigEntry {..} = object
    [ "key" .= configKeyText configEntryKey
    , "key_version" .= configEntryVersion
    , "value" .= configEntryValue
    , "default" .= configEntryDefault
    , "overridden" .= configEntryOverridden
    , "updated_at" .= configEntryUpdatedAt
    ]

runSync :: AppEnv -> SyncCommand -> IO ()
runSync env syncCommand = withRepositoryLock env $ \repo0 -> do
  let options = envOptions env
  _ <- ensureLocalReplica repo0
  identity <- selectedIdentity options
  let verify = do
        repo <- discoverRepository (globalRepo options)
        context <- loadTrust repo identity
        validateAnchor repo context
        count <- rebuildCacheAtomically repo context
        _ <- activeLeases repo (trustVerificationView context)
        advanceGovernanceHead repo context
        writeAnchor repo context
        pure count
      push remote = verify >> syncPushRefs repo0 remote
      pullVerified remote = do
        originalRefs <- listRefTips repo0 "refs/gremlin/"
        resolvedRemote <- resolveRemote repo0 remote
        withTemporaryRepository "sync-pull" $ \temporary -> do
          temporaryRepo <- discoverRepository (Just temporary)
          let localRefspecs =
                [ Text.unpack refName <> ":" <> Text.unpack refName
                | (refName, _) <- originalRefs
                ]
          unless (null localRefspecs) $
            void (gitText temporaryRepo
              (["fetch", "--atomic", repositoryRoot repo0] <> localRefspecs))
          _ <- syncPullRefsWith compareLeaseRefDocuments temporaryRepo resolvedRemote
          stagedIdentity <- selectedIdentity options
          stagedContext <- loadTrust temporaryRepo stagedIdentity
          validateAnchor temporaryRepo stagedContext
          void (rebuildCacheAtomically temporaryRepo stagedContext)
          _ <- activeLeases temporaryRepo (trustVerificationView stagedContext)
          desiredRefs <- listRefTips temporaryRepo "refs/gremlin/"
          stageId <- newEntityId
          let stagePrefix = "refs/gremlin-staging/" <> stageId <> "/"
              stageRefspecs =
                [ Text.unpack refName <> ":" <>
                    Text.unpack (stagePrefix <> Text.drop (Text.length "refs/gremlin/") refName)
                | (refName, _) <- desiredRefs
                ]
              cleanup = listRefTips repo0 stagePrefix >>= mapM_ (\(refName, oid) ->
                void (gitText repo0 ["update-ref", "-d", Text.unpack refName, Text.unpack oid]))
          (do
            unless (null stageRefspecs) $
              void (gitText repo0 (["fetch", "--atomic", temporary] <> stageRefspecs))
            changed <- updateRefsAtomically repo0 originalRefs desiredRefs
            (void verify `onException`
              void (updateRefsAtomically repo0 desiredRefs originalRefs))
            pure changed) `finally` cleanup
  (pulled, pushed) <- case syncCommand of
    SyncPull remote -> (,0) <$> pullVerified remote
    SyncPush remote -> (0,) <$> push remote
    SyncBoth remote -> do
      pulled <- pullVerified remote
      pushed <- syncPushRefs repo0 remote
      pure (pulled, pushed)
  emit env (object ["pulled_refs" .= pulled, "pushed_refs" .= pushed])

resolveRemote :: Repository -> Text -> IO Text
resolveRemote repo remote = do
  result <- try (Text.strip <$> gitText repo ["remote", "get-url", Text.unpack remote])
    :: IO (Either IOException Text)
  pure $ case result of
    Right value | not (Text.null value) -> value
    _ -> remote

runIssue :: AppEnv -> IssueCommand -> IO ()
runIssue env command = case command of
  IssueAdd title body bodyFile tags statusOpt allowCompound reason -> withMutation env $ \repo identity context database -> do
    let options = envOptions env
    issueTitle <- maybe (ioError (userError "issue title is required")) pure title
    forM_ statusOpt validateEditableStatus
    let initialStatus = fromMaybe "backlog" statusOpt
        normalizedTags = normalizeTags tags
    rawBody <- readOptionalContent body bodyFile
    issueBody <- normalizeIssueBody repo rawBody
    let compound = looksCompound issueBody
    when (compound && not allowCompound) $
      ioError (userError "body appears to contain multiple issues; use `issue batch` or --allow-compound --reason ...")
    when (compound && allowCompound && maybe True Text.null reason) $
      ioError (userError "--reason is required with --allow-compound")
    identifier <- newEntityId
    cfg <- loadRepoConfig database
    warnings <- evaluatePendingHealth cfg repo context database False
      (virtAddIssue identifier issueTitle initialStatus normalizedTags)
    now <- timestamp
    state <- repositoryState repo
    let payloadFields =
          [ "operation" .= ("issue.add" :: Text), "id" .= identifier, "title" .= issueTitle
          , "body" .= issueBody, "tags" .= normalizedTags, "anchors" .= issueAnchors issueBody
          , "created_at" .= now, "repository_state" .= state
          ] <> if initialStatus == "backlog"
                 then []
                 else ["schema" .= (2 :: Int), "status" .= initialStatus]
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object payloadFields)
    emitWithWarnings env (object ["id" .= identifier, "title" .= issueTitle, "status" .= initialStatus]) warnings
  IssueBatch path force -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    cfg <- loadRepoConfig database
    bytes <- BS.readFile path
    BatchSpec issues relations <- either (ioError . userError) pure (decodeJsonStrict bytes)
    resolvedRelations <- validateBatch cfg issues relations
    now <- timestamp
    state <- repositoryState repo
    identifiers <- traverse (const newEntityId) issues
    let names = [name | BatchIssue name _ _ _ _ <- issues]
        identifierMap = Map.fromList (zip names identifiers)
    issueOperations <- traverse (batchIssueValue repo now state identifierMap) issues
    relationOperations <- traverse (batchRelationValue identifierMap) resolvedRelations
    let virtualTransform graph0 =
          let withIssues = foldl' (\g (BatchIssue name title _ mStatus tags) ->
                case Map.lookup name identifierMap of
                  Just iid -> virtAddIssue iid title (fromMaybe "backlog" mStatus) (normalizeTags tags) g
                  Nothing -> g) graph0 issues
          in foldl' (\g (src, kind, dst) ->
                case (Map.lookup src identifierMap, Map.lookup dst identifierMap, kind) of
                  (Just sId, Just tId, DependsOn) -> virtLink True sId tId g
                  (Just sId, Just tId, Blocks) -> virtLink True tId sId g
                  _ -> g) withIssues resolvedRelations
    warnings <- evaluatePendingHealth cfg repo context database force virtualTransform
    let items = issueOperations <> relationOperations
    _ <- appendAndRefresh (globalAgentId options) repo identity context database
      (object ["operation" .= ("issue.batch" :: Text), "items" .= items])
    emitWithWarnings env (object ["created" .= length issues, "relations" .= length relations,
      "issues" .= object [AesonKey.fromText name .= identifier | (name, identifier) <- Map.toList identifierMap]]) warnings
  IssueList status tagFilterValue archives limit sortMode -> withContext env $ \repo _ context database -> do
    refresh repo context database
    let queryLimit = case sortMode of
          SortUpdated -> limit
          SortImpact -> Nothing
    rows <- listIssues database status tagFilterValue archives False [] queryLimit
    emitIssues env repo context database sortMode limit rows
  IssueReady tagFilterValue limit sortMode -> withContext env $ \repo _ context database -> do
    refresh repo context database
    let queryLimit = case sortMode of
          SortUpdated -> limit
          SortImpact -> Nothing
    rows <- readyIssues repo context database tagFilterValue queryLimit
    emitIssues env repo context database sortMode limit rows
  IssueShow reference -> withContext env $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveAnyIssue database reference
    rows <- query database "SELECT id,title,body,status,created_at,updated_at,creation_branch,creation_commit,creation_dirty,archived_at,removed_at,removal_reason,removal_actor,removal_agent_id FROM issues WHERE id=?" [SqlText identifier]
    tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag" [SqlText identifier]
    comments <- query database "SELECT id,body,actor,agent_id,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id" [SqlText identifier]
    outgoing <- query database "SELECT kind,target_id FROM issue_relations WHERE source_id=? ORDER BY kind,target_id" [SqlText identifier]
    incoming <- query database "SELECT kind,source_id FROM issue_relations WHERE target_id=? ORDER BY kind,source_id" [SqlText identifier]
    anchors <- query database "SELECT path,snippet,predicate FROM issue_anchors WHERE issue_id=? ORDER BY path,snippet" [SqlText identifier]
    resolutions <- query database "SELECT event_id,actor,agent_id,forced,COALESCE(reason,''),failed_anchors,created_at FROM issue_resolutions WHERE issue_id=? ORDER BY created_at,event_id" [SqlText identifier]
    conflicts <- query database "SELECT event_id,operation,COALESCE(expected_revision,''),COALESCE(actual_revision,''),detail FROM conflicts WHERE entity_type='issue' AND entity_id=? ORDER BY event_id" [SqlText identifier]
    claims <- filter ((== identifier) . leaseIssue) <$> activeLeases repo (trustVerificationView context)
    emit env (issueDetailsJson rows tags comments outgoing incoming anchors resolutions conflicts claims)
  IssueEdit reference title body bodyFile status force -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    forM_ status validateEditableStatus
    identifier <- resolveIssue database reference
    changedBody <- case (body, bodyFile) of
      (Nothing, Nothing) -> pure Nothing
      _ -> Just <$> (readOptionalContent body bodyFile >>= normalizeIssueBody repo)
    when (all not [isJust title, isJust changedBody, isJust status]) (ioError (userError "no issue fields were changed"))
    cfg <- loadRepoConfig database
    warnings <- case status of
      Nothing -> pure []
      Just newStatus -> evaluatePendingHealth cfg repo context database force
        (virtSetStatus identifier newStatus False)
    baseRevision <- entityRevision database "issues" identifier
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("issue.edit" :: Text), "id" .= identifier, "title" .= title,
       "body" .= changedBody, "anchors" .= fmap issueAnchors changedBody,
       "status" .= status, "base_revision" .= baseRevision, "updated_at" .= now])
    renewed <- renewOwnClaim options repo context identity identifier
    currentStatus <- query database "SELECT status FROM issues WHERE id=?" [SqlText identifier]
    statusValue <- case currentStatus of
      [[SqlText value]] -> pure value
      _ -> ioError (userError "invalid issue projection")
    emitWithWarnings env (object
      [ "id" .= identifier
      , "updated" .= True
      , "status" .= statusValue
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ]) warnings
  IssueComment reference bodyOption file -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    identifier <- resolveIssue database reference
    body <- readRequiredContent bodyOption file
    comment <- newEntityId
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("issue.comment" :: Text), "id" .= identifier,
       "comment_id" .= comment, "body" .= body, "created_at" .= now])
    renewed <- renewOwnClaim options repo context identity identifier
    emit env (object
      [ "comment_id" .= comment
      , "issue_id" .= identifier
      , "agent_id" .= globalAgentId options
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ])
  IssueClaim requested duration -> withLockedContext env $ \repo identity context database -> do
    let options = envOptions env
    refresh repo context database
    agent <- requireAgentId options
    identifier <- case requested of
      Just reference -> resolveIssue database reference
      Nothing -> do
        rows <- readyIssues repo context database (TagFilter [] Nothing) (Just 1)
        case rows of
          (SqlText value : _):_ -> pure value
          _ -> ioError (userError "no ready issue is available")
    statusRows <- query database "SELECT status FROM issues WHERE id=?" [SqlText identifier]
    case statusRows of
      [[SqlText value]] | value `elem` ["done", "cancelled"] ->
        ioError (userError "cannot claim a done or cancelled issue")
      [[SqlText _]] -> pure ()
      _ -> ioError (userError "invalid issue projection")
    lease <- claimIssue repo (trustVerificationView context) identity agent identifier duration
    emit env (leaseJson lease)
  IssueRelease reference force -> withLockedContext env $ \repo identity context database -> do
    let options = envOptions env
    refresh repo context database
    identifier <- resolveIssue database reference
    agent <- requireAgentId options
    cfg <- loadRepoConfig database
    let fingerprint = publicIdentityFingerprint (identityPublic identity)
    warnings <- evaluatePendingHealth cfg repo context database force
      (virtReleaseClaim identifier fingerprint agent)
    lease <- releaseIssue repo (trustVerificationView context) identity agent identifier
    emitWithWarnings env (leaseJson lease) warnings
  IssueTag add reference tags force -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
        normalizedTags = normalizeTags tags
    identifier <- resolveIssue database reference
    cfg <- loadRepoConfig database
    warnings <- evaluatePendingHealth cfg repo context database force
      (virtTag add identifier normalizedTags)
    baseRevision <- entityRevision database "issues" identifier
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("issue.tag" :: Text), "id" .= identifier, "base_revision" .= baseRevision,
       "updated_at" .= now, "add" .= add, "tags" .= normalizedTags])
    renewed <- renewOwnClaim options repo context identity identifier
    emitWithWarnings env (object
      [ "id" .= identifier
      , "updated" .= True
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ]) warnings
  IssueLink add reference rawRelation target force -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    cfg <- loadRepoConfig database
    kind <- either (ioError . userError . Text.unpack) pure (resolveRelationKind cfg rawRelation)
    let resolveTarget = if add then resolveIssue database else resolveAnyIssue database
    (identifier, targetId, sourceId, normalizedKind, normalizedTarget) <- case kind of
      Blocks -> do
        srcId <- resolveIssue database target
        blkId <- resolveTarget reference
        pure (blkId, srcId, srcId, DependsOn, blkId)
      _ -> do
        srcId <- resolveIssue database reference
        dstId <- resolveTarget target
        pure (srcId, dstId, srcId, kind, dstId)
    when (add && normalizedKind == DependsOn) $
      validateDependencyAddition database sourceId normalizedTarget
    warnings <- if normalizedKind == DependsOn
      then evaluatePendingHealth cfg repo context database force (virtLink add sourceId normalizedTarget)
      else pure []
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("issue.link" :: Text), "id" .= sourceId, "add" .= add,
       "kind" .= Text.pack (show normalizedKind), "target" .= normalizedTarget, "updated_at" .= now])
    renewed <- renewOwnClaim options repo context identity sourceId
    emitWithWarnings env (object
      [ "id" .= identifier
      , "target" .= targetId
      , "updated" .= True
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ]) warnings
  IssueResolve reference force reason -> do
    when (force && maybe True Text.null reason) (ioError (userError "--reason is required with --force"))
    withMutationIdentity env $ \repo identity context database -> do
      let options = envOptions env
      identifier <- resolveIssue database reference
      failures <- failingAnchors repo database identifier
      when (not (null failures) && not force) $ ioError (userError
        ("source snippets still exist: " <> Text.unpack (Text.intercalate ", " failures) <>
         "; update the source or use --force --reason ..."))
      cfg <- loadRepoConfig database
      -- Resolution only produces warning-level status.done-with-open-prerequisite; never refuse.
      warnings <- evaluatePendingHealth cfg repo context database True
        (virtSetStatus identifier "done" False)
      baseRevision <- entityRevision database "issues" identifier
      now <- timestamp
      _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
        ["operation" .= ("issue.resolve" :: Text), "id" .= identifier,
         "base_revision" .= baseRevision,
         "updated_at" .= now, "force" .= force, "reason" .= reason,
         "failed_anchors" .= failures])
      released <- releaseOwnClaim options repo context identity identifier
      emitWithWarnings env (object
        [ "id" .= identifier
        , "status" .= ("done" :: Text)
        , "forced" .= force
        , "claim_released" .= isJust released
        , "claim" .= fmap leaseJson released
        ]) warnings
  IssueReopen reference force -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    identifier <- resolveIssue database reference
    cfg <- loadRepoConfig database
    warnings <- evaluatePendingHealth cfg repo context database force
      (virtSetStatus identifier "ready" True)
    baseRevision <- entityRevision database "issues" identifier
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("issue.reopen" :: Text), "id" .= identifier,
       "base_revision" .= baseRevision, "updated_at" .= now])
    renewed <- renewOwnClaim options repo context identity identifier
    emitWithWarnings env (object
      [ "id" .= identifier
      , "updated" .= True
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ]) warnings
  IssueArchive archive references status before dryRun ->
    runIssueArchive env archive references status before dryRun
  IssueRemove reference reason force -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    when (Text.null (Text.strip reason)) (ioError (userError "--reason must not be empty"))
    identifier <- resolveIssue database reference
    rows <- query database "SELECT status,revision FROM issues WHERE id=? AND removed_at IS NULL"
      [SqlText identifier]
    (status, baseRevision) <- case rows of
      [[SqlText currentStatus, SqlText revision]] -> pure (currentStatus, revision)
      _ -> ioError (userError "invalid issue projection")
    unless (status `elem` ["done", "cancelled"]) $
      ioError (userError "an issue cannot be removed unless it is done or cancelled")
    leases <- activeLeases repo (trustVerificationView context)
    when (any ((== identifier) . leaseIssue) leases) $
      ioError (userError "a claimed issue cannot be removed; release its claim first")
    cfg <- loadRepoConfig database
    warnings <- evaluatePendingHealth cfg repo context database force (virtRemove identifier)
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      [ "operation" .= ("issue.remove" :: Text), "id" .= identifier
      , "base_revision" .= baseRevision, "removed_at" .= now
      , "reason" .= Text.strip reason
      ])
    emitWithWarnings env (object ["id" .= identifier, "removed" .= True,
      "removed_at" .= now, "reason" .= Text.strip reason]) warnings
  IssueLint reference -> withContext env $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveIssue database reference
    rows <- query database "SELECT body FROM issues WHERE id=?" [SqlText identifier]
    case rows of
      [[SqlText body]] -> do
        _ <- normalizeIssueBody repo body
        failures <- failingAnchors repo database identifier
        let compound = looksCompound body
        emit env (object
          [ "id" .= identifier
          , "ok" .= (not compound && null failures)
          , "compound" .= compound
          , "resolution_ready" .= null failures
          , "source_anchor_failures" .= failures
          ])
      _ -> ioError (userError "invalid issue projection")
  IssueHealth tagFilterValue minSeverity archives checkMode -> withContext env $ \repo _ context database -> do
    refresh repo context database
    cfg <- loadRepoConfig database
    graph <- loadHealthGraph repo (trustVerificationView context) database
    let includeArchived = archives /= ExcludeArchived
        fullReport = analyzeHealthFiltered cfg (combinedTagExpression tagFilterValue) includeArchived True graph
        displayReport = filterReportBySeverity minSeverity fullReport
        checkThreshold = fromMaybe SeverityError minSeverity
        hasCheckFailure = any ((>= checkThreshold) . findingSeverity) (reportFindings fullReport)
    fmt <- readIORef (envFormat env)
    case fmt of
      Human -> TextIO.putStrLn (renderHealthHuman displayReport)
      _ -> emit env (healthReportToJson displayReport)
    when (checkMode && hasCheckFailure) (throwIO HealthCheckFailure)
  IssueWhy reference -> withContext env $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveAnyIssue database reference
    cfg <- loadRepoConfig database
    (leases, totalRefs) <- activeLeasesWithCount repo (trustVerificationView context)
    graph <- loadHealthGraphWithLeases database leases totalRefs
    report <- maybe (ioError (userError ("unknown issue: " <> Text.unpack identifier))) pure
      (explainWhy cfg graph identifier)
    fmt <- readIORef (envFormat env)
    case fmt of
      Human -> TextIO.putStrLn (renderWhyHuman report)
      _ -> emit env (whyReportToJson leases report)
  IssueGrep terms tagFilterValue status archives limit -> withContext env $ \repo _ context database -> do
    refresh repo context database
    rows <- search database terms (Just "issue") tagFilterValue status archives limit
    emitRows env ["type", "id", "title", "snippet"] rows

runIssueArchive :: AppEnv -> Bool -> [Text] -> Maybe Text -> Maybe Text -> Bool -> IO ()
runIssueArchive env archive references status before dryRun =
  (if dryRun then withContext else withMutationIdentity) env $ \repo identity context database -> do
    let options = envOptions env
    when (not archive && (isJust status || isJust before || dryRun)) $
      ioError (userError "unarchive cannot be combined with bulk selectors or --dry-run")
    when (not (null references) && (isJust status || isJust before)) $
      ioError (userError "issue IDs cannot be combined with bulk --status/--before selectors")
    when (null references && not archive) $
      ioError (userError "unarchive requires at least one issue ID")
    when (null references && not (isJust status || isJust before)) $
      ioError (userError "bulk archive requires --status or --before")
    cutoff <- traverse parseArchiveCutoff before
    rows <- if null references
      then query database
        ("SELECT id,title,status,archived_at,revision,updated_at FROM issues " <>
         "WHERE removed_at IS NULL AND archived_at IS NULL " <>
         "AND status IN ('done','cancelled') AND (? IS NULL OR status=?) " <>
         "AND (? IS NULL OR updated_at<?) ORDER BY updated_at,id")
        [ maybe SqlNull SqlText status, maybe SqlNull SqlText status
        , maybe SqlNull SqlText cutoff, maybe SqlNull SqlText cutoff
        ]
      else concat <$> traverse (\identifier -> do
        resolved <- resolveIssue database identifier
        query database
          "SELECT id,title,status,archived_at,revision,updated_at FROM issues WHERE id=? AND removed_at IS NULL"
          [SqlText resolved]) (uniqueTexts references)
    let candidates = filter (matchesArchiveState archive) rows
        identifiers = [identifier | SqlText identifier : _ <- candidates]
    when archive $ forM_ candidates $ \case
      [_, _, SqlText currentStatus, _, _, _]
        | currentStatus `elem` ["done", "cancelled"] -> pure ()
        | otherwise -> ioError (userError "an issue cannot be archived unless it is done or cancelled")
      _ -> ioError (userError "invalid issue archive projection")
    leases <- activeLeases repo (trustVerificationView context)
    let claimed = [identifier | identifier <- identifiers,
          any ((== identifier) . leaseIssue) leases]
    when (archive && not (null claimed)) $ ioError (userError
      ("claimed issues cannot be archived: " <>
       Text.unpack (Text.intercalate ", " claimed)))
    if dryRun || null candidates
      then emit env (archiveResult archive dryRun candidates)
      else do
        now <- timestamp
        let operation = if archive then ("issue.archive" :: Text) else "issue.unarchive"
            items = [object
              [ "schema" .= (1 :: Int), "operation" .= operation
              , "id" .= identifier, "base_revision" .= revision
              , "updated_at" .= now
              ] | [SqlText identifier, _, _, _, SqlText revision, _] <- candidates]
        _ <- appendAndRefresh (globalAgentId options) repo identity context database
          (object ["operation" .= ("issue.lifecycle.batch" :: Text), "items" .= items])
        emit env (archiveResult archive False candidates)
 where
  matchesArchiveState True [_, _, _, SqlNull, _, _] = True
  matchesArchiveState False [_, _, _, SqlText _, _, _] = True
  matchesArchiveState _ _ = False
  archiveResult isArchive isDryRun rows = object
    [ "action" .= if isArchive then ("archive" :: Text) else "unarchive"
    , "dry_run" .= isDryRun
    , "count" .= length rows
    , "issues" .= [object ["id" .= identifier, "title" .= title,
        "status" .= currentStatus, "updated_at" .= updated]
      | [SqlText identifier, SqlText title, SqlText currentStatus, _, _, SqlText updated] <- rows]
    ]

parseArchiveCutoff :: Text -> IO Text
parseArchiveCutoff raw = do
  now <- getCurrentTime
  let trimmed = Text.strip raw
      value = Text.toLower trimmed
      duration = do
        (amountText, unit) <- Text.unsnoc value
        amount <- readMaybe (Text.unpack amountText) :: Maybe Integer
        multiplier <- case unit of
          'h' -> Just 3600
          'd' -> Just 86400
          'w' -> Just 604800
          _ -> Nothing
        if amount > 0 then Just (fromIntegral (amount * multiplier)) else Nothing
      absolute =
        (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (Text.unpack trimmed) :: Maybe UTCTime) <|>
        (parseTimeM True defaultTimeLocale "%Y-%m-%d" (Text.unpack trimmed) :: Maybe UTCTime)
  cutoff <- case duration of
    Just seconds -> pure (addUTCTime (negate seconds) now)
    Nothing -> maybe (ioError (userError
      "--before must be an age such as 90d or 12h, a date, or a UTC timestamp")) pure absolute
  pure (Text.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" cutoff))

runTag :: AppEnv -> TagCommand -> IO ()
runTag env command = case command of
  TagList includeArchived -> withContext env $ \repo _ context database -> do
    refresh repo context database
    rows <- query database
      ("WITH tag_counts(tag,issue_count,document_count) AS (" <>
       "SELECT t.tag,COUNT(*),0 FROM issue_tags t JOIN issues i ON i.id=t.issue_id " <>
       "WHERE i.removed_at IS NULL AND (?=1 OR i.archived_at IS NULL) GROUP BY t.tag UNION ALL " <>
       "SELECT tag,0,COUNT(*) FROM document_tags GROUP BY tag) " <>
       "SELECT tag,SUM(issue_count),SUM(document_count),SUM(issue_count)+SUM(document_count) " <>
       "FROM tag_counts GROUP BY tag ORDER BY 4 DESC,tag")
      [SqlInteger (if includeArchived then 1 else 0)]
    emitRows env ["tag", "issues", "documents", "total"] rows
  TagRename old new includeArchived force -> runTagMutation env includeArchived old (Just new) force
  TagRemove tag includeArchived force -> runTagMutation env includeArchived tag Nothing force

runTagMutation :: AppEnv -> Bool -> Text -> Maybe Text -> Bool -> IO ()
runTagMutation env includeArchived old replacement force =
  withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    oldTag <- normalizeOneTag old
    newTag <- traverse normalizeOneTag replacement
    when (newTag == Just oldTag) (ioError (userError "the new tag must differ from the old tag"))
    issueRows <- query database
      ("SELECT i.id FROM issue_tags t JOIN issues i ON i.id=t.issue_id " <>
       "WHERE t.tag=? AND i.removed_at IS NULL AND (?=1 OR i.archived_at IS NULL) ORDER BY i.id")
      [SqlText oldTag, SqlInteger (if includeArchived then 1 else 0)]
    documentRows <- query database
      "SELECT d.id FROM document_tags t JOIN documents d ON d.id=t.document_id WHERE t.tag=? ORDER BY d.id"
      [SqlText oldTag]
    let issueIds = [identifier | [SqlText identifier] <- issueRows]
        documentIds = [identifier | [SqlText identifier] <- documentRows]
        affected = length issueIds + length documentIds
    if affected == 0 then emit env (tagMutationResult oldTag newTag issueIds documentIds)
    else do
      cfg <- loadRepoConfig database
      let virtualTransform = case newTag of
            Just targetTag -> virtTagRename oldTag targetTag issueIds
            Nothing -> virtTagRemove oldTag issueIds
      warnings <- evaluatePendingHealth cfg repo context database force virtualTransform
      now <- timestamp
      let operation = maybe ("tag.remove" :: Text) (const "tag.rename") newTag
          replacementField = maybe [] (\tag -> ["replacement" .= tag]) newTag
      _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
        ([ "operation" .= operation, "tag" .= oldTag
         , "issue_ids" .= issueIds, "document_ids" .= documentIds
         , "updated_at" .= now
         ] <> replacementField))
      emitWithWarnings env (tagMutationResult oldTag newTag issueIds documentIds) warnings
 where
  tagMutationResult oldTag newTag issueIds documentIds = object
    [ "tag" .= oldTag, "replacement" .= newTag
    , "issues" .= length issueIds, "documents" .= length documentIds
    , "total" .= (length issueIds + length documentIds)
    ]

normalizeOneTag :: Text -> IO Text
normalizeOneTag value = case normalizeTags [value] of
  [tag] -> pure tag
  _ -> ioError (userError "tag must not be empty")

uniqueTexts :: [Text] -> [Text]
uniqueTexts [] = []
uniqueTexts (value : rest) = value : uniqueTexts (filter (/= value) rest)

runDoc :: AppEnv -> DocCommand -> IO ()
runDoc env command = case command of
  DocAdd path title file tags -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    virtualPath <- normalizeDocPath repo path
    duplicate <- query database "SELECT id FROM documents WHERE path=?" [SqlText (Text.pack virtualPath)]
    unless (null duplicate) (ioError (userError "a document already exists at that virtual path"))
    content <- maybe (readStdinOrEmpty) TextIO.readFile file
    identifier <- newEntityId
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("doc.add" :: Text), "id" .= identifier, "path" .= virtualPath,
       "title" .= title, "content" .= content, "tags" .= normalizeTags tags, "updated_at" .= now])
    emit env (object ["id" .= identifier, "path" .= virtualPath])
  DocList tagFilterValue limit -> withContext env $ \repo _ context database -> do
    refresh repo context database
    let (tagClause, tagParameters) = entityTagClause "document_tags" "document_id" "d.id"
          (combinedTagExpression tagFilterValue)
        limitClause = maybe "" (const " LIMIT ?") limit
        limitParameters = maybe [] (pure . SqlInteger . fromIntegral) limit
    rows <- query database
      ("SELECT d.id,d.path,COALESCE(d.title,''),d.updated_at FROM documents d WHERE 1=1" <>
        tagClause <> " ORDER BY d.path" <> limitClause)
      (tagParameters <> limitParameters)
    emitRows env ["id", "path", "title", "updated_at"] rows
  DocShow reference -> withContext env $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveDocument database reference
    query database "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE id=?" [SqlText identifier] >>=
      emitRows env ["id", "path", "title", "content", "updated_at"]
  DocEdit reference content file -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    identifier <- resolveDocument database reference
    newContent <- readRequiredContent content file
    baseRevision <- entityRevision database "documents" identifier
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("doc.edit" :: Text), "id" .= identifier, "content" .= newContent,
       "base_revision" .= baseRevision, "updated_at" .= now])
    emit env (object ["id" .= identifier, "updated" .= True])
  DocMove reference path -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    identifier <- resolveDocument database reference
    virtualPath <- normalizeDocPath repo path
    duplicate <- query database "SELECT id FROM documents WHERE path=? AND id<>?"
      [SqlText (Text.pack virtualPath), SqlText identifier]
    unless (null duplicate) (ioError (userError "a document already exists at that virtual path"))
    baseRevision <- entityRevision database "documents" identifier
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("doc.move" :: Text), "id" .= identifier, "path" .= virtualPath,
       "base_revision" .= baseRevision, "updated_at" .= now])
    emit env (object ["id" .= identifier, "path" .= virtualPath])
  DocRemove reference -> docSimple env reference "doc.remove" []
  DocTag add reference tags -> docSimple env reference "doc.tag" ["add" .= add, "tags" .= normalizeTags tags]
  DocLink add reference rawRelation target -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    cfg <- loadRepoConfig database
    kind <- either (ioError . userError . Text.unpack) pure (resolveRelationKind cfg rawRelation)
    let normalizedKind = case kind of
          Blocks -> DependsOn
          other -> other
    identifier <- resolveDocument database reference
    baseRevision <- entityRevision database "documents" identifier
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      [ "operation" .= ("doc.link" :: Text), "id" .= identifier, "base_revision" .= baseRevision
      , "updated_at" .= now, "add" .= add, "kind" .= Text.pack (show normalizedKind), "target" .= target
      ])
    emit env (object ["id" .= identifier, "updated" .= True])

docSimple :: AppEnv -> Text -> Text -> [Pair] -> IO ()
docSimple env reference operation fields = withMutationIdentity env $ \repo identity context database -> do
  let options = envOptions env
  identifier <- resolveDocument database reference
  baseRevision <- entityRevision database "documents" identifier
  now <- timestamp
  _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
    (["operation" .= operation, "id" .= identifier, "base_revision" .= baseRevision,
      "updated_at" .= now] <> fields))
  emit env (object ["id" .= identifier, "updated" .= True])

requireReviewsEnabled :: Database -> IO ()
requireReviewsEnabled database = do
  cfg <- loadRepoConfig database
  unless (configReviewsEnabled cfg) $
    ioError (userError "margin reviews are disabled for this repository; run `gremlin config set reviews.enabled true` to enable them")

resolveReviewTarget :: Repository -> Database -> Text -> IO (Text, Text)
resolveReviewTarget repo database rawRef = do
  let ref = Text.strip rawRef
  docExact <- query database "SELECT id FROM documents WHERE id=? OR path=? OR path=?"
    [SqlText ref, SqlText ref, SqlText ("gremlin:" <> ref)]
  case docExact of
    [[SqlText did]] -> pure ("doc", did)
    _ -> do
      docPrefix <- query database "SELECT id FROM documents WHERE id LIKE ?" [SqlText (ref <> "%")]
      case docPrefix of
        [[SqlText did]] -> pure ("doc", did)
        _ -> do
          issueExact <- query database "SELECT id FROM issues WHERE removed_at IS NULL AND (id=? OR id LIKE ?)"
            [SqlText ref, SqlText (ref <> "%")]
          case issueExact of
            [[SqlText iid]] -> pure ("issue", iid)
            _ -> do
              fileExists <- doesFileExist (repositoryRoot repo </> Text.unpack ref)
              if fileExists && not (".." `Text.isInfixOf` ref) && not ("/" `Text.isPrefixOf` ref)
                then pure ("file", ref)
                else ioError (userError ("unknown review target (expected doc ID/path, issue ID, or repository file path): " <> Text.unpack ref))

resolveReviewId :: Database -> Text -> IO Text
resolveReviewId database ref = do
  exact <- query database "SELECT id FROM margin_reviews WHERE id=?" [SqlText ref]
  case exact of
    [[SqlText rid]] -> pure rid
    _ -> do
      rows <- query database "SELECT id FROM margin_reviews WHERE id LIKE ? ORDER BY id" [SqlText (ref <> "%")]
      case rows of
        [[SqlText rid]] -> pure rid
        [] -> ioError (userError ("unknown margin review: " <> Text.unpack ref))
        _ -> ioError (userError ("ambiguous margin review prefix: " <> Text.unpack ref))

loadReviewJson :: Database -> [SqlValue] -> IO Value
loadReviewJson database row = case row of
  [SqlText rid, SqlText tkind, SqlText tid, SqlText quote, SqlText prefix, SqlText suffix,
   SqlText body, SqlText actor, agentId, SqlText status, resNote, SqlText createdAt,
   SqlText updatedAt, resolvedAt, resolvedBy] -> do
    replyRows <- query database
      "SELECT id,body,actor,agent_id,created_at FROM margin_review_replies WHERE review_id=? ORDER BY created_at,id"
      [SqlText rid]
    let replies =
          [ object
              [ "id" .= rplId
              , "body" .= rplBody
              , "actor" .= rplActor
              , "agent_id" .= sqlMaybeText rplAgent
              , "created_at" .= rplCreated
              ]
          | [SqlText rplId, SqlText rplBody, SqlText rplActor, rplAgent, SqlText rplCreated] <- replyRows
          ]
    pure $ object
      [ "id" .= rid
      , "short_id" .= Text.take 8 rid
      , "target_kind" .= tkind
      , "target_id" .= tid
      , "status" .= status
      , "quote" .= quote
      , "prefix" .= prefix
      , "suffix" .= suffix
      , "body" .= body
      , "actor" .= actor
      , "agent_id" .= sqlMaybeText agentId
      , "resolution_note" .= sqlMaybeText resNote
      , "created_at" .= createdAt
      , "updated_at" .= updatedAt
      , "resolved_at" .= sqlMaybeText resolvedAt
      , "resolved_by" .= sqlMaybeText resolvedBy
      , "replies" .= replies
      ]
  _ -> ioError (userError "invalid margin_reviews row")
 where
  sqlMaybeText (SqlText t) = Just t
  sqlMaybeText _ = Nothing

runReview :: AppEnv -> ReviewCommand -> IO ()
runReview env command = case command of
  ReviewList maybeTarget maybeStatus includeAll -> withContext env $ \repo _ context database -> do
    refresh repo context database
    requireReviewsEnabled database
    targetClause <- case maybeTarget of
      Nothing -> pure ("", [])
      Just rawTarget -> do
        (tkind, tid) <- resolveReviewTarget repo database rawTarget
        pure (" AND target_kind=? AND target_id=?", [SqlText tkind, SqlText tid])
    let statusClause = case (includeAll, maybeStatus) of
          (True, _) -> ("", [])
          (False, Just st) -> (" AND status=?", [SqlText st])
          (False, Nothing) -> (" AND status='open'", [])
    rows <- query database
      ("SELECT id,target_kind,target_id,quote,prefix,suffix,body,actor,agent_id,status,resolution_note,created_at,updated_at,resolved_at,resolved_by " <>
       "FROM margin_reviews WHERE 1=1" <> fst targetClause <> fst statusClause <> " ORDER BY created_at ASC, id ASC")
      (snd targetClause <> snd statusClause)
    items <- mapM (loadReviewJson database) rows
    emit env (Aeson.toJSON items)
  ReviewShow reference -> withContext env $ \repo _ context database -> do
    refresh repo context database
    requireReviewsEnabled database
    rid <- resolveReviewId database reference
    rows <- query database
      "SELECT id,target_kind,target_id,quote,prefix,suffix,body,actor,agent_id,status,resolution_note,created_at,updated_at,resolved_at,resolved_by FROM margin_reviews WHERE id=?"
      [SqlText rid]
    case rows of
      [row] -> loadReviewJson database row >>= emit env
      _ -> ioError (userError ("unknown margin review: " <> Text.unpack reference))
  ReviewOpen rawTarget quote maybePrefix maybeSuffix body -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    requireReviewsEnabled database
    when (Text.null (Text.strip quote)) (ioError (userError "review quote must not be empty"))
    when (Text.null (Text.strip body)) (ioError (userError "review body must not be empty"))
    (tkind, tid) <- resolveReviewTarget repo database rawTarget
    rid <- newEntityId
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      [ "operation" .= ("review.open" :: Text)
      , "id" .= rid
      , "target_kind" .= tkind
      , "target_id" .= tid
      , "quote" .= quote
      , "prefix" .= fromMaybe "" maybePrefix
      , "suffix" .= fromMaybe "" maybeSuffix
      , "body" .= body
      , "created_at" .= now
      ])
    emit env (object ["id" .= rid, "short_id" .= Text.take 8 rid, "target_kind" .= tkind, "target_id" .= tid, "status" .= ("open" :: Text)])
  ReviewReply reference body -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    requireReviewsEnabled database
    when (Text.null (Text.strip body)) (ioError (userError "reply body must not be empty"))
    rid <- resolveReviewId database reference
    replyId <- newEntityId
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      [ "operation" .= ("review.reply" :: Text)
      , "id" .= replyId
      , "review_id" .= rid
      , "body" .= body
      , "created_at" .= now
      ])
    emit env (object ["id" .= replyId, "review_id" .= rid, "replied" .= True])
  ReviewResolve reference note -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    requireReviewsEnabled database
    rid <- resolveReviewId database reference
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      [ "operation" .= ("review.resolve" :: Text)
      , "id" .= rid
      , "resolution_note" .= note
      , "resolved_at" .= now
      ])
    emit env (object ["id" .= rid, "status" .= ("resolved" :: Text), "resolved" .= True])
  ReviewReopen reference -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    requireReviewsEnabled database
    rid <- resolveReviewId database reference
    now <- timestamp
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      [ "operation" .= ("review.reopen" :: Text)
      , "id" .= rid
      , "reopened_at" .= now
      ])
    emit env (object ["id" .= rid, "status" .= ("open" :: Text), "reopened" .= True])

runSecret :: AppEnv -> SecretCommand -> IO ()
runSecret env command = case command of
  SecretSet name value file allowInsecureValue description -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    when (isJust value && not allowInsecureValue) $
      ioError (userError "--value requires --allow-insecure-value; prefer stdin or --file")
    plaintext <- Text.encodeUtf8 <$> readRequiredContent value file
    let state = trustContextState context
        epoch = trustStateEpoch state
        associated = AssociatedData (Text.encodeUtf8 (trustStateRepository state <> "\NUL" <> name))
    nonce <- generateAeadNonce
    key <- deriveSecretKey context epoch
    ciphertext <- aeadEncrypt key nonce associated plaintext
    _ <- appendAndRefresh (globalAgentId options) repo identity context database (object
      ["operation" .= ("secret.set" :: Text), "name" .= name, "description" .= description,
       "epoch" .= epoch, "nonce" .= encodeBase64Url (aeadNonceBytes nonce), "ciphertext" .= encodeBase64Url ciphertext,
       "cipher_suite" .= ("xchacha20-poly1305-ietf-v1" :: Text)])
    emit env (object ["name" .= name, "set" .= True])
  SecretGet name -> withContext env $ \repo _ context database -> do
    when (globalMessageFormat (envOptions env) `elem` [Just Json, Just JsonLines]) $
      ioError (userError "secret get emits raw bytes and cannot be combined with a JSON message format")
    refresh repo context database
    rows <- query database "SELECT epoch,nonce,ciphertext FROM secrets WHERE name=?" [SqlText name]
    case rows of
      [[SqlInteger epoch, SqlText nonceText, SqlText ciphertextText]] -> do
        nonce <- either (ioError . userError) pure (decodeBase64Url nonceText >>= mkAeadNonce)
        ciphertext <- either (ioError . userError) pure (decodeBase64Url ciphertextText)
        key <- deriveSecretKey context (fromIntegral epoch)
        let associated = AssociatedData (Text.encodeUtf8 (trustStateRepository (trustContextState context) <> "\NUL" <> name))
        plaintext <- aeadDecrypt key nonce associated ciphertext >>= maybe
          (ioError (userError "secret authentication failed")) pure
        BS.putStr plaintext
      _ -> ioError (userError ("unknown secret: " <> Text.unpack name))
  SecretList -> withContext env $ \repo _ context database -> do
    refresh repo context database
    query database "SELECT name,COALESCE(description,''),epoch FROM secrets ORDER BY name" [] >>=
      emitRows env ["name", "description", "epoch"]
  SecretRemove name -> withMutationIdentity env $ \repo identity context database -> do
    let options = envOptions env
    _ <- appendAndRefresh (globalAgentId options) repo identity context database
      (object ["operation" .= ("secret.remove" :: Text), "name" .= name])
    emit env (object ["name" .= name, "removed" .= True])

runAdmin :: AppEnv -> AdminCommand -> IO ()
runAdmin env command = case command of
  AdminList -> withContext env $ \_ _ context _ ->
    emit env (Aeson.toJSON (map memberJson (Map.elems (trustStateMembers (trustContextState context)))))
  AdminShow reference -> withContext env $ \_ _ context _ -> do
    member <- resolveMember context reference
    emit env (memberJson member)
  AdminTrust path role -> withTrustMutation env (\repo identity context -> do
    when (not (trustStateRolesEnabled (trustContextState context)) && isJust role) $
      ioError (userError "--role is only valid after `gremlin admin roles enable`")
    public <- loadPublicIdentity path
    updated <- trustIdentity repo identity context public role
    pure (updated, object ["trusted" .= publicIdentityFingerprint public,
      "trust" .= trustStateId (trustContextState updated)])) >>= emit env
  AdminRevoke reference -> withTrustMutation env (\repo identity context -> do
    member <- resolveMember context reference
    updated <- revokeIdentity repo identity context (trustMemberFingerprint member)
    void (rebuildCacheAtomically repo updated)
    pure (updated, object ["revoked" .= trustMemberFingerprint member,
      "epoch" .= trustStateEpoch (trustContextState updated)])) >>= emit env
  AdminRotate -> withTrustMutation env (\repo identity context -> do
    updated <- rotateTrust repo identity context
    void (rebuildCacheAtomically repo updated)
    pure (updated, object ["rotated" .= True,
      "epoch" .= trustStateEpoch (trustContextState updated)])) >>= emit env
  AdminRolesEnable -> withTrustMutation env (\repo identity context -> do
    updated <- enableRoles repo identity context
    pure (updated, object ["roles_enabled" .=
      trustStateRolesEnabled (trustContextState updated)])) >>= emit env
  AdminRoleSet reference role -> withTrustMutation env (\repo identity context -> do
    member <- resolveMember context reference
    updated <- setMemberRole repo identity context (trustMemberFingerprint member) role
    pure (updated, object ["member" .= trustMemberFingerprint member, "role" .= show role,
      "trust" .= trustStateId (trustContextState updated)])) >>= emit env
  AdminGc -> withLockedContext env $ \repo _ context database -> do
    count <- rebuildProjection repo context database
    void (gitText repo ["gc"])
    emit env (object ["verified_events" .= count, "git_gc" .= True])
  AdminDeinit dryRun confirmation -> runDeinit env dryRun confirmation
  AdminAnchorShow -> withRepositoryMode env Shared $ \repo -> do
    identity <- selectedIdentity (envOptions env)
    context <- loadTrust repo identity
    stored <- readAnchor repo context
    emit env (object ["repository_id" .= trustStateRepository (trustContextState context),
      "anchored_trust" .= fmap rollbackAnchorTrust stored,
      "anchored_data_frontier" .= maybe [] rollbackAnchorData stored,
      "current_trust" .= trustStateId (trustContextState context)])
  AdminAnchorAccept expected reason -> withRepositoryLock env $ \repo -> do
    identity <- selectedIdentity (envOptions env)
    context <- loadTrust repo identity
    stored <- readAnchor repo context
    let expectedValue = if expected == "none" then Nothing else Just expected
    unless (fmap rollbackAnchorTrust stored == expectedValue) $
      ioError (userError "rollback anchor changed; inspect `gremlin admin anchor show` and retry with the exact current value")
    replaceAnchor repo context stored (Just reason)
    emit env (object ["accepted" .= trustStateId (trustContextState context),
      "previous" .= fmap rollbackAnchorTrust stored, "reason" .= reason])

runDeinit :: AppEnv -> Bool -> Maybe Text -> IO ()
runDeinit env dryRun confirmation = do
  let options = envOptions env
  repo <- discoverRepository (globalRepo options)
  (repositoryId, resuming) <- deinitRepositoryIdentity options repo
  case confirmation of
    Just supplied -> unless (supplied == repositoryId) $
      ioError (userError ("invalid --confirm: value does not match this repository ID; expected " <>
        Text.unpack repositoryId))
    Nothing -> unless dryRun $ ioError (userError
      ("--confirm is required; first run `gremlin admin deinit --dry-run`, then rerun with --confirm " <>
        Text.unpack repositoryId))
  plan <- buildDeinitPlan repo repositoryId
  if dryRun
    then emit env (deinitPlanJson repo repositoryId True resuming plan)
    else do
      writeDeinitMarker repo repositoryId
      daemonUnregistered <- unregisterGremlinRepositoryIfRunning repo
      let governanceLock = deinitPlanUserState plan </> "governance-head.lock"
      createDirectoryIfMissing True (deinitPlanUserState plan)
      (refsRemoved, cachesRemoved, excludeRemoved) <-
        withRepositoryModeAt options Exclusive repo $ \lockedRepo ->
          withFileLock governanceLock Exclusive $ \_ -> do
            current <- buildDeinitPlan lockedRepo repositoryId
            mapM_ removePathForcibly (deinitPlanWorktreeCaches current)
            excludeChanged <- removeGremlinExclude lockedRepo
            removed <- updateRefsAtomically lockedRepo (deinitPlanRefs current) []
            mapM_ removePathForcibly (deinitPlanRefLogs current)
            pure (removed, length (deinitPlanWorktreeCaches current), excludeChanged)
      -- These directories contain the locks just released. Keeping the marker
      -- in common state until last makes a killed cleanup safely resumable.
      removePathForcibly (deinitPlanUserState plan)
      removePathForcibly (deinitPlanCommonState plan)
      emit env (object
        [ "deinitialized" .= True
        , "repository_id" .= repositoryId
        , "repository" .= repositoryRoot repo
        , "refs_removed" .= refsRemoved
        , "worktree_caches_removed" .= cachesRemoved
        , "exclude_entry_removed" .= excludeRemoved
        , "daemon_unregistered" .= daemonUnregistered
        , "shared_identity_preserved" .= True
        , "remote_copies_untouched" .= True
        , "git_objects" .= ("unreachable objects are left for normal Git garbage collection" :: Text)
        ])

deinitRepositoryIdentity :: GlobalOptions -> Repository -> IO (Text, Bool)
deinitRepositoryIdentity options repo = do
  trustRefs <- listRefTips repo "refs/gremlin/trust/"
  if null trustRefs
    then do
      marker <- readDeinitMarker repo >>= maybe
        (ioError (userError "Gremlin is not initialized and no interrupted deinitialization can be resumed")) pure
      unless (deinitRepositoryRoot marker == repositoryRoot repo &&
          deinitCommonGitDir marker == repositoryCommonGitDir repo) $
        ioError (userError "deinitialization marker belongs to another repository checkout")
      pure (deinitRepositoryId marker, True)
    else do
      identity <- selectedIdentity options
      context <- loadTrust repo identity
      authorizeAdmin context identity
      pure (trustStateRepository (trustContextState context), False)

buildDeinitPlan :: Repository -> Text -> IO DeinitPlan
buildDeinitPlan repo repositoryId = do
  refs <- deinitRefs repo
  roots <- repositoryWorktrees repo
  attached <- filterM (isAttachedWorktree repo) roots
  caches <- filterM pathExistsIncludingSymlink [root </> ".gremlin" | root <- attached]
  home <- gremlinHomeDirectory
  pure DeinitPlan
    { deinitPlanRefs = refs
    , deinitPlanRefLogs =
        [ repositoryCommonGitDir repo </> "logs" </> "refs" </> namespace
        | namespace <- ["gremlin", "gremlin-remotes", "gremlin-incoming", "gremlin-staging"]
        ]
    , deinitPlanWorktreeCaches = caches
    , deinitPlanCommonState = repositoryCommonGitDir repo </> "gremlin"
    , deinitPlanUserState = home </> ".gremlin" </> "repos" </> Text.unpack repositoryId
    , deinitPlanExclude = repositoryCommonGitDir repo </> "info" </> "exclude"
    }

pathExistsIncludingSymlink :: FilePath -> IO Bool
pathExistsIncludingSymlink path = do
  exists <- doesPathExist path
  if exists then pure True else pathIsSymbolicLink path `catch` \(_ :: IOException) -> pure False

isAttachedWorktree :: Repository -> FilePath -> IO Bool
isAttachedWorktree repo root
  | root == repositoryRoot repo = pure True
  | otherwise = do
      discovered <- try (discoverRepository (Just root))
      pure $ case discovered of
        Right attached -> repositoryCommonGitDir attached == repositoryCommonGitDir repo
        Left (_ :: IOException) -> False

deinitPlanJson :: Repository -> Text -> Bool -> Bool -> DeinitPlan -> Value
deinitPlanJson repo repositoryId dryRun resuming plan = object
  [ "action" .= ("deinit" :: Text)
  , "dry_run" .= dryRun
  , "resuming" .= resuming
  , "repository_id" .= repositoryId
  , "repository" .= repositoryRoot repo
  , "refs" .= map fst (deinitPlanRefs plan)
  , "ref_logs" .= deinitPlanRefLogs plan
  , "worktree_caches" .= deinitPlanWorktreeCaches plan
  , "common_git_state" .= deinitPlanCommonState plan
  , "user_repository_state" .= deinitPlanUserState plan
  , "exclude_file" .= deinitPlanExclude plan
  , "shared_identity_preserved" .= True
  , "remote_copies_untouched" .= True
  , "git_objects" .= ("become unreachable and remain until normal Git garbage collection" :: Text)
  ]

deinitRefs :: Repository -> IO [(Text, Text)]
deinitRefs repo = concat <$> traverse (listRefTips repo)
  [ "refs/gremlin/"
  , "refs/gremlin-remotes/"
  , "refs/gremlin-incoming/"
  , "refs/gremlin-staging/"
  ]

repositoryWorktrees :: Repository -> IO [FilePath]
repositoryWorktrees repo = do
  output <- gitText repo ["worktree", "list", "--porcelain", "-z"]
  let listed = [Text.unpack root | field <- Text.splitOn "\0" output,
        Just root <- [Text.stripPrefix "worktree " field], not (Text.null root)]
  pure (nub (repositoryRoot repo : listed))

deinitMarkerPath :: Repository -> FilePath
deinitMarkerPath repo = repositoryCommonGitDir repo </> "gremlin" </> "deinit.json"

writeDeinitMarker :: Repository -> Text -> IO ()
writeDeinitMarker repo repositoryId = do
  let path = deinitMarkerPath repo
  createDirectoryIfMissing True (takeDirectory path)
  suffix <- Text.unpack <$> newEntityId
  let temporary = path <> "." <> suffix <> ".tmp"
      body = LBS.toStrict (Aeson.encode (object
        [ "format" .= (1 :: Int)
        , "repository_id" .= repositoryId
        , "repository_root" .= repositoryRoot repo
        , "common_git_dir" .= repositoryCommonGitDir repo
        ]))
  BS.writeFile temporary body
  renameFile temporary path `finally` removeIfPresent temporary

readDeinitMarker :: Repository -> IO (Maybe DeinitMarker)
readDeinitMarker repo = do
  let path = deinitMarkerPath repo
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (ioError . userError) pure (decodeJsonStrict bytes :: Either String Value)
    Just <$> either (ioError . userError) pure (AesonTypes.parseEither parseJSON value)

removeGremlinExclude :: Repository -> IO Bool
removeGremlinExclude repo = do
  let path = repositoryCommonGitDir repo </> "info" </> "exclude"
  exists <- doesFileExist path
  if not exists then pure False else do
    original <- TextIO.readFile path
    let retained = filter (`notElem` [".gremlin/", "/.gremlin/"])
          (Text.splitOn "\n" original)
        updated = Text.intercalate "\n" retained
    if updated == original then pure False else do
      suffix <- Text.unpack <$> newEntityId
      let temporary = path <> "." <> suffix <> ".tmp"
      TextIO.writeFile temporary updated
      renameFile temporary path `finally` removeIfPresent temporary
      pure True

runExport :: AppEnv -> OutputFormat -> Maybe FilePath -> IO ()
runExport env format output = withContext env $ \repo _ context database -> do
  refresh repo context database
  issues <- query database "SELECT id,title,body,status,created_at,updated_at,creation_branch,creation_commit,creation_dirty,archived_at FROM issues WHERE removed_at IS NULL ORDER BY created_at,id" []
  docs <- query database "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents ORDER BY path" []
  secrets <- query database "SELECT name,COALESCE(description,''),epoch FROM secrets ORDER BY name" []
  projection <- query database "SELECT value FROM metadata WHERE key='projection_revision'" []
  let projectionRevision = case projection of
        [[SqlText value]] -> value
        _ -> ""
  rendered <- case format of
    OutputJson -> do
      (tagsByIssue, outgoingByIssue, incomingByIssue, claimsByIssue, allLeases, impacts) <-
        loadBulkIssueMetadata repo context database
      let enrichedIssues =
            [ enrichIssueJson tagsByIssue outgoingByIssue incomingByIssue claimsByIssue allLeases impacts
                issueFields row
            | row <- issues
            ]
      pure $ Text.decodeUtf8 (LBS.toStrict (Aeson.encode (object
        [ "format" .= (1 :: Int)
        , "repository_id" .= trustStateRepository (trustContextState context)
        , "trust_head" .= trustStateId (trustContextState context)
        , "projection_revision" .= projectionRevision
        , "secret_policy" .= ("metadata-only" :: Text)
        , "issues" .= enrichedIssues
        , "documents" .= rowsJson ["id", "path", "title", "content", "updated_at"] docs
        , "secret_metadata" .= rowsJson ["name", "description", "epoch"] secrets
        ]))) <> "\n"
    OutputMarkdown -> pure (renderMarkdown issues docs secrets)
  maybe (TextIO.putStr rendered) (`TextIO.writeFile` rendered) output

runBackup :: AppEnv -> BackupCommand -> IO ()
runBackup env backup = case backup of
  BackupCreate path -> withRepositoryMode env Shared $ \repo -> do
      refs <- fmap fst <$> listRefTips repo "refs/gremlin/"
      when (null refs) (ioError (userError "repository has no Gremlin refs"))
      void (gitText repo (["bundle", "create", path] <> map Text.unpack refs))
      emit env (object ["created" .= path, "refs" .= length refs])
  BackupVerify path -> verifyBackup (envOptions env) path >>= emit env
  BackupRestore path -> withRepositoryLock env $ \lockedRepo -> do
      let options = envOptions env
      void (verifyBackup options path)
      current <- listRefTips lockedRepo "refs/gremlin/"
      headsText <- gitText lockedRepo ["bundle", "list-heads", path]
      let heads = [(refName, oid) | line <- Text.lines headsText,
            let (oid, remainder) = Text.breakOn " " line,
            let refName = Text.strip remainder,
            "refs/gremlin/" `Text.isPrefixOf` refName]
          refs = map fst heads
      when (null refs) (ioError (userError "backup contains no Gremlin refs"))
      let desired = Map.fromList heads
      unless (all (\(refName, oid) -> Map.lookup refName desired == Just oid) current) $
        ioError (userError
          "existing Gremlin refs differ from this backup; restore only supports an empty or matching partial restore")
      let refspecs = [Text.unpack refName <> ":" <> Text.unpack refName | refName <- refs]
          rollback = restoreRefs lockedRepo current
      (do
        void (gitText lockedRepo (["fetch", "--atomic", path] <> refspecs))
        identity <- selectedIdentity options
        context <- loadTrust lockedRepo identity
        validateAnchor lockedRepo context
        void (rebuildCacheAtomically lockedRepo context)
        _ <- activeLeases lockedRepo (trustVerificationView context)
        void (ensureLocalReplica lockedRepo)
        advanceGovernanceHead lockedRepo context
        writeAnchor lockedRepo context) `onException` rollback
      emit env (object ["restored" .= path, "refs" .= length refs])

verifyBackup :: GlobalOptions -> FilePath -> IO Value
verifyBackup options path = do
  bundle <- canonicalizePath path
  withTemporaryRepository "backup-verify" $ \temporary -> do
    temporaryRepo0 <- discoverRepository (Just temporary)
    void (gitText temporaryRepo0 ["bundle", "verify", bundle])
    headsText <- gitText temporaryRepo0 ["bundle", "list-heads", bundle]
    let refs = [refName | line <- Text.lines headsText,
          let (_oid, remainder) = Text.breakOn " " line,
          let refName = Text.strip remainder,
          "refs/gremlin/" `Text.isPrefixOf` refName]
    when (null refs) (ioError (userError "backup contains no Gremlin refs"))
    temporaryRepo <- ensureLocalReplica temporaryRepo0
    let refspecs = [Text.unpack refName <> ":" <> Text.unpack refName | refName <- refs]
    void (gitText temporaryRepo (["fetch", "--atomic", bundle] <> refspecs))
    identity <- selectedIdentity options
    context <- loadTrust temporaryRepo identity
    count <- rebuildCacheAtomically temporaryRepo context
    leases <- activeLeases temporaryRepo (trustVerificationView context)
    pure (object
      [ "verified" .= path
      , "refs" .= length refs
      , "repository_id" .= trustStateRepository (trustContextState context)
      , "trust_head" .= trustStateId (trustContextState context)
      , "events" .= count
      , "active_claims" .= length leases
      ])

withTemporaryRepository :: String -> (FilePath -> IO a) -> IO a
withTemporaryRepository label = bracket create removePathForcibly
 where
  create = do
    temporary <- getTemporaryDirectory
    suffix <- Text.unpack <$> newEntityId
    let directory = temporary </> ("gremlin-" <> label <> "-" <> suffix)
    createDirectory directory
    callProcess "git" ["-C", directory, "init", "-q"]
    pure directory

withContext :: AppEnv -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withContext env action = do
  let options = envOptions env
  repo <- discoverRepository (globalRepo options)
  trustRefs <- listRefTips repo "refs/gremlin/trust/"
  when (null trustRefs) $
    ioError (userError "Gremlin is not initialized; run `gremlin init` or `gremlin sync pull`")
  withRepositoryModeAt options Shared repo $ \lockedRepo ->
    withContextAt env lockedRepo action

withContextAt :: AppEnv -> Repository ->
  (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withContextAt env repo action = do
  let options = envOptions env
  trustRefs <- listRefTips repo "refs/gremlin/trust/"
  when (null trustRefs) $
    ioError (userError "Gremlin is not initialized; run `gremlin init` or `gremlin sync pull`")
  identity <- selectedIdentity options
  context <- loadTrust repo identity
  unless (globalHistorical options) (validateAnchor repo context)
  withUsableCache repo context $ \database -> do
    cfg <- loadRepoConfig database
    writeIORef (envFormat env) (fromMaybe (configMessageFormat cfg) (globalMessageFormat options))
    action repo identity context database

withLockedContext :: AppEnv -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withLockedContext env action = withRepositoryLock env $ \repo -> do
  when (globalHistorical (envOptions env)) $
    ioError (userError "--historical is read-only and cannot be used with mutations")
  lockedRepo <- ensureLocalReplica repo
  withContextAt env lockedRepo $ \_ identity context database -> do
    ensureWriterCompatible context
    validateGovernanceForWrite context
    action lockedRepo identity context database

withMutation :: AppEnv -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withMutation = withMutationIdentity

withMutationIdentity :: AppEnv -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withMutationIdentity = withLockedContext

withTrustMutation :: AppEnv ->
  (Repository -> Identity -> TrustContext -> IO (TrustContext, a)) -> IO a
withTrustMutation env action = withRepositoryLock env $ \repo -> do
  let options = envOptions env
  when (globalHistorical options) $
    ioError (userError "--historical is read-only and cannot be used with trust mutations")
  repoWithReplica <- ensureLocalReplica repo
  identity <- selectedIdentity options
  initialContext <- loadTrust repoWithReplica identity
  path <- governanceHeadPath initialContext
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    context <- loadTrust repoWithReplica identity
    ensureWriterCompatible context
    validateAnchor repoWithReplica context
    ensureNoGovernancePending path
    validateGovernanceHead path context
    ensureUsableCache repoWithReplica context
    originals <- listRefTips repoWithReplica "refs/gremlin/"
    writeGovernancePendingAt path repoWithReplica context
    let rollback = do
          restoreRefs repoWithReplica originals
          oldContext <- loadTrust repoWithReplica identity
          void (rebuildCacheAtomically repoWithReplica oldContext)
            `catch` \(_ :: IOException) -> pure ()
          removeIfPresent (governancePendingPath path)
    (updated, result) <- action repoWithReplica identity context `onException` rollback
    writeGovernanceHeadAt path updated
    writeAnchor repoWithReplica updated
    removeIfPresent (governancePendingPath path)
    pure result

withRepositoryLock :: AppEnv -> (Repository -> IO a) -> IO a
withRepositoryLock env = withRepositoryMode env Exclusive

withRepositoryMode :: AppEnv -> SharedExclusive -> (Repository -> IO a) -> IO a
withRepositoryMode env mode action = do
  let options = envOptions env
  repo <- discoverRepository (globalRepo options)
  withRepositoryModeAt options mode repo action

withRepositoryModeAt :: GlobalOptions -> SharedExclusive -> Repository ->
  (Repository -> IO a) -> IO a
withRepositoryModeAt options mode repo action = do
  ensureRuntimeLayout repo
  let path = repositoryCommonGitDir repo </> "gremlin" </> "writer.lock"
      attempts = max 1 (globalLockTimeoutSeconds options * 10)
      acquire 0 = ioError (userError "timed out waiting for Gremlin writer lock")
      acquire remaining = tryLockFile path mode >>= maybe
        (threadDelay 100000 >> acquire (remaining - 1)) pure
  bracket (acquire attempts) unlockFile (const (action repo))

selectedIdentity :: GlobalOptions -> IO Identity
selectedIdentity options = do
  path <- case globalIdentity options of
    Just selected -> pure selected
    Nothing -> ensureDefaultIdentity
  loadIdentity path

ensureLocalReplica :: Repository -> IO Repository
ensureLocalReplica repo@Repository {repositoryReplicaId = Just replica}
  | validReplicaId replica = pure repo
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

projectionKey :: TrustContext -> IO (Maybe BS.ByteString)
projectionKey context = case trustStateVisibility (trustContextState context) of
  Private -> Just <$> deriveDatabaseKey context
  Public -> pure Nothing

databasePath :: Repository -> FilePath
databasePath repo = repositoryRuntimeDir repo </> "db.sqlite3"

cacheLockPath :: Repository -> FilePath
cacheLockPath repo = repositoryCommonGitDir repo </> "gremlin" </> "cache.lock"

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
  result <- try openAndUse
  case result of
    Right value -> pure value
    Left (failure :: IOException) -> do
      entered <- readIORef enteredAction
      if entered then throwIO failure else do
        void (rebuildCacheAtomically repo context)
        openAndUse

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

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = doesFileExist path >>= \exists -> when exists (removeFile path)

refresh :: Repository -> TrustContext -> Database -> IO ()
refresh repo context database = void (ensureProjection repo context database)

appendAndRefresh :: Maybe Text -> Repository -> Identity -> TrustContext -> Database -> Value -> IO Text
appendAndRefresh agentId repo identity context database payload =
  appendAndRefreshChecked repo identity context database (withAgentId agentId payload) (const (pure ()))

withAgentId :: Maybe Text -> Value -> Value
withAgentId Nothing payload = payload
withAgentId (Just agentId) (Aeson.Object fields) =
  Aeson.Object (AesonKeyMap.insert "agent_id" (Aeson.toJSON agentId) fields)
withAgentId (Just _) payload = payload

appendAndRefreshChecked
  :: Repository -> Identity -> TrustContext -> Database -> Value -> (Text -> IO ()) -> IO Text
appendAndRefreshChecked repo identity context database payload check = do
  originals <- listRefTips repo "refs/gremlin/"
  (do
    eventId <- appendPayload repo identity context payload
    void (ensureProjection repo context database)
    check eventId
    writeAnchor repo context
    pure eventId) `onException` do
      restoreRefs repo originals
      -- Restore the disposable cache when possible, but preserve the original
      -- exception if rebuilding the previous state also fails.
      refresh repo context database `catch` \(_ :: IOException) -> pure ()

webMutation :: GlobalOptions -> Repository -> Identity -> Value -> IO ()
webMutation options repo identity payload = do
  let webOptions = options
        { globalRepo = Just (repositoryRoot repo)
        , globalIdentity = Just (identityPath identity)
        , globalAgentId = Nothing
        , globalHistorical = False
        }
  formatRef <- newIORef (fromMaybe Human (globalMessageFormat webOptions))
  let webEnv = AppEnv webOptions formatRef
  withMutationIdentity webEnv $ \lockedRepo lockedIdentity context database ->
    void $ appendAndRefreshChecked lockedRepo lockedIdentity context database payload $ \eventId -> do
      conflicts <- query database "SELECT detail FROM conflicts WHERE event_id=?" [SqlText eventId]
      unless (null conflicts) $
        ioError (userError "issue changed while the browser action was being submitted; reload and retry")

validateServeControlOptions :: Int -> Bool -> IO ()
validateServeControlOptions port noOpen = when (port /= 0 || noOpen) $
  ioError (userError "--port and --no-open cannot be used with serve --remove or serve --stop")

entityRevision :: Database -> Text -> Text -> IO Text
entityRevision database table identifier = do
  rows <- query database ("SELECT revision FROM " <> table <> " WHERE id=?") [SqlText identifier]
  case rows of
    [[SqlText revision]] -> pure revision
    _ -> ioError (userError ("unknown " <> Text.unpack table <> " entity: " <> Text.unpack identifier))

validateDependencyAddition :: Database -> Text -> Text -> IO ()
validateDependencyAddition database source target = do
  when (source == target) (ioError (userError "an issue cannot depend on itself"))
  cycleRows <- query database
    "WITH RECURSIVE reachable(id) AS (SELECT target_id FROM issue_relations WHERE source_id=? AND kind='depends-on' UNION SELECT r.target_id FROM issue_relations r JOIN reachable p ON r.source_id=p.id WHERE r.kind='depends-on') SELECT 1 FROM reachable WHERE id=? LIMIT 1"
    [SqlText target, SqlText source]
  unless (null cycleRows) (ioError (userError "dependency relation would create a cycle"))

removeProjection :: Repository -> IO ()
removeProjection repo = forM_ [databasePath repo, databasePath repo <> "-wal", databasePath repo <> "-shm"] $ \path ->
  doesFileExist path >>= \exists -> when exists (removeFile path)

resolveIssue :: Database -> Text -> IO Text
resolveIssue = resolveIssueReference False

resolveAnyIssue :: Database -> Text -> IO Text
resolveAnyIssue = resolveIssueReference True

resolveIssueReference :: Bool -> Database -> Text -> IO Text
resolveIssueReference includeRemoved database reference = do
  let visibility = if includeRemoved then "" else " AND removed_at IS NULL"
  exact <- query database ("SELECT id FROM issues WHERE id=?" <> visibility)
    [SqlText reference]
  case exact of
    [[SqlText identifier]] -> pure identifier
    [] -> do
      rows <- query database
        ("SELECT id FROM issues WHERE id LIKE ?" <> visibility <> " ORDER BY id")
        [SqlText (reference <> "%")]
      case rows of
        [[SqlText identifier]] -> pure identifier
        [] -> ioError (userError ("unknown reference: " <> Text.unpack reference))
        _ -> ioError (userError ("ambiguous reference: " <> Text.unpack reference))
    _ -> ioError (userError ("ambiguous reference: " <> Text.unpack reference))

resolveDocument :: Database -> Text -> IO Text
resolveDocument database reference = do
  exact <- query database "SELECT id FROM documents WHERE id=? OR path=?" [SqlText reference, SqlText reference]
  case exact of
    [[SqlText identifier]] -> pure identifier
    [] | "/" `Text.isPrefixOf` reference -> do
      virtual <- query database "SELECT id FROM documents WHERE path=?" [SqlText ("gremlin:" <> reference)]
      case virtual of
        [[SqlText identifier]] -> pure identifier
        [] -> resolveBy database "documents" "id" reference
        _ -> ioError (userError "ambiguous document reference")
    [] -> resolveBy database "documents" "id" reference
    _ -> ioError (userError "ambiguous document reference")

resolveBy :: Database -> Text -> Text -> Text -> IO Text
resolveBy database table column reference = do
  rows <- query database ("SELECT " <> column <> " FROM " <> table <> " WHERE " <> column <> " LIKE ? ORDER BY " <> column)
    [SqlText (reference <> "%")]
  case rows of
    [[SqlText identifier]] -> pure identifier
    [] -> ioError (userError ("unknown reference: " <> Text.unpack reference))
    _ -> ioError (userError ("ambiguous reference: " <> Text.unpack reference))

resolveMember :: TrustContext -> Text -> IO TrustMember
resolveMember context reference = do
  isFile <- doesFileExist (Text.unpack reference)
  lookupValue <- if isFile || "ssh-ed25519 " `Text.isPrefixOf` reference
    then publicIdentityFingerprint <$> loadPublicIdentity (Text.unpack reference)
    else pure reference
  case filter (matches lookupValue) (Map.elems (trustStateMembers (trustContextState context))) of
    [member] -> pure member
    [] -> ioError (userError ("unknown trusted identity: " <> Text.unpack lookupValue))
    _ -> ioError (userError ("ambiguous identity prefix: " <> Text.unpack lookupValue))
 where
  matches lookupValue member = lookupValue `Text.isPrefixOf` trustMemberFingerprint member

listIssues :: Database -> Maybe Text -> TagFilter -> ArchiveSelection -> Bool -> [Text] -> Maybe Int -> IO [[SqlValue]]
listIssues database status tagFilterValue archives readyOnly claimed limit = query database sql parameters
 where
  (statusClause, statusParameters) = issueStatusClause "i.status" status
  (tagClause, tagParameters) = entityTagClause "issue_tags" "issue_id" "i.id"
    (combinedTagExpression tagFilterValue)
  limitClause = maybe "" (const " LIMIT ?") limit
  limitParameters = maybe [] (pure . SqlInteger . fromIntegral) limit
  claimClause = if null claimed then "" else
    " AND i.id NOT IN (" <> Text.intercalate "," (map (const "?") claimed) <> ")"
  archiveClause = case archives of
    ExcludeArchived -> " AND i.archived_at IS NULL"
    IncludeArchived -> ""
    OnlyArchived -> " AND i.archived_at IS NOT NULL"
  sql = "SELECT i.id,i.title,i.status,i.updated_at,i.archived_at FROM issues i" <>
    " WHERE i.removed_at IS NULL" <> statusClause <> archiveClause <> tagClause <> claimClause <>
    (if readyOnly then " AND NOT EXISTS (SELECT 1 FROM issue_relations r LEFT JOIN issues blocker ON blocker.id=r.target_id WHERE r.source_id=i.id AND r.kind='depends-on' AND (blocker.id IS NULL OR blocker.removed_at IS NOT NULL OR blocker.status<>'done'))" else "") <>
    " ORDER BY i.updated_at,i.id" <> limitClause
  parameters = statusParameters <> tagParameters <> map SqlText claimed <> limitParameters

readyIssues :: Repository -> TrustContext -> Database -> TagFilter -> Maybe Int -> IO [[SqlValue]]
readyIssues repo context database tagFilterValue limit = do
  claimed <- map leaseIssue <$> activeLeases repo (trustVerificationView context)
  listIssues database (Just "ready") tagFilterValue ExcludeArchived True claimed limit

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

loadBulkIssueMetadata
  :: Repository
  -> TrustContext
  -> Database
  -> IO (Map.Map Text [Text], Map.Map Text [[SqlValue]], Map.Map Text [[SqlValue]], Map.Map Text [Lease], [Lease], Map.Map Text Int)
loadBulkIssueMetadata repo context database = do
  tagRows <- query database "SELECT issue_id,tag FROM issue_tags ORDER BY issue_id,tag" []
  relRows <- query database "SELECT source_id,kind,target_id FROM issue_relations ORDER BY source_id,kind,target_id" []
  (leases, totalRefs) <- activeLeasesWithCount repo (trustVerificationView context)
  graph <- loadHealthGraphWithLeases database leases totalRefs
  let tagsByIssue = Map.fromListWith (<>) [(iid, [tag]) | [SqlText iid, SqlText tag] <- tagRows]
      outgoingByIssue = Map.fromListWith (<>)
        [(src, [[SqlText kind, SqlText dst]]) | [SqlText src, SqlText kind, SqlText dst] <- relRows]
      incomingByIssue = Map.fromListWith (<>)
        [(dst, [[SqlText kind, SqlText src]]) | [SqlText src, SqlText kind, SqlText dst] <- relRows]
      claimsByIssue = Map.fromListWith (<>) [(leaseIssue l, [l]) | l <- leases]
      impacts = computeUnblocksCounts graph
  pure (tagsByIssue, outgoingByIssue, incomingByIssue, claimsByIssue, leases, impacts)

enrichIssueJson
  :: Map.Map Text [Text]
  -> Map.Map Text [[SqlValue]]
  -> Map.Map Text [[SqlValue]]
  -> Map.Map Text [Lease]
  -> [Lease]
  -> Map.Map Text Int
  -> [Text]
  -> [SqlValue]
  -> Value
enrichIssueJson tagsByIssue outgoingByIssue incomingByIssue claimsByIssue allLeases impacts fields row =
  let base = [AesonKey.fromText field .= sqlJson value | (field, value) <- zip fields row]
      iid = case row of (SqlText value : _) -> value; _ -> ""
      extra =
        [ "tags" .= Map.findWithDefault [] iid tagsByIssue
        , "relations" .=
            (map (relationJson "outgoing" "target_id") (Map.findWithDefault [] iid outgoingByIssue) <>
             map (relationJson "incoming" "source_id") (Map.findWithDefault [] iid incomingByIssue))
        , "claims" .= map (leaseJsonWith allLeases) (Map.findWithDefault [] iid claimsByIssue)
        , "unblocks_count" .= Map.findWithDefault 0 iid impacts
        ]
  in object (base <> extra)

emitIssues
  :: AppEnv
  -> Repository
  -> TrustContext
  -> Database
  -> IssueSort
  -> Maybe Int
  -> [[SqlValue]]
  -> IO ()
emitIssues env repo context database sortMode limit rows = do
  fmt <- readIORef (envFormat env)
  case (sortMode, fmt) of
    (SortUpdated, Human) -> emitRows env issueListFields rows
    (SortUpdated, Short) -> emitRows env issueListFields rows
    _ -> do
      (tagsByIssue, outgoingByIssue, incomingByIssue, claimsByIssue, allLeases, impacts) <-
        loadBulkIssueMetadata repo context database
      let rowId (SqlText iid : _) = iid
          rowId _ = ""
          rowUpdated (_ : _ : _ : SqlText updated : _) = updated
          rowUpdated _ = ""
          orderedRows = case sortMode of
            SortUpdated -> rows
            SortImpact ->
              let sorted = sortOn (\r -> (Down (Map.findWithDefault 0 (rowId r) impacts), rowUpdated r, rowId r)) rows
              in maybe sorted (`take` sorted) limit
      case fmt of
        Json -> emit env $ Aeson.toJSON
          [ enrichIssueJson tagsByIssue outgoingByIssue incomingByIssue claimsByIssue allLeases impacts
              issueListFields row
          | row <- orderedRows
          ]
        JsonLines -> forM_ orderedRows $ \row ->
          emit env $ enrichIssueJson tagsByIssue outgoingByIssue incomingByIssue claimsByIssue allLeases impacts
            issueListFields row
        _ -> emitRows env (issueListFields <> ["unblocks_count"])
          [ row <> [SqlInteger (fromIntegral (Map.findWithDefault 0 (rowId row) impacts))]
          | row <- orderedRows
          ]

-- "open" is a query aggregate, never a stored workflow state.
issueStatusClause :: Text -> Maybe Text -> (Text, [SqlValue])
issueStatusClause _ Nothing = ("", [])
issueStatusClause column (Just "open") =
  (" AND " <> column <> " IN ('backlog','ready','in_progress','blocked')", [])
issueStatusClause column (Just status) = (" AND " <> column <> "=?", [SqlText status])

search :: Database -> [Text] -> Maybe Text -> TagFilter -> Maybe Text -> ArchiveSelection -> Int -> IO [[SqlValue]]
search database terms entityType tagFilterValue status archives limit = do
  let hasQuery = not (null terms)
      fts = Text.intercalate " AND " (map quoteFts terms)
      textColumn = if hasQuery then "snippet(search_index,3,'[',']','...',24)" else "substr(body,1,240)"
      matchClause = if hasQuery then " AND search_index MATCH ?" else ""
      matchParameters = if hasQuery then [SqlText fts] else []
      (tagClause, tagParameters) = searchTagClause (combinedTagExpression tagFilterValue)
      orderClause = if hasQuery then " ORDER BY rank,entity_type,entity_id" else " ORDER BY entity_type,entity_id"
      archiveClause = case archives of
        ExcludeArchived -> " AND (entity_type<>'issue' OR EXISTS (SELECT 1 FROM issues WHERE id=entity_id AND removed_at IS NULL AND archived_at IS NULL))"
        IncludeArchived -> " AND (entity_type<>'issue' OR EXISTS (SELECT 1 FROM issues WHERE id=entity_id AND removed_at IS NULL))"
        OnlyArchived -> " AND entity_type='issue' AND EXISTS (SELECT 1 FROM issues WHERE id=entity_id AND removed_at IS NULL AND archived_at IS NOT NULL)"
      (statusClause, statusParameters) = issueStatusClause "status" status
      issueClause = case status of
        Nothing -> ""
        Just _ -> " AND entity_type='issue' AND EXISTS (SELECT 1 FROM issues WHERE id=entity_id" <> statusClause <> ")"
  query database
    ("SELECT entity_type,entity_id,title," <> textColumn <> " FROM search_index WHERE 1=1" <>
      matchClause <> " AND (? IS NULL OR entity_type=?)" <>
      tagClause <>
      archiveClause <>
      issueClause <>
      orderClause <> " LIMIT ?")
    (matchParameters <> [maybe SqlNull SqlText entityType, maybe SqlNull SqlText entityType] <>
      tagParameters <>
      statusParameters <> [SqlInteger (fromIntegral limit)])

entityTagClause :: Text -> Text -> Text -> Maybe TagExpression -> (Text, [SqlValue])
entityTagClause _ _ _ Nothing = ("", [])
entityTagClause table ownerColumn entityColumn (Just expression) =
  let (clause, parameters) = compileTagExpression leaf expression
  in (" AND " <> clause, parameters)
 where
  leaf tag =
    ("EXISTS (SELECT 1 FROM " <> table <> " tag_filter WHERE tag_filter." <>
      ownerColumn <> "=" <> entityColumn <> " AND tag_filter.tag=?)", [SqlText tag])

searchTagClause :: Maybe TagExpression -> (Text, [SqlValue])
searchTagClause Nothing = ("", [])
searchTagClause (Just expression) =
  let (clause, parameters) = compileTagExpression leaf expression
  in (" AND " <> clause, parameters)
 where
  leaf tag =
    ("((entity_type='issue' AND EXISTS (SELECT 1 FROM issue_tags tag_filter WHERE tag_filter.issue_id=entity_id AND tag_filter.tag=?)) OR " <>
     "(entity_type='doc' AND EXISTS (SELECT 1 FROM document_tags tag_filter WHERE tag_filter.document_id=entity_id AND tag_filter.tag=?)))",
     [SqlText tag, SqlText tag])

compileTagExpression :: (Text -> (Text, [SqlValue])) -> TagExpression -> (Text, [SqlValue])
compileTagExpression leaf (TagName tag) = leaf tag
compileTagExpression leaf (TagAnd left right) = combine "AND" left right
 where
  combine operator first second =
    let (firstClause, firstParameters) = compileTagExpression leaf first
        (secondClause, secondParameters) = compileTagExpression leaf second
    in ("(" <> firstClause <> " " <> operator <> " " <> secondClause <> ")",
      firstParameters <> secondParameters)
compileTagExpression leaf (TagOr left right) = combine "OR" left right
 where
  combine operator first second =
    let (firstClause, firstParameters) = compileTagExpression leaf first
        (secondClause, secondParameters) = compileTagExpression leaf second
    in ("(" <> firstClause <> " " <> operator <> " " <> secondClause <> ")",
      firstParameters <> secondParameters)

quoteFts :: Text -> Text
quoteFts value = "\"" <> Text.replace "\"" "\"\"" value <> "\""

readOptionalContent :: Maybe Text -> Maybe FilePath -> IO Text
readOptionalContent (Just _) (Just _) = ioError (userError "choose either an inline value or a file")
readOptionalContent (Just value) Nothing = pure value
readOptionalContent Nothing (Just path) = TextIO.readFile path
readOptionalContent Nothing Nothing = readStdinOrEmpty

readRequiredContent :: Maybe Text -> Maybe FilePath -> IO Text
readRequiredContent value file = do
  result <- readOptionalContent value file
  when (Text.null result) (ioError (userError "content is required"))
  pure result

readStdinOrEmpty :: IO Text
readStdinOrEmpty = hIsTerminalDevice stdin >>= \terminal -> if terminal then pure "" else TextIO.getContents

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
  unless (null unsafePaths) $ ioError (userError
    ("issue contains an absolute or traversing path outside this repository: " <>
      Text.unpack (Text.intercalate ", " unsafePaths) <>
      "; use normalized repository-relative paths, and use non-path identifiers for agents or other logical names"))
  forM_ (issueAnchorPairs normalized) $ \(path, _) -> validateSourceReference repo path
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
      ioError (userError "document path uses an absolute path from another platform")
  | isAbsolute path = do
      let relative = Text.replace "\\" "/" (Text.pack (normalise (makeRelative (repositoryRoot repo) path)))
      validateRelative relative
      pure (Text.unpack relative)
  | otherwise = validateRelative portable >> pure (Text.unpack portable)
 where
  portable = Text.replace "\\" "/" (Text.pack path)
  validateRelative value = when (any (`elem` ["", ".", ".."]) (Text.splitOn "/" value))
    (ioError (userError "document path must be a normalized repository-relative or gremlin:/ path"))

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

issueAnchors :: Text -> [Value]
issueAnchors = map toValue . issueAnchorPairs
 where
  toValue (path, snippet) =
    object ["path" .= path, "snippet" .= snippet, "predicate" .= ("absent" :: Text)]

issueAnchorPairs :: Text -> [(Text, Text)]
issueAnchorPairs body = if null paragraphPairs then wholeBodyPair else paragraphPairs
 where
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
  passageSnippet paragraph = smartQuote <|> asciiQuote
   where
    smartQuote = between "Passage: “" "”" paragraph
    asciiQuote = between "Passage: \"" "\"" paragraph
  between begin end textValue =
    let (_, found) = Text.breakOn begin textValue
        remainder = Text.drop (Text.length begin) found
        (result, closing) = Text.breakOn end remainder
    in if Text.null found || Text.null result || Text.null closing then Nothing else Just result
failingAnchors :: Repository -> Database -> Text -> IO [Text]
failingAnchors repo database identifier = do
  rows <- query database "SELECT path,snippet FROM issue_anchors WHERE issue_id=? AND predicate='absent'" [SqlText identifier]
  fmap concat $ traverse check rows
 where
  check [SqlText referencedPath, SqlText snippet] = do
    validateSourceReference repo referencedPath
    let path = sourcePath referencedPath
        absolute = repositoryRoot repo </> Text.unpack path
    exists <- doesFileExist absolute
    if not exists then pure [] else do
      content <- TextIO.readFile absolute
      pure [referencedPath | snippet `Text.isInfixOf` content]
  check _ = ioError (userError "invalid source-anchor projection")

validateSourceReference :: Repository -> Text -> IO ()
validateSourceReference repo reference = do
  let path = sourcePath reference
      parts = Text.splitOn "/" (Text.replace "\\" "/" path)
  when (portableAbsolutePath path || any (`elem` ["", ".", ".."]) parts) $
    ioError (userError ("unsafe source-anchor path: " <> Text.unpack reference))
  let absolute = repositoryRoot repo </> Text.unpack path
  exists <- doesFileExist absolute
  when exists $ do
    root <- canonicalizePath (repositoryRoot repo)
    resolved <- canonicalizePath absolute
    let relative = makeRelative root resolved
    when (isAbsolute relative || ".." `elem` Text.splitOn "/" (Text.replace "\\" "/" (Text.pack relative))) $
      ioError (userError ("source anchor escapes the repository through a symlink: " <> Text.unpack reference))

sourcePath :: Text -> Text
sourcePath = stripLine . Text.takeWhile (/= '#')
 where
  stripLine value = case Text.breakOnEnd ":" value of
    (prefix, suffix)
      | not (Text.null prefix) && validLineSuffix suffix -> Text.dropEnd 1 prefix
    _ -> value
  validLineSuffix suffix = case Text.splitOn "-" suffix of
    [line] -> digits line
    [firstLine, lastLine] -> digits firstLine && digits lastLine
    _ -> False
  digits value = not (Text.null value) && Text.all isDigit value

portableAbsolutePath :: Text -> Bool
portableAbsolutePath value =
  let stripped = Text.strip value
  in PosixPath.isAbsolute (Text.unpack stripped) || WindowsPath.isAbsolute (Text.unpack stripped)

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
  -- Counts such as "64 cards /166 edges" and ratios are ordinary prose.
  numericSeparator path = case Text.stripPrefix "/" path of
    Just value -> Text.any isDigit value && Text.all (\c -> isDigit c || c `elem` (",._%+-" :: String)) value
    Nothing -> False
  -- Bare slash-prefixed identifiers are ambiguous. Explicit nearby JSON-pointer
  -- or coordinate terminology disambiguates them; Markdown file links are
  -- checked separately and never exempted by this prose heuristic.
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

normalizeTags :: [Text] -> [Text]
normalizeTags = unique . filter (not . Text.null) . map (Text.toLower . Text.strip)
 where
  unique [] = []
  unique (value : rest) = value : unique (filter (/= value) rest)

validateEditableStatus :: Text -> IO ()
validateEditableStatus status = unless (status `elem` ["backlog", "ready", "in_progress", "blocked", "cancelled"]) $
  ioError (userError "issue edit status must be backlog, ready, in_progress, blocked, or cancelled; use issue resolve to mark work done")

validateBatch :: RepoConfig -> [BatchIssue] -> [BatchRelation] -> IO [(Text, RelationKind, Text)]
validateBatch cfg issues relations = do
  when (null issues) (ioError (userError "batch issues must not be empty"))
  when (any (Text.null . Text.strip) names) (ioError (userError "batch issue names must not be empty"))
  forM_ issues $ \(BatchIssue _ title _ statusOpt tags) -> do
    when (Text.null (Text.strip title)) (ioError (userError "batch issue titles must not be empty"))
    forM_ statusOpt validateEditableStatus
    when (any (Text.null . Text.strip) tags) (ioError (userError "batch issue tags must not be empty"))
  unless (length names == Map.size (Map.fromList [(name, ()) | name <- names]))
    (ioError (userError "batch issue names must be unique"))
  resolved <- traverse resolveRel relations
  let dependencies name =
        [ target | (source, DependsOn, target) <- resolved, source == name ] <>
        [ source | (source, Blocks, target) <- resolved, target == name ]
      graph = stronglyConnComp [(name, name, dependencies name) | name <- names]
  when (any cyclic graph) (ioError (userError "batch dependency graph contains a cycle"))
  pure resolved
 where
  names = [name | BatchIssue name _ _ _ _ <- issues]
  resolveRel (BatchRelation source rawKind target) = do
    unless (source `elem` names && target `elem` names)
      (ioError (userError "batch relation refers to an unknown local issue name"))
    kind <- either (ioError . userError . Text.unpack) pure (resolveRelationKind cfg rawKind)
    pure (source, kind, target)
  cyclic (CyclicSCC _) = True
  cyclic (AcyclicSCC _) = False

batchIssueValue :: Repository -> Text -> Value -> Map.Map Text Text -> BatchIssue -> IO Value
batchIssueValue repo now state identifiers (BatchIssue name title body statusOpt tags) = do
  normalized <- normalizeIssueBody repo body
  identifier <- maybe (ioError (userError "invalid batch issue name")) pure (Map.lookup name identifiers)
  let initialStatus = fromMaybe "backlog" statusOpt
      fields =
        [ "operation" .= ("issue.add" :: Text), "id" .= identifier
        , "title" .= title, "body" .= normalized, "tags" .= normalizeTags tags
        , "anchors" .= issueAnchors normalized, "created_at" .= now, "repository_state" .= state
        ] <> if initialStatus == "backlog"
               then ["schema" .= (1 :: Int)]
               else ["schema" .= (2 :: Int), "status" .= initialStatus]
  pure (object fields)

repositoryState :: Repository -> IO Value
repositoryState repo = do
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

batchRelationValue :: Map.Map Text Text -> (Text, RelationKind, Text) -> IO Value
batchRelationValue identifiers (source, kind, target) = do
  sourceId <- lookupName source
  targetId <- lookupName target
  let (normalizedSource, normalizedKind, normalizedTarget) = case kind of
        Blocks -> (targetId, "depends-on" :: Text, sourceId)
        other -> (sourceId, Text.pack (show other), targetId)
  pure (object ["schema" .= (1 :: Int), "operation" .= ("issue.link" :: Text), "id" .= normalizedSource,
    "add" .= True, "kind" .= normalizedKind, "target" .= normalizedTarget])
 where
  lookupName name = maybe (ioError (userError "invalid batch relation")) pure (Map.lookup name identifiers)

requireAgentId :: GlobalOptions -> IO Text
requireAgentId options = case globalAgentId options of
  Just value | not (Text.null (Text.strip value)) -> pure value
  _ -> ioError (userError "claims require a non-empty --agent-id or GREMLIN_AGENT_ID")

renewOwnClaim :: GlobalOptions -> Repository -> TrustContext -> Identity -> Text -> IO (Maybe Lease)
renewOwnClaim options repo context identity identifier = do
  case globalAgentId options of
    Nothing -> pure Nothing
    Just agent -> do
      let view = trustVerificationView context
      leases <- activeLeases repo view
      let fingerprint = publicIdentityFingerprint (identityPublic identity)
          held = find (\lease -> leaseIssue lease == identifier &&
            leaseFingerprint lease == fingerprint && leaseAgentId lease == agent) leases
      case held of
        Just lease | claimState leases lease /= ClaimContestedLoser ->
          Just <$> claimIssue repo view identity agent identifier 7200
        _ -> pure Nothing

releaseOwnClaim :: GlobalOptions -> Repository -> TrustContext -> Identity -> Text -> IO (Maybe Lease)
releaseOwnClaim options repo context identity identifier = do
  case globalAgentId options of
    Nothing -> pure Nothing
    Just agent -> do
      let view = trustVerificationView context
      leases <- activeLeases repo view
      let fingerprint = publicIdentityFingerprint (identityPublic identity)
          held = any (\lease -> leaseIssue lease == identifier &&
            leaseFingerprint lease == fingerprint && leaseAgentId lease == agent) leases
      if held then Just <$> releaseIssue repo view identity agent identifier else pure Nothing

timestamp :: IO Text
timestamp = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime

leaseJson :: Lease -> Value
leaseJson = leaseJsonWith []

leaseJsonWith :: [Lease] -> Lease -> Value
leaseJsonWith leases lease = object $
  [ "id" .= leaseId lease
  , "issue" .= leaseIssue lease
  , "agent_id" .= leaseAgentId lease
  , "fingerprint" .= leaseFingerprint lease
  , "issued_at" .= renderUtc (leaseIssuedAt lease)
  , "expires_at" .= renderUtc (leaseExpiresAt lease)
  , "counter" .= leaseCounter lease
  , "released" .= leaseReleased lease
  ] <> if null leases then [] else ["state" .= claimStateText (claimState leases lease)]
 where
  renderUtc = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

memberJson :: TrustMember -> Value
memberJson member = object
  ["fingerprint" .= trustMemberFingerprint member, "public_key" .= trustMemberPublicKey member,
   "role" .= show (trustMemberRole member)]

emit :: AppEnv -> Value -> IO ()
emit env value = readIORef (envFormat env) >>= \case
  Json -> json
  JsonLines -> json
  Short -> TextIO.putStrLn (shortValue value)
  Human -> TextIO.putStrLn (humanValue value)
 where
  json = BS.putStr (LBS.toStrict (Aeson.encode value)) >> TextIO.putStrLn ""

emitWithWarnings :: AppEnv -> Value -> [HealthFinding] -> IO ()
emitWithWarnings env value [] = emit env value
emitWithWarnings env value warnings = readIORef (envFormat env) >>= \case
  Json -> emit env (attachWarnings value)
  JsonLines -> emit env (attachWarnings value)
  _ -> do
    emit env value
    forM_ warnings (TextIO.hPutStrLn stderr . renderMutationWarningHuman)
 where
  attachWarnings (Aeson.Object fields) = Aeson.Object
    (AesonKeyMap.insert "warnings" (Aeson.toJSON (map findingToJson warnings)) fields)
  attachWarnings other = other

emitRows :: AppEnv -> [Text] -> [[SqlValue]] -> IO ()
emitRows env fields rows = readIORef (envFormat env) >>= \case
  Json -> emit env (Aeson.toJSON (rowsJson fields rows))
  JsonLines -> forM_ (rowsJson fields rows) (emit env)
  _ -> if null rows then TextIO.putStrLn "No results." else forM_ rows (TextIO.putStrLn . Text.intercalate "\t" . map sqlText)

emitError :: AppEnv -> GremlinError -> IO ()
emitError env failure = readIORef (envFormat env) >>= \case
  Json -> json
  JsonLines -> json
  _ -> TextIO.hPutStrLn stderr ("gremlin [" <> errorCodeText (gremlinErrorCode failure) <> "]: " <>
    gremlinErrorMessage failure <> maybe "" ("\nHint: " <>) (gremlinErrorHint failure))
 where
  json = BS.hPutStr stderr (LBS.toStrict (Aeson.encode (object
    [ "code" .= errorCodeText (gremlinErrorCode failure)
    , "message" .= gremlinErrorMessage failure
    , "hint" .= gremlinErrorHint failure
    , "details" .= object []
    ]))) >> TextIO.hPutStrLn stderr ""

emitHealthRefused :: AppEnv -> [HealthFinding] -> IO ()
emitHealthRefused env findings = readIORef (envFormat env) >>= \case
  Json -> json
  JsonLines -> json
  _ -> do
    TextIO.hPutStrLn stderr ("gremlin [dependency_health_refused]: mutation refused because health.on_mutation=refuse detected " <>
      Text.pack (show (length findings)) <> " new dependency-health error(s).")
    forM_ findings (TextIO.hPutStrLn stderr . renderMutationWarningHuman)
    TextIO.hPutStrLn stderr "Hint: Resolve the dependency issue first, or pass --force to proceed anyway."
 where
  json = BS.hPutStr stderr (LBS.toStrict (Aeson.encode (object
    [ "code" .= ("dependency_health_refused" :: Text)
    , "message" .= ("mutation refused because health.on_mutation=refuse detected " <>
        Text.pack (show (length findings)) <> " new dependency-health error(s)")
    , "hint" .= ("Resolve the dependency issue first, or pass --force to proceed anyway." :: Text)
    , "details" .= object ["findings" .= map findingToJson findings]
    ]))) >> TextIO.hPutStrLn stderr ""

rowsJson :: [Text] -> [[SqlValue]] -> [Value]
rowsJson fields = map (rowJson fields)

rowJson :: [Text] -> [SqlValue] -> Value
rowJson fields values = object
  [AesonKey.fromText field .= sqlJson value | (field, value) <- zip fields values]

issueFields :: [Text]
issueFields = ["id", "title", "body", "status", "created_at", "updated_at",
  "creation_branch", "creation_commit", "creation_dirty", "archived_at"]

issueListFields :: [Text]
issueListFields = ["id", "title", "status", "updated_at", "archived_at"]

issueDetailsJson
  :: [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]]
  -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [Lease] -> Value
issueDetailsJson rows tags comments outgoing incoming anchors resolutions conflicts claims = case rows of
  [[SqlText identifier, _, _, _, _, _, _, _, _, _, SqlText removedAt,
    SqlText reason, SqlText actor, agentId]] -> object
      [ "id" .= identifier
      , "removed" .= True
      , "removed_at" .= removedAt
      , "reason" .= reason
      , "actor" .= actor
      , "agent_id" .= sqlJson agentId
      ]
  [[SqlText identifier, SqlText title, SqlText body, SqlText status,
    SqlText createdAt, SqlText updatedAt, branch, commit, dirty, archivedAt,
    SqlNull, _, _, _]] -> object
      [ "id" .= identifier
      , "title" .= title
      , "body" .= body
      , "status" .= status
      , "created_at" .= createdAt
      , "updated_at" .= updatedAt
      , "archived_at" .= sqlJson archivedAt
      , "repository_state" .= object
          [ "branch" .= sqlJson branch
          , "commit" .= sqlJson commit
          , "worktree_dirty" .= case dirty of
              SqlInteger value -> Aeson.Bool (value /= 0)
              _ -> Aeson.Null
          ]
      , "tags" .= [tag | [SqlText tag] <- tags]
      , "comments" .= rowsJson ["id", "body", "actor", "agent_id", "created_at"] comments
      , "relations" .=
          (map (relationJson "outgoing" "target_id") outgoing <>
           map (relationJson "incoming" "source_id") incoming)
      , "source_anchors" .= rowsJson ["path", "snippet", "predicate"] anchors
      , "resolutions" .= rowsJson ["event_id", "actor", "agent_id", "forced", "reason", "failed_anchors", "created_at"] resolutions
      , "conflicts" .= rowsJson ["event_id", "operation", "expected_revision", "actual_revision", "detail"] conflicts
      , "claims" .= map (leaseJsonWith claims) claims
      ]
  _ -> object ["error" .= ("invalid issue projection" :: Text)]

relationJson :: Text -> Text -> [SqlValue] -> Value
relationJson direction endpoint [SqlText kind, SqlText identifier] = object
  ["direction" .= direction, "kind" .= kind, AesonKey.fromText endpoint .= identifier]
relationJson direction _ values = object
  ["direction" .= direction, "error" .= ("invalid relation projection" :: Text),
   "values" .= map sqlJson values]

sqlJson :: SqlValue -> Value
sqlJson SqlNull = Aeson.Null
sqlJson (SqlInteger value) = Aeson.toJSON value
sqlJson (SqlReal value) = Aeson.toJSON value
sqlJson (SqlText value) = Aeson.toJSON value
sqlJson (SqlBlob _) = Aeson.String "<binary>"

sqlText :: SqlValue -> Text
sqlText SqlNull = ""
sqlText (SqlInteger value) = Text.pack (show value)
sqlText (SqlReal value) = Text.pack (show value)
sqlText (SqlText value) = value
sqlText (SqlBlob _) = "<binary>"

shortValue :: Value -> Text
shortValue = Text.decodeUtf8 . canonicalJson

humanValue :: Value -> Text
humanValue (Aeson.Object fields) = Text.intercalate "\n"
  [renderField (AesonKey.toText key) value |
    (key, value) <- sortOn (AesonKey.toText . fst) (AesonKeyMap.toList fields)]
 where
  renderField key (Aeson.String value)
    | "\n" `Text.isInfixOf` value = key <> ":\n" <> indent value
    | otherwise = key <> ": " <> value
  renderField key (Aeson.Array values)
    | null items = key <> ": (none)"
    | otherwise = key <> ":\n" <> Text.intercalate "\n" (map ("  - " <>) items)
   where
    items = map renderCompact (foldr (:) [] values)
  renderField key value = key <> ": " <> renderCompact value
  renderCompact (Aeson.String value) = Text.replace "\n" " ↵ " value
  renderCompact value = Text.decodeUtf8 (LBS.toStrict (Aeson.encode value))
  indent = Text.unlines . map ("  " <>) . Text.lines
humanValue value = Text.decodeUtf8 (LBS.toStrict (Aeson.encode value))

renderMarkdown :: [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> Text
renderMarkdown issues docs secrets = Text.unlines $
  ["# Gremlin export", "", "## Issues", ""] <>
  concatMap issueBlock issues <>
  ["## Documents", ""] <> concatMap docBlock docs <>
  ["## Secret metadata", ""] <> map secretLine secrets
 where
  issueBlock (SqlText identifier : SqlText title : SqlText body : SqlText status : _) =
    ["### " <> title <> " (`" <> identifier <> "`)", "", "Status: " <> status, "", body, ""]
  issueBlock _ = []
  docBlock [SqlText _, SqlText path, SqlText title, SqlText content, _] =
    ["### " <> (if Text.null title then path else title), "", "Path: `" <> path <> "`", "", content, ""]
  docBlock _ = []
  secretLine (SqlText name : _) = "- `" <> name <> "`"
  secretLine _ = ""

resolveCommandSchema :: [Text] -> CommandSchema -> Either Text CommandSchema
resolveCommandSchema [] schema = Right schema
resolveCommandSchema (segment : rest) schema = case filter matches (schemaCommandSubcommands schema) of
  [child] -> resolveCommandSchema rest child
  [] -> Left ("unknown command path segment: " <> segment)
  _ -> Left ("ambiguous command path segment: " <> segment)
 where
  matches child = schemaCommandName child == segment ||
    any ((== segment) . schemaCommandAliasName) (schemaCommandAliases child)

governanceHeadPath :: TrustContext -> IO FilePath
governanceHeadPath context = do
  home <- gremlinHomeDirectory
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
    value <- either (ioError . userError) pure (decodeJsonStrict bytes :: Either String Value)
    either (ioError . userError) pure (AesonTypes.parseEither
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
  Just pending -> ioError (userError
    ("an interrupted governance transition must be repaired from " <>
      governancePendingClone pending <> " before changing trust"))

readGovernanceHeadAt :: FilePath -> IO (Maybe Text)
readGovernanceHeadAt path = do
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (ioError . userError . show) (pure . Text.strip) (Text.decodeUtf8' bytes)
    if not (validDocumentId value)
      then ioError (userError "local governance checkpoint is malformed; run `gremlin doctor --repair`")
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
    ioError (userError
      "this clone is behind the local governance checkpoint; synchronize it before writing")

validateGovernanceForWrite :: TrustContext -> IO ()
validateGovernanceForWrite context = do
  path <- governanceHeadPath context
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
advanceGovernanceHead _repo context = do
  path <- governanceHeadPath context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    ensureNoGovernancePending path
    validateGovernanceHead path context
    writeGovernanceHeadAt path context

anchorPath :: Repository -> TrustContext -> IO FilePath
anchorPath repo context = do
  home <- gremlinHomeDirectory
  cloneId <- encodeBase64Url <$> sha256 (Text.encodeUtf8 (Text.pack (repositoryCommonGitDir repo)))
  pure (home </> ".gremlin" </> "repos" </>
    Text.unpack (trustStateRepository (trustContextState context)) </> "clones" </>
    Text.unpack cloneId </> "anchor.json")

readAnchor :: Repository -> TrustContext -> IO (Maybe RollbackAnchor)
readAnchor repo context = do
  path <- anchorPath repo context
  readAnchorAt context path

readAnchorAt :: TrustContext -> FilePath -> IO (Maybe RollbackAnchor)
readAnchorAt context path = do
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (ioError . userError) pure (decodeJsonStrict bytes :: Either String Value)
    either (ioError . userError) pure (AesonTypes.parseEither
      (withObject "rollback anchor" $ \fields -> do
        rejectUnknownFields "rollback anchor" ["format", "repository", "trust", "data_frontier", "reason"] fields
        format <- fields .: "format"
        unless (format == (2 :: Int)) (fail "unsupported rollback-anchor format")
        repository <- fields .: "repository"
        unless (repository == trustStateRepository (trustContextState context))
          (fail "rollback anchor belongs to another repository")
        Just <$> (RollbackAnchor <$> fields .: "trust" <*> fields .: "data_frontier" <*> fields .:? "reason")) value)

validateAnchor :: Repository -> TrustContext -> IO ()
validateAnchor repo context = readAnchor repo context >>= \case
  Nothing -> pure ()
  Just anchored -> validateAnchorValue repo context anchored

rollbackAnchorRevision :: Repository -> TrustContext -> IO Text
rollbackAnchorRevision repo context = readAnchor repo context >>= \case
  Nothing -> pure "missing"
  Just anchored -> rollbackAnchorDigest context anchored

rollbackAnchorDigest :: TrustContext -> RollbackAnchor -> IO Text
rollbackAnchorDigest context anchored = encodeBase64Url <$> sha256 (canonicalJson (object
    [ "repository" .= trustStateRepository (trustContextState context)
    , "trust" .= rollbackAnchorTrust anchored
    , "data_frontier" .= rollbackAnchorData anchored
    , "reason" .= rollbackAnchorReason anchored
    ]))

validateAnchorValue :: Repository -> TrustContext -> RollbackAnchor -> IO ()
validateAnchorValue repo context anchored = do
  unless (Map.member (rollbackAnchorTrust anchored) (trustContextStates context)) $
    ioError (userError
      "trust history is older than the local rollback anchor; inspect with `gremlin admin anchor show` and explicitly accept only if expected")
  cached <- validateReachabilityCache repo context anchored
  unless cached (validateAnchorByHistory repo context anchored)

writeAnchor :: Repository -> TrustContext -> IO ()
writeAnchor repo context = writeAnchorWithReason repo context Nothing

writeAnchorWithReason :: Repository -> TrustContext -> Maybe Text -> IO ()
writeAnchorWithReason repo context reason = do
  path <- anchorPath repo context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    current <- readAnchorAt context path
    forM_ current (validateAnchorValue repo context)
    writeAnchorAt repo context path reason

replaceAnchor :: Repository -> TrustContext -> Maybe RollbackAnchor -> Maybe Text -> IO ()
replaceAnchor repo context expected reason = do
  path <- anchorPath repo context
  createDirectoryIfMissing True (takeDirectory path)
  withFileLock (path <> ".lock") Exclusive $ \_ -> do
    current <- readAnchorAt context path
    unless (current == expected) $
      ioError (userError "rollback anchor changed; inspect `gremlin admin anchor show` and retry")
    writeAnchorAt repo context path reason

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
  documentId bytes = either (ioError . userError) signedDocumentId (decodeSignedDocument bytes)

currentDataEvents :: Repository -> IO [(Text, Text)]
currentDataEvents repo = readEvents repo DataEvents >>= traverse location
 where
  location (objectId, bytes) = (, objectId) <$> documentId bytes
  documentId bytes = either (ioError . userError) signedDocumentId (decodeSignedDocument bytes)

validateReachabilityCache :: Repository -> TrustContext -> RollbackAnchor -> IO Bool
validateReachabilityCache repo context anchored = do
  path <- anchorPath repo context
  expected <- rollbackAnchorDigest context anchored
  readReachabilityCache path >>= \case
    Just cache
      | rollbackReachabilityAnchor cache == expected
      , map fst (rollbackReachabilityEvents cache) == rollbackAnchorData anchored -> do
          checked <- try (verifyReachabilityCache repo cache)
          pure (either (const False) id (checked :: Either IOException Bool))
    _ -> pure False

verifyReachabilityCache :: Repository -> RollbackReachability -> IO Bool
verifyReachabilityCache repo cache = do
  let locations = rollbackReachabilityEvents cache
  stored <- readRefDocumentsAt repo [(eventId, objectId) | (eventId, objectId) <- locations]
  identifiers <- traverse (\(eventId, _objectId, bytes) -> do
    document <- either (ioError . userError) pure (decodeSignedDocument bytes)
    actual <- signedDocumentId document
    pure (eventId == actual)) stored
  if not (and identifiers) then pure False else do
    currentTips <- map snd <$> listRefTips repo "refs/gremlin/data/"
    and <$> traverse (\(_eventId, anchoredObject) ->
      anyMIO (commitDescendsFrom repo anchoredObject) currentTips) locations

validateAnchorByHistory :: Repository -> TrustContext -> RollbackAnchor -> IO ()
validateAnchorByHistory repo context anchored = do
  reachable <- currentDataEvents repo
  let byIdentifier = Map.fromList reachable
      locations = traverse (\eventId -> (eventId,) <$> Map.lookup eventId byIdentifier)
        (rollbackAnchorData anchored)
  case locations of
    Nothing -> rollbackFailure
    Just found -> do
      path <- anchorPath repo context
      digest <- rollbackAnchorDigest context anchored
      writeReachabilityCache path (RollbackReachability digest found)

rollbackFailure :: IO a
rollbackFailure = ioError (userError
  "data history is older than the local rollback anchor; inspect with `gremlin admin anchor show` and explicitly accept only if expected")

readReachabilityCache :: FilePath -> IO (Maybe RollbackReachability)
readReachabilityCache anchor = do
  let path = anchor <> ".reachability.json"
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    decoded <- try $ do
      bytes <- BS.readFile path
      value <- either (ioError . userError) pure (decodeJsonStrict bytes :: Either String Value)
      either (ioError . userError) pure (AesonTypes.parseEither
        (withObject "rollback reachability cache" $ \fields -> do
          rejectUnknownFields "rollback reachability cache" ["format", "anchor", "events"] fields
          format <- fields .: "format"
          unless (format == (1 :: Int)) (fail "unsupported rollback reachability cache")
          RollbackReachability <$> fields .: "anchor" <*> fields .: "events") value)
    pure (either (const Nothing) Just (decoded :: Either IOException RollbackReachability))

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

anyMIO :: (a -> IO Bool) -> [a] -> IO Bool
anyMIO _ [] = pure False
anyMIO predicate (value : rest) = predicate value >>= \case
  True -> pure True
  False -> anyMIO predicate rest
