{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}

module Gremlin.Conversations
  ( ConversationSource (..)
  , allConversationSources
  , conversationSourceText
  , parseConversationSource
  , conversationSourceLabel
  , ConversationConfig (..)
  , ConversationSourcePaths (..)
  , ConversationMention (..)
  , ConversationTurn (..)
  , ConversationLink (..)
  , ConversationDetail (..)
  , ConversationIndexStats (..)
  , PeekTurnResult (..)
  , defaultConversationConfig
  , defaultConversationSourcePaths
  , conversationConfigPath
  , conversationsIndexPath
  , tryLoadConversationConfig
  , loadConversationConfig
  , saveConversationConfig
  , isRepoConversationsEnabled
  , encodeClaudeProjectDir
  , refreshRepoConversations
  , refreshRepoConversationsWith
  , refreshRepoConversationsWithMatcher
  , queryConversationMentions
  , queryConversationMentionsWithConfig
  , loadConversationDetail
  , loadConversationDetailFocused
  , loadConversationDetailFocusedWithConfig
  , loadConversationStats
  , clearRepoConversationIndex
  , findFirstLineContaining
  , peekConversationMention
  , peekConversationMentionWith
  , peekConversationMentionWithConfig
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Handler (..), IOException, catches, onException)
import Control.Monad (filterM, forM_, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAscii, isHexDigit, isLetter)
import Data.Int (Int64)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import qualified Data.Vector as Vector
import Gremlin.Conversations.Turns
import Gremlin.Conversations.Types
import Gremlin.Crypto (sha256)
import Gremlin.Database (Database, DatabaseError, SqlValue (..), databaseErrorMessage, execute, query, tryDatabaseOrIO, withDatabase, withReadOnlyDatabase)
import Gremlin.FileIndex
  ( RepoRefMatcher
  , lineMightMatchJsonBytes
  , loadRepoRefMatcher
  , lookupUniqueCommit
  , matcherDigest
  , matcherIsEmpty
  , scanBlockMentions
  )
import Gremlin.Repository (Repository (..), discoverRepository, gitText)
import Gremlin.Types (ErrorCode (..), GremlinError, throwGremlinError)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , getModificationTime
  , listDirectory
  )
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>), dropExtension, isAbsolute, makeRelative, normalise,
  splitDirectories, takeDirectory, takeExtension, takeFileName)
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)
import System.IO.Error (tryIOError)
#ifndef mingw32_HOST_OS
import System.Posix.Files (fileID, getFileStatus)
#endif

tryRepoIO :: IO a -> IO (Either Text a)
tryRepoIO action =
  (Right <$> action) `catches`
    [ Handler (\(err :: GremlinError) -> pure (Left (Text.pack (show err))))
    , Handler (\(err :: DatabaseError) -> pure (Left (databaseErrorMessage err)))
    , Handler (\(err :: IOException) -> pure (Left (Text.pack (show err))))
    ]

withConversationIndexWriter :: FilePath -> IO a -> IO a
withConversationIndexWriter path action =
  withFileLock (path <> ".lock") Exclusive (const action)

convIndexSchemaVersion :: Text
convIndexSchemaVersion = "9"

maxCommitsPerConversation :: Int
maxCommitsPerConversation = 50

initializeConvIndexSchema :: Database -> IO ()
initializeConvIndexSchema db = do
  execute db "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)" []
  current <- hasCurrentConversationSchema db
  when (not current) $ do
    execute db "BEGIN IMMEDIATE" []
    let rebuild = do
          execute db "DROP TABLE IF EXISTS conversation_mentions" []
          execute db "DROP TABLE IF EXISTS conversations" []
          execute db "DROP TABLE IF EXISTS source_watermarks" []
          execute db "DROP TABLE IF EXISTS repo_matcher_digests" []
          execute db
            ("CREATE TABLE repo_matcher_digests (" <>
             "repo_id TEXT PRIMARY KEY, digest TEXT NOT NULL)") []
          execute db
            ("CREATE TABLE source_watermarks (" <>
             "repo_id TEXT NOT NULL, source TEXT NOT NULL, conv_id TEXT NOT NULL, source_key TEXT NOT NULL, inode INTEGER NOT NULL, " <>
             "size_bytes INTEGER NOT NULL, mtime_ns INTEGER NOT NULL, scanned_offset INTEGER NOT NULL, " <>
             "header_hash BLOB, last_scanned_at INTEGER NOT NULL, PRIMARY KEY(repo_id, source, conv_id, source_key))") []
          execute db
            ("CREATE TABLE conversations (" <>
             "source TEXT NOT NULL, conv_id TEXT NOT NULL, repo_id TEXT NOT NULL, repo_root TEXT NOT NULL, " <>
             "title TEXT NOT NULL, status TEXT NOT NULL, archived INTEGER NOT NULL DEFAULT 0, " <>
             "pinned INTEGER NOT NULL DEFAULT 0, created_at TEXT, last_messaged_at TEXT, last_opened_at TEXT, " <>
             "git_branch TEXT, worktree_path TEXT, model TEXT, parent_conv_id TEXT, " <>
             "is_subagent INTEGER NOT NULL DEFAULT 0, provider_source TEXT, provider_conv_id TEXT, " <>
             "source_path TEXT, step_count INTEGER, tokens_used INTEGER, " <>
             "spawn_parent_conv_id TEXT, PRIMARY KEY(repo_id, source, conv_id))") []
          execute db "CREATE INDEX idx_conv_repo ON conversations(repo_id, last_messaged_at DESC)" []
          execute db "CREATE INDEX idx_conv_spawn_parent ON conversations(repo_id, source, spawn_parent_conv_id)" []
          execute db
            ("CREATE TABLE conversation_mentions (" <>
             "source TEXT NOT NULL, conv_id TEXT NOT NULL, repo_id TEXT NOT NULL, " <>
             "target_type TEXT NOT NULL, target_id TEXT NOT NULL, " <>
             "first_byte_offset INTEGER, first_byte_len INTEGER, first_line_hash BLOB, " <>
             "first_record_id TEXT, first_role TEXT, first_at TEXT, last_at TEXT, " <>
             "mention_count INTEGER NOT NULL DEFAULT 1, snippet TEXT NOT NULL, " <>
             "PRIMARY KEY(repo_id, source, conv_id, target_type, target_id))") []
          execute db "CREATE INDEX idx_conv_mentions_target ON conversation_mentions(repo_id, target_type, target_id)" []
          execute db "INSERT OR REPLACE INTO meta(key,value) VALUES ('schema_version',?)" [SqlText convIndexSchemaVersion]
          execute db "COMMIT" []
    rebuild `onException` (tryDatabaseOrIO (execute db "ROLLBACK" []) >> pure ())

hasCurrentConversationSchema :: Database -> IO Bool
hasCurrentConversationSchema db =
  (== [[SqlText convIndexSchemaVersion]]) <$> query db "SELECT value FROM meta WHERE key='schema_version'" []

withCurrentConversationIndex :: FilePath -> a -> (Database -> IO a) -> IO a
withCurrentConversationIndex path unavailable action = do
  result <- tryDatabaseOrIO $ withReadOnlyDatabase path $ \db -> do
    current <- hasCurrentConversationSchema db
    if current then action db else pure unavailable
  pure (either (const unavailable) id result)

-- | Refresh local conversation index for a repository using default tool paths
-- and @~/.gremlin/serve.json@.
refreshRepoConversations :: Repository -> Database -> Text -> [FilePath] -> IO Int
refreshRepoConversations repo projectionDb repoId worktreeRoots = do
  matcher <- loadRepoRefMatcher repo projectionDb
  refreshRepoConversationsWithMatcher repo matcher repoId worktreeRoots

-- | Refresh using an already-loaded 'RepoRefMatcher' so projection DB locks
-- can be released before scanning local conversation histories.
refreshRepoConversationsWithMatcher :: Repository -> RepoRefMatcher -> Text -> [FilePath] -> IO Int
refreshRepoConversationsWithMatcher repo matcher repoId worktreeRoots = do
  cfg <- loadConversationConfig
  if not (isRepoConversationsEnabled cfg repoId)
    then pure 0
    else do
      paths <- defaultConversationSourcePaths
      refreshRepoConversationsWithMatcherAndPaths loadConversationConfig paths repo matcher repoId worktreeRoots

refreshRepoConversationsWith
  :: ConversationConfig -> ConversationSourcePaths -> Repository -> Database -> Text -> [FilePath] -> IO Int
refreshRepoConversationsWith cfg paths repo projectionDb repoId worktreeRoots
  | not (isRepoConversationsEnabled cfg repoId) = pure 0
  | otherwise = do
      matcher <- loadRepoRefMatcher repo projectionDb
      refreshRepoConversationsWithMatcherAndPaths (pure cfg) paths repo matcher repoId worktreeRoots

refreshRepoConversationsWithMatcherAndPaths
  :: IO ConversationConfig -> ConversationSourcePaths -> Repository -> RepoRefMatcher -> Text -> [FilePath] -> IO Int
refreshRepoConversationsWithMatcherAndPaths readConfig paths repo matcher repoId worktreeRoots
  | matcherIsEmpty matcher = pure 0
  | otherwise = do
      createDirectoryIfMissing True (takeDirectory (pathsIndexDb paths))
      canonMain <- canonicalizePath (repositoryRoot repo)
      allRoots <- conversationWorktreeRoots repo worktreeRoots
      workspaceOwner <- newConversationWorkspaceOwner repo allRoots
      originUrl <- either (const Nothing) (Just . normalizeGitUrl . Text.strip) <$>
        tryRepoIO (gitText repo ["remote", "get-url", "origin"])
      withConversationIndexWriter (pathsIndexDb paths) $ do
        sources <- flip enabledConversationSources repoId <$> readConfig
        if null sources
          then pure 0
          else withDatabase (pathsIndexDb paths) Nothing $ \idxDb -> do
            initializeConvIndexSchema idxDb
            digestRows <- query idxDb
              "SELECT digest FROM repo_matcher_digests WHERE repo_id=?" [SqlText repoId]
            let forceReset = digestRows /= [[SqlText (matcherDigest matcher)]]
            codexCount <- if "codex" `elem` sources
              then indexCodexRepo forceReset paths idxDb matcher repoId canonMain workspaceOwner originUrl
              else pure 0
            claudeCount <- if "claude" `elem` sources
              then indexClaudeRepo forceReset paths idxDb matcher repoId canonMain allRoots workspaceOwner
              else pure 0
            agCount <- if "antigravity" `elem` sources
              then indexAntigravityRepo forceReset paths idxDb matcher repoId canonMain workspaceOwner
              else pure 0
            t3Count <- if "t3" `elem` sources
              then indexT3Repo forceReset paths idxDb matcher repoId canonMain workspaceOwner
              else pure 0
            execute idxDb
              "INSERT OR REPLACE INTO repo_matcher_digests(repo_id,digest) VALUES (?,?)"
              [SqlText repoId, SqlText (matcherDigest matcher)]
            pure (codexCount + claudeCount + agCount + t3Count)

conversationWorktreeRoots :: Repository -> [FilePath] -> IO [FilePath]
conversationWorktreeRoots repo extraRoots = do
  inventory <- tryRepoIO (gitText repo ["worktree", "list", "--porcelain", "-z"])
  let listed = either (const []) (mapMaybe worktreePath . Text.splitOn "\NUL\NUL") inventory
      roots = repositoryRoot repo : extraRoots <> map Text.unpack listed
  existing <- filterM doesDirectoryExist roots
  canonical <- mapM (\path -> either (const path) id <$> tryIOError (canonicalizePath path)) existing
  pure (Set.toList (Set.fromList (existing <> canonical)))
 where
  worktreePath block = case Text.splitOn "\NUL" block of
    first : flags | "bare" `notElem` flags && not (any ("prunable" `Text.isPrefixOf`) flags) ->
      Text.stripPrefix "worktree " first
    _ -> Nothing

newConversationWorkspaceOwner :: Repository -> [FilePath] -> IO (Text -> IO (Maybe Bool))
newConversationWorkspaceOwner repo roots = do
  known <- newIORef (Map.fromList [(normalise root, Just True) | root <- roots])
  let owner dir = do
        cache <- readIORef known
        case Map.lookup dir cache of
          Just result -> pure result
          Nothing -> do
            let parent = takeDirectory dir
            hasGit <- doesPathExist (dir </> ".git")
            result <- if hasGit
              then do
                checkout <- tryRepoIO (discoverRepository (Just dir))
                pure (either (const Nothing) (Just . (== repositoryCommonGitDir repo) . repositoryCommonGitDir) checkout)
              else if dir == parent then pure Nothing else owner parent
            modifyIORef' known (Map.insert dir result)
            pure result
  pure $ \cwd -> do
    let path = Text.unpack cwd
    if not (isAbsolute path)
      then pure Nothing
      else do
        let normalized = normalise path
        cache <- readIORef known
        case Map.lookup normalized cache of
          Just result -> pure result
          Nothing -> do
            canonical <- either (const normalized) normalise <$> tryIOError (canonicalizePath path)
            resolved <- owner canonical
            result <- case resolved of
              Nothing | canonical /= normalized -> owner normalized
              _ -> pure resolved
            modifyIORef' known (Map.insert normalized result)
            pure result

pruneVanishedConversations :: Database -> Text -> Text -> Set.Set Text -> IO Int
pruneVanishedConversations idxDb repoId source activeIds = do
  rows <- query idxDb
    "SELECT conv_id FROM conversations WHERE repo_id=? AND source=?"
    [SqlText repoId, SqlText source]
  let staleIds = [cid | [SqlText cid] <- rows, Set.notMember cid activeIds]
  removed <- mapM (\cid -> fromEnum <$> forgetConversation idxDb repoId source cid Nothing) staleIds
  pure (sum removed)

-- ============================================================================
-- Adapter 1: Codex (~/.codex/state_5.sqlite + rollout .jsonl)
-- ============================================================================

data CodexThreadRow = CodexThreadRow
  { cxId :: !Text
  , cxRolloutPath :: !FilePath
  , cxCwd :: !Text
  , cxTitle :: !Text
  , cxArchived :: !Bool
  , cxPinned :: !Bool
  , cxCreatedAt :: !(Maybe Text)
  , cxUpdatedAt :: !(Maybe Text)
  , cxRecencyAt :: !(Maybe Text)
  , cxBranch :: !(Maybe Text)
  , cxGitSha :: !(Maybe Text)
  , cxOriginUrl :: !(Maybe Text)
  , cxModel :: !(Maybe Text)
  , cxTokensUsed :: !(Maybe Int64)
  , cxParentId :: !(Maybe Text)
  , cxSpawnParentId :: !(Maybe Text)
  , cxIsSubagent :: !Bool
  }

indexCodexRepo
  :: Bool -> ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath
  -> (Text -> IO (Maybe Bool)) -> Maybe Text -> IO Int
indexCodexRepo forceReset paths idxDb matcher repoId canonMain workspaceOwner originUrl = do
  let stateDbPath = pathsCodexDir paths </> "state_5.sqlite"
  exists <- doesFileExist stateDbPath
  if not exists
    then pure 0
    else do
      rowsRes <- tryDatabaseOrIO $ withReadOnlyDatabase stateDbPath $ \cxDb -> do
        spawnRows <- either (const []) id <$> tryDatabaseOrIO
          (query cxDb "SELECT child_thread_id,parent_thread_id FROM thread_spawn_edges" [])
        let spawnParentMap = Map.fromList
              [(child, parent) | [SqlText child, SqlText parent] <- spawnRows]
        threadRows <- query cxDb
          ("SELECT id,COALESCE(rollout_path,''),COALESCE(cwd,''),COALESCE(NULLIF(name,''),NULLIF(title,''),COALESCE(first_user_message,''))," <>
           "COALESCE(archived,0),COALESCE(is_pinned,0),created_at,created_at_ms,updated_at,updated_at_ms,recency_at_ms," <>
           "git_branch,git_sha,git_origin_url,model,tokens_used,attached_thread_parent_id,agent_role," <>
           "COALESCE(source,''),COALESCE(thread_source,'') " <>
           "FROM threads ORDER BY COALESCE(updated_at_ms, updated_at * 1000, 0) DESC") []
        pure (parseCodexRows spawnParentMap threadRows)
      case rowsRes of
        Left _ -> pure 0
        Right threads -> do
          let parents = Map.fromList [(cxId th, th) | th <- threads, not (cxIsSubagent th)]
          matched <- filterM (matchesRepo parents) threads
          scanned <- mapM (\th -> do
            n <- indexCodexThread forceReset (pathsCodexDir paths) idxDb matcher repoId canonMain th
            when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
            pure n) matched
          pruned <- pruneVanishedConversations idxDb repoId "codex" (Set.fromList (map cxId matched))
          pure (sum scanned + pruned)
 where
  parseCodexRows spawnMap rawRows =
    let jsonParents = Map.fromList
          [ (tid, pid)
          | (SqlText tid : rest) <- rawRows
          , [SqlText srcTxt, _] <- [drop 17 rest]
          , Just pid <- [extractSubagentParent srcTxt]
          ]
        fullParentMap = Map.union spawnMap jsonParents
        interactiveIds = Set.fromList
          [ tid
          | (SqlText tid : rest) <- rawRows
          , [SqlText srcTxt, SqlText thSrc] <- [drop 17 rest]
          , isInteractiveCodexThread srcTxt thSrc
          ]
        resolveRoot visited tid = case Map.lookup tid fullParentMap of
          Nothing -> tid
          Just pid
            | Set.member pid visited -> tid
            | otherwise -> resolveRoot (Set.insert tid visited) pid
    in catMaybes (map (parseOne fullParentMap interactiveIds resolveRoot) rawRows)

  isInteractiveCodexThread srcTxt thSrc
    | srcTxt == "exec" = False
    | "{" `Text.isPrefixOf` srcTxt = False
    | thSrc `elem` ["guardian_review", "subagent"] = False
    | otherwise = True

  extractSubagentParent srcTxt
    | not ("{" `Text.isPrefixOf` srcTxt) = Nothing
    | otherwise = case eitherDecodeStrict' (Text.encodeUtf8 srcTxt) of
        Right (Object rootObj) -> case KeyMap.lookup "subagent" rootObj of
          Just (Object subObj) -> case KeyMap.lookup "thread_spawn" subObj of
            Just (Object spObj) -> lookupStr "parent_thread_id" spObj
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing

  parseOne fullParentMap interactiveIds resolveRoot
    [ SqlText tid, SqlText rpath, SqlText cwdTxt, SqlText rawTitle
    , archVal, pinVal, crSec, crMs, upSec, upMs, recMs
    , brVal, shaVal, urlVal, modVal, tokVal, attParent, roleVal
    , SqlText srcTxt, SqlText thSrc
    ]
    | Text.null tid = Nothing
    | isInteractiveCodexThread srcTxt thSrc =
        let title = cleanTitle rawTitle ("Codex thread " <> Text.take 8 tid)
        in Just CodexThreadRow
            { cxId = tid
            , cxRolloutPath = Text.unpack rpath
            , cxCwd = cwdTxt
            , cxTitle = title
            , cxArchived = sqlInt archVal /= 0
            , cxPinned = sqlInt pinVal /= 0
            , cxCreatedAt = epochToIso crMs crSec
            , cxUpdatedAt = epochToIso upMs upSec
            , cxRecencyAt = epochToIso recMs SqlNull
            , cxBranch = nonEmptySqlText brVal
            , cxGitSha = nonEmptySqlText shaVal
            , cxOriginUrl = nonEmptySqlText urlVal
            , cxModel = nonEmptySqlText modVal
            , cxTokensUsed = sqlMaybeInt tokVal
            , cxParentId = nonEmptySqlText attParent
            , cxSpawnParentId = Nothing
            , cxIsSubagent = False
            }
    | Just (directParent, rootParent) <-
        (Map.lookup tid fullParentMap `orElseMaybe` nonEmptySqlText attParent) >>= \p ->
          let rootId = resolveRoot Set.empty p
          in if Set.member rootId interactiveIds then Just (p, rootId) else Nothing
    , thSrc /= "guardian_review" =
        let _ = roleVal
            title = cleanTitle rawTitle ("Codex subagent " <> Text.take 8 tid)
        in Just CodexThreadRow
            { cxId = tid
            , cxRolloutPath = Text.unpack rpath
            , cxCwd = cwdTxt
            , cxTitle = title
            , cxArchived = sqlInt archVal /= 0
            , cxPinned = False
            , cxCreatedAt = epochToIso crMs crSec
            , cxUpdatedAt = epochToIso upMs upSec
            , cxRecencyAt = epochToIso recMs SqlNull
            , cxBranch = nonEmptySqlText brVal
            , cxGitSha = nonEmptySqlText shaVal
            , cxOriginUrl = nonEmptySqlText urlVal
            , cxModel = nonEmptySqlText modVal
            , cxTokensUsed = sqlMaybeInt tokVal
            , cxParentId = Just rootParent
            , cxSpawnParentId = Just directParent
            , cxIsSubagent = True
            }
    | otherwise = Nothing
  parseOne _ _ _ _ = Nothing

  matchesRepo parents th = do
    ownership <- workspaceOwner (cxCwd th)
    case ownership of
      Just owned -> pure owned
      Nothing -> case cxParentId th >>= (`Map.lookup` parents) of
        Just parent | cxIsSubagent th -> do
          parentOwner <- workspaceOwner (cxCwd parent)
          pure (fromMaybe (originMatches parent || originMatches th) parentOwner)
        _ -> pure (originMatches th)

  originMatches th = case (originUrl, cxOriginUrl th) of
    (Just a, Just b) -> not (Text.null a) && a == normalizeGitUrl b
    _ -> False

indexCodexThread :: Bool -> FilePath -> Database -> RepoRefMatcher -> Text -> FilePath -> CodexThreadRow -> IO Int
indexCodexThread forceReset codexDir idxDb matcher repoId canonMain th = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let statusTxt = if cxArchived th then "archived" else "idle"
      rpath = cxRolloutPath th
  rpathValid <- if null rpath
    then pure False
    else do
      ex <- doesFileExist rpath
      if not ex then pure False else isConfinedUnder codexDir rpath
  let sourcePathText = if rpathValid then Just (Text.pack rpath) else Nothing
  upsertConversation idxDb
    "codex" (cxId th) repoId (Text.pack canonMain) (cxTitle th) statusTxt
    (cxArchived th) (cxPinned th) (cxCreatedAt th) (cxUpdatedAt th) (cxRecencyAt th)
    (cxBranch th) (nonEmptyText (cxCwd th)) (cxModel th) (cxParentId th) (cxIsSubagent th) (cxSpawnParentId th)
    Nothing Nothing sourcePathText Nothing (cxTokensUsed th)

  didScan <- if rpathValid
    then fst <$> scanJsonlConversation forceReset (\_ _ -> pure True) idxDb matcher "codex" (cxId th) repoId rpath nowSec parseCodexJsonlMeta
    else pure False

  metadataMentionAdded <- case cxGitSha th >>= \s -> lookupUniqueCommit matcher (Text.toLower s) of
    Just fullSha -> do
      existing <- query idxDb
        "SELECT 1 FROM conversation_mentions WHERE repo_id=? AND source='codex' AND conv_id=? AND target_type='commit' AND target_id=?"
        [SqlText repoId, SqlText (cxId th), SqlText fullSha]
      if null existing
        then do
          execute idxDb
            ("INSERT INTO conversation_mentions(source,conv_id,repo_id,target_type,target_id," <>
             "first_byte_offset,first_byte_len,first_line_hash,first_record_id,first_role,first_at,last_at,mention_count,snippet) " <>
             "VALUES ('codex',?,?,'commit',?,NULL,NULL,NULL,NULL,'session',?,?,1,?)")
            [ SqlText (cxId th), SqlText repoId, SqlText fullSha
            , maybe SqlNull SqlText (cxCreatedAt th), maybe SqlNull SqlText (cxUpdatedAt th)
            , SqlText ("Session started at commit " <> Text.take 10 fullSha)
            ]
          pure True
        else pure False
    Nothing -> pure False

  pure (if didScan || metadataMentionAdded then 1 else 0)

-- ============================================================================
-- Adapter 2: Claude Code (~/.claude/projects/<encoded-cwd> JSONL + sessions)
-- ============================================================================

encodeClaudeProjectDir :: FilePath -> Text
encodeClaudeProjectDir path =
  Text.map (\c -> if c == '/' || c == '\\' || c == ':' || c == '.' || c == '_' || c == ' ' then '-' else c)
    (Text.pack path)

data ClaudeLiveSession = ClaudeLiveSession
  { clsStatus :: !Text
  , clsName :: !(Maybe Text)
  , clsStartedAt :: !(Maybe Text)
  , clsUpdatedAt :: !(Maybe Text)
  , clsCwd :: !(Maybe Text)
  }

loadClaudeLiveSessions :: FilePath -> IO (Map.Map Text ClaudeLiveSession)
loadClaudeLiveSessions claudeDir = do
  let sessDir = claudeDir </> "sessions"
  exists <- doesDirectoryExist sessDir
  if not exists
    then pure Map.empty
    else do
      entries <- either (const []) id <$> tryIOError (listDirectory sessDir)
      parsed <- mapM (\name ->
        if takeExtension name /= ".json" then pure Nothing else do
          res <- tryIOError (BS.readFile (sessDir </> name))
          pure $ case res of
            Right bytes -> case eitherDecodeStrict' bytes of
              Right (Object obj) -> do
                sid <- lookupStr "sessionId" obj
                let st = fromMaybe "running" (lookupStr "status" obj)
                    nm = lookupStr "name" obj
                    started = lookupTimestampField "startedAt" obj
                    updated = lookupTimestampField "updatedAt" obj
                Just (sid, ClaudeLiveSession st nm started updated (lookupStr "cwd" obj))
              _ -> Nothing
            Left _ -> Nothing
        ) entries
      pure (Map.fromList (catMaybes parsed))

indexClaudeRepo
  :: Bool -> ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath -> [FilePath]
  -> (Text -> IO (Maybe Bool)) -> IO Int
indexClaudeRepo forceReset paths idxDb matcher repoId canonMain allRoots workspaceOwner = do
  let projectsDir = pathsClaudeDir paths </> "projects"
  exists <- doesDirectoryExist projectsDir
  if not exists
    then pure 0
    else do
      liveMap <- loadClaudeLiveSessions (pathsClaudeDir paths)
      liveWorkspaces <- filterM (fmap (== Just True) . workspaceOwner)
        (Set.toList (Set.fromList (mapMaybe clsCwd (Map.elems liveMap))))
      dirNamesRes <- tryIOError (listDirectory projectsDir)
      case dirNamesRes of
        Left _ -> pure 0
        Right dirNames -> do
          let encodedRoots = map encodeClaudeProjectDir allRoots
              candidates = encodedRoots <> map (encodeClaudeProjectDir . Text.unpack) liveWorkspaces
              matchesDir dirName =
                let d = Text.pack dirName
                in any (\enc -> d == enc || (enc <> "-") `Text.isPrefixOf` d) candidates
              matchingDirs = [projectsDir </> d | d <- dirNames, matchesDir d]
          fileEntries <- fmap concat $ mapM collectClaudeJsonlFiles matchingDirs
          confinedEntries <- filterM (\(fp, _) -> isConfinedUnder (pathsClaudeDir paths) fp) fileEntries
          let sortedFiles = sortOn (Down . snd) confinedEntries
          results <- mapM (\(fpath, mtimeUtc) -> do
            let verify = verifyClaudeWorkspace projectsDir encodedRoots workspaceOwner liveMap fpath
            (n, maybeId) <- indexClaudeFile forceReset verify idxDb matcher liveMap repoId canonMain fpath mtimeUtc
            when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
            pure (n, maybeId)) sortedFiles
          let activeIds = Set.fromList (mapMaybe snd results)
          pruned <- pruneVanishedConversations idxDb repoId "claude" activeIds
          pure (sum (map fst results) + pruned)

verifyClaudeWorkspace
  :: FilePath -> [Text] -> (Text -> IO (Maybe Bool)) -> Map.Map Text ClaudeLiveSession
  -> FilePath -> Bool -> Handle -> IO Bool
verifyClaudeWorkspace projectsDir encodedRoots workspaceOwner liveMap fpath isAppend handle = do
  cwd <- readClaudeWorkspaceHint handle
  let sid = Text.pack (dropExtension (takeFileName fpath))
      liveCwd = Map.lookup sid liveMap >>= clsCwd
  case cwd `orElseMaybe` liveCwd of
    Just path -> workspaceOwner path >>= maybe inParentWorkspace pure
    Nothing
      | isAppend -> pure True
      | otherwise -> case splitDirectories (makeRelative projectsDir fpath) of
          project : _ | Text.pack project `elem` encodedRoots -> pure True
          _ -> inParentWorkspace
 where
  inParentWorkspace
    | takeFileName (takeDirectory fpath) /= "subagents" = pure False
    | otherwise = do
        let parentTranscript = takeDirectory (takeDirectory fpath) <> ".jsonl"
        parentCwd <- tryIOError (withBinaryFile parentTranscript ReadMode readClaudeWorkspaceHint)
        case parentCwd of
          Right (Just path) -> (== Just True) <$> workspaceOwner path
          _ -> pure False

readClaudeWorkspaceHint :: Handle -> IO (Maybe Text)
readClaudeWorkspaceHint handle = do
  hSeek handle AbsoluteSeek 0
  bytes <- BS.hGet handle (256 * 1024)
  let linesInPrefix = maybe [] (\n -> BS.split 10 (BS.take n bytes)) (BS.elemIndexEnd 10 bytes)
      cwdFromLine line
        | BS.isInfixOf "\"cwd\"" line = case eitherDecodeStrict' line of
            Right (Object obj) -> lookupStr "cwd" obj >>= nonEmptyText
            _ -> Nothing
        | otherwise = Nothing
  pure (listToMaybe (mapMaybe cwdFromLine linesInPrefix))

collectClaudeJsonlFiles :: FilePath -> IO [(FilePath, UTCTime)]
collectClaudeJsonlFiles dir = do
  entries <- either (const []) id <$> tryIOError (listDirectory dir)
  fmap concat $ mapM (\name -> do
    let full = dir </> name
    if takeExtension name == ".jsonl"
      then do
        mRes <- tryIOError (getModificationTime full)
        pure (either (const []) (\t -> [(full, t)]) mRes)
      else do
        isDir <- doesDirectoryExist full
        if isDir && name /= "memory"
          then do
            subEntries <- either (const []) id <$> tryIOError (listDirectory full)
            let subagentDir = full </> "subagents"
            hasSub <- doesDirectoryExist subagentDir
            direct <- fmap concat $ mapM (\sn ->
              if takeExtension sn /= ".jsonl" then pure [] else do
                mRes <- tryIOError (getModificationTime (full </> sn))
                pure (either (const []) (\t -> [(full </> sn, t)]) mRes)) subEntries
            nested <- if hasSub
              then do
                saEntries <- either (const []) id <$> tryIOError (listDirectory subagentDir)
                fmap concat $ mapM (\sn ->
                  if takeExtension sn /= ".jsonl" then pure [] else do
                    mRes <- tryIOError (getModificationTime (subagentDir </> sn))
                    pure (either (const []) (\t -> [(subagentDir </> sn, t)]) mRes)) saEntries
              else pure []
            pure (direct <> nested)
          else pure []
    ) entries

indexClaudeFile
  :: Bool -> (Bool -> Handle -> IO Bool) -> Database -> RepoRefMatcher -> Map.Map Text ClaudeLiveSession
  -> Text -> FilePath -> FilePath -> UTCTime -> IO (Int, Maybe Text)
indexClaudeFile forceReset verify idxDb matcher liveMap repoId canonMain fpath mtimeUtc = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let convId = Text.pack (dropExtension (takeFileNameOnly fpath))
      mtimeIso = formatUtcIso mtimeUtc
      parentDirName = takeFileNameOnly (takeDirectory fpath)
      grandParentName = takeFileNameOnly (takeDirectory (takeDirectory fpath))
      isSubagentPath = parentDirName == "subagents"
      pathParentId = if isSubagentPath && not (null grandParentName) then Just (Text.pack grandParentName) else Nothing
  launchDescription <- if isSubagentPath
    then readClaudeSubagentDescription (dropExtension fpath <> ".meta.json")
    else pure Nothing

  -- Upsert conversation atomically INSIDE the same transaction as mentions & watermarks.
  let commitClaudeMeta scanMode meta = do
        let live = Map.lookup convId liveMap
            statusTxt = maybe "idle" (\l -> if clsStatus l == "idle" then "idle" else "running") live
            explicitTitle = (live >>= clsName) `orElseMaybe` cmaCustomTitle meta `orElseMaybe` cmaAgentName meta
              `orElseMaybe` launchDescription
            title = fromMaybe ("Claude session " <> Text.take 8 convId)
              (explicitTitle `orElseMaybe` cmaFirstPrompt meta `orElseMaybe` cmaLastPrompt meta)
            created = cmaCreatedAt meta `orElseMaybe` (live >>= clsStartedAt) `orElseMaybe` Just mtimeIso
            lastMsg = cmaLastMessagedAt meta `orElseMaybe` Just mtimeIso
            lastOpen = (live >>= clsUpdatedAt) `orElseMaybe` Just mtimeIso
            isSub = isSubagentPath || cmaIsSidechain meta
            parentId = if isSub then pathParentId `orElseMaybe` cmaParentSessionId meta else Nothing
        prevRows <- query idxDb
          "SELECT title,created_at,git_branch,worktree_path,model,step_count FROM conversations WHERE repo_id=? AND source='claude' AND conv_id=?"
          [SqlText repoId, SqlText convId]
        let (finalTitle, finalCreated, finalBranch, finalCwd, finalModel, finalSteps) = case (scanMode, prevRows) of
              (ScanAppended, [[SqlText pTitle, pCreated, pBranch, pCwd, pModel, pSteps]]) ->
                ( fromMaybe pTitle explicitTitle
                , nonEmptySqlText pCreated `orElseMaybe` created
                , cmaBranch meta `orElseMaybe` nonEmptySqlText pBranch
                , cmaCwd meta `orElseMaybe` nonEmptySqlText pCwd
                , cmaModel meta `orElseMaybe` nonEmptySqlText pModel
                , Just (fromMaybe 0 (sqlMaybeInt pSteps) + fromIntegral (cmaTurnCount meta))
                )
              _ ->
                -- Full reset or first scan: never double-count previous step_count!
                (title, created, cmaBranch meta, cmaCwd meta, cmaModel meta, Just (fromIntegral (cmaTurnCount meta)))
        upsertConversation idxDb
          "claude" convId repoId (Text.pack canonMain) (cleanTitle finalTitle ("Claude session " <> Text.take 8 convId))
          statusTxt False False finalCreated lastMsg lastOpen
          finalBranch finalCwd finalModel parentId isSub parentId
          Nothing Nothing (Just (Text.pack fpath)) finalSteps Nothing

  outcome <- scanJsonlConversationWithMeta forceReset verify idxDb matcher "claude" convId repoId fpath nowSec
    parseClaudeJsonlLine emptyClaudeMetaAcc updateClaudeMeta commitClaudeMeta
  case outcome of
    JsonlNotOwned removed -> pure (fromEnum removed, Nothing)
    JsonlUnchanged -> do
      case Map.lookup convId liveMap of
        Just live ->
          execute idxDb
            "UPDATE conversations SET status='running', last_opened_at=COALESCE(?, last_opened_at) WHERE repo_id=? AND source='claude' AND conv_id=?"
            [maybe SqlNull SqlText (clsUpdatedAt live), SqlText repoId, SqlText convId]
        Nothing ->
          execute idxDb
            "UPDATE conversations SET status='idle' WHERE repo_id=? AND source='claude' AND conv_id=? AND status='running'"
            [SqlText repoId, SqlText convId]
      pure (0, Just convId)
    JsonlScanned _ -> pure (1, Just convId)
    JsonlIoSkipped -> pure (0, Just convId)

readClaudeSubagentDescription :: FilePath -> IO (Maybe Text)
readClaudeSubagentDescription path = do
  bytes <- tryIOError (BS.readFile path)
  pure $ case bytes of
    Right raw | BS.length raw <= 65536, Right (Object obj) <- eitherDecodeStrict' raw ->
      lookupStr "description" obj >>= nonEmptyText . Text.strip
    _ -> Nothing

-- ============================================================================
-- Adapter 3: Antigravity (~/.gemini/antigravity/conversation_summaries.db + transcript.jsonl)
-- ============================================================================

data AntigravityConvRow = AntigravityConvRow
  { agId :: !Text
  , agTitle :: !Text
  , agStepCount :: !(Maybe Int64)
  , agLastModifiedAt :: !(Maybe Text)
  , agLastUserAt :: !(Maybe Text)
  , agWorkspacePaths :: ![Text]
  , agStatus :: !Text
  , agParentId :: !(Maybe Text)
  , agSpawnParentId :: !(Maybe Text)
  , agIsSubagent :: !Bool
  , agTranscriptPath :: !FilePath
  }

indexAntigravityRepo
  :: Bool -> ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath
  -> (Text -> IO (Maybe Bool)) -> IO Int
indexAntigravityRepo forceReset paths idxDb matcher repoId canonMain workspaceOwner = do
  let summaryDbPath = pathsAntigravityDir paths </> "conversation_summaries.db"
  exists <- doesFileExist summaryDbPath
  if not exists
    then pure 0
    else do
      rowsRes <- tryDatabaseOrIO $ withReadOnlyDatabase summaryDbPath $ \agDb -> do
        parentRows <- either (const []) id <$> tryDatabaseOrIO
          (query agDb "SELECT conversation_id,parent_id FROM conversation_parents" [])
        let parentTblMap = Map.fromList
              [(cid, pid) | [SqlText cid, SqlText pid] <- parentRows, not (Text.null pid)]
        summaryRows <- query agDb
          ("SELECT conversation_id,COALESCE(title,''),COALESCE(step_count,0)," <>
           "COALESCE(last_modified_time,''),COALESCE(workspace_uris,''),COALESCE(status,'')," <>
           "COALESCE(parent_conversation_id,''),COALESCE(nesting_depth,0)," <>
           "COALESCE(not_fully_idle,0),COALESCE(last_user_input_time,''),COALESCE(app_data_dir,'') " <>
           "FROM conversation_summaries ORDER BY last_modified_time DESC") []
        pure (parseAgRows (pathsAntigravityDir paths) parentTblMap summaryRows)
      case rowsRes of
        Left _ -> pure 0
        Right convs -> do
          let convMap = Map.fromList [(agId c, c) | c <- convs]
          matching <- filterM (matchesAgRepo convMap) convs
          scanned <- mapM (\c -> do
            n <- indexAntigravityConv forceReset (pathsAntigravityDir paths) idxDb matcher repoId canonMain c
            when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
            pure n) matching
          pruned <- pruneVanishedConversations idxDb repoId "antigravity" (Set.fromList (map agId matching))
          pure (sum scanned + pruned)
 where
  parseAgRows defaultAgDir parentTblMap rows =
    let directParentMap = Map.union parentTblMap $ Map.fromList
          [ (cid, pid)
          | [SqlText cid, _, _, _, _, _, SqlText pid, _, _, _, _] <- rows
          , not (Text.null pid)
          ]
        resolveRoot seen cid = case Map.lookup cid directParentMap of
          Just p | Set.notMember p seen -> resolveRoot (Set.insert cid seen) p
          _ -> cid
    in mapMaybe (parseOne defaultAgDir directParentMap resolveRoot) rows

  parseOne defaultAgDir directParentMap resolveRoot
    [ SqlText cid, SqlText rawTitle, stepVal, SqlText lastMod, SqlText wsUris
    , SqlText statusStr, SqlText directParentCol, depthVal, notIdleVal, SqlText lastUser, SqlText appDir
    ]
    | not (isSafeSingleSegment cid) = Nothing
    | otherwise =
        let mDirectParent = nonEmptyText directParentCol `orElseMaybe` Map.lookup cid directParentMap
            isSub = sqlInt depthVal > 0 || isJust mDirectParent
            mRootParent = fmap (resolveRoot (Set.singleton cid)) mDirectParent
            title = cleanTitle rawTitle ("Antigravity " <> Text.take 8 cid)
            wsPaths = parseWorkspaceUris wsUris
            isRunning = statusStr == "CASCADE_RUN_STATUS_RUNNING" || sqlInt notIdleVal /= 0
            stTxt = if isRunning then "running" else "idle"
            appDirStr = Text.unpack (Text.strip appDir)
            baseDir
              | null appDirStr = defaultAgDir
              | isAbsolute appDirStr = appDirStr
              | otherwise = takeDirectory defaultAgDir </> appDirStr
            transcriptPath = baseDir </> "brain" </> Text.unpack cid </> ".system_generated" </> "logs" </> "transcript.jsonl"
        in Just AntigravityConvRow
            { agId = cid
            , agTitle = title
            , agStepCount = sqlMaybeInt stepVal
            , agLastModifiedAt = normalizeAgTimestamp lastMod
            , agLastUserAt = normalizeAgTimestamp lastUser
            , agWorkspacePaths = wsPaths
            , agStatus = stTxt
            , agParentId = if isSub then mRootParent else Nothing
            , agSpawnParentId = if isSub then mDirectParent else Nothing
            , agIsSubagent = isSub
            , agTranscriptPath = transcriptPath
            }
  parseOne _ _ _ _ = Nothing

  matchesAgRepo convMap conv = do
    ownHit <- anyWorkspaceMatches (agWorkspacePaths conv)
    case ownHit of
      Just b -> pure b
      Nothing -> case agParentId conv >>= (`Map.lookup` convMap) of
        Just parent | agIsSubagent conv -> fromMaybe False <$> anyWorkspaceMatches (agWorkspacePaths parent)
        _ -> pure False

  anyWorkspaceMatches [] = pure Nothing
  anyWorkspaceMatches (p:ps) = do
    r <- workspaceOwner p
    case r of
      Just True -> pure (Just True)
      Just False -> do
        rest <- anyWorkspaceMatches ps
        pure (case rest of Just True -> Just True; _ -> Just False)
      Nothing -> anyWorkspaceMatches ps

indexAntigravityConv :: Bool -> FilePath -> Database -> RepoRefMatcher -> Text -> FilePath -> AntigravityConvRow -> IO Int
indexAntigravityConv forceReset agRoot idxDb matcher repoId canonMain conv = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let tpath = agTranscriptPath conv
      confinementRoot = takeDirectory agRoot
  tValid <- do
    ex <- doesFileExist tpath
    if not ex then pure False else isConfinedUnder confinementRoot tpath
  let srcPathTxt = if tValid then Just (Text.pack tpath) else Nothing
      lastMsg = agLastModifiedAt conv `orElseMaybe` agLastUserAt conv
      stepAgCreated (Just existing) _ = Just existing
      stepAgCreated Nothing rawLine =
        if BS.isInfixOf "\"created_at\"" rawLine
          then case eitherDecodeStrict' rawLine of
            Right (Object o) -> lookupStr "created_at" o >>= normalizeAgTimestamp
            _ -> Nothing
          else Nothing
      upsertWithCreated mTranscriptCreated = do
        prevRows <- query idxDb
          "SELECT created_at FROM conversations WHERE repo_id=? AND source='antigravity' AND conv_id=?"
          [SqlText repoId, SqlText (agId conv)]
        let prevCreated = case prevRows of
              [[crVal]] -> nonEmptySqlText crVal
              _ -> Nothing
            finalCreated = mTranscriptCreated `orElseMaybe` prevCreated `orElseMaybe` agLastUserAt conv
        upsertConversation idxDb
          "antigravity" (agId conv) repoId (Text.pack canonMain) (agTitle conv) (agStatus conv)
          False False finalCreated lastMsg (agLastModifiedAt conv)
          Nothing (listToMaybe (agWorkspacePaths conv)) Nothing (agParentId conv) (agIsSubagent conv) (agSpawnParentId conv)
          Nothing Nothing srcPathTxt (agStepCount conv) Nothing
  if not tValid
    then do
      upsertWithCreated Nothing
      pure 0
    else do
      outcome <- scanJsonlConversationWithMeta forceReset (\_ _ -> pure True) idxDb matcher
        "antigravity" (agId conv) repoId tpath nowSec parseAntigravityJsonlLine Nothing stepAgCreated
        (\_ mCreated -> upsertWithCreated mCreated)
      case outcome of
        JsonlScanned _ -> pure 1
        _ -> do
          upsertWithCreated Nothing
          pure 0

parseWorkspaceUris :: Text -> [Text]
parseWorkspaceUris raw =
  case eitherDecodeStrict' (Text.encodeUtf8 raw) of
    Right (Array arr) -> mapMaybe decodeUriVal (Vector.toList arr)
    _ -> maybe [] pure (decodeFileUri raw)
 where
  decodeUriVal (String u) = decodeFileUri u
  decodeUriVal _ = Nothing

decodeFileUri :: Text -> Maybe Text
decodeFileUri raw =
  let s = Text.strip raw
  in case Text.stripPrefix "file://" s of
       Just rest -> nonEmptyText (stripLeadingWindowsSlash (percentDecodeText rest))
       Nothing | "/" `Text.isPrefixOf` s || isAbsolute (Text.unpack s) -> nonEmptyText s
       _ -> Nothing
 where
  stripLeadingWindowsSlash t = case Text.unpack (Text.take 3 t) of
    ['/', drive, ':'] | isAscii drive && isLetter drive -> Text.drop 1 t
    _ -> t

percentDecodeText :: Text -> Text
percentDecodeText = decodeLenient . BS.pack . go . BS.unpack . Text.encodeUtf8
 where
  go [] = []
  go (37 : a : b : rest)
    | isHexDigit (toEnum (fromIntegral a)) && isHexDigit (toEnum (fromIntegral b)) =
        let hi = digitToInt (toEnum (fromIntegral a))
            lo = digitToInt (toEnum (fromIntegral b))
        in fromIntegral (hi * 16 + lo) : go rest
  go (c : rest) = c : go rest

normalizeAgTimestamp :: Text -> Maybe Text
normalizeAgTimestamp raw =
  let s0 = Text.strip raw
  in if Text.null s0 || "0001-" `Text.isPrefixOf` s0 || "1970-01-01" `Text.isPrefixOf` s0
       then Nothing
       else
         let s1 = Text.replace " " "T" (Text.take 19 s0)
         in if Text.length s1 == 19 then Just (s1 <> "Z") else nonEmptyText s0

-- ============================================================================
-- Adapter 4: T3 Code (~/.t3/userdata/statev2.sqlite or state.sqlite)
-- ============================================================================

data T3ThreadRow = T3ThreadRow
  { t3Id :: !Text
  , t3Title :: !Text
  , t3WorkspaceRoot :: !(Maybe Text)
  , t3WorktreePath :: !(Maybe Text)
  , t3Branch :: !(Maybe Text)
  , t3CreatedAt :: !(Maybe Text)
  , t3UpdatedAt :: !(Maybe Text)
  , t3Archived :: !Bool
  , t3Pinned :: !Bool
  , t3Status :: !Text
  , t3ProviderSource :: !(Maybe Text)
  , t3ProviderConvId :: !(Maybe Text)
  , t3ParentId :: !(Maybe Text)
  , t3SpawnParentId :: !(Maybe Text)
  , t3IsSubagent :: !Bool
  , t3IsV2 :: !Bool
  }

resolveT3DbPath :: FilePath -> IO (Maybe FilePath)
resolveT3DbPath t3Dir = do
  let v2 = t3Dir </> "userdata" </> "statev2.sqlite"
      v1 = t3Dir </> "userdata" </> "state.sqlite"
  hasV2 <- doesFileExist v2
  if hasV2
    then do
      ok <- isConfinedUnder t3Dir v2
      pure (if ok then Just v2 else Nothing)
    else do
      hasV1 <- doesFileExist v1
      if hasV1
        then do
          ok <- isConfinedUnder t3Dir v1
          pure (if ok then Just v1 else Nothing)
        else pure Nothing

readT3EnvironmentId :: FilePath -> IO (Maybe Text)
readT3EnvironmentId t3Dir = do
  let envFile = t3Dir </> "userdata" </> "environment-id"
  ok <- isConfinedUnder t3Dir envFile
  if not ok
    then pure Nothing
    else do
      res <- tryIOError (BS.readFile envFile)
      pure $ case res of
        Right bs -> nonEmptyText (Text.strip (decodeLenient bs))
        Left _ -> Nothing

indexT3Repo
  :: Bool -> ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath
  -> (Text -> IO (Maybe Bool)) -> IO Int
indexT3Repo forceReset paths idxDb matcher repoId canonMain workspaceOwner = do
  mDbPath <- resolveT3DbPath (pathsT3Dir paths)
  case mDbPath of
    Nothing -> pure 0
    Just t3DbPath -> do
      mEnvId <- readT3EnvironmentId (pathsT3Dir paths)
      forM_ mEnvId $ \eid ->
        execute idxDb "INSERT OR REPLACE INTO meta(key,value) VALUES ('t3_environment_id',?)" [SqlText eid]
      threadsRes <- tryDatabaseOrIO $ withReadOnlyDatabase t3DbPath loadT3Threads
      case threadsRes of
        Left _ -> pure 0
        Right threads -> do
          let threadMap = Map.fromList [(t3Id t, t) | t <- threads]
          matching <- filterM (matchesT3Repo threadMap) threads
          scanned <- mapM (\th -> do
            n <- indexT3Thread forceReset idxDb t3DbPath matcher repoId canonMain th
            when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
            pure n) matching
          pruned <- pruneVanishedConversations idxDb repoId "t3" (Set.fromList (map t3Id matching))
          pure (sum scanned + pruned)
 where
  matchesT3Repo threadMap th = do
    let pathsToCheck = catMaybes [t3WorktreePath th, t3WorkspaceRoot th]
    own <- checkPaths pathsToCheck
    case own of
      Just b -> pure b
      Nothing -> case t3ParentId th >>= (`Map.lookup` threadMap) of
        Just parent | t3IsSubagent th ->
          fromMaybe False <$> checkPaths (catMaybes [t3WorktreePath parent, t3WorkspaceRoot parent])
        _ -> pure False

  checkPaths [] = pure Nothing
  checkPaths (p:ps) = do
    r <- workspaceOwner p
    case r of
      Just True -> pure (Just True)
      Just False -> do
        rest <- checkPaths ps
        pure (case rest of Just True -> Just True; _ -> Just False)
      Nothing -> checkPaths ps

loadT3Threads :: Database -> IO [T3ThreadRow]
loadT3Threads t3Db = do
  tblRows <- query t3Db "SELECT name FROM sqlite_master WHERE type='table'" []
  let tables = Set.fromList [n | [SqlText n] <- tblRows]
  projRows <- if Set.member "projection_projects" tables
    then query t3Db "SELECT project_id,workspace_root FROM projection_projects WHERE deleted_at IS NULL" []
    else pure []
  let projMap = Map.fromList [(pid, root) | [SqlText pid, SqlText root] <- projRows]
  runtimeMap <- if Set.member "provider_session_runtime" tables
    then do
      rs <- either (const []) id <$> tryDatabaseOrIO
        (query t3Db "SELECT thread_id,provider_name,status,COALESCE(resume_cursor_json,'') FROM provider_session_runtime" [])
      pure $ Map.fromList
        [ (tid, (normalizeT3Provider pname, st, parseT3ResumeCursor cursorJson))
        | [SqlText tid, SqlText pname, SqlText st, SqlText cursorJson] <- rs
        ]
    else pure Map.empty
  v1SessMap <- if Set.member "projection_thread_sessions" tables
    then do
      rs <- either (const []) id <$> tryDatabaseOrIO
        (query t3Db "SELECT thread_id,COALESCE(provider_name,''),COALESCE(status,''),COALESCE(provider_thread_id,''),COALESCE(provider_session_id,'') FROM projection_thread_sessions" [])
      pure $ Map.fromList
        [ (tid, (normalizeT3Provider pname, st, nonEmptyText ptid `orElseMaybe` nonEmptyText psid))
        | [SqlText tid, SqlText pname, SqlText st, SqlText ptid, SqlText psid] <- rs
        ]
    else pure Map.empty
  v2ProvMap <- if Set.member "orchestration_v2_projection_provider_threads" tables
    then do
      rs <- either (const []) id <$> tryDatabaseOrIO
        (query t3Db "SELECT COALESCE(thread_id,''),provider,COALESCE(status,''),provider_thread_id FROM orchestration_v2_projection_provider_threads WHERE thread_id IS NOT NULL" [])
      pure $ Map.fromList
        [ (tid, (normalizeT3Provider pname, st, nonEmptyText ptid))
        | [SqlText tid, SqlText pname, SqlText st, SqlText ptid] <- rs
        , not (Text.null tid)
        ]
    else pure Map.empty

  v2Rows <- if Set.member "orchestration_v2_projection_threads" tables
    then either (const []) id <$> tryIOError
      (query t3Db
        ("SELECT thread_id,project_id,title,default_provider,COALESCE(active_provider_thread_id,'')," <>
         "created_at,updated_at,archived_at,payload_json " <>
         "FROM orchestration_v2_projection_threads WHERE deleted_at IS NULL ORDER BY updated_at DESC") [])
    else pure []
  if not (null v2Rows)
    then pure (parseV2Rows projMap runtimeMap v1SessMap v2ProvMap v2Rows)
    else if Set.member "projection_threads" tables
      then do
        v1Rows <- either (const []) id <$> tryIOError
          (query t3Db
            ("SELECT thread_id,project_id,title,COALESCE(branch,''),COALESCE(worktree_path,'')," <>
             "created_at,updated_at,archived_at " <>
             "FROM projection_threads WHERE deleted_at IS NULL ORDER BY updated_at DESC") [])
        pure (mapMaybe (parseV1Row projMap runtimeMap v1SessMap) v1Rows)
      else pure []
 where
  parseV2Rows projMap runtimeMap v1SessMap v2ProvMap rows =
    let parsed0 = mapMaybe (parseV2One projMap runtimeMap v1SessMap v2ProvMap) rows
        parentMap = Map.fromList [(t3Id t, p) | t <- parsed0, Just p <- [t3SpawnParentId t]]
        resolveRoot seen tid = case Map.lookup tid parentMap of
          Just p | Set.notMember p seen -> resolveRoot (Set.insert tid seen) p
          _ -> tid
    in [ if t3IsSubagent t
           then t {t3ParentId = fmap (resolveRoot (Set.singleton (t3Id t))) (t3SpawnParentId t)}
           else t
       | t <- parsed0
       ]

  parseV2One projMap runtimeMap v1SessMap v2ProvMap
    [ SqlText tid, SqlText pid, SqlText rawTitle, SqlText defProv, SqlText activeProvTid
    , SqlText crAt, SqlText upAt, archVal, SqlText payloadJson
    ] =
    let mPayload = case eitherDecodeStrict' (Text.encodeUtf8 payloadJson) of
          Right (Object o) -> Just o
          _ -> Nothing
        mWt = mPayload >>= lookupStr "worktreePath"
        mBr = mPayload >>= lookupStr "branch"
        pinned = isJust (mPayload >>= lookupStr "pinnedAt")
        mLineage = mPayload >>= \o -> case KeyMap.lookup "lineage" o of Just (Object lo) -> Just lo; _ -> Nothing
        isSub = (mLineage >>= lookupStr "relationshipToParent") == Just "subagent"
        mDirectParent = mLineage >>= lookupStr "parentThreadId"
        mRootFromJson = mLineage >>= lookupStr "rootThreadId"
        v2Prov = Map.lookup tid v2ProvMap
        rtProv = Map.lookup tid runtimeMap
        v1Prov = Map.lookup tid v1SessMap
        provSrc = (v2Prov >>= \(p, _, _) -> p)
          `orElseMaybe` (rtProv >>= \(p, _, _) -> p)
          `orElseMaybe` (v1Prov >>= \(p, _, _) -> p)
          `orElseMaybe` normalizeT3Provider defProv
        provId = nonEmptyText activeProvTid
          `orElseMaybe` (v2Prov >>= \(_, _, cid) -> cid)
          `orElseMaybe` (rtProv >>= \(_, _, cid) -> cid)
          `orElseMaybe` (v1Prov >>= \(_, _, cid) -> cid)
        rawSt = fromMaybe "idle" ((v2Prov >>= \(_, s, _) -> nonEmptyText s)
          `orElseMaybe` (rtProv >>= \(_, s, _) -> nonEmptyText s)
          `orElseMaybe` (v1Prov >>= \(_, s, _) -> nonEmptyText s))
        isArch = archVal /= SqlNull
        stTxt = if isArch then "archived" else if rawSt == "running" || rawSt == "active" then "running" else "idle"
    in Just T3ThreadRow
        { t3Id = tid
        , t3Title = cleanTitle rawTitle ("T3 thread " <> Text.take 8 tid)
        , t3WorkspaceRoot = Map.lookup pid projMap
        , t3WorktreePath = mWt
        , t3Branch = mBr
        , t3CreatedAt = nonEmptyText crAt
        , t3UpdatedAt = nonEmptyText upAt
        , t3Archived = isArch
        , t3Pinned = pinned
        , t3Status = stTxt
        , t3ProviderSource = provSrc
        , t3ProviderConvId = provId
        , t3ParentId = if isSub then mRootFromJson `orElseMaybe` mDirectParent else Nothing
        , t3SpawnParentId = if isSub then mDirectParent else Nothing
        , t3IsSubagent = isSub
        , t3IsV2 = True
        }
  parseV2One _ _ _ _ _ = Nothing

  parseV1Row projMap runtimeMap v1SessMap
    [ SqlText tid, SqlText pid, SqlText rawTitle, SqlText brTxt, SqlText wtTxt
    , SqlText crAt, SqlText upAt, archVal
    ] =
    let rtProv = Map.lookup tid runtimeMap
        v1Prov = Map.lookup tid v1SessMap
        provSrc = (rtProv >>= \(p, _, _) -> p) `orElseMaybe` (v1Prov >>= \(p, _, _) -> p)
        provId = (rtProv >>= \(_, _, cid) -> cid) `orElseMaybe` (v1Prov >>= \(_, _, cid) -> cid)
        rawSt = fromMaybe "idle" ((v1Prov >>= \(_, s, _) -> nonEmptyText s) `orElseMaybe` (rtProv >>= \(_, s, _) -> nonEmptyText s))
        isArch = archVal /= SqlNull
        stTxt = if isArch then "archived" else if rawSt == "running" || rawSt == "active" then "running" else "idle"
    in Just T3ThreadRow
        { t3Id = tid
        , t3Title = cleanTitle rawTitle ("T3 thread " <> Text.take 8 tid)
        , t3WorkspaceRoot = Map.lookup pid projMap
        , t3WorktreePath = nonEmptyText wtTxt
        , t3Branch = nonEmptyText brTxt
        , t3CreatedAt = nonEmptyText crAt
        , t3UpdatedAt = nonEmptyText upAt
        , t3Archived = isArch
        , t3Pinned = False
        , t3Status = stTxt
        , t3ProviderSource = provSrc
        , t3ProviderConvId = provId
        , t3ParentId = Nothing
        , t3SpawnParentId = Nothing
        , t3IsSubagent = False
        , t3IsV2 = False
        }
  parseV1Row _ _ _ _ = Nothing

normalizeT3Provider :: Text -> Maybe Text
normalizeT3Provider raw =
  let lo = Text.toLower (Text.strip raw)
  in if "codex" `Text.isInfixOf` lo then Just "codex"
     else if "claude" `Text.isInfixOf` lo then Just "claude"
     else Nothing

parseT3ResumeCursor :: Text -> Maybe Text
parseT3ResumeCursor raw = case eitherDecodeStrict' (Text.encodeUtf8 raw) of
  Right (Object obj) ->
    lookupStr "threadId" obj `orElseMaybe` lookupStr "sessionId" obj `orElseMaybe` lookupStr "conversationId" obj
  _ -> Nothing

indexT3Thread :: Bool -> Database -> FilePath -> RepoRefMatcher -> Text -> FilePath -> T3ThreadRow -> IO Int
indexT3Thread forceReset idxDb t3DbPath matcher repoId canonMain th = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let tid = t3Id th
      srcKey = "t3:" <> tid
      stampBytes = Text.encodeUtf8 (fromMaybe "" (t3UpdatedAt th))
  stampHash <- BS.take 8 <$> sha256 stampBytes
  wmRows <- query idxDb
    "SELECT header_hash FROM source_watermarks WHERE repo_id=? AND source='t3' AND conv_id=? AND source_key=?"
    [SqlText repoId, SqlText tid, SqlText srcKey]
  let upsertMeta = upsertConversation idxDb
        "t3" tid repoId (Text.pack canonMain) (t3Title th) (t3Status th)
        (t3Archived th) (t3Pinned th) (t3CreatedAt th) (t3UpdatedAt th) (t3UpdatedAt th)
        (t3Branch th) (t3WorktreePath th `orElseMaybe` t3WorkspaceRoot th) Nothing
        (t3ParentId th) (t3IsSubagent th) (t3SpawnParentId th)
        (t3ProviderSource th) (t3ProviderConvId th) (Just (Text.pack t3DbPath)) Nothing Nothing
  case wmRows of
    [[SqlBlob oldHash]] | not forceReset && oldHash == stampHash -> do
      upsertMeta
      pure 0
    _ -> do
      msgsRes <- tryIOError $ withReadOnlyDatabase t3DbPath $ \t3Db ->
        loadT3ThreadMessages t3Db (t3IsV2 th) tid
      case msgsRes of
        -- Never wipe existing mentions or advance watermark on SQLite read failure.
        Left _ -> pure 0
        Right (Left _) -> pure 0
        Right (Right msgs) -> do
          let stepMsg (!acc, !cmSet) (msgId, role, ts, bodyTxt) =
                let hits = scanBlockMentions matcher bodyTxt
                    stepHit (!m, !cs) (tType, tId, matchedTok)
                      | tType == "commit" && not (Set.member tId cs) && Set.size cs >= maxCommitsPerConversation =
                          (m, cs)
                      | otherwise =
                          let !cs' = if tType == "commit" then Set.insert tId cs else cs
                              !snip = snippetAroundToken matchedTok bodyTxt
                              !newRec = LineMentionAcc 0 0 BS.empty (Just msgId) role ts ts 1 snip
                              mergeRec fresh existing =
                                let preferFresh = lmaFirstRole existing == "tool" && role /= "tool"
                                in if preferFresh
                                     then fresh
                                       { lmaCount = lmaCount existing + 1
                                       , lmaFirstAt = lmaFirstAt existing `orElseMaybe` lmaFirstAt fresh
                                       , lmaLastAt = ts `orElseMaybe` lmaLastAt existing
                                       }
                                     else existing
                                       { lmaCount = lmaCount existing + 1
                                       , lmaLastAt = ts `orElseMaybe` lmaLastAt existing
                                       }
                              !m' = Map.insertWith mergeRec (tType, tId) newRec m
                          in (m', cs')
                in foldl' stepHit (acc, cmSet) hits
              (mentionsMap, _) = foldl' stepMsg (Map.empty, Set.empty) msgs
          execute idxDb "BEGIN IMMEDIATE" []
          let writeAll = do
                upsertMeta
                execute idxDb "DELETE FROM conversation_mentions WHERE repo_id=? AND source='t3' AND conv_id=?"
                  [SqlText repoId, SqlText tid]
                forM_ (Map.toList mentionsMap) $ \((tType, tId), LineMentionAcc {..}) ->
                  execute idxDb
                    ("INSERT OR REPLACE INTO conversation_mentions(source,conv_id,repo_id,target_type,target_id," <>
                     "first_byte_offset,first_byte_len,first_line_hash,first_record_id,first_role,first_at,last_at,mention_count,snippet) " <>
                     "VALUES ('t3',?,?,?,?,NULL,NULL,NULL,?,?,?,?,?,?)")
                    [ SqlText tid, SqlText repoId, SqlText tType, SqlText tId
                    , maybe SqlNull SqlText lmaFirstRecId, SqlText lmaFirstRole
                    , maybe SqlNull SqlText lmaFirstAt, maybe SqlNull SqlText lmaLastAt
                    , SqlInteger (fromIntegral lmaCount), SqlText lmaSnippet
                    ]
                execute idxDb
                  ("INSERT OR REPLACE INTO source_watermarks(repo_id,source,conv_id,source_key,inode,size_bytes,mtime_ns,scanned_offset,header_hash,last_scanned_at) " <>
                   "VALUES (?,'t3',?,?,0,?,0,0,?,?)")
                  [ SqlText repoId, SqlText tid, SqlText srcKey
                  , SqlInteger (fromIntegral (length msgs)), SqlBlob stampHash, SqlInteger nowSec
                  ]
                execute idxDb "COMMIT" []
          writeAll `onException` (tryDatabaseOrIO (execute idxDb "ROLLBACK" []) >> pure ())
          pure 1

-- ============================================================================
-- Shared Streaming Byte-Offset JSONL Scanner + Self-Healing Peek
-- ============================================================================

data JsonlScanOutcome meta
  = JsonlScanned !meta
  | JsonlUnchanged
  | JsonlNotOwned !Bool
  | JsonlIoSkipped

scanJsonlConversation
  :: Bool -> (Bool -> Handle -> IO Bool) -> Database -> RepoRefMatcher -> Text -> Text -> Text -> FilePath -> Int64
  -> (BS.ByteString -> (Text, Maybe Text, Maybe Text, Text))
  -> IO (Bool, ())
scanJsonlConversation forceReset verify idxDb matcher source convId repoId fpath nowSec parseLine = do
  outcome <- scanJsonlConversationWithMeta forceReset verify idxDb matcher source convId repoId fpath nowSec
    parseLine () (\() _ -> ()) (\_ _ -> pure ())
  let didChange = case outcome of
        JsonlScanned () -> True
        JsonlNotOwned removed -> removed
        _ -> False
  pure (didChange, ())

scanJsonlConversationWithMeta
  :: Bool -> (Bool -> Handle -> IO Bool) -> Database -> RepoRefMatcher -> Text -> Text -> Text -> FilePath -> Int64
  -> (BS.ByteString -> (Text, Maybe Text, Maybe Text, Text))
  -> meta
  -> (meta -> BS.ByteString -> meta)
  -> (ScanMode -> meta -> IO ())
  -> IO (JsonlScanOutcome meta)
scanJsonlConversationWithMeta forceReset verify idxDb matcher source convId repoId fpath nowSec parseLine initMeta stepMeta onCommit = do
  snapshot <- tryRepoIO $ do
    inode <- getFileInode fpath
    withBinaryFile fpath ReadMode $ \handle -> do
      sizeBytes <- fromIntegral <$> hFileSize handle
      mtime <- getModificationTime fpath
      let mtimeNs = round (utcTimeToPOSIXSeconds mtime * 1e9)
      header <- BS.hGet handle (fromIntegral (min 512 sizeBytes))
      headerHash <- hashHeader header
      wmRows <- query idxDb
        "SELECT inode,size_bytes,mtime_ns,scanned_offset,header_hash FROM source_watermarks WHERE repo_id=? AND source=? AND conv_id=? AND source_key=?"
        [SqlText repoId, SqlText source, SqlText convId, SqlText (Text.pack fpath)]
      (scanMode, startOffset, skipEntirely) <- case wmRows of
        [[SqlInteger oldInode, SqlInteger oldSize, SqlInteger oldMtime, SqlInteger oldOff, oldHdr]]
          | not forceReset && oldInode == inode && oldOff >= 0 && oldOff <= oldSize ->
              if oldSize == sizeBytes && oldMtime == mtimeNs && oldHdr == SqlBlob headerHash
                then pure (ScanAppended, oldOff, True)
                else do
                  oldPrefixHash <- if oldSize >= 512
                    then pure headerHash
                    else hashHeader (BS.take (fromIntegral oldSize) header)
                  pure $ if sizeBytes > oldSize && oldHdr == SqlBlob oldPrefixHash
                    then (ScanAppended, oldOff, False)
                    else (ScanFullReset, 0, False)
        _ -> pure (ScanFullReset, 0, False)
      if skipEntirely
        then pure (Right Nothing)
        else do
          belongs <- verify (scanMode == ScanAppended) handle
          if not belongs
            then do
              stable <- snapshotCurrent handle inode sizeBytes mtime False
              pure (if stable then Left () else Right Nothing)
            else do
              existingCommitRows <- if scanMode == ScanFullReset then pure [] else query idxDb
                "SELECT target_id FROM conversation_mentions WHERE repo_id=? AND source=? AND conv_id=? AND target_type='commit'"
                [SqlText repoId, SqlText source, SqlText convId]
              let existingCommits = Set.fromList [cid | [SqlText cid] <- existingCommitRows]
              (finalOff, mentionMap, finalMeta) <-
                streamScanJsonl handle startOffset sizeBytes matcher existingCommits parseLine initMeta stepMeta
              current <- snapshotCurrent handle inode sizeBytes mtime True
              if current
                then pure (Right (Just (scanMode, inode, sizeBytes, mtimeNs, headerHash, finalOff, mentionMap, finalMeta)))
                else pure (Right Nothing)
  case snapshot of
    Right (Left ()) -> do
      removed <- forgetConversation idxDb repoId source convId (Just fpath)
      pure (JsonlNotOwned removed)
    Right (Right (Just (scanMode, inode, sizeBytes, mtimeNs, headerHash, finalOff, mentionMap, finalMeta))) -> do
      execute idxDb "BEGIN IMMEDIATE" []
      let writeAll = do
            when (scanMode == ScanFullReset) $
              execute idxDb "DELETE FROM conversation_mentions WHERE repo_id=? AND source=? AND conv_id=?"
                [SqlText repoId, SqlText source, SqlText convId]
            forM_ (Map.toList mentionMap) $ \((tType, tId), LineMentionAcc {..}) -> do
              existing <- query idxDb
                "SELECT mention_count, first_byte_offset FROM conversation_mentions WHERE repo_id=? AND source=? AND conv_id=? AND target_type=? AND target_id=?"
                [SqlText repoId, SqlText source, SqlText convId, SqlText tType, SqlText tId]
              case existing of
                [[SqlInteger prevCnt, SqlInteger _]] ->
                  execute idxDb
                    "UPDATE conversation_mentions SET mention_count=?, last_at=COALESCE(?, last_at) WHERE repo_id=? AND source=? AND conv_id=? AND target_type=? AND target_id=?"
                    [ SqlInteger (prevCnt + fromIntegral lmaCount), maybe SqlNull SqlText lmaLastAt
                    , SqlText repoId, SqlText source, SqlText convId, SqlText tType, SqlText tId
                    ]
                _ ->
                  execute idxDb
                    ("INSERT OR REPLACE INTO conversation_mentions(source,conv_id,repo_id,target_type,target_id," <>
                     "first_byte_offset,first_byte_len,first_line_hash,first_record_id,first_role,first_at,last_at,mention_count,snippet) " <>
                     "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?)")
                    [ SqlText source, SqlText convId, SqlText repoId, SqlText tType, SqlText tId
                    , SqlInteger lmaFirstOffset, SqlInteger (fromIntegral lmaFirstLen)
                    , SqlBlob lmaFirstHash, maybe SqlNull SqlText lmaFirstRecId
                    , SqlText lmaFirstRole, maybe SqlNull SqlText lmaFirstAt
                    , maybe SqlNull SqlText lmaLastAt, SqlInteger (fromIntegral lmaCount)
                    , SqlText lmaSnippet
                    ]
            execute idxDb
              ("INSERT OR REPLACE INTO source_watermarks(repo_id,source,conv_id,source_key,inode,size_bytes,mtime_ns,scanned_offset,header_hash,last_scanned_at) " <>
               "VALUES (?,?,?,?,?,?,?,?,?,?)")
              [ SqlText repoId, SqlText source, SqlText convId, SqlText (Text.pack fpath), SqlInteger inode, SqlInteger sizeBytes
              , SqlInteger mtimeNs, SqlInteger finalOff, SqlBlob headerHash, SqlInteger nowSec
              ]
            onCommit scanMode finalMeta
            execute idxDb "COMMIT" []
      writeAll `onException` (tryIOError (execute idxDb "ROLLBACK" []) >> pure ())
      pure (JsonlScanned finalMeta)
    Right (Right Nothing) -> pure JsonlUnchanged
    Left _ -> pure JsonlIoSkipped
 where
  hashHeader bytes = BS.take 8 <$> sha256 bytes
  snapshotCurrent handle inode sizeBytes mtime allowGrowth = do
    finalInode <- getFileInode fpath
    finalSize <- fromIntegral <$> hFileSize handle
    finalMtime <- getModificationTime fpath
    pure (finalInode == inode &&
      ((allowGrowth && finalSize > sizeBytes) || (finalSize == sizeBytes && finalMtime == mtime)))

streamScanJsonl
  :: Handle -> Int64 -> Int64 -> RepoRefMatcher -> Set.Set Text
  -> (BS.ByteString -> (Text, Maybe Text, Maybe Text, Text))
  -> meta
  -> (meta -> BS.ByteString -> meta)
  -> IO (Int64, Map.Map (Text, Text) LineMentionAcc, meta)
streamScanJsonl handle startOffset endOffset matcher existingCommits parseLine initMeta stepMeta = do
  hSeek handle AbsoluteSeek (fromIntegral startOffset)
  loop startOffset BS.empty Map.empty existingCommits initMeta
 where
  readChunk offset = do
    let count = fromIntegral (min 65536 (endOffset - offset))
    chunk <- BS.hGet handle count
    when (BS.length chunk /= count) (throwGremlinError ErrConflict "Conversation file shrank during scan.")
    pure chunk

  loop !lineOff !pending !acc !commits !meta = do
    chunk <- readChunk (lineOff + fromIntegral (BS.length pending))
    if BS.null chunk
      then pure (lineOff, acc, meta)
      else drainLines lineOff (if BS.null pending then chunk else pending <> chunk) acc commits meta

  skipOversized !lineOff !off !acc !commits !meta = do
    chunk <- readChunk off
    if BS.null chunk
      then pure (lineOff, acc, meta)
      else case BS.elemIndex 10 chunk of
        Nothing -> skipOversized lineOff (off + fromIntegral (BS.length chunk)) acc commits meta
        Just nlIdx ->
          let afterNl = BS.drop (nlIdx + 1) chunk
              nextOff = off + fromIntegral (nlIdx + 1)
          in drainLines nextOff afterNl acc commits meta

  drainLines !lineOff !buf !acc !commits !meta =
    case BS.elemIndex 10 buf of
      Nothing | BS.length buf > maxJsonlLineBytes ->
        skipOversized lineOff (lineOff + fromIntegral (BS.length buf)) acc commits meta
      Nothing -> loop lineOff buf acc commits meta
      Just nlIdx -> do
        let rawLine = stripCR (BS.take nlIdx buf)
            afterNl = BS.drop (nlIdx + 1) buf
            nextOff = lineOff + fromIntegral (nlIdx + 1)
        (!acc', !commits', !meta') <- if BS.length rawLine <= maxJsonlLineBytes
          then processLine lineOff rawLine acc commits meta
          else pure (acc, commits, meta)
        drainLines nextOff afterNl acc' commits' meta'

  stripCR bs = case BS.unsnoc bs of
    Just (prefix, 13) -> prefix
    _ -> bs

  processLine !lineOff rawLine !acc !commits !meta
    | BS.null rawLine = pure (acc, commits, meta)
    | otherwise = do
        let !meta' = stepMeta meta rawLine
        if not (lineMightMatchJsonBytes matcher rawLine)
          then pure (acc, commits, meta')
          else do
            let (role, ts, recId, bodyTxt) = parseLine rawLine
                hits = scanBlockMentions matcher bodyTxt
            if null hits
              then pure (acc, commits, meta')
              else do
                lineHash <- BS.take 8 <$> sha256 rawLine
                let lineLen = BS.length rawLine
                    stepHit (!m, !cmSet) (tType, tId, matchedTok)
                      | tType == "commit" && not (Set.member tId cmSet) && Set.size cmSet >= maxCommitsPerConversation =
                          (m, cmSet)
                      | otherwise =
                          let !cmSet' = if tType == "commit" then Set.insert tId cmSet else cmSet
                              !snip = snippetAroundToken matchedTok bodyTxt
                              !newRec = LineMentionAcc lineOff lineLen lineHash recId role ts ts 1 snip
                              mergeRec fresh existing =
                                let preferFresh = lmaFirstRole existing == "tool" && role /= "tool"
                                in if preferFresh
                                     then fresh
                                       { lmaCount = lmaCount existing + 1
                                       , lmaFirstAt = lmaFirstAt existing `orElseMaybe` lmaFirstAt fresh
                                       , lmaLastAt = ts `orElseMaybe` lmaLastAt existing
                                       }
                                     else existing
                                       { lmaCount = lmaCount existing + 1
                                       , lmaLastAt = ts `orElseMaybe` lmaLastAt existing
                                       }
                              !m' = Map.insertWith mergeRec (tType, tId) newRec m
                          in (m', cmSet')
                    (!acc', !commits') = foldl' stepHit (acc, commits) hits
                pure (acc', commits', meta')

-- ============================================================================
-- O(1) Byte-Offset Peek (JSONL) + Real SQLite Peek (T3)
-- ============================================================================

peekConversationMention
  :: Repository -> Database -> Text -> Text -> Text -> Text -> Text -> IO (Either Text PeekTurnResult)
peekConversationMention repo projectionDb repoId source convId targetType targetId = do
  cfg <- loadConversationConfig
  paths <- defaultConversationSourcePaths
  peekConversationMentionWithConfig cfg paths repo projectionDb repoId source convId targetType targetId

peekConversationMentionWith
  :: ConversationSourcePaths -> Repository -> Database -> Text -> Text -> Text -> Text -> Text
  -> IO (Either Text PeekTurnResult)
peekConversationMentionWith paths repo projectionDb repoId source convId targetType targetId = do
  cfg <- loadConversationConfig
  peekConversationMentionWithConfig cfg paths repo projectionDb repoId source convId targetType targetId

peekConversationMentionWithConfig
  :: ConversationConfig -> ConversationSourcePaths -> Repository -> Database -> Text -> Text -> Text -> Text -> Text
  -> IO (Either Text PeekTurnResult)
peekConversationMentionWithConfig cfg paths repo projectionDb repoId source convId targetType targetId =
  whenEnabled $ do
    exists <- doesFileExist dbPath
    if not exists
      then pure (Left "Conversation index has not been initialized yet.")
      else do
        result <- withCurrentConversationIndex dbPath
          (Right (Left "Conversation index has not been initialized yet.")) (\idxDb -> tryPeek idxDb False)
        case result of
          Left _ -> withConversationIndexWriter dbPath $ whenEnabled $
            withDatabase dbPath Nothing $ \idxDb -> do
              latest <- tryPeek idxDb False
              either (rescan idxDb) pure latest
          Right ready -> pure ready
 where
  dbPath = pathsIndexDb paths
  whenEnabled action =
    if source `elem` enabledConversationSources cfg repoId
      then action
      else pure (Left "Conversation indexing is disabled for this repository or source.")

  confinementDirFor
    | source == "codex" = pathsCodexDir paths
    | source == "claude" = pathsClaudeDir paths
    | source == "antigravity" = takeDirectory (pathsAntigravityDir paths)
    | source == "t3" = pathsT3Dir paths
    | otherwise = pathsCodexDir paths

  rescan idxDb fpath = do
    allowed <- isConfinedUnder confinementDirFor fpath
    if not allowed
      then pure (Left "Conversation source path is outside its expected directory.")
      else do
        matcher <- loadRepoRefMatcher repo projectionDb
        nowSec <- round <$> getPOSIXTime :: IO Int64
        verify <- if source == "claude"
          then do
            roots <- conversationWorktreeRoots repo []
            workspaceOwner <- newConversationWorkspaceOwner repo roots
            liveMap <- loadClaudeLiveSessions (pathsClaudeDir paths)
            pure (verifyClaudeWorkspace (pathsClaudeDir paths </> "projects") (map encodeClaudeProjectDir roots)
              workspaceOwner liveMap fpath)
          else pure (\_ _ -> pure True)
        (didScan, _) <- scanJsonlConversation True verify idxDb matcher source convId repoId fpath nowSec parseFn
        if didScan
          then either (const (Left "Mention offset changed during re-indexing.")) id <$> tryPeek idxDb True
          else pure (Left "Conversation file could not be re-indexed.")

  parseFn
    | source == "codex" = parseCodexJsonlMeta
    | source == "claude" = parseClaudeJsonlLine
    | source == "antigravity" = parseAntigravityJsonlLine
    | otherwise = parseCodexJsonlMeta

  tryPeek idxDb alreadyHealed = do
    rows <- query idxDb
      ("SELECT c.title,c.source_path,m.first_byte_offset,m.first_byte_len,m.first_line_hash,m.first_record_id,m.first_role,m.first_at " <>
       "FROM conversation_mentions m JOIN conversations c ON c.repo_id=m.repo_id AND c.source=m.source AND c.conv_id=m.conv_id " <>
       "WHERE m.source=? AND m.conv_id=? AND m.repo_id=? AND m.target_type=? AND m.target_id=? LIMIT 1")
      [SqlText source, SqlText convId, SqlText repoId, SqlText targetType, SqlText targetId]
    case rows of
      [[SqlText title, SqlText srcPath, SqlInteger off, SqlInteger len, SqlBlob expectedHash, recIdVal, roleVal, atVal]] -> do
        let fpath = Text.unpack srcPath
        allowed <- isConfinedUnder confinementDirFor fpath
        if not allowed
          then pure (Right (Left "Conversation transcript path is outside its expected directory."))
          else do
            readRes <- readExactLine fpath off (fromIntegral len)
            verified <- case readRes of
              Just rawLine -> do
                actualHash <- BS.take 8 <$> sha256 rawLine
                pure (if actualHash == expectedHash then Just rawLine else Nothing)
              Nothing -> pure Nothing
            case verified of
              Just rawLine -> do
                let (role, ts, recId, bodyTxt) = parseFn rawLine
                pure $ Right $ Right PeekTurnResult
                  { peekSource = source
                  , peekConvId = convId
                  , peekTitle = title
                  , peekRole = if Text.null role then fromMaybe "assistant" (nonEmptySqlText roleVal) else role
                  , peekTimestamp = ts `orElseMaybe` nonEmptySqlText atVal
                  , peekRecordId = recId `orElseMaybe` nonEmptySqlText recIdVal
                  , peekContent = bodyTxt
                  , peekHealed = alreadyHealed
                  }
              Nothing -> pure (Left fpath)
      [[SqlText title, srcPathVal, SqlNull, _, _, recIdVal, roleVal, atVal]]
        | source == "t3", SqlText srcPath <- srcPathVal -> do
            let t3DbPath = Text.unpack srcPath
                targetMsgId = nonEmptySqlText recIdVal
            allowed <- isConfinedUnder (pathsT3Dir paths) t3DbPath
            if not allowed
              then pure (Right (Left "T3 database path is outside its expected directory."))
              else do
                msgsRes <- tryDatabaseOrIO $ withReadOnlyDatabase t3DbPath $ \t3Db ->
                  loadT3ThreadMessages t3Db True convId
                pure $ case msgsRes of
                  Right (Right msgs) ->
                    let matched = case targetMsgId of
                          Just mid -> find (\(m, _, _, _) -> m == mid) msgs
                          Nothing -> listToMaybe msgs
                    in case matched of
                         Just (mid, role, ts, bodyTxt) -> Right $ Right PeekTurnResult
                           { peekSource = source
                           , peekConvId = convId
                           , peekTitle = title
                           , peekRole = role
                           , peekTimestamp = ts `orElseMaybe` nonEmptySqlText atVal
                           , peekRecordId = Just mid
                           , peekContent = bodyTxt
                           , peekHealed = alreadyHealed
                           }
                         Nothing -> Right (Left "T3 message was not found in local state database.")
                  _ -> Right (Left "Unable to read T3 state database for peek.")
        | otherwise ->
            pure $ Right $ Right PeekTurnResult
              { peekSource = source
              , peekConvId = convId
              , peekTitle = title
              , peekRole = fromMaybe "session" (nonEmptySqlText roleVal)
              , peekTimestamp = nonEmptySqlText atVal
              , peekRecordId = nonEmptySqlText recIdVal
              , peekContent = "Recorded via session metadata."
              , peekHealed = alreadyHealed
              }
      _ -> pure (Right (Left "Conversation mention not found in local index."))

readExactLine :: FilePath -> Int64 -> Int -> IO (Maybe BS.ByteString)
readExactLine fpath off len
  | off < 0 || len <= 0 || len > maxJsonlLineBytes = pure Nothing
  | otherwise = do
      res <- tryIOError $ withBinaryFile fpath ReadMode $ \handle -> do
        sz <- hFileSize handle
        if fromIntegral off + fromIntegral len > sz
          then pure Nothing
          else do
            hSeek handle AbsoluteSeek (fromIntegral off)
            bytes <- BS.hGet handle len
            pure (if BS.length bytes == len then Just bytes else Nothing)
      pure (either (const Nothing) id res)

-- ============================================================================
-- Query & Pure Subagent Folding
-- ============================================================================

queryConversationMentions :: Maybe FilePath -> Text -> Text -> Text -> IO [ConversationMention]
queryConversationMentions maybeIdxPath repoId targetType targetId = do
  cfg <- loadConversationConfig
  queryConversationMentionsWithConfig cfg maybeIdxPath repoId targetType targetId

queryConversationMentionsWithConfig
  :: ConversationConfig -> Maybe FilePath -> Text -> Text -> Text -> IO [ConversationMention]
queryConversationMentionsWithConfig cfg maybeIdxPath repoId targetType targetId = do
  let sources = enabledConversationSources cfg repoId
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if null sources || not exists
    then pure []
    else
      withCurrentConversationIndex dbPath [] $ \idxDb -> do
        rows <- query idxDb
          ("SELECT c.source,c.conv_id,c.title,c.status,c.archived,c.pinned," <>
           "c.created_at,c.last_messaged_at,c.last_opened_at,c.git_branch,c.model," <>
           "c.parent_conv_id,c.is_subagent," <>
           "m.first_byte_offset,m.first_byte_len,m.first_role,m.mention_count,m.snippet " <>
           "FROM conversation_mentions m JOIN conversations c ON c.repo_id=m.repo_id AND c.source=m.source AND c.conv_id=m.conv_id " <>
           "WHERE m.repo_id=? AND m.target_type=? AND m.target_id=? AND c.status<>'deleted' " <>
           "AND m.source IN (" <> Text.intercalate "," (map (const "?") sources) <> ") LIMIT 80")
          (map SqlText (repoId : targetType : targetId : sources))
        let parsed = catMaybes (map parseRow rows)
            missingParents = Set.toList $ Set.fromList
              [ (src, pid)
              | (src, _, _, _, _, _, _, _, _, _, _, Just pid, True, _, _, _, _, _) <- parsed
              ]
        parentInfoRows <- fmap concat $ mapM (\(src, pid) ->
          query idxDb
            ("SELECT source,conv_id,title,status,archived,pinned,created_at,last_messaged_at,last_opened_at,git_branch,model " <>
             "FROM conversations WHERE repo_id=? AND source=? AND conv_id=? AND status<>'deleted' LIMIT 1")
            [SqlText repoId, SqlText src, SqlText pid]) missingParents
        let parentMeta = Map.fromList
              [ ((src, cid), (title, st, sqlInt arch /= 0, sqlInt pin /= 0, nonEmptySqlText cr, nonEmptySqlText lm, nonEmptySqlText lo, nonEmptySqlText br, nonEmptySqlText mdl))
              | [SqlText src, SqlText cid, SqlText title, SqlText st, arch, pin, cr, lm, lo, br, mdl] <- parentInfoRows
              ]
        envRows <- query idxDb "SELECT value FROM meta WHERE key='t3_environment_id' LIMIT 1" []
        let mT3EnvId = case envRows of
              [[SqlText eid]] -> nonEmptyText eid
              _ -> Nothing
        linkRows <- query idxDb
          ("SELECT conv_id,provider_source,provider_conv_id FROM conversations " <>
           "WHERE repo_id=? AND source='t3' AND provider_source IS NOT NULL AND provider_conv_id IS NOT NULL AND status<>'deleted'")
          [SqlText repoId]
        let t3ToProv = Map.fromList
              [ (t3Cid, (pSrc, pCid))
              | [SqlText t3Cid, SqlText pSrc, SqlText pCid] <- linkRows
              , not (Text.null pSrc) && not (Text.null pCid)
              ]
            provToT3 = Map.fromList
              [ ((pSrc, pCid), t3Cid)
              | (t3Cid, (pSrc, pCid)) <- Map.toList t3ToProv
              ]
        pure (mergeCrossToolT3 mT3EnvId t3ToProv provToT3 (foldSubagents mT3EnvId parentMeta parsed))
 where
  parseRow
    [ SqlText src, SqlText cid, SqlText title, SqlText st, arch, pin
    , cr, lm, lo, br, mdl, parentVal, isSubVal
    , offVal, lenVal, roleVal, cntVal, SqlText snip
    ] = Just
      ( src, cid, title, st, sqlInt arch /= 0, sqlInt pin /= 0
      , nonEmptySqlText cr, nonEmptySqlText lm, nonEmptySqlText lo
      , nonEmptySqlText br, nonEmptySqlText mdl
      , nonEmptySqlText parentVal, sqlInt isSubVal /= 0
      , sqlMaybeInt offVal, fromIntegral <$> sqlMaybeInt lenVal
      , nonEmptySqlText roleVal, fromIntegral (sqlInt cntVal), snip
      )
  parseRow _ = Nothing

  foldSubagents mT3EnvId parentMeta rows =
    let groupKey row@(src, cid, _, _, _, _, _, _, _, _, _, mParent, isSub, _, _, _, _, _) =
          case (isSub, mParent) of
            (True, Just pid) | Map.member (src, pid) parentMeta -> ((src, pid), row)
            _ -> ((src, cid), row)
        rowLastMessaged (_, _, _, _, _, _, _, lm, _, _, _, _, _, _, _, _, _, _) = lm
        grouped = Map.fromListWith (flip (<>))
          [ (key, [row]) | (key, row) <- map groupKey (sortOn (Down . rowLastMessaged) rows) ]
        buildGroup (src, rootId) groupRows =
          let isOwn (_, cid, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) = cid == rootId
              (ownRows, subRows) = (filter isOwn groupRows, filter (not . isOwn) groupRows)
              representative = listToMaybe (ownRows <> subRows)
              subLink (_, cid, title, st, _, _, _, lm, _, _, _, _, _, _, _, _, _, _) = ConversationLink cid title st lm
              totalCount = sum [cnt | (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, cnt, _) <- groupRows]
              latest f = maximum (Nothing : map f groupRows)
              rootMeta = case ownRows of
                (_, _, title, st, arch, pin, cr, lm, lo, br, mdl, _, _, _, _, _, _, _) : _ ->
                  Just (title, st, arch, pin, cr, lm, lo, br, mdl)
                [] -> Map.lookup (src, rootId) parentMeta
              links = appLinksFor mT3EnvId src rootId Nothing Nothing
          in case (representative, rootMeta) of
               ( Just (_, mCid, mTitle, _, _, _, _, _, _, mBr, mMdl, _, _, off, len, role, _, snip)
                 , Just (title, st, arch, pin, cr, lm, lo, br, mdl) ) -> Just ConversationMention
                   { cmSource = src, cmConvId = rootId, cmTitle = title, cmStatus = st
                   , cmArchived = arch, cmPinned = pin
                   , cmCreatedAt = cr
                   , cmLastMessagedAt = max lm (latest rowLastMessaged)
                   , cmLastOpenedAt = max lo (latest (\(_, _, _, _, _, _, _, _, rowLo, _, _, _, _, _, _, _, _, _) -> rowLo))
                   , cmGitBranch = br `orElseMaybe` mBr, cmModel = mdl `orElseMaybe` mMdl
                   , cmSubagentCount = length subRows
                   , cmSubagents = map subLink subRows
                   , cmMatchConvId = mCid, cmMatchTitle = mTitle
                   , cmMentionCount = totalCount
                   , cmFirstRole = role, cmFirstByteOffset = off, cmFirstByteLen = len
                   , cmSnippet = snip
                   , cmDeepLink = snd <$> listToMaybe links
                   , cmAppLinks = links
                   , cmResumeCommand = resumeCmdFor src rootId
                   }
               _ -> Nothing
    in catMaybes (Map.elems (Map.mapWithKey buildGroup grouped))

  mergeCrossToolT3 mT3EnvId t3ToProv provToT3 items =
    let keyOf cm = case cmSource cm of
          "t3" -> case Map.lookup (cmConvId cm) t3ToProv of
            Just (pSrc, pCid) -> (pSrc, pCid)
            Nothing -> ("t3", cmConvId cm)
          src -> (src, cmConvId cm)
        combineOne a b =
          let (primary, secondary) = if cmSource a == "t3" && cmSource b /= "t3" then (b, a) else (a, b)
              t3Cid = if cmSource primary == "t3" then Just (cmConvId primary)
                      else if cmSource secondary == "t3" then Just (cmConvId secondary)
                      else Map.lookup (cmSource primary, cmConvId primary) provToT3
              mProv = if cmSource primary /= "t3"
                        then Just (cmSource primary, cmConvId primary)
                        else t3Cid >>= (`Map.lookup` t3ToProv)
              links = appLinksFor mT3EnvId (cmSource primary) (cmConvId primary) mProv t3Cid
          in primary
              { cmMentionCount = max (cmMentionCount primary) (cmMentionCount secondary)
              , cmLastMessagedAt = max (cmLastMessagedAt primary) (cmLastMessagedAt secondary)
              , cmLastOpenedAt = max (cmLastOpenedAt primary) (cmLastOpenedAt secondary)
              , cmPinned = cmPinned primary || cmPinned secondary
              , cmStatus = if cmStatus primary == "running" || cmStatus secondary == "running" then "running" else cmStatus primary
              , cmDeepLink = snd <$> listToMaybe links
              , cmAppLinks = links
              , cmResumeCommand = cmResumeCommand primary `orElseMaybe` cmResumeCommand secondary
              }
        decorate cm =
          let (mProv, mT3) = case cmSource cm of
                "t3" -> (Map.lookup (cmConvId cm) t3ToProv, Just (cmConvId cm))
                src -> (Nothing, Map.lookup (src, cmConvId cm) provToT3)
              links = appLinksFor mT3EnvId (cmSource cm) (cmConvId cm) mProv mT3
              resume = cmResumeCommand cm `orElseMaybe` (mProv >>= uncurry resumeCmdFor)
          in cm
              { cmDeepLink = snd <$> listToMaybe links
              , cmAppLinks = links
              , cmResumeCommand = resume
              }
        mergedMap = foldl' (\acc cm -> Map.insertWith combineOne (keyOf cm) (decorate cm) acc) Map.empty items
        rankItem cm =
          let archRank :: Int
              archRank = if cmArchived cm then 1 else 0
              runRank :: Int
              runRank = if cmStatus cm == "running" then 0 else 1
              pinRank :: Int
              pinRank = if cmPinned cm then 0 else 1
          in (archRank, runRank, pinRank, Down (fromMaybe "" (cmLastMessagedAt cm)))
    in take 30 (sortOn rankItem (Map.elems mergedMap))

sourceDisplayLabel :: Text -> Text
sourceDisplayLabel s = maybe s conversationSourceLabel (parseConversationSource s)

t3DeepLinkFor :: Maybe Text -> Text -> Text
t3DeepLinkFor (Just envId) tid | not (Text.null envId) = "t3code://threads/" <> envId <> "/" <> tid
t3DeepLinkFor _ tid = "t3code://threads/" <> tid

appLinksFor :: Maybe Text -> Text -> Text -> Maybe (Text, Text) -> Maybe Text -> [(Text, Text)]
appLinksFor mT3EnvId src cid mProv mWrappedT3 =
  let nativeLink s i = case deepLinkFor s i of
        Just u -> [(sourceDisplayLabel s, u)]
        Nothing -> []
      t3Link = case (src == "t3", mWrappedT3) of
        (True, _) -> [("T3 Code", t3DeepLinkFor mT3EnvId cid)]
        (False, Just t3Cid) -> [("T3 Code", t3DeepLinkFor mT3EnvId t3Cid)]
        (False, Nothing) -> []
      provLink = case (src == "t3", mProv) of
        (True, Just (pSrc, pCid)) -> nativeLink pSrc pCid
        (False, _) -> nativeLink src cid
        _ -> []
  in nub (t3Link <> provLink)

deepLinkFor :: Text -> Text -> Maybe Text
deepLinkFor "codex" cid = Just ("codex://threads/" <> cid)
deepLinkFor "claude" cid
  | isUuid cid = Just ("claude://resume?session=" <> cid)
  | otherwise = Nothing
deepLinkFor "t3" cid = Just (t3DeepLinkFor Nothing cid)
deepLinkFor _ _ = Nothing

isUuid :: Text -> Bool
isUuid t =
  Text.length t == 36 &&
  case Text.splitOn "-" t of
    [a, b, c, d, e] ->
      map Text.length [a, b, c, d, e] == [8, 4, 4, 4, 12] &&
      all (Text.all isHexChar) [a, b, c, d, e]
    _ -> False
 where
  isHexChar ch = (ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'f') || (ch >= 'A' && ch <= 'F')

resumeCmdFor :: Text -> Text -> Maybe Text
resumeCmdFor "codex" cid = Just ("codex resume " <> cid)
resumeCmdFor "claude" cid = Just ("claude --resume " <> cid)
resumeCmdFor "antigravity" cid = Just ("agy --conversation " <> cid)
resumeCmdFor _ _ = Nothing

-- ============================================================================
-- Structured Conversation Turn Loader (for /conversation/<source>/<id>)
-- ============================================================================

loadConversationDetail
  :: Maybe FilePath -> Text -> Text -> Text -> Maybe (Text, Text) -> Bool -> IO (Either Text ConversationDetail)
loadConversationDetail maybeIdxPath repoId source convId maybeTarget showAll =
  loadConversationDetailFocused maybeIdxPath repoId source convId maybeTarget Nothing showAll

loadConversationDetailFocused
  :: Maybe FilePath -> Text -> Text -> Text -> Maybe (Text, Text) -> Maybe Text -> Bool
  -> IO (Either Text ConversationDetail)
loadConversationDetailFocused maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll = do
  cfg <- loadConversationConfig
  loadConversationDetailFocusedWithConfig cfg maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll

loadConversationDetailFocusedWithConfig
  :: ConversationConfig -> Maybe FilePath -> Text -> Text -> Text -> Maybe (Text, Text) -> Maybe Text -> Bool
  -> IO (Either Text ConversationDetail)
loadConversationDetailFocusedWithConfig cfg maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll = do
  let sources = enabledConversationSources cfg repoId
  if source `notElem` sources
    then pure (Left "Conversation indexing is disabled for this repository or source.")
    else do
      dbPath <- maybe conversationsIndexPath pure maybeIdxPath
      exists <- doesFileExist dbPath
      if not exists
        then pure (Left "Conversation index has not been initialized yet.")
        else do
          metaRes <- withCurrentConversationIndex dbPath Nothing $ \idxDb -> do
            convRows <- query idxDb
              ("SELECT title,status,archived,pinned,created_at,last_messaged_at,last_opened_at," <>
               "git_branch,model,source_path,parent_conv_id,is_subagent,spawn_parent_conv_id," <>
               "provider_source,provider_conv_id " <>
               "FROM conversations WHERE source=? AND conv_id=? AND repo_id=? LIMIT 1")
              [SqlText source, SqlText convId, SqlText repoId]
            case convRows of
              [[SqlText title, SqlText st, archVal, pinVal, crVal, lmVal, loVal, brVal, mdlVal, srcPathVal, parentVal, isSubVal, spawnVal, provSrcVal, provIdVal]] -> do
                (targetOff, extraNeedles) <- case maybeTarget of
                  Just (tType, tId) -> do
                    mRows <- query idxDb
                      ("SELECT first_byte_offset,snippet FROM conversation_mentions " <>
                       "WHERE source=? AND conv_id=? AND repo_id=? AND target_type=? AND target_id=? LIMIT 1")
                      [SqlText source, SqlText convId, SqlText repoId, SqlText tType, SqlText tId]
                    pure $ case mRows of
                      [[offVal, SqlText snip]] ->
                        (sqlMaybeInt offVal, extractGremlinPathNeedles snip)
                      _ -> (Nothing, [])
                  Nothing -> pure (Nothing, [])
                envRows <- query idxDb "SELECT value FROM meta WHERE key='t3_environment_id' LIMIT 1" []
                let mT3EnvId = case envRows of
                      [[SqlText eid]] -> nonEmptyText eid
                      _ -> Nothing
                mWrappedT3 <- if source == "t3"
                  then pure (Just convId)
                  else do
                    wRows <- query idxDb
                      ("SELECT conv_id FROM conversations WHERE repo_id=? AND source='t3' " <>
                       "AND provider_source=? AND provider_conv_id=? AND status<>'deleted' LIMIT 1")
                      [SqlText repoId, SqlText source, SqlText convId]
                    pure $ case wRows of
                      [[SqlText t3Cid]] -> Just t3Cid
                      _ -> Nothing
                let mProv = (,) <$> nonEmptySqlText provSrcVal <*> nonEmptySqlText provIdVal
                    appLinks = appLinksFor mT3EnvId source convId mProv mWrappedT3
                    resumeCmd = resumeCmdFor source convId `orElseMaybe` (mProv >>= uncurry resumeCmdFor)
                    isSub = sqlInt isSubVal /= 0
                lineage <- if isSub
                  then conversationLineage idxDb repoId source convId (nonEmptySqlText spawnVal) (nonEmptySqlText parentVal)
                  else pure []
                children <- conversationChildren idxDb repoId source convId
                focusChild <- maybe (pure Nothing) (launchingChild idxDb repoId source convId) maybeLaunched
                pure (Just ( title, st, archVal, pinVal, crVal, lmVal, loVal, brVal, mdlVal, nonEmptySqlText srcPathVal
                           , targetOff, extraNeedles, isSub, lineage, children, focusChild, appLinks, resumeCmd ))
              _ -> pure Nothing
          case metaRes of
            Just (title, st, archVal, pinVal, crVal, lmVal, loVal, brVal, mdlVal, mSrcPath, targetOff, extraNeedles, isSub, lineage, children, focusChild, appLinks, resumeCmd) -> do
              launchOff <- case (focusChild >>= launchNeedle source, mSrcPath) of
                (Just needle, Just p) | source /= "t3" -> findFirstLineContaining (Text.unpack p) needle
                _ -> pure Nothing
              let launchNeedles = [(clConvId c, n) | c <- children, Just n <- [launchNeedle source (clConvId c)]]
                  (scanOff, scanTarget, scanExtra) =
                    if isJust focusChild
                      then (launchOff, Nothing, [])
                      else (targetOff, maybeTarget, extraNeedles)
              (turns, clippedBefore, clippedAfter) <- case (source, mSrcPath) of
                (_, Nothing) -> pure ([], False, False)
                ("t3", Just p) -> do
                  t3Turns <- loadT3StructuredTurns (Text.unpack p) convId scanTarget scanExtra
                  pure (t3Turns, False, False)
                (_, Just p) -> parseStructuredTurns source (Text.unpack p) scanOff scanTarget scanExtra launchNeedles showAll
              let matchedIdxs = case focusChild of
                    Just child -> take 1 [ctIndex t | t <- turns, ctMatchesTarget t || child `elem` ctLaunched t]
                    Nothing -> [ctIndex t | t <- turns, ctMatchesTarget t]
              pure $ Right ConversationDetail
                { cdSource = source
                , cdConvId = convId
                , cdTitle = title
                , cdStatus = st
                , cdArchived = sqlInt archVal /= 0
                , cdPinned = sqlInt pinVal /= 0
                , cdCreatedAt = nonEmptySqlText crVal
                , cdLastMessagedAt = nonEmptySqlText lmVal
                , cdLastOpenedAt = nonEmptySqlText loVal
                , cdGitBranch = nonEmptySqlText brVal
                , cdModel = nonEmptySqlText mdlVal
                , cdDeepLink = snd <$> listToMaybe appLinks
                , cdAppLinks = appLinks
                , cdResumeCommand = resumeCmd
                , cdTurns = turns
                , cdMatchedTurnIndices = matchedIdxs
                , cdWindowClippedBefore = clippedBefore
                , cdWindowClippedAfter = clippedAfter
                , cdIsSubagent = isSub
                , cdLineage = lineage
                , cdChildren = children
                , cdLaunchFocus = focusChild
                }
            _ -> pure (Left "Conversation not found in local index for this repository.")

loadConversationStats :: Maybe FilePath -> Text -> IO ConversationIndexStats
loadConversationStats maybeIdxPath repoId = do
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if not exists
    then pure (ConversationIndexStats 0 0 [])
    else withCurrentConversationIndex dbPath (ConversationIndexStats 0 0 []) $ \idxDb -> do
      convRows <- query idxDb
        "SELECT source,count(*) FROM conversations WHERE repo_id=? AND status<>'deleted' GROUP BY source ORDER BY source"
        [SqlText repoId]
      mentionRows <- query idxDb
        "SELECT count(*) FROM conversation_mentions WHERE repo_id=?"
        [SqlText repoId]
      let bySrc = [(s, fromIntegral (sqlInt c)) | [SqlText s, c] <- convRows]
          totalConvs = sum (map snd bySrc)
          totalMentions = case mentionRows of
            [[c]] -> fromIntegral (sqlInt c)
            _ -> 0
      pure (ConversationIndexStats totalConvs totalMentions bySrc)

clearRepoConversationIndex :: Maybe FilePath -> Text -> IO ()
clearRepoConversationIndex maybeIdxPath repoId = do
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  when exists $ withConversationIndexWriter dbPath $
    withDatabase dbPath Nothing $ \idxDb -> do
      initializeConvIndexSchema idxDb
      execute idxDb "BEGIN IMMEDIATE" []
      let wipe = do
            execute idxDb "DELETE FROM conversation_mentions WHERE repo_id=?" [SqlText repoId]
            execute idxDb "DELETE FROM source_watermarks WHERE repo_id=?" [SqlText repoId]
            execute idxDb "DELETE FROM conversations WHERE repo_id=?" [SqlText repoId]
            execute idxDb "DELETE FROM repo_matcher_digests WHERE repo_id=?" [SqlText repoId]
            execute idxDb "COMMIT" []
      wipe `onException` (tryDatabaseOrIO (execute idxDb "ROLLBACK" []) >> pure ())

conversationLineage :: Database -> Text -> Text -> Text -> Maybe Text -> Maybe Text -> IO [ConversationLink]
conversationLineage db repoId source convId spawnParent foldRoot =
  go (Set.singleton convId) (spawnParent `orElseMaybe` foldRoot) [] (8 :: Int)
 where
  go _ Nothing acc _ = pure acc
  go _ _ acc 0 = pure acc
  go seen (Just pid) acc depth
    | Set.member pid seen = pure acc
    | otherwise = do
        rows <- query db
          ("SELECT title,status,last_messaged_at,is_subagent,COALESCE(spawn_parent_conv_id,parent_conv_id) " <>
           "FROM conversations WHERE repo_id=? AND source=? AND conv_id=? AND status<>'deleted' LIMIT 1")
          [SqlText repoId, SqlText source, SqlText pid]
        case rows of
          [[SqlText title, SqlText st, lm, isSubVal, nextVal]] ->
            let next = if sqlInt isSubVal /= 0 then nonEmptySqlText nextVal else Nothing
            in go (Set.insert pid seen) next (ConversationLink pid title st (nonEmptySqlText lm) : acc) (depth - 1)
          _ | foldRoot /= Just pid -> go (Set.insert pid seen) foldRoot acc (depth - 1)
            | otherwise -> pure acc

conversationChildren :: Database -> Text -> Text -> Text -> IO [ConversationLink]
conversationChildren db repoId source convId = do
  rows <- query db
    ("SELECT conv_id,title,status,last_messaged_at FROM conversations " <>
     "WHERE repo_id=? AND source=? AND spawn_parent_conv_id=? AND is_subagent=1 AND status<>'deleted' " <>
     "ORDER BY COALESCE(created_at,last_messaged_at,''),conv_id LIMIT 60")
    [SqlText repoId, SqlText source, SqlText convId]
  pure [ConversationLink cid title st (nonEmptySqlText lm) | [SqlText cid, SqlText title, SqlText st, lm] <- rows]

launchingChild :: Database -> Text -> Text -> Text -> Text -> IO (Maybe Text)
launchingChild db repoId source convId = go Set.empty (8 :: Int)
 where
  go _ 0 _ = pure Nothing
  go seen depth cid
    | Set.member cid seen = pure Nothing
    | otherwise = do
        rows <- query db
          "SELECT spawn_parent_conv_id FROM conversations WHERE repo_id=? AND source=? AND conv_id=? LIMIT 1"
          [SqlText repoId, SqlText source, SqlText cid]
        case rows of
          [[SqlText parent]]
            | parent == convId -> pure (Just cid)
            | otherwise -> go (Set.insert cid seen) (depth - 1) parent
          _ -> pure Nothing

launchNeedle :: Text -> Text -> Maybe BS.ByteString
launchNeedle source cid =
  let needle = if source == "claude" then fromMaybe cid (Text.stripPrefix "agent-" cid) else cid
  in if Text.length needle >= 6 then Just (Text.encodeUtf8 needle) else Nothing

findFirstLineContaining :: FilePath -> BS.ByteString -> IO (Maybe Int64)
findFirstLineContaining fpath needle
  | BS.null needle = pure Nothing
  | otherwise = either (const Nothing) id <$> tryIOError (withBinaryFile fpath ReadMode (\h -> loop h 0 BS.empty 0))
 where
  keepBytes = BS.length needle - 1
  loop h !carryStart !carry !lineStart = do
    chunk <- BS.hGet h 65536
    if BS.null chunk
      then pure Nothing
      else do
        let buf = carry <> chunk
            (before, rest) = BS.breakSubstring needle buf
            lineStartAt prefix = maybe lineStart (\i -> carryStart + fromIntegral i + 1) (BS.elemIndexEnd 10 prefix)
        if not (BS.null rest)
          then pure (Just (lineStartAt before))
          else do
            let dropCount = max 0 (BS.length buf - keepBytes)
            loop h (carryStart + fromIntegral dropCount) (BS.drop dropCount buf) (lineStartAt (BS.take dropCount buf))

-- ============================================================================
-- Low-level persistence helpers
-- ============================================================================

forgetConversation :: Database -> Text -> Text -> Text -> Maybe FilePath -> IO Bool
forgetConversation db repoId source convId expectedPath = do
  let key = map SqlText [repoId, source, convId]
  rows <- query db "SELECT source_path FROM conversations WHERE repo_id=? AND source=? AND conv_id=?" key
  case rows of
    [[path]] | maybe True ((== path) . SqlText . Text.pack) expectedPath -> do
      execute db "BEGIN IMMEDIATE" []
      let remove = do
            execute db "DELETE FROM conversation_mentions WHERE repo_id=? AND source=? AND conv_id=?" key
            execute db "DELETE FROM source_watermarks WHERE repo_id=? AND source=? AND conv_id=?" key
            execute db "DELETE FROM conversations WHERE repo_id=? AND source=? AND conv_id=?" key
            execute db "COMMIT" []
      remove `onException` (tryDatabaseOrIO (execute db "ROLLBACK" []) >> pure ())
      pure True
    _ -> pure False

upsertConversation
  :: Database -> Text -> Text -> Text -> Text -> Text -> Text -> Bool -> Bool
  -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text
  -> Maybe Text -> Bool -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int64 -> Maybe Int64
  -> IO ()
upsertConversation db src cid repoId repoRoot title st archived pinned cr lm lo br wt mdl parentId isSub spawnParent provSrc provId srcPath steps toks =
  execute db
    ("INSERT OR REPLACE INTO conversations(source,conv_id,repo_id,repo_root,title,status,archived,pinned," <>
     "created_at,last_messaged_at,last_opened_at,git_branch,worktree_path,model,parent_conv_id,is_subagent," <>
     "spawn_parent_conv_id,provider_source,provider_conv_id,source_path,step_count,tokens_used) " <>
     "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)")
    [ SqlText src, SqlText cid, SqlText repoId, SqlText repoRoot, SqlText title, SqlText st
    , SqlInteger (if archived then 1 else 0), SqlInteger (if pinned then 1 else 0)
    , maybe SqlNull SqlText cr, maybe SqlNull SqlText lm, maybe SqlNull SqlText lo
    , maybe SqlNull SqlText br, maybe SqlNull SqlText wt, maybe SqlNull SqlText mdl
    , maybe SqlNull SqlText parentId, SqlInteger (if isSub then 1 else 0)
    , maybe SqlNull SqlText (if isSub then spawnParent else Nothing)
    , maybe SqlNull SqlText provSrc, maybe SqlNull SqlText provId, maybe SqlNull SqlText srcPath
    , maybe SqlNull SqlInteger steps, maybe SqlNull SqlInteger toks
    ]

getFileInode :: FilePath -> IO Int64
#ifndef mingw32_HOST_OS
getFileInode fpath = fromIntegral . fileID <$> getFileStatus fpath
#else
getFileInode _ = pure 0
#endif
