{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}

module Gremlin.Conversations
  ( ConversationConfig (..)
  , ConversationSourcePaths (..)
  , ConversationMention (..)
  , ConversationTurn (..)
  , ConversationDetail (..)
  , ConversationLink (..)
  , ConversationIndexStats (..)
  , PeekTurnResult (..)
  , defaultConversationConfig
  , defaultConversationSourcePaths
  , conversationConfigPath
  , conversationsIndexPath
  , loadConversationConfig
  , saveConversationConfig
  , isRepoConversationsEnabled
  , encodeClaudeProjectDir
  , refreshRepoConversations
  , refreshRepoConversationsWith
  , refreshRepoConversationsWithMatcher
  , queryConversationMentions
  , loadConversationDetail
  , loadConversationDetailFocused
  , loadConversationStats
  , clearRepoConversationIndex
  , findFirstLineContaining
  , peekConversationMention
  , peekConversationMentionWith
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, onException)
import Control.Monad (filterM, forM_, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecodeStrict', encode, object,
  withObject, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (digitToInt, isAscii, isHexDigit, isLetter)
import Data.Int (Int64)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (mapAccumL, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Data.Vector as Vector
import Gremlin.Crypto (sha256)
import Gremlin.Database (Database, SqlValue (..), execute, query, withDatabase, withReadOnlyDatabase)
import Gremlin.FileIndex (RepoRefMatcher (..), loadRepoRefMatcher, scanLineMentions)
import Gremlin.Identity (gremlinHomeDirectory)
import Gremlin.Repository (Repository (..), discoverRepository, gitText)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , getFileSize
  , getModificationTime
  , listDirectory
  , removeFile
  , renameFile
  )
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>), dropExtension, isAbsolute, makeRelative, normalise,
  splitDirectories, takeDirectory, takeExtension, takeFileName)
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hClose, hFileSize,
  hSeek, openBinaryTempFile, withBinaryFile)
import System.IO.Error (isDoesNotExistError, tryIOError)
#ifndef mingw32_HOST_OS
import System.Posix.Files (fileID, getFileStatus)
#endif

data ConversationConfig = ConversationConfig
  { convEnabled :: !Bool
  , convAntigravity :: !Bool
  , convCodex :: !Bool
  , convClaude :: !Bool
  , convT3 :: !Bool
  , convDisabledRepos :: ![Text]
  }
  deriving stock (Eq, Show)

defaultConversationConfig :: ConversationConfig
defaultConversationConfig = ConversationConfig
  { convEnabled = True
  , convAntigravity = True
  , convCodex = True
  , convClaude = True
  , convT3 = True
  , convDisabledRepos = []
  }

instance ToJSON ConversationConfig where
  toJSON ConversationConfig {..} = object
    [ "conversations_enabled" .= convEnabled
    , "sources" .= object
        [ "antigravity" .= convAntigravity
        , "codex" .= convCodex
        , "claude" .= convClaude
        , "t3" .= convT3
        ]
    , "disabled_repos" .= convDisabledRepos
    ]

instance FromJSON ConversationConfig where
  parseJSON = withObject "serve config" $ \obj -> do
    sources <- setting obj "sources" KeyMap.empty
    ConversationConfig
      <$> setting obj "conversations_enabled" True
      <*> setting sources "antigravity" True
      <*> setting sources "codex" True
      <*> setting sources "claude" True
      <*> setting sources "t3" True
      <*> setting obj "disabled_repos" []
   where
    setting obj key fallback = maybe (pure fallback) parseJSON (KeyMap.lookup key obj)

data ConversationSourcePaths = ConversationSourcePaths
  { pathsIndexDb :: !FilePath
  , pathsCodexDir :: !FilePath
  , pathsClaudeDir :: !FilePath
  , pathsAntigravityDir :: !FilePath
  , pathsT3Dir :: !FilePath
  , pathsPaceDelayMicros :: !Int
  }
  deriving stock (Eq, Show)

data ConversationMention = ConversationMention
  { cmSource :: !Text
  , cmConvId :: !Text
  , cmTitle :: !Text
  , cmStatus :: !Text
  , cmArchived :: !Bool
  , cmPinned :: !Bool
  , cmCreatedAt :: !(Maybe Text)
  , cmLastMessagedAt :: !(Maybe Text)
  , cmLastOpenedAt :: !(Maybe Text)
  , cmGitBranch :: !(Maybe Text)
  , cmModel :: !(Maybe Text)
  , cmSubagentCount :: !Int
  , cmSubagents :: ![ConversationLink]
    -- ^ Folded subagents that mention the target, most recently active first.
  , cmMatchConvId :: !Text
    -- ^ The conversation whose transcript holds the offset and snippet below: the
    -- grouped conversation itself, or the subagent that mentioned the target.
  , cmMatchTitle :: !Text
  , cmMentionCount :: !Int
  , cmFirstRole :: !(Maybe Text)
  , cmFirstByteOffset :: !(Maybe Int64)
  , cmFirstByteLen :: !(Maybe Int)
  , cmSnippet :: !Text
  , cmDeepLink :: !(Maybe Text)
  , cmAppLinks :: ![(Text, Text)]
    -- ^ Native app deeplinks as (appLabel, url); merged T3 + Codex/Claude rows carry both.
  , cmResumeCommand :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ConversationTurn = ConversationTurn
  { ctIndex :: !Int
  , ctTriggerKind :: !Text
  , ctTriggerMeta :: !(Maybe Text)
  , ctUserPrompt :: !(Maybe Text)
  , ctUserAt :: !(Maybe Text)
  , ctThoughts :: ![Text]
  , ctToolCalls :: ![(Text, Text)]
  , ctAssistantAnswer :: !(Maybe Text)
  , ctAssistantAt :: !(Maybe Text)
  , ctMatchesTarget :: !Bool
  , ctLaunched :: ![Text]
    -- ^ Subagents whose transcript ID first appears in this turn, which is where they were launched.
  }
  deriving stock (Eq, Show)

data ConversationLink = ConversationLink
  { clConvId :: !Text
  , clTitle :: !Text
  , clStatus :: !Text
  , clLastMessagedAt :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ConversationDetail = ConversationDetail
  { cdSource :: !Text
  , cdConvId :: !Text
  , cdTitle :: !Text
  , cdStatus :: !Text
  , cdArchived :: !Bool
  , cdPinned :: !Bool
  , cdCreatedAt :: !(Maybe Text)
  , cdLastMessagedAt :: !(Maybe Text)
  , cdLastOpenedAt :: !(Maybe Text)
  , cdGitBranch :: !(Maybe Text)
  , cdModel :: !(Maybe Text)
  , cdDeepLink :: !(Maybe Text)
  , cdAppLinks :: ![(Text, Text)]
  , cdResumeCommand :: !(Maybe Text)
  , cdTurns :: ![ConversationTurn]
  , cdMatchedTurnIndices :: ![Int]
  , cdWindowClippedBefore :: !Bool
  , cdWindowClippedAfter :: !Bool
  , cdIsSubagent :: !Bool
  , cdLineage :: ![ConversationLink]
    -- ^ Conversations that launched this subagent, outermost first.
  , cdChildren :: ![ConversationLink]
    -- ^ Subagents this conversation launched directly, in launch order.
  , cdLaunchFocus :: !(Maybe Text)
    -- ^ The direct child whose launch point the matched turns show.
  }
  deriving stock (Eq, Show)

data ConversationIndexStats = ConversationIndexStats
  { cisTotalConversations :: !Int
  , cisTotalMentions :: !Int
  , cisBySource :: ![(Text, Int)]
  }
  deriving stock (Eq, Show)

data PeekTurnResult = PeekTurnResult
  { peekSource :: !Text
  , peekConvId :: !Text
  , peekTitle :: !Text
  , peekRole :: !Text
  , peekTimestamp :: !(Maybe Text)
  , peekRecordId :: !(Maybe Text)
  , peekContent :: !Text
  , peekHealed :: !Bool
  }
  deriving stock (Eq, Show)

conversationConfigPath :: IO FilePath
conversationConfigPath = (\h -> h </> ".gremlin" </> "serve.json") <$> gremlinHomeDirectory

conversationsIndexPath :: IO FilePath
conversationsIndexPath = (\h -> h </> ".gremlin" </> "conversations-index.sqlite3") <$> gremlinHomeDirectory

defaultConversationSourcePaths :: IO ConversationSourcePaths
defaultConversationSourcePaths = do
  home <- gremlinHomeDirectory
  idxPath <- conversationsIndexPath
  pure ConversationSourcePaths
    { pathsIndexDb = idxPath
    , pathsCodexDir = home </> ".codex"
    , pathsClaudeDir = home </> ".claude"
    , pathsAntigravityDir = home </> ".gemini" </> "antigravity"
    , pathsT3Dir = home </> ".t3"
    , pathsPaceDelayMicros = 12000
    }

loadConversationConfig :: IO ConversationConfig
loadConversationConfig = do
  path <- conversationConfigPath
  res <- tryIOError (BS.readFile path)
  pure $ case res of
    Right bytes -> either (const disabled) id (eitherDecodeStrict' bytes)
    Left err | isDoesNotExistError err -> defaultConversationConfig
    Left _ -> disabled
 where
  disabled = defaultConversationConfig {convEnabled = False}

saveConversationConfig :: ConversationConfig -> IO ()
saveConversationConfig cfg = do
  path <- conversationConfigPath
  createDirectoryIfMissing True (takeDirectory path)
  bracket (openBinaryTempFile (takeDirectory path) "serve.json.tmp") cleanup $ \(temporary, handle) -> do
    LBS.hPut handle (encode cfg <> "\n")
    hClose handle
    renameFile temporary path
 where
  cleanup (temporary, handle) = do
    _ <- tryIOError (hClose handle)
    _ <- tryIOError (removeFile temporary)
    pure ()

isRepoConversationsEnabled :: ConversationConfig -> Text -> Bool
isRepoConversationsEnabled cfg repoId =
  convEnabled cfg && repoId `notElem` convDisabledRepos cfg

enabledConversationSources :: ConversationConfig -> Text -> [Text]
enabledConversationSources cfg repoId =
  [source | isRepoConversationsEnabled cfg repoId, (source, True) <-
    [("antigravity", convAntigravity cfg), ("codex", convCodex cfg),
     ("claude", convClaude cfg), ("t3", convT3 cfg)]]

withConversationIndexWriter :: FilePath -> IO a -> IO a
withConversationIndexWriter path action =
  withFileLock (path <> ".lock") Exclusive (const action)

convIndexSchemaVersion :: Text
convIndexSchemaVersion = "8"

maxCommitsPerConversation :: Int
maxCommitsPerConversation = 50

maxJsonlLineBytes :: Int
maxJsonlLineBytes = 4 * 1024 * 1024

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
             -- parent_conv_id is the conversation a subagent folds under; spawn_parent_conv_id is the
             -- conversation that launched it, which differs for subagents launched by other subagents.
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
    rebuild `onException` (tryIOError (execute db "ROLLBACK" []) >> pure ())

hasCurrentConversationSchema :: Database -> IO Bool
hasCurrentConversationSchema db =
  (== [[SqlText convIndexSchemaVersion]]) <$> query db "SELECT value FROM meta WHERE key='schema_version'" []

withCurrentConversationIndex :: FilePath -> a -> (Database -> IO a) -> IO a
withCurrentConversationIndex path unavailable action = do
  result <- tryIOError $ withReadOnlyDatabase path $ \db -> do
    current <- hasCurrentConversationSchema db
    if current then action db else pure unavailable
  pure (either (const unavailable) id result)

-- Refresh local conversation index for a repository using default tool paths & ~/.gremlin/serve.json.
refreshRepoConversations :: Repository -> Database -> Text -> [FilePath] -> IO Int
refreshRepoConversations repo projectionDb repoId worktreeRoots = do
  matcher <- loadRepoRefMatcher repo projectionDb
  refreshRepoConversationsWithMatcher repo matcher repoId worktreeRoots

-- The caller can release the repository projection locks before this refresh.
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
  | Map.null (matcherRefs matcher) && Map.null (matcherDocPaths matcher) && Map.null (matcherCommits matcher) =
      pure 0
  | otherwise = do
      createDirectoryIfMissing True (takeDirectory (pathsIndexDb paths))
      canonMain <- canonicalizePath (repositoryRoot repo)
      allRoots <- conversationWorktreeRoots repo worktreeRoots
      workspaceOwner <- newConversationWorkspaceOwner repo allRoots
      originUrl <- either (const Nothing) (Just . normalizeGitUrl . Text.strip) <$>
        tryIOError (gitText repo ["remote", "get-url", "origin"])
      withConversationIndexWriter (pathsIndexDb paths) $ do
        sources <- flip enabledConversationSources repoId <$> readConfig
        if null sources
          then pure 0
          else withDatabase (pathsIndexDb paths) Nothing $ \idxDb -> do
            initializeConvIndexSchema idxDb
            codexCount <- if "codex" `elem` sources
              then indexCodexRepo paths idxDb matcher repoId canonMain workspaceOwner originUrl
              else pure 0
            claudeCount <- if "claude" `elem` sources
              then indexClaudeRepo paths idxDb matcher repoId canonMain allRoots workspaceOwner
              else pure 0
            agCount <- if "antigravity" `elem` sources
              then indexAntigravityRepo paths idxDb matcher repoId canonMain workspaceOwner
              else pure 0
            t3Count <- if "t3" `elem` sources
              then indexT3Repo paths idxDb matcher repoId canonMain workspaceOwner
              else pure 0
            pure (codexCount + claudeCount + agCount + t3Count)

conversationWorktreeRoots :: Repository -> [FilePath] -> IO [FilePath]
conversationWorktreeRoots repo extraRoots = do
  inventory <- tryIOError (gitText repo ["worktree", "list", "--porcelain", "-z"])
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

-- A known checkout takes precedence over weaker origin and directory-name hints.
-- Reuse the result for paths in the same checkout during this refresh.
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
                checkout <- tryIOError (discoverRepository (Just dir))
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
  :: ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath ->
     (Text -> IO (Maybe Bool)) -> Maybe Text -> IO Int
indexCodexRepo paths idxDb matcher repoId canonMain workspaceOwner originUrl = do
  let stateDbPath = pathsCodexDir paths </> "state_5.sqlite"
  exists <- doesFileExist stateDbPath
  if not exists
    then pure 0
    else do
      rowsRes <- tryIOError $ withReadOnlyDatabase stateDbPath $ \cxDb -> do
        spawnRows <- either (const []) id <$> tryIOError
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
          previouslyIndexed <- query idxDb
            "SELECT conv_id FROM conversations WHERE repo_id=? AND source='codex'" [SqlText repoId]
          let cachedIds = Set.fromList [cid | [SqlText cid] <- previouslyIndexed]
          scanned <- mapM (\th -> do
            matching <- matchesRepo parents th
            if matching
              then do
                n <- indexCodexThread idxDb matcher repoId canonMain th
                when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
                pure n
              else if Set.member (cxId th) cachedIds
                then fromEnum <$> forgetConversation idxDb repoId "codex" (cxId th) Nothing
                else pure 0) threads
          pure (sum scanned)
 where
  parseCodexRows spawnMap rawRows =
    let -- Build full parent map (from both thread_spawn_edges and JSON source.subagent.thread_spawn.parent_thread_id)
        jsonParents = Map.fromList
          [ (tid, pid)
          | (SqlText tid : rest) <- rawRows
          , [SqlText srcTxt, _] <- [drop 17 rest]
          , Just pid <- [extractSubagentParent srcTxt]
          ]
        fullParentMap = Map.union spawnMap jsonParents
        -- Identify real interactive top-level threads (exclude headless `exec`, `guardian_review`, `review`, etc.)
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
    | "{" `Text.isPrefixOf` srcTxt = False -- subagent / guardian / review JSON source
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
        -- Pure spawned subagent of an interactive UI thread: index and fold under rootParent!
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

indexCodexThread :: Database -> RepoRefMatcher -> Text -> FilePath -> CodexThreadRow -> IO Int
indexCodexThread idxDb matcher repoId canonMain th = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let statusTxt = if cxArchived th then "archived" else "idle"
      rpath = cxRolloutPath th
  rpathExists <- if null rpath then pure False else doesFileExist rpath
  let sourcePathText = if rpathExists then Just (Text.pack rpath) else Nothing
  -- Always keep conversation metadata fresh (title/archived/pinned/recency may change without rollout growth).
  upsertConversation idxDb
    "codex" (cxId th) repoId (Text.pack canonMain) (cxTitle th) statusTxt
    (cxArchived th) (cxPinned th) (cxCreatedAt th) (cxUpdatedAt th) (cxRecencyAt th)
    (cxBranch th) (nonEmptyText (cxCwd th)) (cxModel th) (cxParentId th) (cxIsSubagent th) (cxSpawnParentId th)
    Nothing Nothing sourcePathText Nothing (cxTokensUsed th)

  didScan <- if rpathExists
    then fst <$> scanJsonlConversation False (\_ _ -> pure True) idxDb matcher "codex" (cxId th) repoId rpath nowSec parseCodexJsonlMeta
    else pure False

  -- Record the session's commit after scanning so a reset cannot drop this fallback.
  metadataMentionAdded <- case cxGitSha th >>= \s -> lookupUniqueCommitSha matcher (Text.toLower s) of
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

parseCodexJsonlMeta :: BS.ByteString -> (Text, Maybe Text, Maybe Text, Text)
parseCodexJsonlMeta rawBytes = case eitherDecodeStrict' rawBytes of
  Right (Object obj) ->
    let recType = fromMaybe "" (lookupStr "type" obj)
        ts = lookupStr "timestamp" obj
        ordTxt = case KeyMap.lookup "ordinal" obj of
          Just (Number n) -> Just (Text.pack (show (round n :: Integer)))
          _ -> Nothing
        (role, bodyTxt) = case KeyMap.lookup "payload" obj of
          Just (Object pObj) ->
            let pType = fromMaybe recType (lookupStr "type" pObj)
            in if pType == "reasoning" || pType == "token_count"
                 then ("thought", "") -- Never index reasoning/thought blocks or token telemetry.
                 else
                   let r = case lookupStr "role" pObj of
                         Just roleStr -> normalizeRole roleStr
                         Nothing
                           | "tool" `Text.isInfixOf` pType || "call" `Text.isInfixOf` pType -> "tool"
                           | pType == "user_message" -> "user"
                           | otherwise -> "assistant"
                       rawTxt = extractVisibleText pObj
                   in if r == "user"
                        then case classifyUserMessage rawTxt of
                          UserHarnessSkip -> ("system", "")
                          UserTaskNotification _ summary _ -> ("tool", summary)
                          UserTraceEvent _ body -> ("tool", body)
                          UserCommand cmd -> ("user", cmd)
                          UserPrompt clean -> ("user", clean)
                        else (r, rawTxt)
          _ -> ("assistant", "")
    in (role, ts, ordTxt, bodyTxt)
  _ -> ("assistant", Nothing, Nothing, "")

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
  :: ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath -> [FilePath] ->
     (Text -> IO (Maybe Bool)) -> IO Int
indexClaudeRepo paths idxDb matcher repoId canonMain allRoots workspaceOwner = do
  let projectsDir = pathsClaudeDir paths </> "projects"
  exists <- doesDirectoryExist projectsDir
  if not exists
    then pure 0
    else do
      liveMap <- loadClaudeLiveSessions (pathsClaudeDir paths)
      liveWorkspaces <- filterM (fmap (== Just True) . workspaceOwner)
        (Set.toList (Set.fromList (mapMaybe clsCwd (Map.elems liveMap))))
      dirNames <- either (const []) id <$> tryIOError (listDirectory projectsDir)
      let encodedRoots = map encodeClaudeProjectDir allRoots
          candidates = encodedRoots <> map (encodeClaudeProjectDir . Text.unpack) liveWorkspaces
          matchesDir dirName =
            let d = Text.pack dirName
            in any (\enc -> d == enc || (enc <> "-") `Text.isPrefixOf` d) candidates
          matchingDirs = [projectsDir </> d | d <- dirNames, matchesDir d]
      -- Collect all JSONL files across matching project directories (including subagents nested dirs if present)
      fileEntries <- fmap concat $ mapM collectClaudeJsonlFiles matchingDirs
      -- Sort newest-first by mtime so recent conversations appear within seconds.
      let sortedFiles = sortOn (Down . snd) fileEntries
      scanned <- mapM (\(fpath, mtimeUtc) -> do
        let verify = verifyClaudeWorkspace projectsDir encodedRoots workspaceOwner liveMap fpath
        n <- indexClaudeFile verify idxDb matcher liveMap repoId canonMain fpath mtimeUtc
        when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
        pure n) sortedFiles
      pure (sum scanned)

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
        -- A sidechain can run in a temporary directory outside its parent's checkout.
        let parentTranscript = takeDirectory (takeDirectory fpath) <> ".jsonl"
        parentCwd <- tryIOError (withBinaryFile parentTranscript ReadMode readClaudeWorkspaceHint)
        case parentCwd of
          Right (Just path) -> (== Just True) <$> workspaceOwner path
          _ -> pure False

readClaudeWorkspaceHint :: Handle -> IO (Maybe Text)
readClaudeWorkspaceHint handle = do
  hSeek handle AbsoluteSeek 0
  bytes <- BS.hGet handle (256 * 1024)
  -- Inspect only complete metadata records. A directory-name prefix by itself is ambiguous.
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
        -- Also descend into <session-uuid>/subagents/ if present, but not arbitrary deep trees.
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

data ClaudeMetaAcc = ClaudeMetaAcc
  { cmaSessionId :: !(Maybe Text)
  , cmaCustomTitle :: !(Maybe Text)
  , cmaAgentName :: !(Maybe Text)
  , cmaFirstPrompt :: !(Maybe Text)
  , cmaLastPrompt :: !(Maybe Text)
  , cmaCreatedAt :: !(Maybe Text)
  , cmaLastMessagedAt :: !(Maybe Text)
  , cmaBranch :: !(Maybe Text)
  , cmaCwd :: !(Maybe Text)
  , cmaModel :: !(Maybe Text)
  , cmaIsSidechain :: !Bool
  , cmaParentSessionId :: !(Maybe Text)
  , cmaTurnCount :: !Int
  }

emptyClaudeMetaAcc :: ClaudeMetaAcc
emptyClaudeMetaAcc = ClaudeMetaAcc Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing False Nothing 0

indexClaudeFile
  :: (Bool -> Handle -> IO Bool) -> Database -> RepoRefMatcher -> Map.Map Text ClaudeLiveSession ->
     Text -> FilePath -> FilePath -> UTCTime -> IO Int
indexClaudeFile verify idxDb matcher liveMap repoId canonMain fpath mtimeUtc = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let fallbackId = Text.pack (dropExtension (takeFileNameOnly fpath))
      mtimeIso = formatUtcIso mtimeUtc
      -- Check if file sits inside .../<parent-uuid>/subagents/<agent-id>.jsonl
      parentDirName = takeFileNameOnly (takeDirectory fpath)
      grandParentName = takeFileNameOnly (takeDirectory (takeDirectory fpath))
      isSubagentPath = parentDirName == "subagents"
      pathParentId = if isSubagentPath && not (null grandParentName) then Just (Text.pack grandParentName) else Nothing
  -- First scan mentions incrementally (reusing watermark check).
  (didScan, maybeMeta) <- scanJsonlConversationWithMeta False verify idxDb matcher "claude" fallbackId repoId fpath nowSec
    parseClaudeJsonlLine emptyClaudeMetaAcc updateClaudeMeta
  case maybeMeta of
    Nothing -> do
      -- File unchanged; still refresh live running status if currently active in sessions JSON.
      case Map.lookup fallbackId liveMap of
        Just live ->
          execute idxDb
            "UPDATE conversations SET status='running', last_opened_at=COALESCE(?, last_opened_at) WHERE repo_id=? AND source='claude' AND conv_id=?"
            [maybe SqlNull SqlText (clsUpdatedAt live), SqlText repoId, SqlText fallbackId]
        Nothing ->
          execute idxDb
            "UPDATE conversations SET status='idle' WHERE repo_id=? AND source='claude' AND conv_id=? AND status='running'"
            [SqlText repoId, SqlText fallbackId]
      pure (fromEnum didScan)
    Just meta -> do
      -- Claude writes the Agent call's short description next to a subagent transcript.
      launchDescription <- if isSubagentPath
        then readClaudeSubagentDescription (dropExtension fpath <> ".meta.json")
        else pure Nothing
      let convId = fallbackId
          live = Map.lookup convId liveMap
          statusTxt = maybe "idle" (\l -> if clsStatus l == "idle" then "idle" else "running") live
          explicitTitle = (live >>= clsName) `orElseMaybe` cmaCustomTitle meta `orElseMaybe` cmaAgentName meta
            `orElseMaybe` launchDescription
          title = fromMaybe ("Claude session " <> Text.take 8 convId)
            (explicitTitle `orElseMaybe` cmaFirstPrompt meta `orElseMaybe` cmaLastPrompt meta)
          created = cmaCreatedAt meta `orElseMaybe` (live >>= clsStartedAt) `orElseMaybe` Just mtimeIso
          lastMsg = cmaLastMessagedAt meta `orElseMaybe` Just mtimeIso
          lastOpen = (live >>= clsUpdatedAt) `orElseMaybe` Just mtimeIso
          -- Pure automated sidechains fold under parent; non-sidechain nested sessions stay separate!
          isSub = isSubagentPath || cmaIsSidechain meta
          parentId = if isSub then pathParentId `orElseMaybe` cmaParentSessionId meta else Nothing
      -- Merge with existing conversation metadata on incremental tailing so title/created_at are preserved.
      prevRows <- query idxDb
        "SELECT title,created_at,git_branch,worktree_path,model,step_count FROM conversations WHERE repo_id=? AND source='claude' AND conv_id=?"
        [SqlText repoId, SqlText convId]
      let (finalTitle, finalCreated, finalBranch, finalCwd, finalModel, finalSteps) = case prevRows of
            [[SqlText pTitle, pCreated, pBranch, pCwd, pModel, pSteps]] ->
              ( fromMaybe pTitle explicitTitle
              , nonEmptySqlText pCreated `orElseMaybe` created
              , cmaBranch meta `orElseMaybe` nonEmptySqlText pBranch
              , cmaCwd meta `orElseMaybe` nonEmptySqlText pCwd
              , cmaModel meta `orElseMaybe` nonEmptySqlText pModel
              , Just (fromMaybe 0 (sqlMaybeInt pSteps) + fromIntegral (cmaTurnCount meta))
              )
            _ -> (title, created, cmaBranch meta, cmaCwd meta, cmaModel meta, Just (fromIntegral (cmaTurnCount meta)))
      upsertConversation idxDb
        "claude" convId repoId (Text.pack canonMain) (cleanTitle finalTitle ("Claude session " <> Text.take 8 convId))
        statusTxt False False finalCreated lastMsg lastOpen
        finalBranch finalCwd finalModel parentId isSub parentId
        Nothing Nothing (Just (Text.pack fpath)) finalSteps Nothing
      pure (if didScan then 1 else 0)

readClaudeSubagentDescription :: FilePath -> IO (Maybe Text)
readClaudeSubagentDescription path = do
  bytes <- tryIOError (BS.readFile path)
  pure $ case bytes of
    Right raw | BS.length raw <= 65536, Right (Object obj) <- eitherDecodeStrict' raw ->
      lookupStr "description" obj >>= nonEmptyText . Text.strip
    _ -> Nothing

parseClaudeJsonlLine :: BS.ByteString -> (Text, Maybe Text, Maybe Text, Text)
parseClaudeJsonlLine rawBytes = case eitherDecodeStrict' rawBytes of
  Right (Object obj) ->
    let recType = fromMaybe "" (lookupStr "type" obj)
        ts = lookupStr "timestamp" obj
        recId = lookupStr "uuid" obj `orElseMaybe` lookupStr "messageId" obj
        isMeta = KeyMap.lookup "isMeta" obj == Just (Bool True)
    in if (recType /= "user" && recType /= "assistant") || isMeta
         then ("system", ts, recId, "")
         else
           let (role, bodyTxt) = case KeyMap.lookup "message" obj of
                 Just (Object mObj) ->
                   let isToolResultOnly = hasOnlyToolResults mObj
                       vis = extractVisibleText mObj
                   in if isToolResultOnly
                        then ("tool", vis)
                        else if recType == "user"
                          then case classifyUserMessage vis of
                            UserHarnessSkip -> ("system", "")
                            UserTaskNotification _ summary _ -> ("tool", summary)
                            UserTraceEvent _ body -> ("tool", body)
                            UserCommand cmd -> ("user", cmd)
                            UserPrompt clean -> ("user", clean)
                          else ("assistant", vis)
                 _ -> (if recType == "user" then "user" else "assistant", "")
           in (role, ts, recId, bodyTxt)
  _ -> ("assistant", Nothing, Nothing, "")

updateClaudeMeta :: ClaudeMetaAcc -> BS.ByteString -> ClaudeMetaAcc
updateClaudeMeta !acc rawBytes
  | not shouldParse =
      if isUserLine || isAssistantLine
        then acc {cmaTurnCount = cmaTurnCount acc + 1}
        else acc
  | otherwise = case eitherDecodeStrict' rawBytes of
      Right (Object obj) ->
        let recType = fromMaybe "" (lookupStr "type" obj)
            ts = lookupStr "timestamp" obj
            newCustomTitle = if recType == "custom-title" then lookupStr "customTitle" obj else Nothing
            newAgentName = if recType == "agent-name" then lookupStr "agentName" obj else Nothing
            newLastPrompt = if recType == "last-prompt" then lookupStr "lastPrompt" obj else Nothing
            isMeta = KeyMap.lookup "isMeta" obj == Just (Bool True)
            firstPrompt = if isJust (cmaFirstPrompt acc) || recType /= "user" || isMeta
              then cmaFirstPrompt acc
              else case KeyMap.lookup "message" obj of
                Just (Object mObj) ->
                  case classifyUserMessage (extractVisibleText mObj) of
                    UserPrompt clean ->
                      let candidate = cleanTitle clean ""
                      in if Text.null candidate then Nothing else Just candidate
                    UserCommand cmd ->
                      let candidate = cleanTitle cmd ""
                      in if Text.null candidate then Nothing else Just candidate
                    _ -> Nothing
                _ -> Nothing
            isMsg = recType == "user" || recType == "assistant"
            msgModel = case KeyMap.lookup "message" obj of
              Just (Object mObj) -> lookupStr "model" mObj
              _ -> Nothing
            isSide = case KeyMap.lookup "isSidechain" obj of
              Just (Bool True) -> True
              _ -> False
            sid = lookupStr "sessionId" obj
            parentSid = if isSide then sid else Nothing
        in acc
            { cmaSessionId = cmaSessionId acc `orElseMaybe` sid
            , cmaCustomTitle = newCustomTitle `orElseMaybe` cmaCustomTitle acc
            , cmaAgentName = newAgentName `orElseMaybe` cmaAgentName acc
            , cmaFirstPrompt = firstPrompt
            , cmaLastPrompt = newLastPrompt `orElseMaybe` cmaLastPrompt acc
            , cmaCreatedAt = cmaCreatedAt acc `orElseMaybe` ts
            , cmaLastMessagedAt = if isMsg then ts `orElseMaybe` cmaLastMessagedAt acc else cmaLastMessagedAt acc
            , cmaBranch = lookupStr "gitBranch" obj `orElseMaybe` cmaBranch acc
            , cmaCwd = lookupStr "cwd" obj `orElseMaybe` cmaCwd acc
            , cmaModel = msgModel `orElseMaybe` cmaModel acc
            , cmaIsSidechain = cmaIsSidechain acc || isSide
            , cmaParentSessionId = cmaParentSessionId acc `orElseMaybe` parentSid
            , cmaTurnCount = cmaTurnCount acc + if isMsg then 1 else 0
            }
      _ -> acc
 where
  isTitleMeta = BS.length rawBytes < 65536 && any (`BS.isInfixOf` rawBytes)
    [ "\"type\":\"custom-title\"", "\"type\": \"custom-title\""
    , "\"type\":\"agent-name\"", "\"type\": \"agent-name\""
    , "\"type\":\"last-prompt\"", "\"type\": \"last-prompt\""
    ]
  isUserLine = BS.isInfixOf "\"type\":\"user\"" rawBytes || BS.isInfixOf "\"type\": \"user\"" rawBytes
  isAssistantLine = BS.isInfixOf "\"type\":\"assistant\"" rawBytes || BS.isInfixOf "\"type\": \"assistant\"" rawBytes
  isSideLine = not (cmaIsSidechain acc) &&
    (BS.isInfixOf "\"isSidechain\":true" rawBytes || BS.isInfixOf "\"isSidechain\": true" rawBytes)
  needUserMeta = isNothing (cmaFirstPrompt acc) || isNothing (cmaBranch acc) ||
    isNothing (cmaCwd acc) || isNothing (cmaCreatedAt acc) || isNothing (cmaSessionId acc)
  needAssistantMeta = isNothing (cmaModel acc)
  shouldParse = isTitleMeta || isSideLine || (needUserMeta && isUserLine) || (needAssistantMeta && isAssistantLine)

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
  :: ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath
  -> (Text -> IO (Maybe Bool)) -> IO Int
indexAntigravityRepo paths idxDb matcher repoId canonMain workspaceOwner = do
  let summaryDbPath = pathsAntigravityDir paths </> "conversation_summaries.db"
  exists <- doesFileExist summaryDbPath
  if not exists
    then pure 0
    else do
      rowsRes <- tryIOError $ withReadOnlyDatabase summaryDbPath $ \agDb -> do
        parentRows <- either (const []) id <$> tryIOError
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
            n <- indexAntigravityConv idxDb matcher repoId canonMain c
            when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
            pure n) matching
          pure (sum scanned)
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
    ] =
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

indexAntigravityConv :: Database -> RepoRefMatcher -> Text -> FilePath -> AntigravityConvRow -> IO Int
indexAntigravityConv idxDb matcher repoId canonMain conv = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let tpath = agTranscriptPath conv
  tExists <- doesFileExist tpath
  let srcPathTxt = if tExists then Just (Text.pack tpath) else Nothing
      lastMsg = agLastModifiedAt conv `orElseMaybe` agLastUserAt conv
  upsertConversation idxDb
    "antigravity" (agId conv) repoId (Text.pack canonMain) (agTitle conv) (agStatus conv)
    False False (agLastUserAt conv) lastMsg (agLastModifiedAt conv)
    Nothing (listToMaybe (agWorkspacePaths conv)) Nothing (agParentId conv) (agIsSubagent conv) (agSpawnParentId conv)
    Nothing Nothing srcPathTxt (agStepCount conv) Nothing
  if not tExists
    then pure 0
    else do
      (didScan, _) <- scanJsonlConversation False (\_ _ -> pure True) idxDb matcher "antigravity" (agId conv) repoId tpath nowSec parseAntigravityJsonlLine
      pure (if didScan then 1 else 0)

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
  -- RFC 8089 Windows file URIs look like file:///C:/Users/... -> strip leading '/' before drive letter.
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

unwrapAntigravityUserRequest :: Text -> Text
unwrapAntigravityUserRequest raw =
  case extractXmlTag "USER_REQUEST" raw of
    Just inner -> Text.strip inner
    Nothing ->
      let stripped = stripXmlBlock "CONTEXT_SUMMARY"
            (stripXmlBlock "ADDITIONAL_METADATA"
              (stripXmlBlock "SYSTEM_MESSAGE" raw))
      in Text.strip stripped

parseAntigravityJsonlLine :: BS.ByteString -> (Text, Maybe Text, Maybe Text, Text)
parseAntigravityJsonlLine rawBytes = case eitherDecodeStrict' rawBytes of
  Right (Object obj) ->
    let recType = fromMaybe "" (lookupStr "type" obj)
        ts = lookupStr "created_at" obj
        stepTxt = case KeyMap.lookup "step_index" obj of
          Just (Number n) -> Just (Text.pack (show (round n :: Integer)))
          _ -> Nothing
    in case recType of
         "USER_INPUT" ->
           let raw = fromMaybe "" (lookupStr "content" obj)
               clean = unwrapAntigravityUserRequest raw
           in if Text.null clean then ("system", ts, stepTxt, "") else ("user", ts, stepTxt, clean)
         "PLANNER_RESPONSE" ->
           -- Index visible assistant content; if absent, index tool_calls as "tool". Never index `thinking`!
           let ans = fromMaybe "" (lookupStr "content" obj)
           in if not (Text.null ans)
                then ("assistant", ts, stepTxt, ans)
                else case KeyMap.lookup "tool_calls" obj of
                  Just v ->
                    let tcTxt = decodeLenient (LBS.toStrict (encode v))
                    in if Text.null tcTxt then ("thought", ts, stepTxt, "") else ("tool", ts, stepTxt, tcTxt)
                  Nothing -> ("thought", ts, stepTxt, "")
         "GENERIC" ->
           let out = fromMaybe "" (lookupStr "content" obj)
           in if Text.null out then ("system", ts, stepTxt, "") else ("tool", ts, stepTxt, out)
         _ -> ("system", ts, stepTxt, "")
  _ -> ("system", Nothing, Nothing, "")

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
  if hasV2 then pure (Just v2) else do
    hasV1 <- doesFileExist v1
    pure (if hasV1 then Just v1 else Nothing)

readT3EnvironmentId :: FilePath -> IO (Maybe Text)
readT3EnvironmentId t3Dir = do
  let envFile = t3Dir </> "userdata" </> "environment-id"
  res <- tryIOError (BS.readFile envFile)
  pure $ case res of
    Right bs -> nonEmptyText (decodeLenient bs)
    Left _ -> Nothing

indexT3Repo
  :: ConversationSourcePaths -> Database -> RepoRefMatcher -> Text -> FilePath
  -> (Text -> IO (Maybe Bool)) -> IO Int
indexT3Repo paths idxDb matcher repoId canonMain workspaceOwner = do
  mDbPath <- resolveT3DbPath (pathsT3Dir paths)
  case mDbPath of
    Nothing -> pure 0
    Just t3DbPath -> do
      mEnvId <- readT3EnvironmentId (pathsT3Dir paths)
      forM_ mEnvId $ \eid ->
        execute idxDb "INSERT OR REPLACE INTO meta(key,value) VALUES ('t3_environment_id',?)" [SqlText eid]
      threadsRes <- tryIOError $ withReadOnlyDatabase t3DbPath loadT3Threads
      case threadsRes of
        Left _ -> pure 0
        Right threads -> do
          let threadMap = Map.fromList [(t3Id t, t) | t <- threads]
          matching <- filterM (matchesT3Repo threadMap) threads
          if null matching
            then pure 0
            else do
              scanned <- mapM (\th -> do
                n <- indexT3Thread idxDb t3DbPath matcher repoId canonMain th
                when (n > 0 && pathsPaceDelayMicros paths > 0) (threadDelay (pathsPaceDelayMicros paths))
                pure n) matching
              pure (sum scanned)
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
      rs <- either (const []) id <$> tryIOError
        (query t3Db "SELECT thread_id,provider_name,status,COALESCE(resume_cursor_json,'') FROM provider_session_runtime" [])
      pure $ Map.fromList
        [ (tid, (normalizeT3Provider pname, st, parseT3ResumeCursor cursorJson))
        | [SqlText tid, SqlText pname, SqlText st, SqlText cursorJson] <- rs
        ]
    else pure Map.empty
  v1SessMap <- if Set.member "projection_thread_sessions" tables
    then do
      rs <- either (const []) id <$> tryIOError
        (query t3Db "SELECT thread_id,COALESCE(provider_name,''),COALESCE(status,''),COALESCE(provider_thread_id,''),COALESCE(provider_session_id,'') FROM projection_thread_sessions" [])
      pure $ Map.fromList
        [ (tid, (normalizeT3Provider pname, st, nonEmptyText ptid `orElseMaybe` nonEmptyText psid))
        | [SqlText tid, SqlText pname, SqlText st, SqlText ptid, SqlText psid] <- rs
        ]
    else pure Map.empty
  v2ProvMap <- if Set.member "orchestration_v2_projection_provider_threads" tables
    then do
      rs <- either (const []) id <$> tryIOError
        (query t3Db "SELECT COALESCE(thread_id,''),provider,COALESCE(status,''),provider_thread_id FROM orchestration_v2_projection_provider_threads WHERE thread_id IS NOT NULL" [])
      pure $ Map.fromList
        [ (tid, (normalizeT3Provider pname, st, nonEmptyText ptid))
        | [SqlText tid, SqlText pname, SqlText st, SqlText ptid] <- rs
        , not (Text.null tid)
        ]
    else pure Map.empty

  -- Prefer orchestration_v2_projection_threads when present and populated; otherwise use projection_threads.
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

indexT3Thread :: Database -> FilePath -> RepoRefMatcher -> Text -> FilePath -> T3ThreadRow -> IO Int
indexT3Thread idxDb t3DbPath matcher repoId canonMain th = do
  nowSec <- round <$> getPOSIXTime :: IO Int64
  let tid = t3Id th
      srcKey = "t3:" <> tid
      stampBytes = Text.encodeUtf8 (fromMaybe "" (t3UpdatedAt th))
  stampHash <- BS.take 8 <$> sha256 stampBytes
  -- Always keep conversation metadata fresh (including provider link for cross-tool dedup!).
  upsertConversation idxDb
    "t3" tid repoId (Text.pack canonMain) (t3Title th) (t3Status th)
    (t3Archived th) (t3Pinned th) (t3CreatedAt th) (t3UpdatedAt th) (t3UpdatedAt th)
    (t3Branch th) (t3WorktreePath th `orElseMaybe` t3WorkspaceRoot th) Nothing
    (t3ParentId th) (t3IsSubagent th) (t3SpawnParentId th)
    (t3ProviderSource th) (t3ProviderConvId th) (Just (Text.pack t3DbPath)) Nothing Nothing
  wmRows <- query idxDb
    "SELECT header_hash FROM source_watermarks WHERE repo_id=? AND source='t3' AND conv_id=? AND source_key=?"
    [SqlText repoId, SqlText tid, SqlText srcKey]
  case wmRows of
    [[SqlBlob oldHash]] | oldHash == stampHash -> pure 0
    _ -> do
      msgsRes <- tryIOError $ withReadOnlyDatabase t3DbPath $ \t3Db ->
        loadT3ThreadMessages t3Db (t3IsV2 th) tid
      case msgsRes of
        Left _ -> pure 0
        Right msgs -> do
          let stepMsg (!acc, !cmSet) (msgId, role, ts, bodyTxt) =
                let hits = scanLineMentions matcher bodyTxt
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
          writeAll `onException` (tryIOError (execute idxDb "ROLLBACK" []) >> pure ())
          pure 1

loadT3ThreadMessages :: Database -> Bool -> Text -> IO [(Text, Text, Maybe Text, Text)]
loadT3ThreadMessages t3Db preferV2 tid = do
  v2Rows <- if preferV2
    then either (const []) id <$> tryIOError
      (query t3Db
        ("SELECT message_id,role,created_at,payload_json,COALESCE(search_text,'') " <>
         "FROM orchestration_v2_projection_messages WHERE thread_id=? ORDER BY created_at ASC, message_id ASC")
        [SqlText tid])
    else pure []
  if not (null v2Rows)
    then pure (mapMaybe parseV2Msg v2Rows)
    else do
      v1Rows <- either (const []) id <$> tryIOError
        (query t3Db
          ("SELECT message_id,role,created_at,text " <>
           "FROM projection_thread_messages WHERE thread_id=? ORDER BY created_at ASC, message_id ASC")
          [SqlText tid])
      pure
        [ (mid, normalizeRole role, nonEmptyText crAt, txt)
        | [SqlText mid, SqlText role, SqlText crAt, SqlText txt] <- v1Rows
        , not (Text.null (Text.strip txt))
        ]
 where
  parseV2Msg [SqlText mid, SqlText role, SqlText crAt, SqlText payloadJson, SqlText searchTxt] =
    let mTxt = case eitherDecodeStrict' (Text.encodeUtf8 payloadJson) of
          Right (Object o) -> lookupStr "text" o `orElseMaybe` nonEmptyText (extractVisibleText o)
          _ -> Nothing
        bodyTxt = fromMaybe searchTxt mTxt
    in if Text.null (Text.strip bodyTxt) then Nothing else Just (mid, normalizeRole role, nonEmptyText crAt, bodyTxt)
  parseV2Msg _ = Nothing

-- ============================================================================
-- Shared Streaming Byte-Offset JSONL Scanner + Self-Healing Peek
-- ============================================================================

data LineMentionAcc = LineMentionAcc
  { lmaFirstOffset :: !Int64
  , lmaFirstLen :: !Int
  , lmaFirstHash :: !BS.ByteString
  , lmaFirstRecId :: !(Maybe Text)
  , lmaFirstRole :: !Text
  , lmaFirstAt :: !(Maybe Text)
  , lmaLastAt :: !(Maybe Text)
  , lmaCount :: !Int
  , lmaSnippet :: !Text
  }

scanJsonlConversation
  :: Bool -> (Bool -> Handle -> IO Bool) -> Database -> RepoRefMatcher -> Text -> Text -> Text -> FilePath -> Int64
  -> (BS.ByteString -> (Text, Maybe Text, Maybe Text, Text))
  -> IO (Bool, ())
scanJsonlConversation forceReset verify idxDb matcher source convId repoId fpath nowSec parseLine = do
  (didScan, _) <- scanJsonlConversationWithMeta forceReset verify idxDb matcher source convId repoId fpath nowSec
    parseLine () (\() _ -> ())
  pure (didScan, ())

scanJsonlConversationWithMeta
  :: Bool -> (Bool -> Handle -> IO Bool) -> Database -> RepoRefMatcher -> Text -> Text -> Text -> FilePath -> Int64
  -> (BS.ByteString -> (Text, Maybe Text, Maybe Text, Text))
  -> meta
  -> (meta -> BS.ByteString -> meta)
  -> IO (Bool, Maybe meta)
scanJsonlConversationWithMeta forceReset verify idxDb matcher source convId repoId fpath nowSec parseLine initMeta stepMeta = do
  snapshot <- tryIOError $ do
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
      (needsReset, startOffset, skipEntirely) <- case wmRows of
        [[SqlInteger oldInode, SqlInteger oldSize, SqlInteger oldMtime, SqlInteger oldOff, oldHdr]]
          | not forceReset && oldInode == inode && oldOff >= 0 && oldOff <= oldSize ->
              if oldSize == sizeBytes && oldMtime == mtimeNs && oldHdr == SqlBlob headerHash
                then pure (False, oldOff, True)
                else do
                  oldPrefixHash <- if oldSize >= 512
                    then pure headerHash
                    else hashHeader (BS.take (fromIntegral oldSize) header)
                  pure $ if sizeBytes > oldSize && oldHdr == SqlBlob oldPrefixHash
                    then (False, oldOff, False)
                    else (True, 0, False)
        _ -> pure (True, 0, False)
      if skipEntirely
        then pure (Right Nothing)
        else do
          belongs <- verify (not needsReset) handle
          if not belongs
            then do
              stable <- snapshotCurrent handle inode sizeBytes mtime False
              pure (if stable then Left () else Right Nothing)
            else do
              -- Count existing commit mentions so incremental tailing respects the cap.
              existingCommitRows <- if needsReset then pure [] else query idxDb
                "SELECT target_id FROM conversation_mentions WHERE repo_id=? AND source=? AND conv_id=? AND target_type='commit'"
                [SqlText repoId, SqlText source, SqlText convId]
              let existingCommits = Set.fromList [cid | [SqlText cid] <- existingCommitRows]
              (finalOff, mentionMap, finalMeta) <-
                streamScanJsonl handle startOffset sizeBytes matcher existingCommits parseLine initMeta stepMeta
              -- An append beyond the captured size will be picked up on the next pass.
              current <- snapshotCurrent handle inode sizeBytes mtime True
              if current
                then pure (Right (Just (needsReset, inode, sizeBytes, mtimeNs, headerHash, finalOff, mentionMap, finalMeta)))
                else pure (Right Nothing)
  case snapshot of
    Right (Left ()) -> do
      removed <- forgetConversation idxDb repoId source convId (Just fpath)
      pure (removed, Nothing)
    Right (Right (Just (needsReset, inode, sizeBytes, mtimeNs, headerHash, finalOff, mentionMap, finalMeta))) -> do
      execute idxDb "BEGIN IMMEDIATE" []
      let writeAll = do
            when needsReset $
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
            execute idxDb "COMMIT" []
      writeAll `onException` (tryIOError (execute idxDb "ROLLBACK" []) >> pure ())
      pure (True, Just finalMeta)
    _ -> pure (False, Nothing)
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
    when (BS.length chunk /= count) (ioError (userError "Conversation file shrank during scan."))
    pure chunk

  loop !lineOff !pending !acc !commits !meta = do
    chunk <- readChunk (lineOff + fromIntegral (BS.length pending))
    if BS.null chunk
      -- Leave the cursor at the start of any unterminated record.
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
        if not (lineMightMatchBytes matcher rawLine)
          then pure (acc, commits, meta')
          else do
            let (role, ts, recId, bodyTxt) = parseLine rawLine
                hits = scanLineMentions matcher bodyTxt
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
                              -- Prefer user/assistant prose over noisy tool stdout for primary snippet & peek target.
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

-- Ultra-fast raw-byte pre-filter: skips 99%+ of JSONL lines without UTF-8 decoding or JSON parsing.
lineMightMatchBytes :: RepoRefMatcher -> BS.ByteString -> Bool
lineMightMatchBytes matcher bs
  | not (Map.null (matcherDocPaths matcher)) && BS8.isInfixOf "gremlin:/" bs = True
  | otherwise = go True bs
 where
  go _ s | BS.null s = False
  go atBoundary s
    | atBoundary && isLowerHexByte (BS.head s) =
        let (hexRun, rest) = BS.span isLowerHexByte s
            len = BS.length hexRun
            nextBoundary = BS.null rest || not (isWordByte (BS.head rest))
        in if nextBoundary && len >= 7 && len <= 40
             then
               let hexTxt = Text.decodeLatin1 hexRun
                   hitRef = len >= 8 && len <= 32 && Map.member (Text.take 8 hexTxt) (matcherRefs matcher)
                   hitCommit = Map.member (Text.take 7 hexTxt) (matcherCommits matcher)
               in hitRef || hitCommit || go False rest
             else go False rest
    | otherwise =
        let b = BS.head s
        in if isWordByte b
             then go False (BS.dropWhile isWordByte s)
             else go True (BS.dropWhile (not . isWordByte) s)

  isLowerHexByte w = (w >= 48 && w <= 57) || (w >= 97 && w <= 102)
  isWordByte w = (w >= 48 && w <= 57) || (w >= 65 && w <= 90) || (w >= 97 && w <= 122) || w == 95

-- ============================================================================
-- O(1) Byte-Offset Peek with Self-Healing Invalidation
-- ============================================================================

peekConversationMention
  :: Repository -> Database -> Text -> Text -> Text -> Text -> Text -> IO (Either Text PeekTurnResult)
peekConversationMention repo projectionDb repoId source convId targetType targetId = do
  paths <- defaultConversationSourcePaths
  peekConversationMentionWith paths repo projectionDb repoId source convId targetType targetId

peekConversationMentionWith
  :: ConversationSourcePaths -> Repository -> Database -> Text -> Text -> Text -> Text -> Text
  -> IO (Either Text PeekTurnResult)
peekConversationMentionWith paths repo projectionDb repoId source convId targetType targetId =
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
              -- Another refresh may have repaired the offset while we waited.
              latest <- tryPeek idxDb False
              either (rescan idxDb) pure latest
          Right ready -> pure ready
 where
  dbPath = pathsIndexDb paths
  whenEnabled action = do
    sources <- flip enabledConversationSources repoId <$> loadConversationConfig
    if source `elem` sources
      then action
      else pure (Left "Conversation indexing is disabled for this repository or source.")

  rescan idxDb fpath = do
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
      [[SqlText title, _, SqlNull, _, _, recIdVal, roleVal, atVal]] ->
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
  sources <- flip enabledConversationSources repoId <$> loadConversationConfig
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if null sources || not exists
    then pure []
    else do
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
        -- Also fetch parent conversation rows for any folded pure subagents whose parent wasn't directly in rows.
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

  -- One row per top-level conversation. When only its subagents mention the target, the row keeps
  -- the parent for display but points at the most recently active subagent's transcript.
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

  -- Merge T3 Code threads with their underlying Codex/Claude conversation into one row
  -- carrying BOTH app links (Open in T3 Code + Open in Codex/Claude).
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
sourceDisplayLabel "codex" = "Codex"
sourceDisplayLabel "claude" = "Claude"
sourceDisplayLabel "antigravity" = "Antigravity"
sourceDisplayLabel "t3" = "T3 Code"
sourceDisplayLabel s = s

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

-- | Like 'loadConversationDetail'. Given a subagent this conversation launched, directly or
-- through other subagents, the matched turn is where this conversation started that branch.
loadConversationDetailFocused
  :: Maybe FilePath -> Text -> Text -> Text -> Maybe (Text, Text) -> Maybe Text -> Bool
  -> IO (Either Text ConversationDetail)
loadConversationDetailFocused maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll = do
  sources <- flip enabledConversationSources repoId <$> loadConversationConfig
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
                targetOff <- case maybeTarget of
                  Just (tType, tId) -> do
                    mRows <- query idxDb
                      ("SELECT first_byte_offset FROM conversation_mentions " <>
                       "WHERE source=? AND conv_id=? AND repo_id=? AND target_type=? AND target_id=? LIMIT 1")
                      [SqlText source, SqlText convId, SqlText repoId, SqlText tType, SqlText tId]
                    pure $ case mRows of
                      [[SqlInteger off]] -> Just off
                      _ -> Nothing
                  Nothing -> pure Nothing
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
                           , targetOff, isSub, lineage, children, focusChild, appLinks, resumeCmd ))
              _ -> pure Nothing
          case metaRes of
            Just (title, st, archVal, pinVal, crVal, lmVal, loVal, brVal, mdlVal, mSrcPath, targetOff, isSub, lineage, children, focusChild, appLinks, resumeCmd) -> do
              launchOff <- case (focusChild >>= launchNeedle source, mSrcPath) of
                (Just needle, Just p) | source /= "t3" -> findFirstLineContaining (Text.unpack p) needle
                _ -> pure Nothing
              let launchNeedles = [(clConvId c, n) | c <- children, Just n <- [launchNeedle source (clConvId c)]]
                  -- A launch point is focused instead of mentions, so mentions do not count as matches there.
                  (scanOff, scanTarget) = if isJust focusChild then (launchOff, Nothing) else (targetOff, maybeTarget)
              (turns, clippedBefore, clippedAfter) <- case (source, mSrcPath) of
                (_, Nothing) -> pure ([], False, False)
                ("t3", Just p) -> do
                  t3Turns <- loadT3StructuredTurns (Text.unpack p) convId scanTarget
                  pure (t3Turns, False, False)
                (_, Just p) -> parseStructuredTurns source (Text.unpack p) scanOff scanTarget launchNeedles showAll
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
            execute idxDb "COMMIT" []
      wipe `onException` (tryIOError (execute idxDb "ROLLBACK" []) >> pure ())

loadT3StructuredTurns :: FilePath -> Text -> Maybe (Text, Text) -> IO [ConversationTurn]
loadT3StructuredTurns t3DbPath tid maybeTarget = do
  res <- tryIOError $ withReadOnlyDatabase t3DbPath $ \t3Db ->
    loadT3ThreadMessages t3Db True tid
  pure $ case res of
    Left _ -> []
    Right msgs ->
      let targetNeedles = case maybeTarget of
            Nothing -> []
            Just (tType, tId) ->
              let lower = Text.toLower tId
                  minL = if tType == "commit" then 7 else 8
              in [Text.take minL lower | Text.length lower >= minL]
          matches txt =
            let lo = Text.toLower txt
            in any (`Text.isInfixOf` lo) targetNeedles
          step (done, cur) (_, role, ts, body)
            | role == "user" =
                let done' = if hasTurnContent cur then cur : done else done
                    fresh = emptyTurnBuilder
                      { tbTriggerKind = "user"
                      , tbUserPrompt = Just body
                      , tbUserAt = ts
                      , tbMatched = matches body
                      }
                in (done', fresh)
            | role == "assistant" =
                let cur' = cur
                      { tbAssistantParts = body : tbAssistantParts cur
                      , tbAssistantAt = ts `orElseMaybe` tbAssistantAt cur
                      , tbMatched = tbMatched cur || matches body
                      }
                in (done, cur')
            | otherwise =
                let cur' = cur
                      { tbTools = (role, truncateToolText body) : tbTools cur
                      , tbMatched = tbMatched cur || matches body
                      }
                in (done, cur')
          (doneRev, lastCur) = foldl' step ([], emptyTurnBuilder) msgs
          builders = reverse (if hasTurnContent lastCur then lastCur : doneRev else doneRev)
      in [finalizeTurn idx tb | (idx, tb) <- zip [1 :: Int ..] builders]

-- | The conversations that launched a subagent, outermost first. A launcher this repository did not
-- index is skipped in favour of the conversation the subagent folds under.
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

-- | Subagents a conversation launched directly, in launch order.
conversationChildren :: Database -> Text -> Text -> Text -> IO [ConversationLink]
conversationChildren db repoId source convId = do
  rows <- query db
    ("SELECT conv_id,title,status,last_messaged_at FROM conversations " <>
     "WHERE repo_id=? AND source=? AND spawn_parent_conv_id=? AND is_subagent=1 AND status<>'deleted' " <>
     "ORDER BY COALESCE(created_at,last_messaged_at,''),conv_id LIMIT 60")
    [SqlText repoId, SqlText source, SqlText convId]
  pure [ConversationLink cid title st (nonEmptySqlText lm) | [SqlText cid, SqlText title, SqlText st, lm] <- rows]

-- | The direct child of a conversation on the launch path to a descendant subagent.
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

-- | The text that identifies a subagent inside the transcript that launched it. Codex records the
-- child thread ID; Claude records the agent ID that names the subagent's transcript.
launchNeedle :: Text -> Text -> Maybe BS.ByteString
launchNeedle source cid =
  let needle = if source == "claude" then fromMaybe cid (Text.stripPrefix "agent-" cid) else cid
  in if Text.length needle >= 6 then Just (Text.encodeUtf8 needle) else Nothing

-- | Start offset of the first line containing the needle, read in bounded chunks.
findFirstLineContaining :: FilePath -> BS.ByteString -> IO (Maybe Int64)
findFirstLineContaining fpath needle
  | BS.null needle = pure Nothing
  | otherwise = either (const Nothing) id <$> tryIOError (withBinaryFile fpath ReadMode (\h -> loop h 0 BS.empty 0))
 where
  keepBytes = BS.length needle - 1
  -- carry holds the last bytes of the previous chunk so a needle can span chunks; lineStart is
  -- where the line containing carry's first byte begins.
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

data ClassifiedUserMsg
  = UserPrompt !Text
  | UserCommand !Text
  | UserTaskNotification !(Maybe Text) !Text !(Maybe Text)
  | UserTraceEvent !Text !Text
  | UserHarnessSkip
  deriving stock (Eq, Show)

classifyUserMessage :: Text -> ClassifiedUserMsg
classifyUserMessage raw =
  let stripped0 = stripXmlBlock "system-reminder" (stripXmlBlock "local-command-caveat" raw)
      stripped = Text.strip (unwrapXmlTag "pasted_content" stripped0)
  in if Text.null stripped
       then UserHarnessSkip
       else if "<environment_context>" `Text.isPrefixOf` stripped
            || "# AGENTS.md instructions" `Text.isPrefixOf` stripped
            || "<INSTRUCTIONS>" `Text.isPrefixOf` stripped
            || "<permissions instructions>" `Text.isPrefixOf` stripped
         then UserHarnessSkip
       else if "<task-notification>" `Text.isInfixOf` stripped
         then decodeTaskNotification stripped
       else if "<subagent_notification>" `Text.isPrefixOf` stripped
         then
           let inner = fromMaybe stripped (extractXmlTag "subagent_notification" stripped)
           in UserTaskNotification (Just "subagent") (Text.strip inner) Nothing
       else if "<turn_aborted>" `Text.isPrefixOf` stripped
         then
           let inner = fromMaybe "Turn aborted" (extractXmlTag "turn_aborted" stripped)
           in UserTraceEvent "turn-aborted" (Text.strip inner)
       else if "<local-command-stdout>" `Text.isPrefixOf` stripped
         then case extractXmlTag "local-command-stdout" stripped of
           Just inner | not (Text.null (Text.strip inner)) -> UserTraceEvent "local-command" (Text.strip inner)
           _ -> UserHarnessSkip
       else if "<command-name>" `Text.isInfixOf` stripped || "<command-message>" `Text.isInfixOf` stripped
         then
           let cmdName = fromMaybe "" (extractXmlTag "command-name" stripped `orElseMaybe`
                 fmap ("/" <>) (extractXmlTag "command-message" stripped))
               cmdArgs = fromMaybe "" (extractXmlTag "command-args" stripped)
               combined = Text.strip (cmdName <> if Text.null (Text.strip cmdArgs) then "" else " " <> Text.strip cmdArgs)
           in if Text.null combined then UserHarnessSkip else UserCommand combined
       else UserPrompt stripped

decodeTaskNotification :: Text -> ClassifiedUserMsg
decodeTaskNotification txt =
  let blocks = extractAllXmlTags "task-notification" txt
      -- Also keep any real user text outside the notification blocks, just in case.
      outside = Text.strip (stripXmlBlock "task-notification" txt)
      renderBlock blk =
        let mStatus = Text.strip <$> extractXmlTag "status" blk
            mTaskId = Text.strip <$> extractXmlTag "task-id" blk
            mSummary = Text.strip <$> extractXmlTag "summary" blk
            mResult = Text.strip <$> extractXmlTag "result" blk
            metaParts = catMaybes
              [ mStatus
              , fmap ("task " <>) mTaskId
              ]
            metaTxt = if null metaParts then Nothing else Just (Text.intercalate " · " metaParts)
            summary = fromMaybe (fromMaybe "Background task update" mResult) mSummary
            extraDetail = case mResult of
              Just r | not (Text.null r) && Just r /= mSummary -> Just (truncateToolText r)
              _ -> Nothing
        in (metaTxt, summary, extraDetail)
  in case map renderBlock blocks of
       [(mMeta, summary, mDetail)] ->
         let body = if Text.null outside then summary else summary <> "\n\n" <> outside
         in UserTaskNotification mMeta body mDetail
       manyBlocks@(_:_) ->
         let summaries = [maybe "" (\m -> "[" <> m <> "] ") mMeta <> s | (mMeta, s, _) <- manyBlocks]
             body = Text.intercalate "\n" summaries <> if Text.null outside then "" else "\n\n" <> outside
             metaTxt = Just (Text.pack (show (length manyBlocks)) <> " tasks")
         in UserTaskNotification metaTxt body Nothing
       [] -> UserTaskNotification Nothing txt Nothing

extractXmlTag :: Text -> Text -> Maybe Text
extractXmlTag tag hay =
  let openTok = "<" <> tag <> ">"
      closeTok = "</" <> tag <> ">"
      (_, afterOpen) = Text.breakOn openTok hay
  in if Text.null afterOpen
       then Nothing
       else
         let innerAndRest = Text.drop (Text.length openTok) afterOpen
             (inner, rest) = Text.breakOn closeTok innerAndRest
         in if Text.null rest then Nothing else Just inner

extractAllXmlTags :: Text -> Text -> [Text]
extractAllXmlTags tag = go
 where
  openTok = "<" <> tag <> ">"
  closeTok = "</" <> tag <> ">"
  go s =
    let (_, afterOpen) = Text.breakOn openTok s
    in if Text.null afterOpen
         then []
         else
           let innerAndRest = Text.drop (Text.length openTok) afterOpen
               (inner, rest) = Text.breakOn closeTok innerAndRest
           in if Text.null rest
                then []
                else inner : go (Text.drop (Text.length closeTok) rest)

stripXmlBlock :: Text -> Text -> Text
stripXmlBlock tag = go
 where
  openPrefix = "<" <> tag
  closeTok = "</" <> tag <> ">"
  go s =
    let (before, after) = Text.breakOn openPrefix s
    in if Text.null after
         then s
         else
           let (_, afterClose) = Text.breakOn closeTok after
           in if Text.null afterClose
                then before
                else before <> go (Text.drop (Text.length closeTok) afterClose)

unwrapXmlTag :: Text -> Text -> Text
unwrapXmlTag tag = go
 where
  openPrefix = "<" <> tag
  closeTok = "</" <> tag <> ">"
  go s =
    let (before, after) = Text.breakOn openPrefix s
    in if Text.null after
         then s
         else
           let (_, gtRest) = Text.breakOn ">" after
           in if Text.null gtRest
                then s
                else
                  let innerAndRest = Text.drop 1 gtRest
                      (inner, afterClose) = Text.breakOn closeTok innerAndRest
                  in if Text.null afterClose
                       then before <> innerAndRest
                       else before <> inner <> go (Text.drop (Text.length closeTok) afterClose)

data TurnBuilder = TurnBuilder
  { tbTriggerKind :: !Text
  , tbTriggerMeta :: !(Maybe Text)
  , tbUserPrompt :: !(Maybe Text)
  , tbUserAt :: !(Maybe Text)
  , tbThoughts :: ![Text]
  , tbTools :: ![(Text, Text)]
  , tbAssistantParts :: ![Text]
  , tbAssistantAt :: !(Maybe Text)
  , tbMatched :: !Bool
  , tbLaunched :: ![Text]
  }

emptyTurnBuilder :: TurnBuilder
emptyTurnBuilder = TurnBuilder "user" Nothing Nothing Nothing [] [] [] Nothing False []

hasTurnContent :: TurnBuilder -> Bool
hasTurnContent tb =
  isJust (tbUserPrompt tb) || not (null (tbAssistantParts tb)) ||
  not (null (tbThoughts tb)) || not (null (tbTools tb))

finalizeTurn :: Int -> TurnBuilder -> ConversationTurn
finalizeTurn idx tb =
  let ansParts = reverse (tbAssistantParts tb)
      -- Keep the final substantive assistant answer (or join non-empty assistant replies in order).
      answer = case filter (not . Text.null) ansParts of
        [] -> Nothing
        parts -> Just (Text.intercalate "\n\n" parts)
  in ConversationTurn
      { ctIndex = idx
      , ctTriggerKind = tbTriggerKind tb
      , ctTriggerMeta = tbTriggerMeta tb
      , ctUserPrompt = tbUserPrompt tb
      , ctUserAt = tbUserAt tb
      , ctThoughts = reverse (tbThoughts tb)
      , ctToolCalls = reverse (tbTools tb)
      , ctAssistantAnswer = answer
      , ctAssistantAt = tbAssistantAt tb
      , ctMatchesTarget = tbMatched tb
      , ctLaunched = reverse (tbLaunched tb)
      }

-- | Keep each launched subagent only on the first turn that mentions it; later turns only talk to it.
firstLaunchesOnly :: [ConversationTurn] -> [ConversationTurn]
firstLaunchesOnly = snd . mapAccumL step Set.empty
 where
  step seen turn =
    let fresh = nub (filter (`Set.notMember` seen) (ctLaunched turn))
    in (foldr Set.insert seen fresh, turn {ctLaunched = fresh})

parseStructuredTurns
  :: Text -> FilePath -> Maybe Int64 -> Maybe (Text, Text) -> [(Text, BS.ByteString)] -> Bool
  -> IO ([ConversationTurn], Bool, Bool)
parseStructuredTurns source fpath targetOff maybeTarget launchNeedles showAll = do
  sizeRes <- tryIOError (fromIntegral <$> getFileSize fpath :: IO Int64)
  let fileSize = either (const 0) id sizeRes
      useWindow = not showAll && fileSize > 4 * 1024 * 1024 && isJust targetOff
  case (useWindow, targetOff) of
    (True, Just off) -> do
      let winRadius = 2 * 1024 * 1024 :: Int64
          winStart = max 0 (off - winRadius)
          winEnd = min fileSize (off + winRadius)
      turns <- scanRange winStart (Just winEnd)
      if any ctMatchesTarget turns
        then pure (turns, winStart > 0, winEnd < fileSize)
        else do
          fullTurns <- scanRange 0 Nothing
          pure (fullTurns, False, False)
    _ -> do
      fullTurns <- scanRange 0 Nothing
      pure (fullTurns, False, False)
 where
  chunkSize = 65536
  targetNeedles = case maybeTarget of
    Nothing -> []
    Just (tType, tId) ->
      let lower = Text.toLower tId
          minL = if tType == "commit" then 7 else 8
      in [Text.take minL lower | Text.length lower >= minL]

  textMentionsTarget txt =
    let lowerTxt = Text.toLower txt
    in any (`Text.isInfixOf` lowerTxt) targetNeedles

  scanRange startOff maybeEndOff = do
    res <- tryIOError $ withBinaryFile fpath ReadMode $ \handle -> do
      if startOff > 0
        then do
          hSeek handle AbsoluteSeek (fromIntegral startOff)
          -- Discard partial line at seek boundary so we start on a clean JSONL line.
          skipPartialLine handle startOff maybeEndOff
        else streamTurnLoop handle 0 maybeEndOff BS.empty [] emptyTurnBuilder
    pure $ case res of
      Left _ -> []
      Right builders -> firstLaunchesOnly
        [ finalizeTurn idx tb
        | (idx, tb) <- zip [1 :: Int ..] builders
        ]

  skipPartialLine handle !off maybeEnd = do
    chunk <- BS.hGet handle chunkSize
    if BS.null chunk
      then pure []
      else case BS.elemIndex 10 chunk of
        Nothing ->
          let !nextOff = off + fromIntegral (BS.length chunk)
          in case maybeEnd of
               Just endOff | nextOff >= endOff -> pure []
               _ -> skipPartialLine handle nextOff maybeEnd
        Just nlIdx ->
          let afterNl = BS.drop (nlIdx + 1) chunk
              !nextOff = off + fromIntegral (nlIdx + 1)
          in drain handle nextOff maybeEnd afterNl [] emptyTurnBuilder

  streamTurnLoop handle !lineOff maybeEnd !pending !done !cur = do
    let pastEnd = case maybeEnd of
          Just endOff -> lineOff >= endOff
          Nothing -> False
    if pastEnd
      then pure (reverse (if hasTurnContent cur then cur : done else done))
      else do
        chunk <- BS.hGet handle chunkSize
        if BS.null chunk
          then do
            let (!done', !cur') = if BS.null pending
                  then (done, cur)
                  else applyLine lineOff (stripCR pending) done cur
                finalList = if hasTurnContent cur' then cur' : done' else done'
            pure (reverse finalList)
          else
            let combined = if BS.null pending then chunk else pending <> chunk
            in if BS.length combined > maxJsonlLineBytes && not (BS.elem 10 combined)
                 then skipOversized handle (lineOff + fromIntegral (BS.length combined)) maybeEnd done cur
                 else drain handle lineOff maybeEnd combined done cur

  skipOversized handle !off maybeEnd !done !cur = do
    chunk <- BS.hGet handle chunkSize
    if BS.null chunk
      then pure (reverse (if hasTurnContent cur then cur : done else done))
      else case BS.elemIndex 10 chunk of
        Nothing -> skipOversized handle (off + fromIntegral (BS.length chunk)) maybeEnd done cur
        Just nlIdx -> drain handle (off + fromIntegral (nlIdx + 1)) maybeEnd (BS.drop (nlIdx + 1) chunk) done cur

  drain handle !lineOff maybeEnd !buf !done !cur =
    case BS.elemIndex 10 buf of
      Nothing -> streamTurnLoop handle lineOff maybeEnd buf done cur
      Just nlIdx ->
        let rawLine = stripCR (BS.take nlIdx buf)
            afterNl = BS.drop (nlIdx + 1) buf
            !nextOff = lineOff + fromIntegral (nlIdx + 1)
            (!done', !cur') = applyLine lineOff rawLine done cur
        in case maybeEnd of
             Just endOff | nextOff >= endOff ->
               pure (reverse (if hasTurnContent cur' then cur' : done' else done'))
             _ -> drain handle nextOff maybeEnd afterNl done' cur'

  stripCR bs = case BS.unsnoc bs of
    Just (prefix, 13) -> prefix
    _ -> bs

  -- Fast raw-byte pre-filter skips non-turn JSONL lines (attachment, api-request-blob, telemetry, isMeta) without JSON parsing.
  mightBeTurnLine rawLine
    | source == "claude" =
        not (BS.isInfixOf "\"isMeta\":true" rawLine || BS.isInfixOf "\"isMeta\": true" rawLine) &&
        (BS.isInfixOf "\"type\":\"user\"" rawLine || BS.isInfixOf "\"type\": \"user\"" rawLine ||
         BS.isInfixOf "\"type\":\"assistant\"" rawLine || BS.isInfixOf "\"type\": \"assistant\"" rawLine)
    | source == "codex" =
        BS.isInfixOf "\"type\":\"response_item\"" rawLine || BS.isInfixOf "\"type\": \"response_item\"" rawLine ||
        BS.isInfixOf "\"type\":\"event_msg\"" rawLine || BS.isInfixOf "\"type\": \"event_msg\"" rawLine
    | source == "antigravity" =
        BS.isInfixOf "\"type\":\"USER_INPUT\"" rawLine || BS.isInfixOf "\"type\": \"USER_INPUT\"" rawLine ||
        BS.isInfixOf "\"type\":\"PLANNER_RESPONSE\"" rawLine || BS.isInfixOf "\"type\": \"PLANNER_RESPONSE\"" rawLine ||
        BS.isInfixOf "\"type\":\"GENERIC\"" rawLine || BS.isInfixOf "\"type\": \"GENERIC\"" rawLine
    | otherwise = True

  -- Launch records (Codex SubAgentActivity events, Claude Agent results, Antigravity invoke_subagent) carry one of these keys.
  launchLineHints
    | source == "claude" = ["agentId"]
    | source == "codex" = ["agent_thread_id", "spawn"]
    | source == "antigravity" = ["invoke_subagent", "conversationId"]
    | otherwise = []

  launchedOnLine rawLine
    | null launchNeedles || not (any (`BS.isInfixOf` rawLine) launchLineHints) = []
    | otherwise = [cid | (cid, needle) <- launchNeedles, needle `BS.isInfixOf` rawLine]

  applyLine !lineOff rawLine !done !cur
    | BS.null rawLine = (done, cur)
    | otherwise =
        let offHit = targetOff == Just lineOff
            (!done', !cur') =
              if not (mightBeTurnLine rawLine) then (done, cur)
              else case source of
                "claude" -> applyClaudeTurnLine offHit rawLine done cur
                "codex" -> applyCodexTurnLine offHit rawLine done cur
                "antigravity" -> applyAntigravityTurnLine offHit rawLine done cur
                _ -> (done, cur)
            launched = launchedOnLine rawLine
        in if not offHit && null launched
             then (done', cur')
             else
               -- The indexed record may be one the turn view does not render, such as a launch event;
               -- it still belongs to the turn in progress.
               (done', cur' {tbMatched = tbMatched cur' || offHit, tbLaunched = reverse launched <> tbLaunched cur'})

  applyUserInput offHit ts rawUserText tools done cur =
    let rawHit = offHit || textMentionsTarget rawUserText || any (\(_, out) -> textMentionsTarget out) tools
    in if Text.null rawUserText
         then
           let cur' = cur
                 { tbTools = reverse tools <> tbTools cur
                 , tbMatched = tbMatched cur || rawHit
                 }
           in (done, cur')
         else case classifyUserMessage rawUserText of
           UserHarnessSkip ->
             let cur' = if null tools then cur
                        else cur {tbTools = reverse tools <> tbTools cur, tbMatched = tbMatched cur || rawHit}
             in (done, cur')
           UserTraceEvent lbl body ->
             let cur' = cur
                   { tbTools = (lbl, truncateToolText body) : reverse tools <> tbTools cur
                   , tbMatched = tbMatched cur || rawHit
                   }
             in (done, cur')
           UserTaskNotification mMeta summary mDetail ->
             let extraTools = maybe [] (\d -> [("task-result", d)]) mDetail <> reverse tools
             in if null (tbAssistantParts cur) && hasTurnContent cur
                  then
                    -- Arrived mid-turn while the assistant was still working: keep inside the collapsed trace.
                    let noteLabel = maybe "task-notification" ("task-notification · " <>) mMeta
                        cur' = cur
                          { tbTools = (noteLabel, summary) : extraTools <> tbTools cur
                          , tbMatched = tbMatched cur || rawHit
                          }
                    in (done, cur')
                  else
                    -- Triggered a fresh assistant wakeup turn after a completed turn: render with dedicated notification header!
                    let done' = if hasTurnContent cur then cur : done else done
                        fresh = emptyTurnBuilder
                          { tbTriggerKind = "task-notification"
                          , tbTriggerMeta = mMeta
                          , tbUserPrompt = Just summary
                          , tbUserAt = ts
                          , tbTools = extraTools
                          , tbMatched = rawHit
                          }
                    in (done', fresh)
           UserCommand cmdTxt ->
             let done' = if hasTurnContent cur then cur : done else done
                 fresh = emptyTurnBuilder
                   { tbTriggerKind = "command"
                   , tbUserPrompt = Just cmdTxt
                   , tbUserAt = ts
                   , tbTools = reverse tools
                   , tbMatched = rawHit
                   }
             in (done', fresh)
           UserPrompt cleanTxt ->
             let done' = if hasTurnContent cur then cur : done else done
                 fresh = emptyTurnBuilder
                   { tbTriggerKind = "user"
                   , tbUserPrompt = Just cleanTxt
                   , tbUserAt = ts
                   , tbTools = reverse tools
                   , tbMatched = rawHit
                   }
             in (done', fresh)

  applyClaudeTurnLine offHit rawLine done cur = case eitherDecodeStrict' rawLine of
    Right (Object obj) ->
      let recType = fromMaybe "" (lookupStr "type" obj)
          ts = lookupStr "timestamp" obj
          isMeta = KeyMap.lookup "isMeta" obj == Just (Bool True)
      in case recType of
           "user" | isMeta -> (done, cur)
           "user" -> case KeyMap.lookup "message" obj of
             Just (Object mObj) ->
               let (texts, _, tools) = splitClaudeMessageBlocks mObj
                   userText = Text.strip (Text.intercalate "\n\n" texts)
               in applyUserInput offHit ts userText tools done cur
             _ -> (done, cur)
           "assistant" -> case KeyMap.lookup "message" obj of
             Just (Object mObj) ->
               let (texts, thoughts, tools) = splitClaudeMessageBlocks mObj
                   ansText = Text.strip (Text.intercalate "\n\n" texts)
                   hit = offHit || textMentionsTarget ansText || any (\(_, out) -> textMentionsTarget out) tools
                   cur' = cur
                     { tbThoughts = reverse thoughts <> tbThoughts cur
                     , tbTools = reverse tools <> tbTools cur
                     , tbAssistantParts = if Text.null ansText then tbAssistantParts cur else ansText : tbAssistantParts cur
                     , tbAssistantAt = ts `orElseMaybe` tbAssistantAt cur
                     , tbMatched = tbMatched cur || hit
                     }
               in (done, cur')
             _ -> (done, cur)
           _ -> (done, cur)
    _ -> (done, cur)

  applyCodexTurnLine offHit rawLine done cur = case eitherDecodeStrict' rawLine of
    Right (Object obj) ->
      let ts = lookupStr "timestamp" obj
      in case KeyMap.lookup "payload" obj of
           Just (Object pObj) ->
             let pType = fromMaybe "" (lookupStr "type" pObj)
                 role = fromMaybe "" (lookupStr "role" pObj)
             in case pType of
                  "reasoning" ->
                    let summaryTxt = extractReasoningSummary pObj
                        cur' = if Text.null summaryTxt then cur
                               else cur {tbThoughts = summaryTxt : tbThoughts cur}
                    in (done, cur')
                  "message" | role == "user" ->
                    applyUserInput offHit ts (Text.strip (extractVisibleText pObj)) [] done cur
                  "message" | role == "assistant" ->
                    let ansText = Text.strip (extractVisibleText pObj)
                        hit = offHit || textMentionsTarget ansText
                        cur' = if Text.null ansText then cur
                               else cur
                                 { tbAssistantParts = ansText : tbAssistantParts cur
                                 , tbAssistantAt = ts `orElseMaybe` tbAssistantAt cur
                                 , tbMatched = tbMatched cur || hit
                                 }
                    in (done, cur')
                  "user_message" ->
                    applyUserInput offHit ts (Text.strip (extractVisibleText pObj)) [] done cur
                  _ | "call" `Text.isInfixOf` pType || "tool" `Text.isInfixOf` pType ->
                    let toolName = fromMaybe pType (lookupStr "name" pObj)
                        toolBody = truncateToolText (extractVisibleText pObj)
                        hit = offHit || textMentionsTarget toolBody
                        cur' = if Text.null toolBody then cur
                               else cur
                                 { tbTools = (toolName, toolBody) : tbTools cur
                                 , tbMatched = tbMatched cur || hit
                                 }
                    in (done, cur')
                  _ -> (done, cur)
           _ -> (done, cur)
    _ -> (done, cur)

  applyAntigravityTurnLine offHit rawLine done cur = case eitherDecodeStrict' rawLine of
    Right (Object obj) ->
      let recType = fromMaybe "" (lookupStr "type" obj)
          ts = lookupStr "created_at" obj
      in case recType of
           "USER_INPUT" ->
             let raw = fromMaybe "" (lookupStr "content" obj)
             in case extractXmlTag "USER_REQUEST" raw of
                  Just inner ->
                    let clean = Text.strip inner
                    in if Text.null clean then (done, cur)
                       else
                         let done' = if hasTurnContent cur then cur : done else done
                             fresh = emptyTurnBuilder
                               { tbTriggerKind = "user"
                               , tbUserPrompt = Just clean
                               , tbUserAt = ts
                               , tbMatched = offHit || textMentionsTarget clean
                               }
                         in (done', fresh)
                  Nothing ->
                    case extractXmlTag "SYSTEM_MESSAGE" raw of
                      Just sysInner ->
                        let summary = cleanTitle sysInner "System notification"
                        in if null (tbAssistantParts cur) && hasTurnContent cur
                             then (done, cur {tbTools = ("system-message", truncateToolText sysInner) : tbTools cur, tbMatched = tbMatched cur || offHit})
                             else
                               let done' = if hasTurnContent cur then cur : done else done
                                   fresh = emptyTurnBuilder
                                     { tbTriggerKind = "task-notification"
                                     , tbTriggerMeta = Just "system"
                                     , tbUserPrompt = Just summary
                                     , tbUserAt = ts
                                     , tbMatched = offHit || textMentionsTarget summary
                                     }
                               in (done', fresh)
                      Nothing ->
                        let clean = unwrapAntigravityUserRequest raw
                        in if Text.null clean then (done, cur)
                           else applyUserInput offHit ts clean [] done cur
           "PLANNER_RESPONSE" ->
             let mThought = lookupStr "thinking" obj
                 mAns = lookupStr "content" obj
                 toolList = case KeyMap.lookup "tool_calls" obj of
                   Just (Array arr) -> mapMaybe parseAgToolCall (Vector.toList arr)
                   _ -> []
                 hit = offHit || maybe False textMentionsTarget mAns || any (\(_, b) -> textMentionsTarget b) toolList
                 cur' = cur
                   { tbThoughts = maybe (tbThoughts cur) (\th -> truncateToolText th : tbThoughts cur) mThought
                   , tbTools = reverse toolList <> tbTools cur
                   , tbAssistantParts = maybe (tbAssistantParts cur) (: tbAssistantParts cur) mAns
                   , tbAssistantAt = if isJust mAns then ts `orElseMaybe` tbAssistantAt cur else tbAssistantAt cur
                   , tbMatched = tbMatched cur || hit
                   }
             in (done, cur')
           "GENERIC" ->
             case lookupStr "content" obj of
               Just out ->
                 let body = truncateToolText out
                     hit = offHit || textMentionsTarget out
                 in (done, cur {tbTools = ("tool_output", body) : tbTools cur, tbMatched = tbMatched cur || hit})
               Nothing -> (done, cur)
           _ -> (done, cur)
    _ -> (done, cur)

  parseAgToolCall (Object o) =
    let nm = fromMaybe "tool" (lookupStr "name" o `orElseMaybe` lookupStr "tool" o)
        args = case KeyMap.lookup "arguments" o `orElseMaybe` KeyMap.lookup "args" o `orElseMaybe` KeyMap.lookup "input" o of
          Just (String s) -> truncateToolText s
          Just v -> truncateToolText (decodeLenient (LBS.toStrict (encode v)))
          Nothing -> ""
    in Just (nm, args)
  parseAgToolCall _ = Nothing

splitClaudeMessageBlocks :: KeyMap.KeyMap Value -> ([Text], [Text], [(Text, Text)])
splitClaudeMessageBlocks mObj = case KeyMap.lookup "content" mObj of
  Just (String t) ->
    let s = Text.strip t
    in if Text.null s then ([], [], []) else ([s], [], [])
  Just (Array arr) -> foldl' step ([], [], []) (Vector.toList arr)
  _ -> ([], [], [])
 where
  step (ts, ths, tls) (Object bObj) = case lookupStr "type" bObj of
    Just "text" -> case lookupStr "text" bObj of
      Just t -> (ts <> [t], ths, tls)
      Nothing -> (ts, ths, tls)
    Just "thinking" -> case lookupStr "thinking" bObj `orElseMaybe` lookupStr "text" bObj of
      Just t -> (ts, ths <> [truncateToolText t], tls)
      Nothing -> (ts, ths, tls)
    Just "tool_use" ->
      let nm = fromMaybe "tool_use" (lookupStr "name" bObj)
          inp = case KeyMap.lookup "input" bObj of
            Just v -> truncateToolText (decodeLenient (LBS.toStrict (encode v)))
            Nothing -> ""
      in (ts, ths, tls <> [(nm, inp)])
    Just "tool_result" ->
      let out = truncateToolText (fromMaybe "" (lookupTextValue "content" bObj))
      in (ts, ths, tls <> [("tool_result", out)])
    _ -> (ts, ths, tls)
  step acc _ = acc

extractReasoningSummary :: KeyMap.KeyMap Value -> Text
extractReasoningSummary pObj =
  truncateToolText (fromMaybe "" (lookupTextValue "summary" pObj `orElseMaybe` lookupTextValue "text" pObj))

truncateToolText :: Text -> Text
truncateToolText raw =
  let s = Text.strip raw
  in if Text.length s <= 1800 then s else Text.take 1797 s <> "…"

hasOnlyToolResults :: KeyMap.KeyMap Value -> Bool
hasOnlyToolResults mObj = case KeyMap.lookup "content" mObj of
  Just (Array arr) ->
    let items = Vector.toList arr
    in not (null items) && all isToolResultBlock items
  _ -> False
 where
  isToolResultBlock (Object o) = lookupStr "type" o == Just "tool_result"
  isToolResultBlock _ = False

-- Extract visible text from a message/payload, explicitly excluding `thinking` and `reasoning` blocks!
extractVisibleText :: KeyMap.KeyMap Value -> Text
extractVisibleText obj =
  let parts = catMaybes
        [ KeyMap.lookup "content" obj >>= flattenVisibleValue
        , lookupStr "text" obj
        , lookupStr "output" obj
        , lookupStr "input" obj
        , lookupStr "arguments" obj
        ]
  in Text.intercalate "\n" (filter (not . Text.null) parts)

flattenVisibleValue :: Value -> Maybe Text
flattenVisibleValue (String t) = nonEmptyText t
flattenVisibleValue (Array arr) =
  let items = catMaybes (map flattenVisibleValue (Vector.toList arr))
  in if null items then Nothing else Just (Text.intercalate "\n" items)
flattenVisibleValue (Object o) = case lookupStr "type" o of
  Just "thinking" -> Nothing
  Just "reasoning" -> Nothing
  Just "redacted_thinking" -> Nothing
  _ ->
    let direct = catMaybes
          [ lookupStr "text" o
          , lookupStr "input_text" o
          , lookupStr "output_text" o
          , KeyMap.lookup "content" o >>= flattenVisibleValue
          , lookupStr "command" o
          ]
    in if null direct then Nothing else Just (Text.intercalate "\n" direct)
flattenVisibleValue _ = Nothing

-- ============================================================================
-- Low-level helpers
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
      remove `onException` (tryIOError (execute db "ROLLBACK" []) >> pure ())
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

lookupUniqueCommitSha :: RepoRefMatcher -> Text -> Maybe Text
lookupUniqueCommitSha matcher sha
  | Text.length sha < 7 = Nothing
  | otherwise = case Map.lookup (Text.take 7 sha) (matcherCommits matcher) of
      Just cands -> case filter (sha `Text.isPrefixOf`) cands of
        [single] -> Just single
        _ -> Nothing
      Nothing -> Nothing

lookupTextValue :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
lookupTextValue k obj = KeyMap.lookup k obj >>= flattenJsonText

flattenJsonText :: Value -> Maybe Text
flattenJsonText (String t) = nonEmptyText t
flattenJsonText (Array arr) =
  let items = catMaybes (map flattenJsonText (Vector.toList arr))
  in if null items then Nothing else Just (Text.intercalate "\n" items)
flattenJsonText (Object o) =
  let direct = catMaybes [lookupStr "text" o, lookupStr "input_text" o, lookupStr "output_text" o, lookupStr "content" o, lookupStr "command" o]
  in if null direct then Nothing else Just (Text.intercalate "\n" direct)
flattenJsonText _ = Nothing

lookupStr :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
lookupStr k obj = case KeyMap.lookup k obj of
  Just (String t) -> nonEmptyText t
  _ -> Nothing

lookupTimestampField :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
lookupTimestampField k obj = case KeyMap.lookup k obj of
  Just (String t) -> nonEmptyText t
  Just (Number n) ->
    let v = round n :: Int64
    in if v > 1000000000000
         then Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral v / 1000)))
         else if v > 1000000000
           then Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral v)))
           else Nothing
  _ -> Nothing

epochToIso :: SqlValue -> SqlValue -> Maybe Text
epochToIso (SqlInteger ms) _ | ms > 0 =
  Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral ms / 1000)))
epochToIso _ (SqlInteger sec) | sec > 0 =
  Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral sec)))
epochToIso _ _ = Nothing

formatUtcIso :: UTCTime -> Text
formatUtcIso = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

normalizeRole :: Text -> Text
normalizeRole r = case Text.toLower r of
  "user" -> "user"
  "assistant" -> "assistant"
  "developer" -> "system"
  "system" -> "system"
  _ -> "tool"

cleanTitle :: Text -> Text -> Text
cleanTitle raw fallback =
  let compact = Text.unwords (Text.words raw)
  in if Text.null compact then fallback
     else if Text.length compact <= 100 then compact else Text.take 97 compact <> "…"

snippetAroundToken :: Text -> Text -> Text
snippetAroundToken tok raw
  | Text.null tok = compactSnippet raw
  | otherwise = case Text.breakOn tok raw of
      (before, match)
        | Text.null match -> compactSnippet raw
        | otherwise ->
            let pos = Text.length before
                start = max 0 (pos - 65)
                window = Text.take 185 (Text.drop start raw)
                cleaned = Text.unwords (Text.words window)
                prefix = if start > 0 then "…" else ""
                suffix = if start + 185 < Text.length raw then "…" else ""
            in prefix <> cleaned <> suffix

compactSnippet :: Text -> Text
compactSnippet raw =
  let compact = Text.unwords (Text.words raw)
  in if Text.length compact <= 180 then compact else Text.take 177 compact <> "…"

normalizeGitUrl :: Text -> Text
normalizeGitUrl raw =
  let s0 = Text.strip raw
      s1 = fromMaybe s0 (Text.stripSuffix ".git" s0)
      s2 = case Text.stripPrefix "git@" s1 of
        Just rest -> Text.replace ":" "/" rest
        Nothing -> fromMaybe s1 (Text.stripPrefix "https://" s1 `orElseMaybe` Text.stripPrefix "http://" s1 `orElseMaybe` Text.stripPrefix "ssh://git@" s1)
  in Text.toLower (Text.dropWhileEnd (== '/') s2)

takeFileNameOnly :: FilePath -> FilePath
takeFileNameOnly p =
  let isSep c = c == '/' || c == '\\'
      stripped = reverse (dropWhile isSep (reverse p))
  in reverse (takeWhile (not . isSep) (reverse stripped))

decodeLenient :: BS.ByteString -> Text
decodeLenient = Text.decodeUtf8With TextError.lenientDecode

nonEmptyText :: Text -> Maybe Text
nonEmptyText t = let s = Text.strip t in if Text.null s then Nothing else Just s

nonEmptySqlText :: SqlValue -> Maybe Text
nonEmptySqlText (SqlText t) = nonEmptyText t
nonEmptySqlText _ = Nothing

sqlInt :: SqlValue -> Int64
sqlInt (SqlInteger n) = n
sqlInt _ = 0

sqlMaybeInt :: SqlValue -> Maybe Int64
sqlMaybeInt (SqlInteger n) = Just n
sqlMaybeInt _ = Nothing

orElseMaybe :: Maybe a -> Maybe a -> Maybe a
orElseMaybe a@(Just _) _ = a
orElseMaybe Nothing b = b
