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
  , ConversationSummary (..)
  , ConversationIndexStats (..)
  , emptyConversationIndexStats
  , ConversationListFilter (..)
  , noConversationListFilter
  , PeekTurnResult (..)
  , defaultConversationConfig
  , defaultConversationSourcePaths
  , defaultConversationSourcePathsWithEnv
  , conversationConfigPath
  , conversationConfigPathWithEnv
  , conversationsIndexPath
  , conversationsIndexPathWithEnv
  , tryLoadConversationConfig
  , tryLoadConversationConfigWithEnv
  , loadConversationConfig
  , loadConversationConfigWithEnv
  , saveConversationConfig
  , saveConversationConfigWithEnv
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
  , loadConversationDetailAndStatsWithConfig
  , loadConversationStats
  , loadConversationStatsWithConfig
  , loadTopLevelConversationCountWithConfig
  , listRepoConversations
  , listRepoConversationsWithConfig
  , loadRepoConversationsPageWithConfig
  , clearRepoConversationIndex
  , findFirstLineContaining
  , peekConversationMention
  , peekConversationMentionWith
  , peekConversationMentionWithConfig
  ) where

import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Gremlin.Conversations.Antigravity (indexAntigravityRepo)
import Gremlin.Conversations.Claude
  ( encodeClaudeProjectDir
  , indexClaudeRepo
  , loadClaudeLiveSessions
  , verifyClaudeWorkspace
  )
import Gremlin.Conversations.Codex (indexCodexRepo)
import Gremlin.Conversations.Store
  ( clearRepoConversationIndex
  , conversationWorktreeRoots
  , findFirstLineContaining
  , initializeConvIndexSchema
  , loadConversationDetail
  , loadConversationDetailFocused
  , loadConversationDetailFocusedWithConfig
  , loadConversationDetailAndStatsWithConfig
  , loadConversationStats
  , loadConversationStatsWithConfig
  , loadTopLevelConversationCountWithConfig
  , listRepoConversations
  , listRepoConversationsWithConfig
  , loadRepoConversationsPageWithConfig
  , newConversationWorkspaceOwner
  , queryConversationMentions
  , queryConversationMentionsWithConfig
  , readExactLine
  , scanJsonlConversation
  , tryRepoIO
  , withConversationIndexWriter
  , withCurrentConversationIndex
  )
import Gremlin.Conversations.T3 (indexT3Repo)
import Gremlin.Conversations.Turns
  ( loadT3ThreadMessages
  , parseAntigravityJsonlLine
  , parseClaudeJsonlLine
  , parseCodexJsonlMeta
  )
import Gremlin.Conversations.Types
import Gremlin.Crypto (sha256)
import Gremlin.Database
  ( Database
  , SqlValue (..)
  , execute
  , query
  , tryDatabaseOrIO
  , withDatabase
  , withReadOnlyDatabase
  )
import Gremlin.FileIndex (RepoRefMatcher, loadRepoRefMatcher, matcherDigest, matcherIsEmpty)
import Gremlin.Repository (Repository (..), gitText)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), takeDirectory)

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
