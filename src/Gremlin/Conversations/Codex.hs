module Gremlin.Conversations.Codex
  ( indexCodexRepo
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (filterM, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Gremlin.Conversations.Store
  ( pruneVanishedConversations
  , scanJsonlConversation
  , upsertConversation
  )
import Gremlin.Conversations.Turns (parseCodexJsonlMeta)
import Gremlin.Conversations.Types
import Gremlin.Database (Database, SqlValue (..), execute, query, tryDatabaseOrIO, withReadOnlyDatabase)
import Gremlin.FileIndex (RepoRefMatcher, lookupUniqueCommit)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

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
