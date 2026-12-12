{-# LANGUAGE BangPatterns #-}

module Gremlin.Conversations.T3
  ( indexT3Repo
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (onException)
import Control.Monad (filterM, forM_, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Gremlin.Conversations.Store
  ( maxCommitsPerConversation
  , pruneVanishedConversations
  , upsertConversation
  )
import Gremlin.Conversations.Turns (loadT3ThreadMessages)
import Gremlin.Conversations.Types
import Gremlin.Crypto (sha256)
import Gremlin.Database (Database, SqlValue (..), execute, query, tryDatabaseOrIO, withReadOnlyDatabase)
import Gremlin.FileIndex (RepoRefMatcher, scanBlockMentions)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Error (tryIOError)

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
    then either (const []) id <$> tryDatabaseOrIO
      (query t3Db
        ("SELECT thread_id,project_id,title,default_provider,COALESCE(active_provider_thread_id,'')," <>
         "created_at,updated_at,archived_at,payload_json " <>
         "FROM orchestration_v2_projection_threads WHERE deleted_at IS NULL ORDER BY updated_at DESC") [])
    else pure []
  if not (null v2Rows)
    then pure (parseV2Rows projMap runtimeMap v1SessMap v2ProvMap v2Rows)
    else if Set.member "projection_threads" tables
      then do
        v1Rows <- either (const []) id <$> tryDatabaseOrIO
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
      msgsRes <- tryDatabaseOrIO $ withReadOnlyDatabase t3DbPath $ \t3Db ->
        loadT3ThreadMessages t3Db (t3IsV2 th) tid
      case msgsRes of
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
