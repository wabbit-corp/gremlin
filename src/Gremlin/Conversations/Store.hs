{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}

module Gremlin.Conversations.Store
  ( tryRepoIO
  , withConversationIndexWriter
  , convIndexSchemaVersion
  , maxCommitsPerConversation
  , initializeConvIndexSchema
  , hasCurrentConversationSchema
  , withCurrentConversationIndex
  , conversationWorktreeRoots
  , newConversationWorkspaceOwner
  , pruneVanishedConversations
  , JsonlScanOutcome (..)
  , scanJsonlConversation
  , scanJsonlConversationWithMeta
  , readExactLine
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
  , forgetConversation
  , upsertConversation
  , getFileInode
  ) where

import Control.Exception (Handler (..), IOException, catches, onException)
import Control.Monad (filterM, forM_, when)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Gremlin.Conversations.Turns
import Gremlin.Conversations.Types
import Gremlin.Crypto (sha256)
import Gremlin.Database
  ( Database
  , DatabaseError
  , SqlValue (..)
  , databaseErrorMessage
  , execute
  , query
  , tryDatabaseOrIO
  , withDatabase
  , withReadOnlyDatabase
  )
import Gremlin.FileIndex
  ( RepoRefMatcher
  , lineMightMatchJsonBytes
  , scanBlockMentions
  )
import Gremlin.Repository (Repository (..), discoverRepository, gitText)
import Gremlin.Types (ErrorCode (..), GremlinError, throwGremlinError)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , getModificationTime
  )
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory)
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
maxCommitsPerConversation = 40

initializeConvIndexSchema :: Database -> IO ()
initializeConvIndexSchema db = do
  execute db "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)" []
  verRows <- query db "SELECT value FROM meta WHERE key='schema_version'" []
  when (verRows /= [[SqlText convIndexSchemaVersion]]) $ do
    execute db "BEGIN IMMEDIATE" []
    let rebuild = do
          execute db "DROP TABLE IF EXISTS conversation_mentions" []
          execute db "DROP TABLE IF EXISTS source_watermarks" []
          execute db "DROP TABLE IF EXISTS conversations" []
          execute db "DROP TABLE IF EXISTS repo_matcher_digests" []
          execute db "CREATE TABLE repo_matcher_digests (repo_id TEXT PRIMARY KEY, digest TEXT NOT NULL)" []
          execute db
            ("CREATE TABLE source_watermarks (" <>
             "repo_id TEXT NOT NULL, source TEXT NOT NULL, conv_id TEXT NOT NULL, source_key TEXT NOT NULL, " <>
             "inode INTEGER NOT NULL, size_bytes INTEGER NOT NULL, mtime_ns INTEGER NOT NULL, " <>
             "scanned_offset INTEGER NOT NULL, header_hash BLOB NOT NULL, last_scanned_at INTEGER NOT NULL, " <>
             "PRIMARY KEY(repo_id, source, conv_id, source_key))") []
          execute db
            ("CREATE TABLE conversations (" <>
             "source TEXT NOT NULL, conv_id TEXT NOT NULL, repo_id TEXT NOT NULL, repo_root TEXT NOT NULL, " <>
             "title TEXT NOT NULL, status TEXT NOT NULL, archived INTEGER NOT NULL DEFAULT 0, " <>
             "pinned INTEGER NOT NULL DEFAULT 0, created_at TEXT, last_messaged_at TEXT, " <>
             "last_opened_at TEXT, git_branch TEXT, worktree_path TEXT, model TEXT, " <>
             "parent_conv_id TEXT, is_subagent INTEGER NOT NULL DEFAULT 0, " <>
             "provider_source TEXT, provider_conv_id TEXT, " <>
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
-- Shared Streaming Byte-Offset JSONL Scanner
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
      writeAll `onException` (tryDatabaseOrIO (execute idxDb "ROLLBACK" []) >> pure ())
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
loadConversationDetailFocusedWithConfig cfg maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll =
  snd <$> loadConversationDetailAndStatsWithConfig cfg maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll

loadConversationDetailAndStatsWithConfig
  :: ConversationConfig -> Maybe FilePath -> Text -> Text -> Text -> Maybe (Text, Text) -> Maybe Text -> Bool
  -> IO (ConversationIndexStats, Either Text ConversationDetail)
loadConversationDetailAndStatsWithConfig cfg maybeIdxPath repoId source convId maybeTarget maybeLaunched showAll = do
  let sources = enabledConversationSources cfg repoId
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if null sources
    then pure (emptyConversationIndexStats, Left "Conversation indexing is disabled for this repository or source.")
    else if not exists
      then pure (emptyConversationIndexStats, Left "Conversation index has not been initialized yet.")
      else if source `notElem` sources
        then do
          stats <- withCurrentConversationIndex dbPath emptyConversationIndexStats $ \idxDb ->
            queryConversationStatsOnDb idxDb repoId (Just sources)
          pure (stats, Left "Conversation indexing is disabled for this repository or source.")
        else do
          (stats, metaRes) <- withCurrentConversationIndex dbPath (emptyConversationIndexStats, Nothing) $ \idxDb -> do
            st <- queryConversationStatsOnDb idxDb repoId (Just sources)
            meta <- queryConversationDetailMetaOnDb idxDb repoId source convId maybeTarget maybeLaunched
            pure (st, meta)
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
              pure (stats, Right ConversationDetail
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
                })
            _ -> pure (stats, Left "Conversation not found in local index for this repository.")
 where
  queryConversationDetailMetaOnDb idxDb rId src cid mTarget mLaunched = do
    convRows <- query idxDb
      ("SELECT title,status,archived,pinned,created_at,last_messaged_at,last_opened_at," <>
       "git_branch,model,source_path,parent_conv_id,is_subagent,spawn_parent_conv_id," <>
       "provider_source,provider_conv_id " <>
       "FROM conversations WHERE source=? AND conv_id=? AND repo_id=? LIMIT 1")
      [SqlText src, SqlText cid, SqlText rId]
    case convRows of
      [[SqlText title, SqlText st, archVal, pinVal, crVal, lmVal, loVal, brVal, mdlVal, srcPathVal, parentVal, isSubVal, spawnVal, provSrcVal, provIdVal]] -> do
        (targetOff, extraNeedles) <- case mTarget of
          Just (tType, tId) -> do
            mRows <- query idxDb
              ("SELECT first_byte_offset,snippet FROM conversation_mentions " <>
               "WHERE source=? AND conv_id=? AND repo_id=? AND target_type=? AND target_id=? LIMIT 1")
              [SqlText src, SqlText cid, SqlText rId, SqlText tType, SqlText tId]
            pure $ case mRows of
              [[offVal, SqlText snip]] ->
                (sqlMaybeInt offVal, extractGremlinPathNeedles snip)
              _ -> (Nothing, [])
          Nothing -> pure (Nothing, [])
        envRows <- query idxDb "SELECT value FROM meta WHERE key='t3_environment_id' LIMIT 1" []
        let mT3EnvId = case envRows of
              [[SqlText eid]] -> nonEmptyText eid
              _ -> Nothing
        mWrappedT3 <- if src == "t3"
          then pure (Just cid)
          else do
            wRows <- query idxDb
              ("SELECT conv_id FROM conversations WHERE repo_id=? AND source='t3' " <>
               "AND provider_source=? AND provider_conv_id=? AND status<>'deleted' LIMIT 1")
              [SqlText rId, SqlText src, SqlText cid]
            pure $ case wRows of
              [[SqlText t3Cid]] -> Just t3Cid
              _ -> Nothing
        let mProv = (,) <$> nonEmptySqlText provSrcVal <*> nonEmptySqlText provIdVal
            appLinks = appLinksFor mT3EnvId src cid mProv mWrappedT3
            resumeCmd = resumeCmdFor src cid `orElseMaybe` (mProv >>= uncurry resumeCmdFor)
            isSub = sqlInt isSubVal /= 0
        lineage <- if isSub
          then conversationLineage idxDb rId src cid (nonEmptySqlText spawnVal) (nonEmptySqlText parentVal)
          else pure []
        children <- conversationChildren idxDb rId src cid
        focusChild <- maybe (pure Nothing) (launchingChild idxDb rId src cid) mLaunched
        pure (Just ( title, st, archVal, pinVal, crVal, lmVal, loVal, brVal, mdlVal, nonEmptySqlText srcPathVal
                   , targetOff, extraNeedles, isSub, lineage, children, focusChild, appLinks, resumeCmd ))
      _ -> pure Nothing

queryConversationStatsOnDb :: Database -> Text -> Maybe [Text] -> IO ConversationIndexStats
queryConversationStatsOnDb _ _ (Just []) = pure emptyConversationIndexStats
queryConversationStatsOnDb idxDb repoId maybeSources = do
  let (srcClause, srcParams) = case maybeSources of
        Nothing -> ("", [])
        Just srcs ->
          (" AND source IN (" <> Text.intercalate "," (map (const "?") srcs) <> ")", map SqlText srcs)
      (mSrcClause, mSrcParams) = case maybeSources of
        Nothing -> ("", [])
        Just srcs ->
          (" AND m.source IN (" <> Text.intercalate "," (map (const "?") srcs) <> ")", map SqlText srcs)
  convRows <- query idxDb
    ("SELECT source, COUNT(*), " <>
     "SUM(CASE WHEN status='running' THEN 1 ELSE 0 END), " <>
     "SUM(CASE WHEN pinned<>0 THEN 1 ELSE 0 END) " <>
     "FROM conversations WHERE repo_id=? AND status<>'deleted' AND is_subagent=0" <>
     srcClause <> " GROUP BY source ORDER BY source")
    (SqlText repoId : srcParams)
  mentionRows <- query idxDb
    ("SELECT COUNT(*), COALESCE(SUM(row_cnt), 0) FROM (" <>
     "  SELECT m.source AS src, " <>
     "         CAST(CASE WHEN c.is_subagent=1 AND c.parent_conv_id IS NOT NULL " <>
     "                   THEN c.parent_conv_id ELSE m.conv_id END AS TEXT) AS root_id, " <>
     "         COUNT(*) AS row_cnt " <>
     "  FROM conversation_mentions m " <>
     "  JOIN conversations c ON c.repo_id=m.repo_id AND c.source=m.source AND c.conv_id=m.conv_id " <>
     "  JOIN conversations r ON r.repo_id=m.repo_id AND r.source=m.source " <>
     "   AND r.conv_id=CAST(CASE WHEN c.is_subagent=1 AND c.parent_conv_id IS NOT NULL " <>
     "                           THEN c.parent_conv_id ELSE m.conv_id END AS TEXT) " <>
     "  WHERE m.repo_id=? AND r.is_subagent=0 AND r.status<>'deleted'" <> mSrcClause <> " " <>
     "  GROUP BY src, root_id)")
    (SqlText repoId : mSrcParams)
  let bySrc = [(s, fromIntegral (sqlInt c)) | [SqlText s, c, _, _] <- convRows]
      totalConvs = sum (map snd bySrc)
      runningConvs = sum [fromIntegral (sqlInt r) | [_, _, r, _] <- convRows]
      pinnedConvs = sum [fromIntegral (sqlInt p) | [_, _, _, p] <- convRows]
      (mentionedConvs, totalMentions) = case mentionRows of
        [[mc, tm]] -> (fromIntegral (sqlInt mc), fromIntegral (sqlInt tm))
        _ -> (0, 0)
  pure ConversationIndexStats
    { cisTotalConversations = totalConvs
    , cisRunningConversations = runningConvs
    , cisPinnedConversations = pinnedConvs
    , cisMentionedConversations = mentionedConvs
    , cisTotalMentions = totalMentions
    , cisBySource = bySrc
    }

loadConversationStats :: Maybe FilePath -> Text -> IO ConversationIndexStats
loadConversationStats maybeIdxPath repoId = do
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if not exists
    then pure emptyConversationIndexStats
    else withCurrentConversationIndex dbPath emptyConversationIndexStats $ \idxDb ->
      queryConversationStatsOnDb idxDb repoId Nothing

loadConversationStatsWithConfig :: ConversationConfig -> Maybe FilePath -> Text -> IO ConversationIndexStats
loadConversationStatsWithConfig cfg maybeIdxPath repoId = do
  let sources = enabledConversationSources cfg repoId
  if null sources
    then pure emptyConversationIndexStats
    else do
      dbPath <- maybe conversationsIndexPath pure maybeIdxPath
      exists <- doesFileExist dbPath
      if not exists
        then pure emptyConversationIndexStats
        else withCurrentConversationIndex dbPath emptyConversationIndexStats $ \idxDb ->
          queryConversationStatsOnDb idxDb repoId (Just sources)

loadTopLevelConversationCountWithConfig :: ConversationConfig -> Maybe FilePath -> Text -> IO Int
loadTopLevelConversationCountWithConfig cfg maybeIdxPath repoId = do
  let sources = enabledConversationSources cfg repoId
  if null sources
    then pure 0
    else do
      dbPath <- maybe conversationsIndexPath pure maybeIdxPath
      exists <- doesFileExist dbPath
      if not exists
        then pure 0
        else withCurrentConversationIndex dbPath 0 $ \idxDb -> do
          rows <- query idxDb
            ("SELECT COUNT(*) FROM conversations " <>
             "WHERE repo_id=? AND status<>'deleted' AND is_subagent=0 " <>
             "AND source IN (" <> Text.intercalate "," (map (const "?") sources) <> ")")
            (map SqlText (repoId : sources))
          pure $ case rows of
            [[c]] -> fromIntegral (sqlInt c)
            _ -> 0

listRepoConversations :: Maybe FilePath -> Text -> IO [ConversationSummary]
listRepoConversations maybeIdxPath repoId = do
  cfg <- loadConversationConfig
  listRepoConversationsWithConfig cfg maybeIdxPath repoId

listRepoConversationsWithConfig :: ConversationConfig -> Maybe FilePath -> Text -> IO [ConversationSummary]
listRepoConversationsWithConfig cfg maybeIdxPath repoId = do
  let sources = enabledConversationSources cfg repoId
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if null sources || not exists
    then pure []
    else withCurrentConversationIndex dbPath [] $ \idxDb ->
      queryRepoConversationsOnDb idxDb repoId sources noConversationListFilter

loadRepoConversationsPageWithConfig
  :: ConversationConfig -> Maybe FilePath -> Text -> ConversationListFilter
  -> IO (ConversationIndexStats, [ConversationSummary])
loadRepoConversationsPageWithConfig cfg maybeIdxPath repoId flt = do
  let sources = enabledConversationSources cfg repoId
  dbPath <- maybe conversationsIndexPath pure maybeIdxPath
  exists <- doesFileExist dbPath
  if null sources || not exists
    then pure (emptyConversationIndexStats, [])
    else withCurrentConversationIndex dbPath (emptyConversationIndexStats, []) $ \idxDb -> do
      stats <- queryConversationStatsOnDb idxDb repoId (Just sources)
      convs <- queryRepoConversationsOnDb idxDb repoId sources flt
      pure (stats, convs)

queryRepoConversationsOnDb :: Database -> Text -> [Text] -> ConversationListFilter -> IO [ConversationSummary]
queryRepoConversationsOnDb idxDb repoId enabledSources ConversationListFilter {..} = do
  let activeSources = case clfSource of
        Just s -> [s | s `elem` enabledSources]
        Nothing -> enabledSources
  if null activeSources
    then pure []
    else do
      let (filterClause, filterParams) = case clfFilter of
            Just "running" -> (" AND c.status='running'", [])
            Just "pinned" -> (" AND c.pinned<>0", [])
            Just "mentioned" -> (" AND COALESCE(mt.total_mentions, 0) > 0", [])
            _ -> ("", [])
          (queryClause, queryParams) = case clfQuery of
            Just q | not (Text.null q) ->
              ( " AND instr(lower(c.title || ' ' || c.conv_id || ' ' || COALESCE(c.git_branch,'') || ' ' || COALESCE(c.model,'')), ?) > 0"
              , [SqlText (Text.toLower q)]
              )
            _ -> ("", [])
          sql =
            "WITH mention_totals AS (" <>
            "  SELECT m.source AS source," <>
            "         CAST(CASE WHEN c.is_subagent=1 AND c.parent_conv_id IS NOT NULL" <>
            "                   THEN c.parent_conv_id ELSE m.conv_id END AS TEXT) AS root_conv_id," <>
            "         SUM(m.mention_count) AS total_mentions" <>
            "  FROM conversation_mentions m" <>
            "  JOIN conversations c" <>
            "    ON c.repo_id=m.repo_id AND c.source=m.source AND c.conv_id=m.conv_id" <>
            "  WHERE m.repo_id=?" <>
            "  GROUP BY m.source, root_conv_id" <>
            "), " <>
            "subagent_counts AS (" <>
            "  SELECT source, spawn_parent_conv_id AS parent_id, COUNT(*) AS cnt" <>
            "  FROM conversations" <>
            "  WHERE repo_id=? AND is_subagent=1 AND status<>'deleted' AND spawn_parent_conv_id IS NOT NULL" <>
            "  GROUP BY source, spawn_parent_conv_id" <>
            ") " <>
            "SELECT c.source,c.conv_id,c.title,c.status,c.archived,c.pinned," <>
            "c.created_at,c.last_messaged_at,c.git_branch,c.model," <>
            "COALESCE(mt.total_mentions, 0), COALESCE(sc.cnt, 0) " <>
            "FROM conversations c " <>
            "LEFT JOIN mention_totals mt ON mt.source=c.source AND mt.root_conv_id=c.conv_id " <>
            "LEFT JOIN subagent_counts sc ON sc.source=c.source AND sc.parent_id=c.conv_id " <>
            "WHERE c.repo_id=? AND c.status<>'deleted' AND c.is_subagent=0 " <>
            "AND c.source IN (" <> Text.intercalate "," (map (const "?") activeSources) <> ")" <>
            filterClause <> queryClause <> " " <>
            "ORDER BY c.archived ASC, CASE WHEN c.status='running' THEN 0 ELSE 1 END, " <>
            "c.pinned DESC, COALESCE(c.last_messaged_at, c.created_at, '') DESC LIMIT 200"
          params =
            [SqlText repoId, SqlText repoId, SqlText repoId] <>
            map SqlText activeSources <>
            filterParams <> queryParams
      rows <- query idxDb sql params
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
          toSummary [SqlText src, SqlText cid, SqlText title, SqlText st, arch, pin, cr, lm, br, mdl, mentions, subagents] =
            let (mProv, mT3) = case src of
                  "t3" -> (Map.lookup cid t3ToProv, Just cid)
                  _ -> (Nothing, Map.lookup (src, cid) provToT3)
                links = appLinksFor mT3EnvId src cid mProv mT3
                resume = resumeCmdFor src cid `orElseMaybe` (mProv >>= uncurry resumeCmdFor)
            in Just ConversationSummary
                 { csSource = src
                 , csConvId = cid
                 , csTitle = title
                 , csStatus = st
                 , csArchived = sqlInt arch /= 0
                 , csPinned = sqlInt pin /= 0
                 , csCreatedAt = nonEmptySqlText cr
                 , csLastMessagedAt = nonEmptySqlText lm
                 , csGitBranch = nonEmptySqlText br
                 , csModel = nonEmptySqlText mdl
                 , csMentionCount = fromIntegral (sqlInt mentions)
                 , csSubagentCount = fromIntegral (sqlInt subagents)
                 , csAppLinks = links
                 , csResumeCommand = resume
                 }
          toSummary _ = Nothing
      pure (catMaybes (map toSummary rows))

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
