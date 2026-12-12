module Gremlin.Conversations.Antigravity
  ( indexAntigravityRepo
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (filterM, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAscii, isHexDigit, isLetter)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.Vector as Vector
import Gremlin.Conversations.Store
  ( JsonlScanOutcome (..)
  , pruneVanishedConversations
  , scanJsonlConversationWithMeta
  , upsertConversation
  )
import Gremlin.Conversations.Turns (parseAntigravityJsonlLine)
import Gremlin.Conversations.Types
import Gremlin.Database (Database, SqlValue (..), query, tryDatabaseOrIO, withReadOnlyDatabase)
import Gremlin.FileIndex (RepoRefMatcher)
import System.Directory (doesFileExist)
import System.FilePath ((</>), isAbsolute, takeDirectory)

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
