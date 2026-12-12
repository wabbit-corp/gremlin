module Gremlin.Conversations.Claude
  ( encodeClaudeProjectDir
  , ClaudeLiveSession (..)
  , loadClaudeLiveSessions
  , verifyClaudeWorkspace
  , indexClaudeRepo
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (filterM, when)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Gremlin.Conversations.Store
  ( JsonlScanOutcome (..)
  , pruneVanishedConversations
  , scanJsonlConversationWithMeta
  , upsertConversation
  )
import Gremlin.Conversations.Turns (parseClaudeJsonlLine, updateClaudeMeta)
import Gremlin.Conversations.Types
import Gremlin.Database (Database, SqlValue (..), execute, query)
import Gremlin.FileIndex (RepoRefMatcher)
import System.Directory (doesDirectoryExist, getModificationTime, listDirectory)
import System.FilePath
  ( (</>)
  , dropExtension
  , makeRelative
  , splitDirectories
  , takeDirectory
  , takeExtension
  , takeFileName
  )
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hSeek, withBinaryFile)
import System.IO.Error (tryIOError)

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
