module Gremlin.FileIndex
  ( RepoRefMatcher (..)
  , MentionHit (..)
  , FileMention (..)
  , loadRepoRefMatcher
  , classifyRepoFile
  , isRepoMarkdownPath
  , scanLineMentions
  , scanTextMentions
  , refreshRepoFileIndex
  , refreshRepoFileIndexWithMatcher
  , queryFileMentions
  , loadFileIndexStats
  , clearRepoFileIndex
  , fileIndexPath
  ) where

import Control.Exception (onException)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isDigit, isHexDigit)
import Data.Int (Int64)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import Gremlin.Database (Database, SqlValue (..), execute, query, withDatabase, withReadOnlyDatabase)
import Gremlin.Repository (Repository (..), gitText)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , getModificationTime
  , pathIsSymbolicLink
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>), isAbsolute, makeRelative, takeDirectory, takeExtension, takeFileName)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import System.IO.Error (tryIOError)
import System.Process (readProcessWithExitCode)

data RepoRefMatcher = RepoRefMatcher
  { matcherRefs :: !(Map.Map Text (Text, Text)) -- 8-char lower-hex -> ("issue"|"doc", fullId)
  , matcherDocPaths :: !(Map.Map Text Text)     -- "gremlin:/..." -> fullDocId
  , matcherCommits :: !(Map.Map Text [Text])    -- 7-char lower-hex -> [fullSha40]
  }
  deriving stock (Eq, Show)

data MentionHit = MentionHit
  { hitTargetType :: !Text
  , hitTargetId :: !Text
  , hitLineNo :: !Int
  , hitByteOffset :: !Int
  , hitMentionCount :: !Int
  , hitSnippet :: !Text
  }
  deriving stock (Eq, Show)

data FileMention = FileMention
  { fileMentionPath :: !Text
  , fileMentionTier :: !Int
  , fileMentionLineNo :: !Int
  , fileMentionByteOffset :: !Int
  , fileMentionCount :: !Int
  , fileMentionSnippet :: !Text
  }
  deriving stock (Eq, Show)

fileIndexPath :: Repository -> FilePath
fileIndexPath repo = repositoryRuntimeDir repo </> "local-file-mentions.sqlite3"

fileIndexSchemaVersion :: Text
fileIndexSchemaVersion = "1"

maxIndexedFileBytes :: Integer
maxIndexedFileBytes = 512 * 1024

maxCommitsPerLine :: Int
maxCommitsPerLine = 15

maxIndexedCommits :: Int
maxIndexedCommits = 20000

loadRepoRefMatcher :: Repository -> Database -> IO RepoRefMatcher
loadRepoRefMatcher repo database = do
  issueRows <- query database "SELECT id FROM issues WHERE removed_at IS NULL" []
  docRows <- query database "SELECT id,path FROM documents" []
  let issueBuckets =
        [ (Text.toLower (Text.take 8 iid), [("issue", iid)])
        | [SqlText iid] <- issueRows
        , Text.length iid >= 8
        ]
      docBuckets =
        [ (Text.toLower (Text.take 8 did), [("doc", did)])
        | [SqlText did, _] <- docRows
        , Text.length did >= 8
        ]
      refPrefixes = Map.mapMaybe (\case [single] -> Just single; _ -> Nothing)
        (Map.fromListWith (<>) (issueBuckets <> docBuckets))
      docPaths = Map.fromList
        [ (path, did)
        | [SqlText did, SqlText path] <- docRows
        , "gremlin:/" `Text.isPrefixOf` path
        ]
  -- Strictly branch and tag refs; never --all and never refs/gremlin/*.
  commitRes <- tryIOError $ gitText repo
    ["rev-list", "--branches", "--tags", "--max-count=" <> show maxIndexedCommits]
  let commitMap = case commitRes of
        Left _ -> Map.empty
        Right output ->
          Map.fromListWith (<>)
            [ (Text.take 7 sha, [sha])
            | rawLine <- Text.lines output
            , let sha = Text.toLower (Text.strip rawLine)
            , Text.length sha == 40 && Text.all isHexDigit sha
            ]
  pure RepoRefMatcher
    { matcherRefs = refPrefixes
    , matcherDocPaths = docPaths
    , matcherCommits = commitMap
    }

isRepoMarkdownPath :: Text -> Bool
isRepoMarkdownPath path =
  Text.toLower (Text.pack (takeExtension (Text.unpack path)))
    `elem` [".md", ".markdown", ".mdown", ".mkd"]

-- Tier 1: prose & docs (prioritized first)
-- Tier 2: source code & config
-- Nothing: skipped (binaries, lockfiles, generated/vendored, non-code data)
classifyRepoFile :: Text -> Maybe Int
classifyRepoFile path
  | Text.null path || isAbsolute (Text.unpack path) = Nothing
  | any (\p -> Text.null p || p == "." || p == ".." || p `Set.member` skippedDirs) parts = Nothing
  | any (`Text.isSuffixOf` lowerBase) [".min.js", ".min.css", ".bundle.js", ".map", ".lock"] = Nothing
  | lowerBase `Set.member` skippedFileNames = Nothing
  | ext `Set.member` tier1Extensions = Just 1
  | ext `Set.member` tier2Extensions || baseName `Set.member` tier2FileNames = Just 2
  | otherwise = Nothing
 where
  parts = Text.splitOn "/" path
  baseName = Text.pack (takeFileName (Text.unpack path))
  lowerBase = Text.toLower baseName
  ext = Text.toLower (Text.pack (takeExtension (Text.unpack path)))
  skippedDirs = Set.fromList
    [ ".git", ".gremlin", "node_modules", "dist-newstyle", "target", ".venv", "venv"
    , "__pycache__", "vendor", ".cabal", ".stack-work", ".next", ".nuxt", "build", "dist"
    ]
  skippedFileNames = Set.fromList
    [ "package-lock.json", "pnpm-lock.yaml", "yarn.lock", "bun.lockb", "cargo.lock"
    , "cabal.project.freeze", "poetry.lock", "pipfile.lock", "composer.lock", "gemfile.lock"
    , "go.sum", "flake.lock"
    ]
  tier1Extensions = Set.fromList
    [ ".md", ".markdown", ".mdown", ".mkd", ".txt", ".rst", ".adoc", ".asciidoc", ".org"
    ]
  tier2Extensions = Set.fromList
    [ ".hs", ".lhs", ".cabal", ".rs", ".ts", ".tsx", ".js", ".jsx", ".mjs", ".cjs"
    , ".py", ".pyi", ".go", ".c", ".h", ".cpp", ".hpp", ".cc", ".cxx", ".hh", ".m", ".mm"
    , ".java", ".kt", ".kts", ".swift", ".rb", ".sh", ".bash", ".zsh", ".fish", ".ps1"
    , ".sql", ".nix", ".toml", ".yaml", ".yml", ".json", ".jsonc", ".html", ".htm"
    , ".css", ".scss", ".sass", ".less", ".xml", ".el", ".lua", ".ml", ".mli", ".zig"
    , ".ex", ".exs", ".erl", ".hrl", ".clj", ".cljs", ".cljc", ".scala", ".php", ".cs"
    , ".fs", ".fsx", ".r", ".jl", ".proto", ".graphql", ".gql", ".tf", ".tfvars"
    , ".cmake", ".mk", ".vim", ".dockerfile", ".agda", ".lean", ".v", ".idr", ".purs"
    , ".elm", ".dart", ".groovy", ".pl", ".pm", ".awk", ".sed", ".ini", ".cfg", ".conf"
    ]
  tier2FileNames = Set.fromList
    [ "Makefile", "GNUmakefile", "Dockerfile", "Justfile", "CMakeLists.txt"
    , "Gemfile", "Rakefile", "Vagrantfile", "Jenkinsfile", "Containerfile"
    ]

scanTextMentions :: RepoRefMatcher -> Text -> [MentionHit]
scanTextMentions matcher content =
  Map.elems (go 1 0 Map.empty (Text.lines content))
 where
  go _ _ acc [] = acc
  go lineNo byteOff acc (line : rest) =
    let hits = scanLineMentions matcher line
        nextAcc = foldl' (recordHit lineNo byteOff line) acc hits
        -- Account for UTF-8 byte length + newline byte.
        nextOff = byteOff + BS.length (Text.encodeUtf8 line) + 1
    in go (lineNo + 1) nextOff nextAcc rest
  recordHit lineNo byteOff line acc (targetType, targetId, _) =
    let key = (targetType, targetId)
        snippet = cleanLineSnippet line
    in Map.insertWith
         (\_ existing -> existing {hitMentionCount = hitMentionCount existing + 1})
         key
         (MentionHit targetType targetId lineNo byteOff 1 snippet)
         acc

cleanLineSnippet :: Text -> Text
cleanLineSnippet line =
  let compact = Text.unwords (Text.words line)
  in if Text.length compact <= 160 then compact else Text.take 157 compact <> "…"

-- Returns (targetType, targetId, matchedToken) for a single line, with commit-dump noise guard.
scanLineMentions :: RepoRefMatcher -> Text -> [(Text, Text, Text)]
scanLineMentions matcher line
  | Map.null (matcherRefs matcher) && Map.null (matcherDocPaths matcher) && Map.null (matcherCommits matcher) = []
  | otherwise =
      let rawHits = go True line
          distinctCommits = Set.fromList [tid | ("commit", tid, _) <- rawHits]
      in if Set.size distinctCommits > maxCommitsPerLine
           then filter (\(t, _, _) -> t /= "commit") rawHits
           else rawHits
 where
  go _ text | Text.null text = []
  go atBoundary text
    | atBoundary, "gremlin:/" `Text.isPrefixOf` text =
        let (rawTok, rest) = Text.span isPathTokenChar text
            (candidate, trailing) = trimTrailingPunct rawTok
            rawPath = fst (Text.breakOn "#" candidate)
        in case Map.lookup rawPath (matcherDocPaths matcher) of
             Just docId -> ("doc", docId, candidate) : go False (trailing <> rest)
             Nothing -> go False (Text.drop 9 text)
    | atBoundary, Just afterScheme <- Text.stripPrefix "gremlin:" text
    , not ("/" `Text.isPrefixOf` afterScheme) =
        let (hexRun, afterHex) = Text.span isLowerHexChar afterScheme
            nextBoundary = maybe True (not . isWordChar . fst) (Text.uncons afterHex)
        in case if nextBoundary then lookupGremlinRef matcher hexRun else Nothing of
             Just (tType, fullId) -> (tType, fullId, "gremlin:" <> hexRun) : go False afterHex
             Nothing -> go False afterScheme
    | atBoundary, Just (c, _) <- Text.uncons text, isLowerHexChar c =
        let (hexRun, afterHex) = Text.span isLowerHexChar text
            nextBoundary = maybe True (not . isWordChar . fst) (Text.uncons afterHex)
            len = Text.length hexRun
        in if not nextBoundary || len < 7 || len > 40
             then go False afterHex
             else case lookupGremlinRef matcher hexRun of
               Just (tType, fullId) -> (tType, fullId, hexRun) : go False afterHex
               Nothing -> case lookupUniqueCommit matcher hexRun of
                 Just fullSha -> ("commit", fullSha, hexRun) : go False afterHex
                 Nothing -> go False afterHex
    | otherwise = case Text.uncons text of
        Nothing -> []
        Just (c, _)
          | isWordChar c ->
              let (_, rest) = Text.span isWordChar text
              in go False rest
          | otherwise ->
              let (_, rest) = Text.span (not . isWordChar) text
              in go True rest

lookupGremlinRef :: RepoRefMatcher -> Text -> Maybe (Text, Text)
lookupGremlinRef matcher hexRun
  | len < 8 || len > 32 = Nothing
  | otherwise = case Map.lookup (Text.take 8 hexRun) (matcherRefs matcher) of
      Just hit@(_, fullId) | hexRun `Text.isPrefixOf` Text.toLower fullId -> Just hit
      _ -> Nothing
 where
  len = Text.length hexRun

lookupUniqueCommit :: RepoRefMatcher -> Text -> Maybe Text
lookupUniqueCommit matcher hexRun
  | len < 7 || len > 40 = Nothing
  | otherwise = case Map.lookup (Text.take 7 hexRun) (matcherCommits matcher) of
      Just candidates -> case filter (hexRun `Text.isPrefixOf`) candidates of
        [single] -> Just single
        _ -> Nothing
      Nothing -> Nothing
 where
  len = Text.length hexRun

isLowerHexChar :: Char -> Bool
isLowerHexChar c = isDigit c || (c >= 'a' && c <= 'f')

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '_'

isPathTokenChar :: Char -> Bool
isPathTokenChar c = not (c `elem` (" \t\r\n<>\"'()[]{}`" :: String))

trimTrailingPunct :: Text -> (Text, Text)
trimTrailingPunct = go ""
 where
  go trailing current = case Text.unsnoc current of
    Just (prefix, c) | c `elem` (".,;:!?" :: String) -> go (Text.cons c trailing) prefix
    _ -> (current, trailing)

initializeFileIndexSchema :: Database -> IO ()
initializeFileIndexSchema db = do
  execute db "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)" []
  execute db
    "CREATE TABLE IF NOT EXISTS file_scan_state (path TEXT PRIMARY KEY, tier INTEGER NOT NULL, blob_oid TEXT, mtime_ns INTEGER NOT NULL, size_bytes INTEGER NOT NULL, scanned_at INTEGER NOT NULL)" []
  execute db
    "CREATE TABLE IF NOT EXISTS file_mentions (path TEXT NOT NULL, tier INTEGER NOT NULL, target_type TEXT NOT NULL, target_id TEXT NOT NULL, line_no INTEGER NOT NULL, byte_offset INTEGER NOT NULL, mention_count INTEGER NOT NULL, snippet TEXT NOT NULL, PRIMARY KEY(path, target_type, target_id))" []
  execute db
    "CREATE INDEX IF NOT EXISTS idx_file_mentions_target ON file_mentions(target_type, target_id)" []
  verRows <- query db "SELECT value FROM meta WHERE key='schema_version'" []
  when (verRows /= [[SqlText fileIndexSchemaVersion]]) $ do
    execute db "DELETE FROM file_mentions" []
    execute db "DELETE FROM file_scan_state" []
    execute db "INSERT OR REPLACE INTO meta(key,value) VALUES ('schema_version',?)" [SqlText fileIndexSchemaVersion]

-- Incrementally refreshes .gremlin/local-file-mentions.sqlite3.
-- Scans Tier 1 docs first, then Tier 2 source code. Returns number of files scanned.
refreshRepoFileIndex :: Repository -> Database -> IO Int
refreshRepoFileIndex repo projectionDb = do
  matcher <- loadRepoRefMatcher repo projectionDb
  refreshRepoFileIndexWithMatcher repo matcher

-- Lock-free refresh using an already-loaded RepoRefMatcher (so projection DB locks can be released first).
refreshRepoFileIndexWithMatcher :: Repository -> RepoRefMatcher -> IO Int
refreshRepoFileIndexWithMatcher repo matcher = do
  let dbPath = fileIndexPath repo
  createDirectoryIfMissing True (takeDirectory dbPath)
  candidates <- listIndexableRepoFiles repo
  nowSec <- round <$> getPOSIXTime :: IO Int64
  withDatabase dbPath Nothing $ \idxDb -> do
    initializeFileIndexSchema idxDb
    existingRows <- query idxDb "SELECT path,blob_oid,mtime_ns,size_bytes FROM file_scan_state" []
    let existingMap = Map.fromList
          [ (p, (fromSqlMaybe oid, mtime, sz))
          | [SqlText p, oid, SqlInteger mtime, SqlInteger sz] <- existingRows
          ]
        candidateMap = Map.fromList [(p, (tier, oid)) | (tier, p, oid) <- candidates]
        deletedPaths = [p | p <- Map.keys existingMap, Map.notMember p candidateMap]
    -- Determine which files actually need re-reading (Tier 1 first, then Tier 2).
    toScan <- fmap concat $ mapM (\(tier, path, maybeOid) -> do
      case Map.lookup path existingMap of
        Just (Just oldOid, _, _) | Just oldOid == maybeOid -> pure []
        cached -> do
          statRes <- statRepoFile repo path
          case statRes of
            Nothing -> pure []
            Just (mtimeNs, sizeBytes) -> case cached of
              Just (Nothing, oldMtime, oldSize) | maybeOid == Nothing && oldMtime == mtimeNs && oldSize == sizeBytes ->
                pure []
              _ -> pure [(tier, path, maybeOid, mtimeNs, sizeBytes)]
      ) (sortOn (\(tier, p, _) -> (tier, p)) candidates)

    if null deletedPaths && null toScan
      then pure 0
      else do
        -- Read and scan changed files outside the write transaction so SQLite locks stay sub-millisecond.
        scannedResults <- mapM (\(tier, path, maybeOid, mtimeNs, sizeBytes) -> do
          hits <- scanSingleRepoFile repo matcher path sizeBytes
          pure (tier, path, maybeOid, mtimeNs, sizeBytes, hits)
          ) toScan
        execute idxDb "BEGIN IMMEDIATE" []
        let commitWork = do
              forM_ deletedPaths $ \p -> do
                execute idxDb "DELETE FROM file_mentions WHERE path=?" [SqlText p]
                execute idxDb "DELETE FROM file_scan_state WHERE path=?" [SqlText p]
              forM_ scannedResults $ \(tier, path, maybeOid, mtimeNs, sizeBytes, hits) -> do
                execute idxDb "DELETE FROM file_mentions WHERE path=?" [SqlText path]
                forM_ hits $ \MentionHit {..} ->
                  execute idxDb
                    "INSERT OR REPLACE INTO file_mentions(path,tier,target_type,target_id,line_no,byte_offset,mention_count,snippet) VALUES (?,?,?,?,?,?,?,?)"
                    [ SqlText path, SqlInteger (fromIntegral tier), SqlText hitTargetType
                    , SqlText hitTargetId, SqlInteger (fromIntegral hitLineNo)
                    , SqlInteger (fromIntegral hitByteOffset), SqlInteger (fromIntegral hitMentionCount)
                    , SqlText hitSnippet
                    ]
                execute idxDb
                  "INSERT OR REPLACE INTO file_scan_state(path,tier,blob_oid,mtime_ns,size_bytes,scanned_at) VALUES (?,?,?,?,?,?)"
                  [ SqlText path, SqlInteger (fromIntegral tier)
                  , maybe SqlNull SqlText maybeOid
                  , SqlInteger mtimeNs, SqlInteger sizeBytes, SqlInteger nowSec
                  ]
              execute idxDb "COMMIT" []
        commitWork `onException` (tryIOError (execute idxDb "ROLLBACK" []) >> pure ())
        pure (length scannedResults)
 where
  fromSqlMaybe (SqlText t) = Just t
  fromSqlMaybe _ = Nothing

queryFileMentions :: Repository -> Text -> Text -> IO [FileMention]
queryFileMentions repo targetType targetId = do
  let dbPath = fileIndexPath repo
  exists <- doesFileExist dbPath
  if not exists
    then pure []
    else do
      res <- tryIOError $ withReadOnlyDatabase dbPath $ \idxDb -> do
        rows <- query idxDb
          ("SELECT path,tier,line_no,byte_offset,mention_count,snippet FROM file_mentions " <>
           "WHERE target_type=? AND target_id=? ORDER BY tier ASC, path ASC LIMIT 40")
          [SqlText targetType, SqlText targetId]
        pure
          [ FileMention p (fromIntegral tier) (fromIntegral lineNo) (fromIntegral byteOff) (fromIntegral cnt) snip
          | [SqlText p, SqlInteger tier, SqlInteger lineNo, SqlInteger byteOff, SqlInteger cnt, SqlText snip] <- rows
          ]
      pure (either (const []) id res)

loadFileIndexStats :: Repository -> IO (Int, Int)
loadFileIndexStats repo = do
  let dbPath = fileIndexPath repo
  exists <- doesFileExist dbPath
  if not exists
    then pure (0, 0)
    else do
      res <- tryIOError $ withReadOnlyDatabase dbPath $ \idxDb -> do
        fRows <- query idxDb "SELECT count(*) FROM file_scan_state" []
        mRows <- query idxDb "SELECT count(*) FROM file_mentions" []
        let fCnt = case fRows of [[SqlInteger n]] -> fromIntegral n; _ -> 0
            mCnt = case mRows of [[SqlInteger n]] -> fromIntegral n; _ -> 0
        pure (fCnt, mCnt)
      pure (either (const (0, 0)) id res)

clearRepoFileIndex :: Repository -> IO ()
clearRepoFileIndex repo = do
  let dbPath = fileIndexPath repo
  exists <- doesFileExist dbPath
  when exists $ void $ tryIOError $ withDatabase dbPath Nothing $ \idxDb -> do
    initializeFileIndexSchema idxDb
    execute idxDb "BEGIN IMMEDIATE" []
    let wipe = do
          execute idxDb "DELETE FROM file_mentions" []
          execute idxDb "DELETE FROM file_scan_state" []
          execute idxDb "COMMIT" []
    wipe `onException` (tryIOError (execute idxDb "ROLLBACK" []) >> pure ())

listIndexableRepoFiles :: Repository -> IO [(Int, Text, Maybe Text)]
listIndexableRepoFiles repo = do
  (stageCode, stageOut, _) <- readProcessWithExitCode "git"
    ["-C", repositoryRoot repo, "ls-files", "--stage", "-z"] ""
  (diffCode, diffOut, _) <- readProcessWithExitCode "git"
    ["-C", repositoryRoot repo, "diff", "--name-only", "-z"] ""
  (otherCode, otherOut, _) <- readProcessWithExitCode "git"
    ["-C", repositoryRoot repo, "ls-files", "--others", "--exclude-standard", "-z"] ""
  let dirtySet = case diffCode of
        ExitSuccess -> Set.fromList (filter (not . Text.null) (Text.splitOn "\0" (Text.pack diffOut)))
        ExitFailure _ -> Set.empty
      trackedMap = case stageCode of
        ExitSuccess -> Map.fromList
          [ (path, (tier, if Set.member path dirtySet then Nothing else Just oid))
          | entry <- Text.splitOn "\0" (Text.pack stageOut)
          , not (Text.null entry)
          , let (meta, rest) = Text.breakOn "\t" entry
          , not (Text.null rest)
          , let path = Text.drop 1 rest
          , _ : oid : _ <- [Text.words meta]
          , Just tier <- [classifyRepoFile path]
          ]
        ExitFailure _ -> Map.empty
      -- Untracked unignored Tier 1 prose/docs (e.g. newly written local .md plans)
      untrackedDocs = case otherCode of
        ExitSuccess ->
          [ (1, path, Nothing)
          | path <- Text.splitOn "\0" (Text.pack otherOut)
          , not (Text.null path)
          , Map.notMember path trackedMap
          , classifyRepoFile path == Just 1
          ]
        ExitFailure _ -> []
      trackedList = [(tier, path, oid) | (path, (tier, oid)) <- Map.toList trackedMap]
  pure (trackedList <> untrackedDocs)

statRepoFile :: Repository -> Text -> IO (Maybe (Int64, Int64))
statRepoFile repo path = do
  let fullPath = repositoryRoot repo </> Text.unpack path
  res <- tryIOError $ do
    exists <- doesFileExist fullPath
    if not exists then pure Nothing else do
      mtime <- getModificationTime fullPath
      sz <- getFileSize fullPath
      let mtimeNs = round (utcTimeToPOSIXSeconds mtime * 1e9) :: Int64
      pure (Just (mtimeNs, fromIntegral sz))
  pure (either (const Nothing) id res)

scanSingleRepoFile :: Repository -> RepoRefMatcher -> Text -> Int64 -> IO [MentionHit]
scanSingleRepoFile repo matcher path sizeBytes
  | fromIntegral sizeBytes > maxIndexedFileBytes = pure []
  | otherwise = do
      safe <- safeRepoPath repo path
      if not safe then pure [] else do
        let fullPath = repositoryRoot repo </> Text.unpack path
        readRes <- tryIOError $ withBinaryFile fullPath ReadMode $ \handle -> do
          sz <- hFileSize handle
          if sz > maxIndexedFileBytes
            then pure Nothing
            else do
              bytes <- BS.hGet handle (fromIntegral sz)
              if BS.elem 0 (BS.take 4096 bytes)
                then pure Nothing
                else pure (either (const Nothing) Just (Text.decodeUtf8' bytes))
        pure $ case readRes of
          Right (Just txt) -> scanTextMentions matcher txt
          _ -> []

safeRepoPath :: Repository -> Text -> IO Bool
safeRepoPath repo path = do
  let parts = Text.splitOn "/" path
  if Text.null path || isAbsolute (Text.unpack path) ||
     any (\p -> Text.null p || p == "." || p == ".." || p == ".git" || p == ".gremlin") parts
    then pure False
    else do
      let candidate = repositoryRoot repo </> Text.unpack path
      exists <- doesFileExist candidate
      if not exists then pure False else do
        res <- tryIOError $ do
          let components = drop 1 (scanl (</>) (repositoryRoot repo) (map Text.unpack parts))
          symbolic <- or <$> mapM pathIsSymbolicLink components
          root <- canonicalizePath (repositoryRoot repo)
          resolved <- canonicalizePath candidate
          let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
              relParts = Text.splitOn "/" relative
          pure (not symbolic && not (isAbsolute (Text.unpack relative)) &&
            not (".." `elem` relParts) && ".git" `notElem` relParts && ".gremlin" `notElem` relParts)
        pure (either (const False) id res)
