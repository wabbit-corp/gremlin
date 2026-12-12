module Gremlin.FileIndex
  ( RepoRefMatcher
  , FileIndexTier (..)
  , fileIndexTierInt
  , parseFileIndexTier
  , MentionHit (..)
  , FileMention (..)
  , buildRepoRefMatcher
  , loadRepoRefMatcher
  , matcherDigest
  , matcherIsEmpty
  , matcherHasDocPath
  , lookupGremlinRef
  , lookupUniqueCommit
  , lineMightMatchJsonBytes
  , classifyRepoFile
  , isRepoMarkdownPath
  , scanLineMentions
  , scanBlockMentions
  , scanTextMentions
  , refreshRepoFileIndex
  , refreshRepoFileIndexWithMatcher
  , queryFileMentions
  , loadFileIndexStats
  , clearRepoFileIndex
  , fileIndexPath
  ) where

import Control.Exception (Handler (..), IOException, catches, onException)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAlphaNum, isDigit, isHexDigit)
import Data.Int (Int64)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import Data.Word (Word8)
import Gremlin.Crypto (sha256)
import Gremlin.Database (Database, SqlValue (..), execute, query, tryDatabaseOrIO, withDatabase, withReadOnlyDatabase)
import Gremlin.Identity (encodeBase64Url)
import Gremlin.PathSafety (isRepoMarkdownPath, safeRepoFile)
import Gremlin.Repository (Repository (..), gitBytes, gitText)
import Gremlin.Types (GremlinError)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , getModificationTime
  )
import System.FilePath ((</>), isAbsolute, takeDirectory, takeExtension, takeFileName)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import System.IO.Error (tryIOError)

-- | Sealed reference-matching index over active issues, tracked documents,
-- and branch/tag commits. Preserves full exact IDs even when two entities
-- share an 8-character hex prefix, and carries a canonical SHA-256 digest
-- for cache invalidation.
data RepoRefMatcher = RepoRefMatcher
  { matcherExactRefs :: !(Map.Map Text (Text, Text))  -- full lower-hex id -> ("issue"|"doc", fullId)
  , matcherPrefixRefs :: !(Map.Map Text (Text, Text)) -- unambiguous 8-char lower-hex -> ("issue"|"doc", fullId)
  , matcherDocPaths :: !(Map.Map Text Text)           -- "gremlin:/..." -> fullDocId
  , matcherCommits :: !(Map.Map Text [Text])          -- 7-char lower-hex -> [fullSha40]
  , matcherDigestValue :: !Text                       -- base64url(SHA-256) over sorted canonical keys
  }
  deriving stock (Eq, Show)

data FileIndexTier
  = TierProse
  | TierCode
  deriving stock (Eq, Ord, Show, Enum, Bounded)

fileIndexTierInt :: FileIndexTier -> Int
fileIndexTierInt TierProse = 1
fileIndexTierInt TierCode = 2

parseFileIndexTier :: Int -> Maybe FileIndexTier
parseFileIndexTier 1 = Just TierProse
parseFileIndexTier 2 = Just TierCode
parseFileIndexTier _ = Nothing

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
  , fileMentionTier :: !FileIndexTier
  , fileMentionLineNo :: !Int
  , fileMentionByteOffset :: !Int
  , fileMentionCount :: !Int
  , fileMentionSnippet :: !Text
  }
  deriving stock (Eq, Show)

matcherDigest :: RepoRefMatcher -> Text
matcherDigest = matcherDigestValue

matcherIsEmpty :: RepoRefMatcher -> Bool
matcherIsEmpty m =
  Map.null (matcherExactRefs m)
    && Map.null (matcherPrefixRefs m)
    && Map.null (matcherDocPaths m)
    && Map.null (matcherCommits m)

matcherHasDocPath :: RepoRefMatcher -> Text -> Bool
matcherHasDocPath m path = Map.member path (matcherDocPaths m)

-- | Build a sealed 'RepoRefMatcher' from typed entity lists:
-- @refs@ as @("issue"|"doc", fullId)@, @docPaths@ as @(path, fullDocId)@,
-- and @commits@ as full 40-char commit SHAs.
buildRepoRefMatcher :: [(Text, Text)] -> [(Text, Text)] -> [Text] -> IO RepoRefMatcher
buildRepoRefMatcher refs docPathPairs commits = do
  let validRefs = [(kind, fullId) | (kind, fullId) <- refs, Text.length fullId >= 8]
      exactMap = Map.fromList
        [(Text.toLower fullId, (kind, fullId)) | (kind, fullId) <- validRefs]
      prefixBuckets = Map.fromListWith (<>)
        [(Text.toLower (Text.take 8 fullId), [(kind, fullId)]) | (kind, fullId) <- validRefs]
      prefixMap = Map.mapMaybe (\case [single] -> Just single; _ -> Nothing) prefixBuckets
      docMap = Map.fromList
        [(path, did) | (path, did) <- docPathPairs, "gremlin:/" `Text.isPrefixOf` path]
      validCommits =
        [ sha
        | rawSha <- commits
        , let sha = Text.toLower (Text.strip rawSha)
        , Text.length sha == 40 && Text.all isHexDigit sha
        ]
      commitMap = Map.fromListWith (<>)
        [(Text.take 7 sha, [sha]) | sha <- Set.toList (Set.fromList validCommits)]
      canonicalLines =
        [ "R:" <> kind <> ":" <> Text.toLower fullId
        | (kind, fullId) <- sort validRefs
        ]
        <> [ "D:" <> path <> ":" <> did | (path, did) <- Map.toAscList docMap ]
        <> [ "C:" <> sha | sha <- Set.toAscList (Set.fromList validCommits) ]
  digest <- encodeBase64Url <$> sha256 (Text.encodeUtf8 (Text.intercalate "\n" canonicalLines))
  pure RepoRefMatcher
    { matcherExactRefs = exactMap
    , matcherPrefixRefs = prefixMap
    , matcherDocPaths = docMap
    , matcherCommits = commitMap
    , matcherDigestValue = digest
    }

fileIndexPath :: Repository -> FilePath
fileIndexPath repo = repositoryRuntimeDir repo </> "local-file-mentions.sqlite3"

fileIndexSchemaVersion :: Text
fileIndexSchemaVersion = "2"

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
  let issueRefs = [("issue", iid) | [SqlText iid] <- issueRows, Text.length iid >= 8]
      docRefs = [("doc", did) | [SqlText did, _] <- docRows, Text.length did >= 8]
      docPathPairs =
        [ (path, did)
        | [SqlText did, SqlText path] <- docRows
        , "gremlin:/" `Text.isPrefixOf` path
        ]
  -- Strictly branch and tag refs; never --all and never refs/gremlin/*.
  commitRes <- tryGit $ gitText repo
    ["rev-list", "--branches", "--tags", "--max-count=" <> show maxIndexedCommits]
  let commitShas = case commitRes of
        Left _ -> []
        Right output -> Text.lines output
  buildRepoRefMatcher (issueRefs <> docRefs) docPathPairs commitShas

-- | Classify repository files into prose ('TierProse'), source/config
-- ('TierCode'), or skipped ('Nothing' for binaries, lockfiles, vendored dirs).
classifyRepoFile :: Text -> Maybe FileIndexTier
classifyRepoFile path
  | Text.null path || isAbsolute (Text.unpack path) = Nothing
  | any (\p -> Text.null p || p == "." || p == ".." || p `Set.member` skippedDirs) parts = Nothing
  | any (`Text.isSuffixOf` lowerBase) [".min.js", ".min.css", ".bundle.js", ".map", ".lock"] = Nothing
  | lowerBase `Set.member` skippedFileNames = Nothing
  | ext `Set.member` tier1Extensions = Just TierProse
  | ext `Set.member` tier2Extensions || baseName `Set.member` tier2FileNames = Just TierCode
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

-- | Scan a multi-line text block line-by-line so commit-dump noise suppression
-- applies per line rather than across an entire multi-line chat turn.
scanBlockMentions :: RepoRefMatcher -> Text -> [(Text, Text, Text)]
scanBlockMentions matcher content
  | matcherIsEmpty matcher = []
  | otherwise = concatMap (scanLineMentions matcher) (Text.lines content)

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

-- | Returns @(targetType, targetId, matchedToken)@ for a single line, with
-- per-line commit-dump noise suppression.
scanLineMentions :: RepoRefMatcher -> Text -> [(Text, Text, Text)]
scanLineMentions matcher line
  | matcherIsEmpty matcher = []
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
  | otherwise = case Map.lookup hexRun (matcherExactRefs matcher) of
      Just exactHit -> Just exactHit
      Nothing -> case Map.lookup (Text.take 8 hexRun) (matcherPrefixRefs matcher) of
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

-- | Escape-aware fast prefilter over raw JSON/JSONL bytes.
-- Guarantees zero false negatives for any JSON-encoded string containing a
-- matching @gremlin:/...@ path (including @gremlin:\/...@), @gremlin:<hex>@,
-- or bare hex ref/commit token preceded by JSON escapes (@\n@, @\r@, @\t@,
-- @\b@, @\f@, @\"@, @\\@, @\/@, or @\uXXXX@).
lineMightMatchJsonBytes :: RepoRefMatcher -> BS.ByteString -> Bool
lineMightMatchJsonBytes matcher bs
  | matcherIsEmpty matcher = False
  | not (Map.null (matcherDocPaths matcher))
    && (BS8.isInfixOf "gremlin:/" bs || BS8.isInfixOf "gremlin:\\/" bs) = True
  | Map.null (matcherExactRefs matcher)
    && Map.null (matcherPrefixRefs matcher)
    && Map.null (matcherCommits matcher) = False
  | otherwise = go True 0
 where
  totalLen = BS.length bs
  go !_ !i
    | i >= totalLen = False
    | BS.index bs i == 92 = handleBackslash (i + 1) -- '\\'
  go True !i
    | matchesPrefixAt i "gremlin:" = go True (i + 8)
    | isLowerHexByte (BS.index bs i) =
        let j = spanLowerHex (i + 1)
            runLen = j - i
            nextOk = j >= totalLen || not (isWordByte (BS.index bs j))
        in if nextOk && runLen >= 7 && runLen <= 40
             then
               let hexSlice = BS.take runLen (BS.drop i bs)
                   hexTxt = Text.decodeUtf8 hexSlice
                   hitRef = runLen >= 8 && runLen <= 32 &&
                     (Map.member (Text.take 8 hexTxt) (matcherPrefixRefs matcher)
                       || Map.member hexTxt (matcherExactRefs matcher))
                   hitCommit = Map.member (Text.take 7 hexTxt) (matcherCommits matcher)
               in hitRef || hitCommit || go False j
             else go False (spanWord j)
    | isWordByte (BS.index bs i) = go False (spanWord (i + 1))
    | otherwise = go True (i + 1)
  go False !i
    | isWordByte (BS.index bs i) = go False (spanWord (i + 1))
    | otherwise = go True (i + 1)

  handleBackslash !nextIdx
    | nextIdx >= totalLen = False
    | otherwise = case BS.index bs nextIdx of
        -- \n, \r, \t, \b, \f, \", \\, \/ all decode to non-word boundaries.
        110 -> go True (nextIdx + 1) -- 'n'
        114 -> go True (nextIdx + 1) -- 'r'
        116 -> go True (nextIdx + 1) -- 't'
        98  -> go True (nextIdx + 1) -- 'b'
        102 -> go True (nextIdx + 1) -- 'f'
        34  -> go True (nextIdx + 1) -- '"'
        92  -> go True (nextIdx + 1) -- '\\'
        47  -> go True (nextIdx + 1) -- '/'
        117 -> -- 'u' (\uXXXX): conservative if hex-digit codepoint, else boundary
          if nextIdx + 4 < totalLen
            then
              let u0 = BS.index bs (nextIdx + 1)
                  u1 = BS.index bs (nextIdx + 2)
                  u2 = BS.index bs (nextIdx + 3)
                  -- \u0030..\u0039, \u0061..\u0067, \u006d, \u006e, \u0072, \u0069, \u006c, \u002f, \u003a
                  maybeTokenChar = u0 == 48 && u1 == 48 && (u2 == 50 || u2 == 51 || u2 == 54 || u2 == 55)
              in if maybeTokenChar
                   then True
                   else go True (nextIdx + 5)
            else go True (nextIdx + 1)
        _ -> go True (nextIdx + 1)

  matchesPrefixAt !i !pat =
    let pLen = BS.length pat
    in i + pLen <= totalLen && BS.take pLen (BS.drop i bs) == pat

  spanLowerHex !k
    | k < totalLen && isLowerHexByte (BS.index bs k) = spanLowerHex (k + 1)
    | otherwise = k

  spanWord !k
    | k < totalLen && isWordByte (BS.index bs k) = spanWord (k + 1)
    | otherwise = k

  isLowerHexByte :: Word8 -> Bool
  isLowerHexByte b = (b >= 48 && b <= 57) || (b >= 97 && b <= 102)

  isWordByte :: Word8 -> Bool
  isWordByte b =
    (b >= 48 && b <= 57)
      || (b >= 65 && b <= 90)
      || (b >= 97 && b <= 122)
      || b == 95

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
    execute db "DELETE FROM meta WHERE key='matcher_digest'" []
    execute db "INSERT OR REPLACE INTO meta(key,value) VALUES ('schema_version',?)" [SqlText fileIndexSchemaVersion]

-- | Incrementally refreshes @.gremlin/local-file-mentions.sqlite3@.
-- Scans prose docs first, then source code. Returns number of files scanned.
refreshRepoFileIndex :: Repository -> Database -> IO Int
refreshRepoFileIndex repo projectionDb = do
  matcher <- loadRepoRefMatcher repo projectionDb
  refreshRepoFileIndexWithMatcher repo matcher

-- | Lock-free refresh using an already-loaded 'RepoRefMatcher' (so projection
-- DB locks can be released first). Aborts cleanly without wiping existing index
-- rows if Git inventory enumeration fails, and invalidates cached scan state
-- automatically when 'matcherDigest' changes.
refreshRepoFileIndexWithMatcher :: Repository -> RepoRefMatcher -> IO Int
refreshRepoFileIndexWithMatcher repo matcher = do
  candidatesRes <- listIndexableRepoFiles repo
  case candidatesRes of
    Left _gitErr ->
      -- Never wipe existing file_mentions / file_scan_state when git fails.
      pure 0
    Right candidates -> do
      let dbPath = fileIndexPath repo
      createDirectoryIfMissing True (takeDirectory dbPath)
      nowSec <- round <$> getPOSIXTime :: IO Int64
      withDatabase dbPath Nothing $ \idxDb -> do
        initializeFileIndexSchema idxDb
        digestRows <- query idxDb "SELECT value FROM meta WHERE key='matcher_digest'" []
        let digestChanged = digestRows /= [[SqlText (matcherDigest matcher)]]
        existingRows <- query idxDb "SELECT path,blob_oid,mtime_ns,size_bytes FROM file_scan_state" []
        let existingMap = Map.fromList
              [ (p, (fromSqlMaybe oid, mtime, sz))
              | [SqlText p, oid, SqlInteger mtime, SqlInteger sz] <- existingRows
              ]
            candidateMap = Map.fromList [(p, (tier, oid)) | (tier, p, oid) <- candidates]
            deletedPaths = [p | p <- Map.keys existingMap, Map.notMember p candidateMap]
        -- Determine which files actually need re-reading (TierProse first, then TierCode).
        toScan <- fmap concat $ mapM (\(tier, path, maybeOid) ->
          case Map.lookup path existingMap of
            Just (Just oldOid, _, _)
              | not digestChanged && Just oldOid == maybeOid -> pure []
            cached -> do
              statRes <- statRepoFile repo path
              case statRes of
                Nothing -> pure []
                Just (mtimeNs, sizeBytes) -> case cached of
                  Just (Nothing, oldMtime, oldSize)
                    | not digestChanged && maybeOid == Nothing && oldMtime == mtimeNs && oldSize == sizeBytes ->
                        pure []
                  _ -> pure [(tier, path, maybeOid, mtimeNs, sizeBytes)]
          ) (sortOn (\(tier, p, _) -> (tier, p)) candidates)

        if null deletedPaths && null toScan && not digestChanged
          then pure 0
          else do
            -- Read and scan changed files outside the write transaction so SQLite locks stay sub-millisecond.
            scannedResults <- mapM (\(tier, path, maybeOid, mtimeNs, sizeBytes) -> do
              scanOutcome <- scanSingleRepoFile repo matcher path sizeBytes
              pure (tier, path, maybeOid, mtimeNs, sizeBytes, scanOutcome)
              ) toScan
            let allScannedOk = all (\(_, _, _, _, _, outcome) -> case outcome of FileReadFailed -> False; _ -> True) scannedResults
            execute idxDb "BEGIN IMMEDIATE" []
            let commitWork = do
                  forM_ deletedPaths $ \p -> do
                    execute idxDb "DELETE FROM file_mentions WHERE path=?" [SqlText p]
                    execute idxDb "DELETE FROM file_scan_state WHERE path=?" [SqlText p]
                  forM_ scannedResults $ \(tier, path, maybeOid, mtimeNs, sizeBytes, outcome) ->
                    case outcome of
                      -- Never overwrite prior mentions or mark scan state fresh on transient I/O errors.
                      FileReadFailed -> pure ()
                      FileSkipped -> do
                        execute idxDb "DELETE FROM file_mentions WHERE path=?" [SqlText path]
                        execute idxDb
                          "INSERT OR REPLACE INTO file_scan_state(path,tier,blob_oid,mtime_ns,size_bytes,scanned_at) VALUES (?,?,?,?,?,?)"
                          [ SqlText path, SqlInteger (fromIntegral (fileIndexTierInt tier))
                          , maybe SqlNull SqlText maybeOid
                          , SqlInteger mtimeNs, SqlInteger sizeBytes, SqlInteger nowSec
                          ]
                      FileScanned hits -> do
                        execute idxDb "DELETE FROM file_mentions WHERE path=?" [SqlText path]
                        forM_ hits $ \MentionHit {..} ->
                          execute idxDb
                            "INSERT OR REPLACE INTO file_mentions(path,tier,target_type,target_id,line_no,byte_offset,mention_count,snippet) VALUES (?,?,?,?,?,?,?,?)"
                            [ SqlText path, SqlInteger (fromIntegral (fileIndexTierInt tier)), SqlText hitTargetType
                            , SqlText hitTargetId, SqlInteger (fromIntegral hitLineNo)
                            , SqlInteger (fromIntegral hitByteOffset), SqlInteger (fromIntegral hitMentionCount)
                            , SqlText hitSnippet
                            ]
                        execute idxDb
                          "INSERT OR REPLACE INTO file_scan_state(path,tier,blob_oid,mtime_ns,size_bytes,scanned_at) VALUES (?,?,?,?,?,?)"
                          [ SqlText path, SqlInteger (fromIntegral (fileIndexTierInt tier))
                          , maybe SqlNull SqlText maybeOid
                          , SqlInteger mtimeNs, SqlInteger sizeBytes, SqlInteger nowSec
                          ]
                  -- Only advance matcher_digest when every due file scanned without transient I/O errors.
                  when allScannedOk $
                    execute idxDb "INSERT OR REPLACE INTO meta(key,value) VALUES ('matcher_digest',?)"
                      [SqlText (matcherDigest matcher)]
                  execute idxDb "COMMIT" []
            commitWork `onException` (tryDatabaseOrIO (execute idxDb "ROLLBACK" []) >> pure ())
            pure (length [() | (_, _, _, _, _, FileScanned _) <- scannedResults]
                  + length [() | (_, _, _, _, _, FileSkipped) <- scannedResults])
 where
  fromSqlMaybe (SqlText t) = Just t
  fromSqlMaybe _ = Nothing

data SingleFileScanOutcome
  = FileScanned ![MentionHit]
  | FileSkipped
  | FileReadFailed

queryFileMentions :: Repository -> Text -> Text -> IO [FileMention]
queryFileMentions repo targetType targetId = do
  let dbPath = fileIndexPath repo
  exists <- doesFileExist dbPath
  if not exists
    then pure []
    else do
      res <- tryDatabaseOrIO $ withReadOnlyDatabase dbPath $ \idxDb -> do
        rows <- query idxDb
          ("SELECT path,tier,line_no,byte_offset,mention_count,snippet FROM file_mentions " <>
           "WHERE target_type=? AND target_id=? ORDER BY tier ASC, path ASC LIMIT 40")
          [SqlText targetType, SqlText targetId]
        pure
          [ FileMention p tier (fromIntegral lineNo) (fromIntegral byteOff) (fromIntegral cnt) snip
          | [SqlText p, SqlInteger tierInt, SqlInteger lineNo, SqlInteger byteOff, SqlInteger cnt, SqlText snip] <- rows
          , Just tier <- [parseFileIndexTier (fromIntegral tierInt)]
          ]
      pure (either (const []) id res)

loadFileIndexStats :: Repository -> IO (Int, Int)
loadFileIndexStats repo = do
  let dbPath = fileIndexPath repo
  exists <- doesFileExist dbPath
  if not exists
    then pure (0, 0)
    else do
      res <- tryDatabaseOrIO $ withReadOnlyDatabase dbPath $ \idxDb -> do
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
  when exists $ void $ tryDatabaseOrIO $ withDatabase dbPath Nothing $ \idxDb -> do
    initializeFileIndexSchema idxDb
    execute idxDb "BEGIN IMMEDIATE" []
    let wipe = do
          execute idxDb "DELETE FROM file_mentions" []
          execute idxDb "DELETE FROM file_scan_state" []
          execute idxDb "DELETE FROM meta WHERE key='matcher_digest'" []
          execute idxDb "COMMIT" []
    wipe `onException` (tryDatabaseOrIO (execute idxDb "ROLLBACK" []) >> pure ())

tryGit :: IO a -> IO (Either Text a)
tryGit action =
  (Right <$> action) `catches`
    [ Handler (\(err :: GremlinError) -> pure (Left (Text.pack (show err))))
    , Handler (\(err :: IOException) -> pure (Left (Text.pack (show err))))
    ]

-- | Enumerate indexable tracked and untracked prose files via UTF-8
-- ByteString Git output. Fails closed ('Left') if @git ls-files@ or @git diff@
-- fails so callers never wipe the existing index on transient Git errors.
listIndexableRepoFiles :: Repository -> IO (Either Text [(FileIndexTier, Text, Maybe Text)])
listIndexableRepoFiles repo = do
  stageRes <- tryGit (gitBytes repo ["ls-files", "--stage", "-z"])
  diffRes <- tryGit (gitBytes repo ["diff", "--name-only", "-z"])
  otherRes <- tryGit (gitBytes repo ["ls-files", "--others", "--exclude-standard", "-z"])
  pure $ case (stageRes, diffRes, otherRes) of
    (Right stageOut, Right diffOut, Right otherOut) ->
      let splitNul bs = [t | raw <- BS.split 0 bs, not (BS.null raw), Right t <- [Text.decodeUtf8' raw]]
          dirtySet = Set.fromList (splitNul diffOut)
          trackedMap = Map.fromList
            [ (path, (tier, if Set.member path dirtySet then Nothing else Just oid))
            | entry <- splitNul stageOut
            , let (meta, rest) = Text.breakOn "\t" entry
            , not (Text.null rest)
            , let path = Text.drop 1 rest
            , _ : oid : _ <- [Text.words meta]
            , Just tier <- [classifyRepoFile path]
            ]
          -- Untracked unignored prose/docs (e.g. newly written local .md plans)
          untrackedDocs =
            [ (TierProse, path, Nothing)
            | path <- splitNul otherOut
            , Map.notMember path trackedMap
            , classifyRepoFile path == Just TierProse
            ]
          trackedList = [(tier, path, oid) | (path, (tier, oid)) <- Map.toList trackedMap]
      in Right (trackedList <> untrackedDocs)
    (Left err, _, _) -> Left ("git ls-files --stage failed: " <> err)
    (_, Left err, _) -> Left ("git diff --name-only failed: " <> err)
    (_, _, Left err) -> Left ("git ls-files --others failed: " <> err)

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

scanSingleRepoFile :: Repository -> RepoRefMatcher -> Text -> Int64 -> IO SingleFileScanOutcome
scanSingleRepoFile repo matcher path sizeBytes
  | fromIntegral sizeBytes > maxIndexedFileBytes = pure FileSkipped
  | otherwise = do
      safe <- safeRepoFile repo path
      if not safe then pure FileSkipped else do
        let fullPath = repositoryRoot repo </> Text.unpack path
        readRes <- tryIOError $ withBinaryFile fullPath ReadMode $ \handle -> do
          sz <- hFileSize handle
          if sz > maxIndexedFileBytes
            then pure FileSkipped
            else do
              bytes <- BS.hGet handle (fromIntegral sz)
              if BS.elem 0 (BS.take 4096 bytes)
                then pure FileSkipped
                else case Text.decodeUtf8' bytes of
                  Left _ -> pure FileSkipped
                  Right txt -> pure (FileScanned (scanTextMentions matcher txt))
        pure $ case readRes of
          Right outcome -> outcome
          Left _ -> FileReadFailed
