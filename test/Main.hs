{-# LANGUAGE CPP #-}
module Main (main) where

import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, bracket_, catch, displayException, evaluate, finally, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (digitToInt)
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (addUTCTime, diffUTCTime, getCurrentTime)
import Gremlin.Anchor (anchorPathWithEnv, governanceHeadPathWithEnv)
import Gremlin.Anchors
import Gremlin.Commands
import Gremlin.Config
import Gremlin.Conversations
import Gremlin.Conversations.Turns (classifyUserMessage, parseAntigravityJsonlLine, parseStructuredTurns, stripXmlBlock, updateClaudeMeta)
import Gremlin.Conversations.Types (ClassifiedUserMsg (..), ClaudeMetaAcc (..), emptyClaudeMetaAcc, isConfinedUnder)
import Gremlin.Crypto
import Gremlin.App (runGremlin, runGremlinWithEnv)
import Gremlin.CLI (gremlinCommand, gremlinUsageHints)
import Gremlin.CLI.Types
import Gremlin.Database
import Gremlin.Event
import Gremlin.FileIndex
import Gremlin.Health
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv)
import Gremlin.Identity
import Gremlin.Lease
import Gremlin.Markdown (MdBlock (..), MdCalloutKind (..), MdInline (..), parseMarkdownDocument)
import Gremlin.PathSafety (ensureSafeSubdirectory, normalizePortableRelPath)
import Gremlin.Projection
import Gremlin.Projection.Schema (initializeSchema)
import Gremlin.Query (WebSecretSummary (..), loadWebSecretCipher, loadWebSecrets)
import Gremlin.Repository
import Gremlin.TagExpression (TagParseError (..), matchesTagExpression, parseTagExpression, renderTagParseError)
import Gremlin.Trust
import Gremlin.TUI
import qualified Gremlin.TUI.Markdown as Terminal
import Gremlin.Types
import Gremlin.Web (BacklinkItem (..), CommitSummary (..), GitFileHistory (..), IssueBacklinkOrigin (..),
  LinkedWorktree (..), MarkdownLinkResolver (..), RefTarget (..), acceptsGzip, backlinksSection,
  defaultMarkdownLink, findBacklinks, findPathInGitHistory, findPathInLocalBranches, issueBacklinkHref,
  issueBacklinkOriginText, listLinkedWorktrees, markdownPlainText, mermaidScript, renderMarkdown,
  renderMarkdownWith, resolveCommitSummaries, searchWorkspaceResults)
import Gremlin.Web.Daemon (DaemonFile (..), DaemonHttpResponse (..), daemonStatePathWithEnv,
  parseHttpResponse, readDaemonFileWithEnv, repairGremlinDaemonStateWithEnv, writeDaemonFileWithEnv)
import qualified Gremlin.Web.Html as Html
import Gremlin.Web.Routes (RepoRoute (..), StaticAsset (..), TopRoute (..), parseRepoRoute, parseTopRoute)
import Gremlin.Watch
import Network.HTTP.Types (hContentEncoding, methodDelete, methodGet, methodPost, status200, status406)
import Network.Wai (defaultRequest, requestHeaders, responseHeaders, responseStatus)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.IO (IOMode (ReadWriteMode, WriteMode), hClose, hFlush, hSetEncoding, stderr, stdin, stdout,
  withBinaryFile, withFile)
import qualified System.FSNotify as FS
import System.Process (callProcess, readProcess)
import System.Timeout (timeout)
import Wabbit.CLI (Validation (..), defaultParseConfig, parseCommand, renderFailureForArgs)
import qualified Data.List.NonEmpty as NonEmpty

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  results <- traverse runTest
    [ ("authenticated encryption", testAead)
    , ("CLI Boolean tag filters", testCliTagFilters)
    , ("CLI conveniences and focused diagnostics", testCliConveniences)
    , ("terminal issue queries and safe Markdown", testTui)
    , ("ready limits, open filters, and virtual document references", testQueryConveniences)
    , ("RFC 5869 HKDF", testHkdf)
    , ("RFC 8785 JSON and duplicate-key rejection", testCanonicalJson)
    , ("empty SQLite values remain non-null", testEmptySqlValues)
    , ("batched Git reads stream without pipe deadlock", testBatchedGitRead)
    , ("OpenSSH identity conversion", testIdentity)
    , ("private repository replay and trust", testRepository)
    , ("protocol evolution guards", testProtocolEvolution)
    , ("projection incrementally follows safe appends", testIncrementalProjection)
    , ("self-revocation leaves a loadable trust chain", testSelfRevocation)
    , ("signed trust frontiers detect missing data", testMissingFrontier)
    , ("document lifecycle and empty issue projection", testProjectionRegressions)
    , ("concurrent document removal wins deterministically", testDocumentRemovalConcurrency)
    , ("sibling edits materialize a conflict", testSiblingConflict)
    , ("dependency normalization and cycle rejection", testDependencies)
    , ("web user comments and rejection", testWebUserActions)
    , ("claim validation and renewal", testClaims)
    , ("lease cache invalidation and expiry", testLeaseCache)
    , ("filesystem notifications and inventory cache", testRepositoryWatch)
    , ("cache authentication, repair, and action failures", testCacheCompatibility)
    , ("interrupted local state is repairable", testDoctorRepair)
    , ("clone-local anchors and serialized governance", testCloneGovernance)
    , ("partial backup restore is resumable", testPartialRestore)
    , ("command safety and pre-commit diagnostics", testCommandSafety)
    , ("issue archive, tombstones, and tag maintenance", testIssueLifecycle)
    , ("concurrent issue removal wins deterministically", testIssueRemovalConcurrency)
    , ("repository deinitialization and interrupted cleanup", testDeinitialization)
    , ("historical mode rejects mutations before side effects", testHistoricalMutations)
    , ("sync validates staged state before atomic installation", testSyncIsolation)
    , ("version has no initialization side effects", testVersionIsReadOnly)
    , ("outside-repository diagnostics", testOutsideRepository)
    , ("safe Markdown rendering", testMarkdown)
    , ("web autolinks (URLs, issue/doc hashes, gremlin paths, commits)", testWebAutolinksAndCommits)
    , ("conversation index repository isolation", testConversationRepositoryScope)
    , ("conversation subagent lineage and launch points", testConversationSubagentLineage)
    , ("Antigravity & T3 Code adapters, cross-tool merge, and index controls", testPhaseCConversations)
    , ("repository config and key versioning", testConfigAndVersioning)
    , ("dependency health, why, impact, bulk JSON, and mutation checks", testDependencyHealthAndMutations)
    , ("dependency health scale benchmark (2000 issues / 3000 relations)", testDependencyHealthScale)
    , ("Layer A2 security invariants and parentless lease sync", testLayerA2SecurityAndStorage)
    , ("Layer B path safety, fail-closed anchors, and projection hardening", testLayerBProjectionAndAnchors)
    , ("Layer C typed Health, Query, and single-authority Commands", testLayerCCommandsAndHealth)
    , ("Layer D1 FileIndex and Conversations hardening", testLayerD1FileIndexAndConversations)
    , ("Layer D2 typed Web Routes, Daemon HTTP parser, and pure Markdown plain text", testLayerD2WebRoutesDaemonMarkdown)
    , ("Pass 1a typed errors retire userError and classifyFailure", testPass1TypedErrors)
    , ("Pass 1b DataEvent carries typed EventPayload parsed at open boundary", testPass1bEventPayload)
    , ("Pass 3 HostEnv injection, Watch fallback TTL, TagParseError, and mermaidScript Accept-Encoding", testPass3HostEnvAndLowFixes)
    , ("phase-indexed types and typed HTML builder", testPhaseTypesAndHtml)
    ]
  unless (and results) exitFailure

testCliTagFilters :: IO ()
testCliTagFilters = do
  issueResult <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "grep", "printed exercise codes", "--tag", "finding", "--tag", "ch02"]
  case issueResult of
    Success (GremlinRequest _ (Issue (IssueGrep terms (TagFilter tags Nothing) Nothing ExcludeArchived 50))) [] -> do
      assertEqual "issue grep terms" ["printed exercise codes"] terms
      assertEqual "issue grep tags" ["finding", "ch02"] tags
    other -> ioError (userError ("unexpected issue grep parse result: " <> show other))
  globalResult <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["grep", "parser", "--type", "issue", "--tag", "bug", "--tag", "urgent"]
  case globalResult of
    Success (GremlinRequest _ (Grep ["parser"] (Just "issue") (TagFilter tags Nothing) ExcludeArchived 50)) [] ->
      assertEqual "global grep tags" ["bug", "urgent"] tags
    other -> ioError (userError ("unexpected global grep parse result: " <> show other))
  deinitDryRun <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["admin", "deinit", "--dry-run"]
  case deinitDryRun of
    Success (GremlinRequest _ (Admin (AdminDeinit True Nothing))) [] -> pure ()
    other -> ioError (userError ("unexpected deinit dry-run parse result: " <> show other))
  deinitConfirmed <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["admin", "deinit", "--confirm", "repository-id"]
  case deinitConfirmed of
    Success (GremlinRequest _ (Admin (AdminDeinit False (Just "repository-id")))) [] -> pure ()
    other -> ioError (userError ("unexpected confirmed deinit parse result: " <> show other))
  expression <- either (ioError . userError . Text.unpack . renderTagParseError) pure
    (parseTagExpression "bug OR urgent AND documentation")
  assertEqual "AND binds more tightly than OR"
    (TagOr (TagName "bug") (TagAnd (TagName "urgent") (TagName "documentation"))) expression
  assert "Boolean expression matches its OR branch"
    (matchesTagExpression (Set.fromList ["BUG"]) expression)
  assert "Boolean expression enforces its AND branch"
    (not (matchesTagExpression (Set.fromList ["urgent"]) expression))
  tagOnly <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "grep", "--tags", "bug AND (urgent OR documentation)", "--status", "ready"]
  case tagOnly of
    Success (GremlinRequest _ (Issue (IssueGrep [] (TagFilter [] (Just parsed)) (Just "ready") ExcludeArchived 50))) [] ->
      assertEqual "parenthesized CLI tag expression"
        (TagAnd (TagName "bug") (TagOr (TagName "urgent") (TagName "documentation"))) parsed
    other -> ioError (userError ("unexpected tag-only grep parse result: " <> show other))
  limited <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "list", "--tag", "bug", "--limit", "25"]
  case limited of
    Success (GremlinRequest _ (Issue (IssueList Nothing (TagFilter ["bug"] Nothing) ExcludeArchived (Just 25) SortUpdated))) [] -> pure ()
    other -> ioError (userError ("unexpected limited issue-list parse result: " <> show other))
  archived <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "list", "--archived-only"]
  case archived of
    Success (GremlinRequest _ (Issue (IssueList Nothing (TagFilter [] Nothing) OnlyArchived Nothing SortUpdated))) [] -> pure ()
    other -> ioError (userError ("unexpected archived issue-list parse result: " <> show other))
  archive <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "archive", "--status", "done", "--before", "90d", "--dry-run"]
  case archive of
    Success (GremlinRequest _ (Issue (IssueArchive True [] (Just "done") (Just "90d") True))) [] -> pure ()
    other -> ioError (userError ("unexpected issue-archive parse result: " <> show other))
  tagRename <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["tag", "rename", "needs-review", "review", "--include-archived"]
  case tagRename of
    Success (GremlinRequest _ (Tag (TagRename "needs-review" "review" True False))) [] -> pure ()
    other -> ioError (userError ("unexpected tag-rename parse result: " <> show other))
  commented <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "comment", "issue-id", "--message", "reviewed"]
  case commented of
    Success (GremlinRequest _ (Issue (IssueComment "issue-id" (Just "reviewed") Nothing))) [] -> pure ()
    other -> ioError (userError ("unexpected issue-comment parse result: " <> show other))
  linked <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["issue", "link", "child", "blocked-by", "parent"]
  case linked of
    Success (GremlinRequest _ (Issue (IssueLink True "child" "blocked-by" "parent" False))) [] -> pure ()
    other -> ioError (userError ("unexpected blocked-by parse result: " <> show other))
  fromEnvironment <- parseCommand
    (defaultParseConfig (Map.singleton "GREMLIN_REPO" "/tmp/gremlin-repository"))
    gremlinCommand ["status"]
  case fromEnvironment of
    Success (GremlinRequest options Status) [] ->
      assertEqual "GREMLIN_REPO fallback" (Just "/tmp/gremlin-repository") (globalRepo options)
    other -> ioError (userError ("unexpected environment repository parse result: " <> show other))

runTest :: (String, IO ()) -> IO Bool
runTest (name, action) =
  (action >> putStrLn ("PASS  " <> name) >> pure True) `catch` \(failure :: SomeException) -> do
    putStrLn ("FAIL  " <> name <> ": " <> displayException failure)
    pure False

testBatchedGitRead :: IO ()
testBatchedGitRead = withScratch "git-batch-stream" $ \directory -> do
  callProcess "git" ["-C", directory, "init", "-q"]
  repo <- discoverRepository (Just directory)
  let body = BS.replicate 8192 120
      objectCount = 2048
  objectId <- writeRefDocument repo "refs/test/batch-stream" body
  result <- timeout 5000000
    (readRefDocumentsAt repo (replicate objectCount ("refs/test/batch-stream", objectId)))
  case result of
    Nothing -> ioError (userError "batched Git object read deadlocked")
    Just rows -> do
      assertEqual "batched Git object count" objectCount (length rows)
      assert "batched Git object bodies are intact"
        (all (\(_, _, stored) -> stored == body) rows)

testCliConveniences :: IO ()
testCliConveniences = do
  let emptyTags = TagFilter [] Nothing
      cases =
        [ (["issue", "ready", "--limit", "1"], Issue (IssueReady emptyTags (Just 1) SortUpdated))
        , (["issue", "ready"], Issue (IssueReady emptyTags Nothing SortUpdated))
        , (["issue", "ready", "--sort", "impact"], Issue (IssueReady emptyTags Nothing SortImpact))
        , (["issue", "get", "abc"], Issue (IssueShow "abc"))
        , (["issue", "view", "abc"], Issue (IssueShow "abc"))
        , (["issue", "update", "abc", "--status", "ready"], Issue (IssueEdit "abc" Nothing Nothing Nothing (Just "ready") False))
        , (["issue", "create", "--title", "Concern", "--body", "One concern"],
            Issue (IssueAdd (Just "Concern") (Just "One concern") Nothing [] Nothing False Nothing))
        , (["issue", "add", "Concern", "--body", "One concern"],
            Issue (IssueAdd (Just "Concern") (Just "One concern") Nothing [] Nothing False Nothing))
        , (["issue", "comment", "abc", "--body", "Reviewed"], Issue (IssueComment "abc" (Just "Reviewed") Nothing))
        , (["issue", "claim", "abc", "--ttl", "300"], Issue (IssueClaim (Just "abc") 300))
        , (["issue", "list", "--status", "open"], Issue (IssueList (Just "open") emptyTags ExcludeArchived Nothing SortUpdated))
        , (["issue", "grep", "--status", "open"], Issue (IssueGrep [] emptyTags (Just "open") ExcludeArchived 50))
        ]
  forM_ cases $ \(args, expected) -> do
    result <- parseCommand (defaultParseConfig Map.empty) gremlinCommand args
    case result of
      Success (GremlinRequest _ command) [] -> assertEqual ("convenience parse " <> show args) expected command
      other -> ioError (userError ("unexpected convenience parse result: " <> show other))
  forM_ [["--json", "issue", "list"], ["issue", "list", "--json"]] $ \args -> do
    result <- parseCommand (defaultParseConfig Map.empty) gremlinCommand args
    case result of
      Success (GremlinRequest options _) [] -> assertEqual "JSON flag is global" (Just Json) (globalMessageFormat options)
      other -> ioError (userError ("unexpected JSON parse result: " <> show other))
  forM_ [["issue", "ready", "--limit", "0"], ["issue", "edit", "abc", "--status", "open"],
      ["--json", "--message-format", "human", "issue", "list"]] $ \args -> do
    result <- parseCommand (defaultParseConfig Map.empty) gremlinCommand args
    case result of
      Failure _ -> pure ()
      other -> ioError (userError ("expected usage failure: " <> show other))
  let mistakes =
        [ (["issue", "show", "abc", "--format", "json"], "Use --json")
        , (["claim", "renew", "abc"], "gremlin issue claim")
        , (["claim", "list"], "gremlin status")
        , (["issue", "show", "abc", "--include-comments"], "already includes comments")
        , (["issue", "resolve", "abc", "--resolution", "Finished"], "--reason TEXT")
        , (["issue", "lint", "abc", "def"], "once for each issue")
        , (["issue", "add", "--title", "Concern", "--tag", "atlas", "schema", "ingestion"], "Repeat --tag")
        , (["issue", "add", "--title", "Concern", "--tag", "atlas", "schema"], "Repeat --tag")
        , (["issue", "add", "--title", "Concern", "Accidental"], "one positional title")
        ]
  forM_ mistakes $ \(args, expected) -> do
    result <- parseCommand (defaultParseConfig Map.empty) gremlinCommand args
    case result of
      Failure issues -> assert ("repair hint " <> show args)
        (any (Text.isInfixOf expected) (gremlinUsageHints args (NonEmpty.toList issues)))
      other -> ioError (userError ("expected mistaken command to fail: " <> show other))
  let badArgs = ["issue", "update", "abc", "--typo"]
  result <- parseCommand (defaultParseConfig Map.empty) gremlinCommand badArgs
  case result of
    Failure issues -> do
      let message = renderFailureForArgs False gremlinCommand badArgs issues
      assert "focused canonical error usage" ("Usage: gremlin issue edit " `Text.isPrefixOf` message)
      assert "focused help link" ("See `gremlin issue edit --help`" `Text.isInfixOf` message)
      assert "usage does not expand unrelated commands" (not ("backup" `Text.isInfixOf` message))
    other -> ioError (userError ("expected bad option failure: " <> show other))

testQueryConveniences :: IO ()
testQueryConveniences = withScratch "query-conveniences" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    let keyPath = directory </> "identity"
        options = GlobalOptions (Just directory) (Just keyPath) (Just "query-agent") (Just Json) 2 False
        tags = TagFilter [] Nothing
        run = runGremlinJson options
        add title status = do
          created <- run (Issue (IssueAdd (Just title) (Just "Query fixture") Nothing [] Nothing False Nothing))
          identifier <- jsonText "id" created
          case status of
            "backlog" -> pure ()
            "done" -> void (run (Issue (IssueResolve identifier False Nothing)))
            _ -> void (run (Issue (IssueEdit identifier Nothing Nothing Nothing (Just status) False)))
          pure identifier
    generateIdentity keyPath
    void (run (Init False False))
    _ <- add "First ready" "ready"
    _ <- add "Second ready" "ready"
    _ <- add "Third ready" "ready"
    _ <- add "Later ready" "ready"
    blocker <- add "Backlog" "backlog"
    _ <- add "In progress" "in_progress"
    _ <- add "Blocked" "blocked"
    _ <- add "Done" "done"
    _ <- add "Cancelled" "cancelled"
    archived <- add "Archived" "done"
    removed <- add "Removed" "done"
    initialQueue <- run (Issue (IssueReady tags Nothing SortUpdated)) >>= jsonRows >>= traverse (jsonText "id")
    (claimed, blockedReady, remaining) <- case initialQueue of
      first : second : rest | length rest == 2 -> pure (first, second, rest)
      _ -> ioError (userError "expected four ready fixture issues")
    void (run (Issue (IssueLink True blockedReady "depends-on" blocker False)))
    void (run (Issue (IssueClaim (Just claimed) 7200)))
    void (run (Issue (IssueArchive True [archived] Nothing Nothing False)))
    void (run (Issue (IssueRemove removed "Fixture tombstone" False)))
    allReady <- run (Issue (IssueReady tags Nothing SortUpdated)) >>= jsonRows
    assertEqual "omitted ready limit returns all available work" 2 (length allReady)
    availableIds <- traverse (jsonText "id") allReady
    assertEqual "ready query excludes claims and blockers" (Set.fromList remaining) (Set.fromList availableIds)
    ready <- run (Issue (IssueReady tags (Just 1) SortUpdated)) >>= jsonRows
    assertEqual "ready limit applies after claims and blockers" (take 1 availableIds) =<< traverse (jsonText "id") ready
    selected <- run (Issue (IssueClaim Nothing 7200))
    selectedId <- jsonText "issue" selected
    assertEqual "automatic claim uses the same available queue" (take 1 availableIds) [selectedId]
    forM_ [IssueList (Just "open") tags ExcludeArchived Nothing SortUpdated,
           IssueGrep [] tags (Just "open") ExcludeArchived 50,
           IssueGrep ["fixture"] tags (Just "open") IncludeArchived 50] $ \command -> do
      rows <- run (Issue command) >>= jsonRows
      titles <- traverse (jsonText "title") rows
      assertEqual "open query includes every active workflow state" 7 (length titles)
      assert "open query excludes closed, archived, and removed issues"
        (all (`notElem` titles) ["Done", "Cancelled", "Archived", "Removed"])
    let markdownFile = directory </> "queue.md"
    writeFile markdownFile "# Queue\n"
    void (run (Doc (DocAdd "gremlin:/plans/queue.md" Nothing (Just markdownFile) [])))
    full <- run (Doc (DocShow "gremlin:/plans/queue.md"))
    shorthand <- run (Doc (DocShow "/plans/queue.md"))
    assertEqual "virtual shorthand resolves the same document" full shorthand
    void (run (Doc (DocEdit "/plans/queue.md" (Just "# Updated queue") Nothing)))
    void (run (Doc (DocTag True "/plans/queue.md" ["plan"])))
    void (run (Doc (DocMove "/plans/queue.md" "gremlin:/plans/moved.md")))
    void (run (Doc (DocRemove "/plans/moved.md")))

-- Capture real command output to exercise SQL filters, not a parallel test query.
runGremlinJson :: GlobalOptions -> GremlinCommand -> IO Value
runGremlinJson options command = withScratch "json-output" $ \directory -> do
  let path = directory </> "output.json"
  code <- bracket (hDuplicate stdout) hClose $ \original ->
    withFile path WriteMode $ \output -> do
      hFlush stdout
      hDuplicateTo output stdout
      runGremlin (GremlinRequest options command) `finally`
        (hFlush stdout >> hDuplicateTo original stdout)
  assertEqual ("command succeeds " <> show command) 0 code
  bytes <- BS.readFile path
  either (ioError . userError) pure (decodeJsonStrict bytes)

jsonText :: Aeson.Key -> Value -> IO Text.Text
jsonText field (Aeson.Object values) = case KeyMap.lookup field values of
  Just (Aeson.String value) -> pure value
  _ -> ioError (userError ("missing JSON text field: " <> show field))
jsonText field _ = ioError (userError ("expected JSON object for " <> show field))

jsonRows :: Value -> IO [Value]
jsonRows value = case Aeson.fromJSON value of
  Aeson.Success rows -> pure rows
  Aeson.Error detail -> ioError (userError detail)

testTui :: IO ()
testTui = withScratch "tui" $ \directory -> do
  parsed <- parseCommand (defaultParseConfig Map.empty) gremlinCommand
    ["tui", "parser", "--status", "backlog", "--tags", "bug OR ui", "--include-archived"]
  case parsed of
    Success (GremlinRequest _ (Tui "parser" (TagFilter [] (Just _)) (Just "backlog") IncludeArchived)) [] -> pure ()
    other -> ioError (userError ("unexpected tui parse: " <> show other))
  let base = initialQuery "" (TagFilter [] Nothing) Nothing ExcludeArchived
      plain = Text.intercalate "\n" . map (Text.concat . map (\(Terminal.Span _ text) -> text)) . Terminal.terminalLines 48 . Terminal.parseMarkdown
  assertEqual "terminal defaults include backlog" (Just "open") (tuiStatus base)
  assertEqual "archive starts without an incompatible open filter" Nothing
    (tuiStatus (initialQuery "" (TagFilter [] Nothing) Nothing OnlyArchived))
  assert "terminal removes ANSI escape controls"
    (not (Text.any (`elem` ['\ESC', '\BEL', '\x009b', '\x202e']) (Terminal.safeText "\ESC]52;copied\BEL\x009b\x202e")))
  assert "terminal preserves authored newlines" ("First line\nSecond line" `Text.isInfixOf` plain "First line\nSecond line")
  assert "terminal renders code literally" ("**literal**" `Text.isInfixOf` plain "```hs\n**literal**\n```")
  assert "terminal renders links and relative paths" ("src/Main.hs:12" `Text.isInfixOf` plain "[Main](src/Main.hs:12)")
  assert "terminal preserves underscores in identifiers and file paths"
    ("src/chunk_mesh_test.hs" `Text.isInfixOf` plain "See src/chunk_mesh_test.hs for the repair.")
  assert "terminal renders task lists" ("☑" `Text.isInfixOf` plain "- [x] Done")
  let table = "| Name | Description |\n| --- | --- |\n| `a | b` | escaped \\| pipe |"
      tableLines = Terminal.terminalLines 48 (Terminal.parseMarkdown table)
  assert "terminal tables retain escaped and code pipes" ("a | b" `Text.isInfixOf` plain table && "escaped | pipe" `Text.isInfixOf` plain table)
  assert "terminal table cell layout stays bounded" (all (\line -> sum [Text.length text | Terminal.Span _ text <- line] <= 50) tableLines)
  long <- timeout 2000000 (evaluate (sum (map length (Terminal.terminalLines 40 (Terminal.parseMarkdown (Text.replicate 100000 "x"))))))
  assert "long unbroken terminal text renders in bounded time" (long /= Nothing)
  withDatabase (directory </> "queries.sqlite3") Nothing $ \database -> do
    initializeSchema database
    forM_ [("backlog", "Bug in parser", "parser path src/Main.hs", "backlog", SqlNull, SqlNull),
           ("ready", "Ready task", "body", "ready", SqlNull, SqlNull),
           ("closed", "Closed bug", "body", "done", SqlNull, SqlNull),
           ("archived", "Archived bug", "body", "done", SqlText "2026-01-01", SqlNull),
           ("removed", "Removed bug", "body", "done", SqlNull, SqlText "2026-01-01")] $
      \(identifier, title, body, status, archived, removed) -> execute database
        "INSERT INTO issues(id,title,body,status,revision,created_at,updated_at,archived_at,removed_at) VALUES(?,?,?,?,'revision','2026-01-01','2026-01-01',?,?)"
        [SqlText identifier, SqlText title, SqlText body, SqlText status, archived, removed]
    execute database "INSERT INTO issue_tags(issue_id,tag) VALUES('backlog','bug'),('ready','task')" []
    execute database "INSERT INTO issue_comments(id,issue_id,body,actor,created_at) VALUES('comment','backlog','A user comment','user','2026-01-02')" []
    open <- readTuiIssues database base
    assertEqual "TUI open includes ready and backlog, not closed" (Set.fromList ["ready", "backlog"]) (Set.fromList (map tuiId (tuiIssues open)))
    filteredQuery <- either (fail . Text.unpack) pure (setTuiTags "bug OR task" base {tuiSearch = "pars src/Main"})
    filteredResult <- readTuiIssues database filteredQuery
    assertEqual "TUI matches partial words and Boolean tags" ["backlog"] (map tuiId (tuiIssues filteredResult))
    quoted <- readTuiIssues database base {tuiSearch = "' OR 1=1 --"}
    assertEqual "TUI search operands are bound literals" [] (tuiIssues quoted)
    archived <- readTuiIssues database base {tuiStatus = Nothing, tuiArchives = OnlyArchived}
    assertEqual "TUI archived scope excludes tombstones" ["archived"] (map tuiId (tuiIssues archived))
    details <- readTuiDetail database "backlog"
    assert "TUI reader includes comments" (maybe False (any (== MdParagraph [MdText "A user comment"]) . detailBlocks) details)
    assertEqual "TUI reader hides tombstones" Nothing =<< readTuiDetail database "removed"
    assert "invalid TUI tag expressions are rejected at boundary" (isLeft (setTuiTags "bug AND" base))

testAead :: IO ()
testAead = do
  key <- generateAeadKey
  nonce <- generateAeadNonce
  ciphertext <- aeadEncrypt key nonce (AssociatedData "context") "payload"
  opened <- aeadDecrypt key nonce (AssociatedData "context") ciphertext
  assertEqual "AEAD round trip" (Just "payload") opened
  rejected <- aeadDecrypt key nonce (AssociatedData "wrong context") ciphertext
  assertEqual "AEAD associated-data rejection" Nothing rejected
  emptyCiphertext <- aeadEncrypt key nonce (AssociatedData "empty") ""
  empty <- aeadDecrypt key nonce (AssociatedData "empty") emptyCiphertext
  assertEqual "empty AEAD plaintext" (Just "") empty

testHkdf :: IO ()
testHkdf = do
  output <- hkdfSha256
    (hex "000102030405060708090a0b0c")
    (hex "f0f1f2f3f4f5f6f7f8f9")
    (BS.replicate 22 0x0b)
  assertEqual "RFC 5869 test case 1, first output block"
    (hex "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf") output

testCanonicalJson :: IO ()
testCanonicalJson = do
  let duplicate = decodeJsonStrict "{\"field\":1,\"field\":2}" :: Either String Value
  assert "duplicate object keys are rejected" (case duplicate of Left _ -> True; Right _ -> False)
  let enormous = decodeJsonStrict "{\"number\":1e9999}" :: Either String Value
  assert "numbers outside the JCS IEEE-754 range are rejected"
    (case enormous of Left _ -> True; Right _ -> False)
  source <- either (ioError . userError) pure
    (decodeJsonStrict "{\"numbers\":[333333333.33333329,1E30,4.50,2e-3,1e-27]}" :: Either String Value)
  assertEqual "JCS IEEE-754 number serialization"
    "{\"numbers\":[333333333.3333333,1e+30,4.5,0.002,1e-27]}"
    (canonicalJson source)
  firstAlias <- either (ioError . userError) pure
    (decodeJsonStrict "{\"epoch\":9007199254740992}" :: Either String Value)
  secondAlias <- either (ioError . userError) pure
    (decodeJsonStrict "{\"epoch\":9007199254740993}" :: Either String Value)
  assertEqual "JCS aliases have one application meaning" firstAlias secondAlias
  boundary <- either (ioError . userError) pure
    (decodeJsonStrict "{\"number\":1e23}" :: Either String Value)
  assertEqual "JCS uses ECMAScript shortest positive exponent"
    "{\"number\":1e+23}" (canonicalJson boundary)
  notationBoundaries <- either (ioError . userError) pure
    (decodeJsonStrict "[-0,1e20,1e21,1e-6,1e-7]" :: Either String Value)
  assertEqual "JCS follows ECMAScript fixed/scientific notation boundaries"
    "[0,100000000000000000000,1e+21,0.000001,1e-7]"
    (canonicalJson notationBoundaries)
  let unknownEnvelope = decodeSignedDocument
        "{\"format\":1,\"signed\":{},\"signature\":\"\",\"canonicalization\":\"rfc8785\",\"signature_suite\":\"ed25519-v1\",\"future\":true}"
  assert "signed envelopes reject unknown fields"
    (case unknownEnvelope of Left _ -> True; Right _ -> False)

testEmptySqlValues :: IO ()
testEmptySqlValues = withScratch "empty-sql" $ \directory ->
  withDatabase (directory </> "values.sqlite3") Nothing $ \database -> do
    execute database "CREATE TABLE values_test(text_value TEXT NOT NULL, blob_value BLOB NOT NULL)" []
    execute database "INSERT INTO values_test(text_value,blob_value) VALUES (?,?)"
      [SqlText "", SqlBlob ""]
    rows <- query database "SELECT text_value,blob_value FROM values_test" []
    assertEqual "empty SQL values" [[SqlText "", SqlBlob ""]] rows

testIdentity :: IO ()
testIdentity = withScratch "identity" $ \directory -> do
  let path = directory </> "id"
  generateIdentity path
  identity <- loadIdentity path
  signature <- signDetached (identitySecretKey identity) "signed message"
  valid <- verifyDetached (publicIdentityKey (identityPublic identity)) "signed message" signature
  assert "Ed25519 signature" valid
  curvePublic <- ed25519PublicToX25519 (publicIdentityKey (identityPublic identity))
  curveSecret <- ed25519SecretToX25519 (identitySecretKey identity)
  envelope <- sealTo curvePublic "repository secret"
  opened <- openSeal curvePublic curveSecret envelope
  assertEqual "sealed-box round trip" (Just "repository secret") opened

testMarkdown :: IO ()
testMarkdown = do
  let rendered = renderMarkdown (Text.unlines
        [ "# Project brief"
        , ""
        , "Use **care** with `<script>alert(1)</script>` and [docs](https://example.test)."
        , ""
        , "- first"
        , "- [source](src/Main.hs)"
        , ""
        , "```haskell"
        , "main = putStrLn \"hello\""
        , "```"
        ])
  assert "Markdown heading has a stable fragment"
    ("<h1 id='project-brief'>Project brief</h1>" `Text.isInfixOf` rendered)
  assert "Markdown code escapes HTML"
    ("&lt;script&gt;alert(1)&lt;/script&gt;" `Text.isInfixOf` rendered)
  assert "Markdown never emits user HTML" (not ("<script>alert(1)</script>" `Text.isInfixOf` rendered))
  assert "Markdown external link" ("href='https://example.test'" `Text.isInfixOf` rendered)
  assert "Markdown source link is inert" ("<code>src/Main.hs</code>" `Text.isInfixOf` rendered)
  assert "Markdown fenced code" ("data-language='haskell'" `Text.isInfixOf` rendered)
  let lineBreaks = renderMarkdown "first line\nsecond line\n\nthird line"
  assert "Markdown soft line breaks continue the paragraph"
    ("<p>first line\nsecond line</p><p>third line</p>" `Text.isInfixOf` lineBreaks)
  assert "Markdown trailing spaces make a hard break"
    ("<p>first<br>\nsecond</p>" == renderMarkdown "first  \nsecond")
  assert "Markdown trailing backslash makes a hard break"
    ("<p>first<br>\nsecond</p>" == renderMarkdown "first\\\nsecond")
  assert "Markdown escaped backslash before a newline stays a soft break"
    ("<p>first\\\nsecond</p>" == renderMarkdown "first\\\\\nsecond")
  assert "Markdown paragraph end has no hard break"
    ("<p>end\\</p><p>next</p>" == renderMarkdown "end\\\n\nnext")
  let localLinks = renderMarkdown
        "[readme](README.md) [section](docs/guide.md#install) [here](#project-brief)"
  assert "Markdown repository links use the safe file route"
    ("href='/file?path=README.md'" `Text.isInfixOf` localLinks)
  assert "Markdown repository links retain fragments"
    ("href='/file?path=docs%2Fguide.md#install'" `Text.isInfixOf` localLinks)
  assert "Markdown same-document fragments remain links"
    ("href='#project-brief'" `Text.isInfixOf` localLinks)
  let parenthesized = renderMarkdown
        "[one](HTTPS://example.test/a_(b)) and [two](https://example.test/c)"
  assert "Markdown schemes are case-insensitive"
    ("href='HTTPS://example.test/a_(b)'" `Text.isInfixOf` parenthesized)
  assert "Markdown balanced link targets do not leak a closing parenthesis"
    (not ("</a>)" `Text.isInfixOf` parenthesized))
  let list = renderMarkdown "- first\n  continuation\n  - nested\n- second"
  assert "Markdown list continuations remain in their item"
    ("first\ncontinuation" `Text.isInfixOf` list)
  assert "Markdown nested lists remain nested"
    ("<ul><li><p>first\ncontinuation</p><ul><li>nested</li></ul></li><li>second</li></ul>" == list)
  assert "Markdown ordered lists preserve their start"
    ("<ol start='3'><li>third</li><li>fourth</li></ol>" ==
      renderMarkdown "3. third\n4. fourth")
  assert "Markdown nested inline constructs render recursively"
    ("<p><strong>bold and <code>code</code></strong></p>" ==
      renderMarkdown "**bold and `code`**")
  assert "Markdown inline formatting may span soft line breaks"
    ("<p><strong>bold\ncontinuation</strong></p>" ==
      renderMarkdown "**bold\ncontinuation**")
  assert "Markdown escapes suppress formatting"
    ("<p>*literal*</p>" == renderMarkdown "\\*literal*")
  assert "Markdown fence length controls its closing fence"
    ("<pre><code data-language='haskell'>``` inside</code></pre>" ==
      renderMarkdown "````haskell\n``` inside\n````")
  assert "Markdown supports setext headings"
    ("<h2 id='project-notes'>Project notes</h2>" == renderMarkdown "Project notes\n---")
  let table = renderMarkdown (Text.unlines
        [ "| Construct | State | Notes |"
        , "| :--- | :---: | ---: |"
        , "| `a | b` | **ready** | escaped \\| pipe |"
        , "| short | pending |"
        ])
  assert "Markdown renders pipe tables structurally"
    ("<div class='table-scroll'><table><thead><tr>" `Text.isPrefixOf` table &&
      "<tbody><tr>" `Text.isInfixOf` table && "</tbody></table></div>" `Text.isSuffixOf` table)
  assert "Markdown table alignment is retained"
    ("<th class='align-left'>Construct</th>" `Text.isInfixOf` table &&
      "<th class='align-center'>State</th>" `Text.isInfixOf` table &&
      "<th class='align-right'>Notes</th>" `Text.isInfixOf` table)
  assert "Markdown table pipes in code and escapes stay in their cells"
    ("<td class='align-left'><code>a | b</code></td>" `Text.isInfixOf` table &&
      "<td class='align-right'>escaped | pipe</td>" `Text.isInfixOf` table)
  assert "Markdown pads short table rows"
    ("<td class='align-right'></td>" `Text.isInfixOf` table)
  let embeddedImage = renderMarkdown "![diagram](data:image/png;base64,AAAA)"
  assert "Markdown renders supported embedded images without exposing their payload as text"
    ("<p><img src='data:image/png;base64,AAAA' alt='diagram' loading='lazy' decoding='async'></p>" ==
      embeddedImage)
  let hostile = Text.replicate (2 * 1024 * 1024) "["
      hostileRendered = renderMarkdown hostile
  assertEqual "Markdown unmatched delimiters render without data loss"
    (Text.length hostile + Text.length ("<p></p>" :: Text.Text)) (Text.length hostileRendered)
  assert "Markdown autolinks still render with surrounding angle text"
    ("&lt;&lt;<a href='HTTPS://example.test'" `Text.isInfixOf`
      renderMarkdown "<<<HTTPS://example.test> end < tail")
  assertEqual "Markdown non-URL angles remain literal"
    "<p>&lt;tag&gt; and &lt;word&gt;</p>" (renderMarkdown "<tag> and <word>")
  let angles = Text.replicate 64000 "<"
      fragments = Text.replicate 8000 "<http://"
      badAngles = renderMarkdown angles
      badFragments = renderMarkdown fragments
  fastAngles <- timeout 2000000 (evaluate (Text.length badAngles))
  fastFragments <- timeout 2000000 (evaluate (Text.length badFragments))
  assertEqual "Markdown unmatched angles have bounded rendering time"
    (Just (4 * Text.length angles + 7)) fastAngles
  assertEqual "Markdown malformed autolinks do not repeatedly scan the suffix"
    (Just (Text.length fragments + 3 * 8000 + 7)) fastFragments

testRepository :: IO ()
testRepository = withScratch "repository" $ \directory -> do
  callProcess "git" ["-C", directory, "init", "-q"]
  let firstKey = directory </> "first"
      secondKey = directory </> "second"
  generateIdentity firstKey
  generateIdentity secondKey
  first <- loadIdentity firstKey
  second <- loadIdentity secondKey
  repo0 <- discoverRepository (Just directory)
  ensureRuntimeLayout repo0
  replica <- newEntityId
  wrepo <- ensureReplica repo0 replica
  let repo = writableRepository wrepo
  context0 <- initializeTrust wrepo first Private False
  issueId <- newEntityId
  _ <- appendPayload wrepo first context0 (object
    [ "operation" .= ("issue.add" :: Text.Text)
    , "id" .= issueId
    , "title" .= ("Test issue" :: Text.Text)
    , "body" .= ("Secret search canary: purple-marmot" :: Text.Text)
    , "tags" .= (["test"] :: [Text.Text])
    , "anchors" .= ([] :: [Text.Text])
    , "created_at" .= ("2026-01-01T00:00:00Z" :: Text.Text)
    ])
  assertProjection repo context0 issueId
  eventObjects <- readEvents repo DataEvents
  assert "private event object excludes plaintext canary"
    (all (not . BS.isInfixOf "purple-marmot" . snd) eventObjects)
  databaseBytes <- BS.readFile (repositoryRuntimeDir repo </> "test-0.sqlite3")
  assert "private SQLCipher file excludes plaintext canary"
    (not ("purple-marmot" `BS.isInfixOf` databaseBytes))
  context1 <- trustIdentity wrepo first context0 (identityPublic second) Nothing
  loadedBySecond <- loadTrust repo second
  assertEqual "new member sees current trust head"
    (trustStateId (trustContextState context1))
    (trustStateId (trustContextState loadedBySecond))
  assertProjection repo loadedBySecond issueId
  rotated <- rotateTrust wrepo first context1
  loadedAfterRotate <- loadTrust repo second
  assertEqual "rotation advances epoch" 1 (trustStateEpoch (trustContextState rotated))
  assertEqual "member decrypts rotated bundle" (trustContextEpochIds rotated)
    (trustContextEpochIds loadedAfterRotate)
  _ <- revokeIdentity wrepo first rotated (publicIdentityFingerprint (identityPublic second))
  final <- loadTrust repo first
  assertProjection repo final issueId
  lateId <- newEntityId
  _ <- appendPayload wrepo second loadedAfterRotate (object
    [ "operation" .= ("issue.add" :: Text.Text)
    , "id" .= lateId
    , "title" .= ("Late revoked write" :: Text.Text)
    , "body" .= ("must be rejected" :: Text.Text)
    , "tags" .= ([] :: [Text.Text])
    , "anchors" .= ([] :: [Text.Text])
    , "created_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  assertThrows "post-revocation event" (assertProjection repo final issueId)
  exclude <- readFile (repositoryCommonGitDir repo </> "info" </> "exclude")
  assert "runtime directory is locally excluded" (".gremlin/" `elem` lines exclude)

testProtocolEvolution :: IO ()
testProtocolEvolution = do
  withScratch "protocol-writer" $ \directory -> do
    (repo, identity, context) <- initializedRepository directory "identity"
    let future = simulateProtocolUpgradeForTest 2 [] context
    before <- listRefTips repo "refs/gremlin/data/"
    assertThrows "newer writer floor" (appendTestPayload repo identity future
      (issueAdd "blocked" "Blocked old writer" ""))
    assertEqual "writer fence does not move refs" before =<< listRefTips repo "refs/gremlin/data/"
    staleEvent <- appendTestPayload repo identity context (issueAdd "stale" "Stale writer" "")
    let activated = simulateProtocolUpgradeForTest 2 [] context
        observed = simulateProtocolUpgradeForTest 2 [staleEvent] context
    key <- deriveDatabaseKey context
    withDatabase (directory </> "activation.sqlite3") (Just key) $ \database -> do
      initializeSchema database
      assertThrows "stale writer outside activation frontier"
        (rebuildProjection repo activated database)
      _ <- rebuildProjection repo observed database
      rows <- query database "SELECT id FROM issues WHERE id='stale'" []
      assertEqual "observed pre-activation event remains valid" [[SqlText "stale"]] rows
  withScratch "protocol-operation" $ \directory -> do
    (repo, identity, context) <- initializedRepository directory "identity"
    _ <- appendTestPayload repo identity context (object
      [ "operation" .= ("issue.add" :: Text.Text)
      , "id" .= ("future-field" :: Text.Text)
      , "title" .= ("Unknown semantics" :: Text.Text)
      , "body" .= ("" :: Text.Text)
      , "tags" .= ([] :: [Text.Text])
      , "anchors" .= ([] :: [Text.Text])
      , "created_at" .= ("2026-01-01T00:00:00Z" :: Text.Text)
      , "future_meaning" .= True
      ])
    key <- deriveDatabaseKey context
    withDatabase (directory </> "strict.sqlite3") (Just key) $ \database -> do
      initializeSchema database
      assertThrows "unknown operation field" (rebuildProjection repo context database)
  withScratch "projection-schema" $ \directory -> do
    (repo, identity, context) <- initializedRepository directory "identity"
    _ <- appendTestPayload repo identity context (issueAdd "cache" "Cache schema" "")
    key <- deriveDatabaseKey context
    withDatabase (directory </> "projection.sqlite3") (Just key) $ \database -> do
      initializeSchema database
      _ <- rebuildProjection repo context database
      execute database "UPDATE metadata SET value='future-projection' WHERE key='projection_schema'" []
      assertThrows "projection schema mismatch" (ensureProjection repo context database)
  withScratch "required-revision" $ \directory -> do
    (repo, identity, context) <- initializedRepository directory "identity"
    _ <- appendTestPayload repo identity context (issueAdd "revisioned" "Revisioned" "")
    _ <- appendTestPayload repo identity context (object
      [ "operation" .= ("issue.edit" :: Text.Text)
      , "id" .= ("revisioned" :: Text.Text)
      , "title" .= ("Missing revision" :: Text.Text)
      , "updated_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
      ])
    key <- deriveDatabaseKey context
    withDatabase (directory </> "required-revision.sqlite3") (Just key) $ \database -> do
      initializeSchema database
      assertThrows "state changes require base_revision"
        (rebuildProjection repo context database)

testIncrementalProjection :: IO ()
testIncrementalProjection = withScratch "incremental-projection" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  _ <- appendTestPayload repo identity context (issueAdd "first" "First" "")
  key <- deriveDatabaseKey context
  withDatabase (directory </> "incremental.sqlite3") (Just key) $ \database -> do
    initializeSchema database
    assertEqual "initial projection size" 1 =<< rebuildProjection repo context database
    execute database "INSERT INTO metadata(key,value) VALUES ('incremental_probe','retained')" []
    _ <- appendTestPayload repo identity context (issueAdd "second" "Second" "")
    assertEqual "incremental projection size" 2 =<< ensureProjection repo context database
    assertEqual "incremental projection retains unrelated cache metadata"
      [[SqlText "retained"]] =<<
        query database "SELECT value FROM metadata WHERE key='incremental_probe'" []
    assertEqual "incremental projection applies only the appended event"
      [[SqlText "first"], [SqlText "second"]] =<<
        query database "SELECT id FROM issues ORDER BY id" []
    tips <- listRefTips repo "refs/gremlin/data/"
    case tips of
      [(refName, objectId)] -> do
        _ <- gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack objectId]
        assertEqual "rewritten history rebuild size" 0 =<< ensureProjection repo context database
        assertEqual "rewritten history takes full rebuild path" [] =<<
          query database "SELECT value FROM metadata WHERE key='incremental_probe'" []
      other -> ioError (userError ("unexpected data refs: " <> show other))

testSelfRevocation :: IO ()
testSelfRevocation = withScratch "self-revocation" $ \directory -> do
  (repo, first, context0) <- initializedRepository directory "first"
  let secondKey = directory </> "second"
  generateIdentity secondKey
  second <- loadIdentity secondKey
  wrepo <- requireWritableRepository repo
  context1 <- trustIdentity wrepo first context0 (identityPublic second) Nothing
  updated <- revokeIdentity wrepo first context1
    (publicIdentityFingerprint (identityPublic first))
  loaded <- loadTrust repo second
  assertEqual "remaining member loads self-revocation"
    (trustStateId (trustContextState updated))
    (trustStateId (trustContextState loaded))
  assertThrows "revoked signer cannot unwrap the new epoch" (loadTrust repo first)

testMissingFrontier :: IO ()
testMissingFrontier = withScratch "missing-frontier" $ \directory -> do
  (repo, identity, context0) <- initializedRepository directory "identity"
  wrepo <- requireWritableRepository repo
  _ <- appendPayload wrepo identity context0 (issueAdd "frontier-issue" "Frontier" "")
  context1 <- rotateTrust wrepo identity context0
  dataRefs <- listRefTips repo "refs/gremlin/data/"
  mapM_ (\(refName, objectId) ->
    gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack objectId] >> pure ()) dataRefs
  key <- deriveDatabaseKey context1
  withDatabase (directory </> "missing.sqlite3") (Just key) $ \database -> do
    initializeSchema database
    assertThrows "missing signed data frontier" (rebuildProjection repo context1 database)

testProjectionRegressions :: IO ()
testProjectionRegressions = withScratch "projection-regressions" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  _ <- appendTestPayload repo identity context (issueAdd "empty-issue" "Empty body" "")
  documentRevision <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.add" :: Text.Text)
    , "id" .= ("doc-one" :: Text.Text)
    , "path" .= ("notes/test.md" :: Text.Text)
    , "title" .= (Nothing :: Maybe Text.Text)
    , "content" .= ("Document" :: Text.Text)
    , "tags" .= (["review"] :: [Text.Text])
    , "updated_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.add" :: Text.Text)
    , "id" .= ("doc-duplicate" :: Text.Text)
    , "path" .= ("notes/test.md" :: Text.Text)
    , "title" .= (Nothing :: Maybe Text.Text)
    , "content" .= ("Duplicate" :: Text.Text)
    , "tags" .= ([] :: [Text.Text])
    , "updated_at" .= ("2026-01-01T00:00:02Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.remove" :: Text.Text)
    , "id" .= ("doc-one" :: Text.Text)
    , "base_revision" .= documentRevision
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.tag" :: Text.Text)
    , "id" .= ("doc-one" :: Text.Text)
    , "add" .= True
    , "tags" .= (["stale"] :: [Text.Text])
    , "base_revision" .= documentRevision
    , "updated_at" .= ("2026-01-01T00:00:04Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.link" :: Text.Text)
    , "id" .= ("doc-one" :: Text.Text)
    , "add" .= True
    , "kind" .= ("references" :: Text.Text)
    , "target" .= ("README.md" :: Text.Text)
    , "base_revision" .= documentRevision
    , "updated_at" .= ("2026-01-01T00:00:05Z" :: Text.Text)
    ])
  withProjection directory repo context "lifecycle" $ \database -> do
    rows <- query database "SELECT body FROM issues WHERE id='empty-issue'" []
    assertEqual "empty issue body" [[SqlText ""]] rows
    documents <- query database "SELECT id FROM documents" []
    tags <- query database "SELECT document_id FROM document_tags" []
    references <- query database "SELECT source_id FROM references_index WHERE source_type='doc'" []
    conflicts <- query database "SELECT entity_id,operation FROM conflicts ORDER BY operation" []
    assertEqual "tagged document removal" [] documents
    assertEqual "tagged document children removed" [] tags
    assertEqual "removed document has no dangling references" [] references
    assertEqual "duplicate and stale document mutations become explicit conflicts"
      [ [SqlText "doc-duplicate", SqlText "doc.add"]
      , [SqlText "doc-one", SqlText "doc.link"]
      , [SqlText "doc-one", SqlText "doc.tag"]
      ] conflicts
    _ <- rebuildProjection repo context database
    pure ()

testSiblingConflict :: IO ()
testSiblingConflict = withScratch "sibling-conflict" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  baseRevision <- appendTestPayload repo identity context (issueAdd "shared" "Original" "body")
  let repoA = testWritableReplica repo "replica-a"
      repoB = testWritableReplica repo "replica-b"
      edit title = object
        [ "operation" .= ("issue.edit" :: Text.Text)
        , "id" .= ("shared" :: Text.Text)
        , "title" .= (title :: Text.Text)
        , "base_revision" .= baseRevision
        , "updated_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
        ]
  _ <- appendPayload repoA identity context (edit "Edit A")
  [(refA, oidA)] <- filter ((== "refs/gremlin/data/replica-a") . fst) <$>
    listRefTips repo "refs/gremlin/data/replica-a"
  _ <- gitText repo ["update-ref", "-d", Text.unpack refA, Text.unpack oidA]
  _ <- appendPayload repoB identity context (edit "Edit B")
  _ <- gitText repo ["update-ref", Text.unpack refA, Text.unpack oidA]
  withProjection directory repo context "conflict" $ \database -> do
    conflicts <- query database
      "SELECT entity_id,operation,expected_revision FROM conflicts" []
    assertEqual "one sibling edit conflict"
      [[SqlText "shared", SqlText "issue.edit", SqlText baseRevision]] conflicts
    titles <- query database "SELECT title FROM issues WHERE id='shared'" []
    assert "one sibling edit remains visible"
      (titles == [[SqlText "Edit A"]] || titles == [[SqlText "Edit B"]])

testDocumentRemovalConcurrency :: IO ()
testDocumentRemovalConcurrency = withScratch "document-remove-conflict" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  baseRevision <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.add" :: Text.Text)
    , "id" .= ("shared-doc" :: Text.Text)
    , "path" .= ("notes/shared.md" :: Text.Text)
    , "content" .= ("shared" :: Text.Text)
    , "updated_at" .= ("2026-01-01T00:00:00Z" :: Text.Text)
    ])
  let repoA = testWritableReplica repo "replica-a"
      repoB = testWritableReplica repo "replica-b"
  _ <- appendPayload repoA identity context (object
    [ "operation" .= ("doc.tag" :: Text.Text)
    , "id" .= ("shared-doc" :: Text.Text)
    , "add" .= True
    , "tags" .= (["concurrent"] :: [Text.Text])
    , "base_revision" .= baseRevision
    , "updated_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  [(refA, oidA)] <- listRefTips repo "refs/gremlin/data/replica-a"
  void (gitText repo ["update-ref", "-d", Text.unpack refA, Text.unpack oidA])
  _ <- appendPayload repoB identity context (object
    [ "operation" .= ("doc.remove" :: Text.Text)
    , "id" .= ("shared-doc" :: Text.Text)
    , "base_revision" .= baseRevision
    , "updated_at" .= ("2026-01-01T00:00:02Z" :: Text.Text)
    ])
  void (gitText repo ["update-ref", Text.unpack refA, Text.unpack oidA])
  withProjection directory repo context "document-remove" $ \database -> do
    assertEqual "concurrent remove tombstones document" [] =<<
      query database "SELECT id FROM documents WHERE id='shared-doc'" []
    assertEqual "concurrent tag has no surviving child row" [] =<<
      query database "SELECT tag FROM document_tags WHERE document_id='shared-doc'" []
    assertEqual "concurrent additive is explicitly conflicted"
      [[SqlText "doc.tag", SqlText "concurrent document removal supersedes this mutation"]] =<<
      query database "SELECT operation,detail FROM conflicts WHERE entity_id='shared-doc'" []

testDependencies :: IO ()
testDependencies = withScratch "dependencies" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  revisionA <- appendTestPayload repo identity context (issueAdd "issue-a" "A" "")
  revisionB <- appendTestPayload repo identity context (issueAdd "issue-b" "B" "")
  _ <- appendTestPayload repo identity context (issueEdit "issue-a" revisionA "ready")
  _ <- appendTestPayload repo identity context (issueEdit "issue-b" revisionB "ready")
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.link" :: Text.Text)
    , "id" .= ("issue-a" :: Text.Text)
    , "add" .= True
    , "kind" .= ("blocks" :: Text.Text)
    , "target" .= ("issue-b" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.link" :: Text.Text)
    , "id" .= ("issue-a" :: Text.Text)
    , "add" .= True
    , "kind" .= ("depends-on" :: Text.Text)
    , "target" .= ("issue-b" :: Text.Text)
    ])
  withProjection directory repo context "dependencies" $ \database -> do
    relations <- query database
      "SELECT source_id,kind,target_id FROM issue_relations ORDER BY source_id" []
    assertEqual "blocks normalizes to inverse depends-on"
      [[SqlText "issue-b", SqlText "depends-on", SqlText "issue-a"]] relations
    ready <- query database
      "SELECT id FROM issues i WHERE status='ready' AND NOT EXISTS (SELECT 1 FROM issue_relations r LEFT JOIN issues blocker ON blocker.id=r.target_id WHERE r.source_id=i.id AND r.kind='depends-on' AND (blocker.id IS NULL OR blocker.removed_at IS NOT NULL OR blocker.status<>'done')) ORDER BY id" []
    assertEqual "blocked target is absent from ready work" [[SqlText "issue-a"]] ready
    conflicts <- query database "SELECT operation,detail FROM conflicts" []
    assertEqual "reciprocal dependency becomes a conflict"
      [[SqlText "issue.link", SqlText "dependency relation would create a cycle"]] conflicts

testWebUserActions :: IO ()
testWebUserActions = withScratch "web-user-actions" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  revision <- appendTestPayload repo identity context (issueAdd "web-issue" "Review me" "body")
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.comment" :: Text.Text)
    , "id" .= ("web-issue" :: Text.Text)
    , "comment_id" .= ("web-comment" :: Text.Text)
    , "body" .= ("A user comment" :: Text.Text)
    , "origin" .= ("user" :: Text.Text)
    , "created_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.comment" :: Text.Text)
    , "id" .= ("web-issue" :: Text.Text)
    , "comment_id" .= ("web-comment" :: Text.Text)
    , "body" .= ("A user comment" :: Text.Text)
    , "origin" .= ("user" :: Text.Text)
    , "created_at" .= ("2026-01-01T00:00:02Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.comment" :: Text.Text)
    , "id" .= ("web-issue" :: Text.Text)
    , "comment_id" .= ("agent-comment" :: Text.Text)
    , "body" .= ("An attributed agent comment" :: Text.Text)
    , "agent_id" .= ("review-agent" :: Text.Text)
    , "created_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  rejectionRevision <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.reject" :: Text.Text)
    , "id" .= ("web-issue" :: Text.Text)
    , "comment_id" .= ("web-rejection" :: Text.Text)
    , "body" .= ("Not a direction we should pursue" :: Text.Text)
    , "origin" .= ("user" :: Text.Text)
    , "base_revision" .= revision
    , "updated_at" .= ("2026-01-01T00:00:02Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.reject" :: Text.Text)
    , "id" .= ("web-issue" :: Text.Text)
    , "comment_id" .= ("web-rejection" :: Text.Text)
    , "body" .= ("Not a direction we should pursue" :: Text.Text)
    , "origin" .= ("user" :: Text.Text)
    , "base_revision" .= revision
    , "updated_at" .= ("2026-01-01T00:00:03Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.reject" :: Text.Text)
    , "id" .= ("web-issue" :: Text.Text)
    , "comment_id" .= ("duplicate-rejection" :: Text.Text)
    , "body" .= ("Reject it twice" :: Text.Text)
    , "origin" .= ("user" :: Text.Text)
    , "base_revision" .= rejectionRevision
    , "updated_at" .= ("2026-01-01T00:00:04Z" :: Text.Text)
    ])
  withProjection directory repo context "web-actions" $ \database -> do
    issue <- query database "SELECT status FROM issues WHERE id='web-issue'" []
    comments <- query database
      "SELECT body,actor,agent_id FROM issue_comments WHERE issue_id='web-issue' ORDER BY created_at,id" []
    conflicts <- query database "SELECT detail FROM conflicts WHERE operation='issue.reject'" []
    assertEqual "user rejection cancels issue" [[SqlText "cancelled"]] issue
    assertEqual "web actions carry user provenance"
      [ [SqlText "An attributed agent comment", SqlText (publicIdentityFingerprint (identityPublic identity)), SqlText "review-agent"]
      , [SqlText "A user comment", SqlText "user", SqlNull]
      , [SqlText "Not a direction we should pursue", SqlText "user", SqlNull]
      ] comments
    assertEqual "terminal issue rejection is explicit conflict"
      [[SqlText "terminal issue cannot be rejected"]] conflicts

testClaims :: IO ()
testClaims = withScratch "claims" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  let view = trustVerificationView context
  assertThrows "empty claim agent" (claimIssue repo view identity "" "issue" 60)
  first <- claimIssue repo view identity "agent-one" "issue" 60
  second <- claimIssue repo view identity "agent-one" "issue" 60
  assertEqual "claim renewal increments counter" (liveLeaseCounter first + 1) (liveLeaseCounter second)
  leases <- activeLeases repo view
  assertEqual "one active renewed claim" [liveLeaseId second] (map liveLeaseId leases)
  [(firstRef, firstOid)] <- listRefTips repo "refs/gremlin/leases/"
  void (gitText repo ["update-ref", "-d", Text.unpack firstRef, Text.unpack firstOid])
  _ <- claimIssue repo view identity "agent-two" "issue" 60
  void (gitText repo ["update-ref", Text.unpack firstRef, Text.unpack firstOid])
  contested <- activeLeases repo view
  assertEqual "one deterministic contested winner" 1
    (length (filter ((== ClaimContestedWinner) . claimState contested) contested))
  _ <- claimIssue repo view identity "agent-one" "issue" 60
  assertThrows "contested loser cannot renew"
    (claimIssue repo view identity "agent-two" "issue" 60)
  _ <- releaseIssue repo view identity "agent-one" "issue"
  _ <- releaseIssue repo view identity "agent-two" "issue"
  assertEqual "release clears active claim" [] =<< activeLeases repo view

testLeaseCache :: IO ()
testLeaseCache = withScratch "lease-cache" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  let view = trustVerificationView context
  cache <- newLeaseCache
  first <- claimIssue repo view identity "cached-agent" "cached-issue" 60
  assertEqual "cold lease cache" [liveLeaseId first] . map liveLeaseId =<< activeLeasesCached cache repo view
  uncached <- activeLeases repo view
  assertEqual "warm lease cache agrees" uncached =<< activeLeasesCached cache repo view
  renewed <- claimIssue repo view identity "cached-agent" "cached-issue" 60
  assertEqual "changed lease object invalidates cache" [liveLeaseId renewed] . map liveLeaseId =<< activeLeasesCached cache repo view
  [(refName, oid)] <- listRefTips repo "refs/gremlin/leases/"
  _ <- writeRefDocument repo refName "malformed lease"
  assertThrows "cached lease changes are validated" (activeLeasesCached cache repo view)
  void (gitText repo ["update-ref", Text.unpack refName, Text.unpack oid])
  assertEqual "failed validation does not poison cache" [liveLeaseId renewed] . map liveLeaseId =<< activeLeasesCached cache repo view
  void (gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack oid])
  assertEqual "removed ref is not cached as active" [] =<< activeLeasesCached cache repo view
  void (gitText repo ["update-ref", Text.unpack refName, Text.unpack oid])
  _ <- releaseIssue repo view identity "cached-agent" "cached-issue"
  assertEqual "release is reflected immediately" [] =<< activeLeasesCached cache repo view
  -- Wire timestamps have second precision; leave time for the Git write and
  -- initial cache read even when other integration tests load the machine.
  short <- claimIssue repo view identity "expiry-agent" "expiry-issue" 3
  assert "short claim initially active" . any ((== liveLeaseId short) . liveLeaseId) =<< activeLeasesCached cache repo view
  threadDelay 3100000
  assertEqual "unchanged cached claim expires" [] =<< activeLeasesCached cache repo view
  let otherPath = directory </> "other"
  generateIdentity otherPath
  other <- loadIdentity otherPath
  wrepo <- requireWritableRepository repo
  trusted <- trustIdentity wrepo identity context (identityPublic other) Nothing
  let trustedView = trustVerificationView trusted
  _ <- claimIssue repo trustedView other "other-agent" "other-issue" 60
  assertEqual "trust extension refreshes cache" 1 . length =<< activeLeasesCached cache repo trustedView
  revoked <- revokeIdentity wrepo identity trusted (publicIdentityFingerprint (identityPublic other))
  assertEqual "revoked member is no longer active" [] =<< activeLeasesCached cache repo (trustVerificationView revoked)

testRepositoryWatch :: IO ()
testRepositoryWatch = withScratch "repository-watch" $ \directory -> do
  let root = directory </> "checkout"
      common = directory </> "common-git"
      gitDir = common </> "worktrees" </> "checkout"
  createDirectory root
  createDirectory common
  createDirectoryIfMissing True gitDir
  let repo = Repository root gitDir common (root </> ".gremlin") Nothing
      markdown = root </> "README.md"
  writeFile markdown "initial"
  watch <- newRepositoryWatch
  fetchCount <- newIORef (0 :: Int)
  let fetch = modifyIORef' fetchCount (+ 1) >> pure ["README.md"]
  _ <- cachedMarkdownInventory watch fetch
  _ <- cachedMarkdownInventory watch fetch
  assertEqual "unchanged inventory is reused" 1 =<< readIORef fetchCount
  FS.withManager $ \manager -> bracket (startRepositoryWatch manager repo watch) id $ \_ -> do
    generation <- watchGeneration watch
    writeFile markdown "changed"
    waitForGeneration "Markdown edit notification" watch generation
    _ <- cachedMarkdownInventory watch fetch
    assert "generic file notifications invalidate the inventory" . (> 1) =<< readIORef fetchCount
    let nested = root </> "notes"
    createDirectory nested
    writeFile (nested </> "new.md") "new document"
    _ <- waitUntil "new Markdown inventory invalidation" $ do
      _ <- cachedMarkdownInventory watch fetch
      (> 1) <$> readIORef fetchCount
    -- The common Git directory may live outside a worktree checkout.
    createDirectoryIfMissing True (common </> "refs" </> "gremlin" </> "data")
    beforeGit <- watchGeneration watch
    writeFile (common </> "refs" </> "gremlin" </> "data" </> "replica") "new tip"
    waitForGeneration "external common Git ref notification" watch beforeGit
    beforeIndex <- watchGeneration watch
    writeFile (gitDir </> "index") "new worktree index"
    waitForGeneration "linked worktree index notification" watch beforeIndex
    beforeRemoval <- watchGeneration watch
    removeFile (nested </> "new.md")
    waitForGeneration "Markdown removal notification" watch beforeRemoval
  clearMarkdownInventory watch
  _ <- cachedMarkdownInventory watch fetch
  finalCount <- readIORef fetchCount
  assert "reconciliation can refresh the inventory" (finalCount >= 3)
 where
  waitForGeneration label watch before = void (waitUntil label ((> before) <$> watchGeneration watch))
  waitUntil label condition = do
    result <- timeout 5000000 loop
    assert (label <> " arrived") (result == Just ())
   where
    loop = do
      ready <- condition
      if ready then pure () else threadDelay 50000 >> loop

testCacheCompatibility :: IO ()
testCacheCompatibility = withScratch "cache-compatibility" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    let options = GlobalOptions (Just directory) Nothing Nothing (Just Json) 2 False
    assertEqual "private cache fixture initialization" 0 =<< runGremlin (GremlinRequest options (Init False False))
    assertEqual "cache fixture issue" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Existing cache issue") (Just "Original body") Nothing [] Nothing False Nothing)))
    repo <- discoverRepository (Just directory)
    identity <- loadIdentity (directory </> "home" </> ".gremlin" </> "keys" </> "id_default")
    context <- loadTrust repo identity
    key <- deriveDatabaseKey context
    let path = repositoryRuntimeDir repo </> "db.sqlite3"
    withDatabase path (Just key) $ \database -> execute database
      "INSERT INTO metadata(key,value) VALUES ('compatibility_probe','keep')" []
    assertEqual "existing encrypted cache opens unchanged" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueList Nothing (TagFilter [] Nothing) ExcludeArchived Nothing SortUpdated)))
    result <- runGremlin (GremlinRequest options (Issue (IssueShow "not-an-issue")))
    assert "invalid action returns a failure" (result /= 0)
    withDatabase path (Just key) $ \database -> do
      assertEqual "action errors do not rebuild or retry the cache" [[SqlText "keep"]] =<< query database
        "SELECT value FROM metadata WHERE key='compatibility_probe'" []
    writeFile path "interrupted cache"
    assertEqual "corrupt disposable cache is recovered atomically" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueList Nothing (TagFilter [] Nothing) ExcludeArchived Nothing SortUpdated)))
    withDatabase path (Just key) $ \database -> do
      assertEqual "cache repair preserves existing issue data" [[SqlText "Existing cache issue"]] =<< query database
        "SELECT title FROM issues" []
    assertThrows "wrong key still fails authentication" (withDatabase path (Just (BS.replicate 32 0)) (const (pure ())))

testDoctorRepair :: IO ()
testDoctorRepair = withScratch "doctor-repair" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let repository = directory </> "repo"
        home = directory </> "home"
        options = GlobalOptions (Just repository) Nothing Nothing (Just Json) 2 False
    createDirectory repository
    callProcess "git" ["-C", repository, "init", "-q"]
    assertEqual "repair fixture initialization" 0 =<<
      runGremlin (GremlinRequest options (Init True False))
    assertEqual "initialization is idempotent" 0 =<<
      runGremlin (GremlinRequest options (Init True False))
    repo <- discoverRepository (Just repository)
    context <- loadTrust repo =<< loadIdentity (home </> ".gremlin" </> "keys" </> "id_default")
    let repositoryState = home </> ".gremlin" </> "repos" </>
          Text.unpack (trustStateRepository (trustContextState context))
        clones = repositoryState </> "clones"
        replicaFile = repositoryCommonGitDir repo </> "gremlin" </> "replica-id"
        staleCache = repositoryRuntimeDir repo </> "db.sqlite3.rebuild-stale"
        daemonFile = home </> ".gremlin" </> "serve" </> "daemon.json"
        pendingGovernance = repositoryState </> "governance-head.pending"
    cloneEntries <- listDirectory clones
    case cloneEntries of
      [cloneEntry] -> writeFile (clones </> cloneEntry </> "anchor.json") "torn"
      _ -> ioError (userError "expected one clone checkpoint")
    writeFile replicaFile "torn/ref\n"
    writeFile staleCache "partial cache"
    LBS.writeFile pendingGovernance (Aeson.encode (object
      [ "format" .= (1 :: Int)
      , "base" .= trustStateId (trustContextState context)
      , "clone" .= repositoryCommonGitDir repo
      ]))
    createDirectoryIfMissing True (takeDirectory daemonFile)
    writeFile daemonFile "{torn"
    assertEqual "doctor repair succeeds" 0 =<<
      runGremlin (GremlinRequest options (Doctor False True))
    assertEqual "status succeeds after repair" 0 =<<
      runGremlin (GremlinRequest options Status)
    repaired <- discoverRepository (Just repository)
    assert "doctor repairs unsafe replica IDs"
      (maybe False validReplicaId (repositoryReplicaId repaired))
    assert "doctor removes abandoned cache generations" =<< fmap not (doesFileExist staleCache)
    assert "doctor quarantines malformed daemon state" =<< fmap not (doesFileExist daemonFile)

testCloneGovernance :: IO ()
testCloneGovernance = withScratch "clone-governance" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let cloneA = directory </> "clone-a"
        cloneB = directory </> "clone-b"
        options root = GlobalOptions (Just root) Nothing Nothing (Just Json) 2 False
    createDirectory cloneA
    createDirectory cloneB
    callProcess "git" ["-C", cloneA, "init", "-q"]
    callProcess "git" ["-C", cloneB, "init", "-q"]
    assertEqual "first clone initialization" 0 =<<
      runGremlin (GremlinRequest (options cloneA) (Init True False))
    callProcess "git" ["-C", cloneB, "fetch", "-q", cloneA,
      "+refs/gremlin/*:refs/gremlin/*"]
    assertEqual "second clone local initialization" 0 =<<
      runGremlin (GremlinRequest (options cloneB) (Init True False))
    assertEqual "first clone data mutation" 0 =<< runGremlin
      (GremlinRequest (options cloneA) (Issue (IssueAdd (Just "From A") (Just "body") Nothing [] Nothing False Nothing)))
    assertEqual "second clone has an independent rollback anchor" 0 =<< runGremlin
      (GremlinRequest (options cloneB) (Issue (IssueAdd (Just "From B") (Just "body") Nothing [] Nothing False Nothing)))
    assertEqual "first clone trust rotation" 0 =<<
      runGremlin (GremlinRequest (options cloneA) (Admin AdminRotate))
    repoB <- discoverRepository (Just cloneB)
    before <- listRefTips repoB "refs/gremlin/trust/"
    assertEqual "stale clone trust mutation is rejected before writing" 4 =<<
      runGremlin (GremlinRequest (options cloneB) (Admin AdminRotate))
    assertEqual "rejected trust mutation leaves refs unchanged" before =<<
      listRefTips repoB "refs/gremlin/trust/"
    dataBefore <- listRefTips repoB "refs/gremlin/data/"
    assertEqual "stale clone data mutation is rejected" 4 =<< runGremlin
      (GremlinRequest (options cloneB) (Issue (IssueAdd (Just "Too stale") (Just "body") Nothing [] Nothing False Nothing)))
    assertEqual "rejected stale data mutation leaves refs unchanged" dataBefore =<<
      listRefTips repoB "refs/gremlin/data/"

testPartialRestore :: IO ()
testPartialRestore = withScratch "partial-restore" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let source = directory </> "source"
        target = directory </> "target"
        backup = directory </> "backup.bundle"
        options root = GlobalOptions (Just root) Nothing Nothing (Just Json) 2 False
    createDirectory source
    createDirectory target
    callProcess "git" ["-C", source, "init", "-q"]
    callProcess "git" ["-C", target, "init", "-q"]
    assertEqual "backup source initialization" 0 =<<
      runGremlin (GremlinRequest (options source) (Init True False))
    assertEqual "backup source issue" 0 =<< runGremlin
      (GremlinRequest (options source) (Issue (IssueAdd (Just "Recover me") (Just "body") Nothing [] Nothing False Nothing)))
    assertEqual "backup source creation" 0 =<<
      runGremlin (GremlinRequest (options source) (Backup (BackupCreate backup)))
    heads <- Text.lines . Text.pack <$> readProcess "git" ["-C", target, "bundle", "list-heads", backup] ""
    let gremlinHeads = [(Text.strip rest, oid) | line <- heads,
          let (oid, rest) = Text.breakOn " " line,
          "refs/gremlin/" `Text.isPrefixOf` Text.strip rest]
    case gremlinHeads of
      (refName, _) : _ -> callProcess "git"
        ["-C", target, "fetch", "-q", backup,
         Text.unpack refName <> ":" <> Text.unpack refName]
      [] -> ioError (userError "backup contains no test refs")
    assertEqual "matching partial restore resumes" 0 =<<
      runGremlin (GremlinRequest (options target) (Backup (BackupRestore backup)))
    assertEqual "restored repository is readable" 0 =<<
      runGremlin (GremlinRequest (options target) Status)

testCommandSafety :: IO ()
testCommandSafety = withScratch "command-safety" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    writeFile (directory </> "README.md") "# Overview\n\nGremlin source canary\n"
    callProcess "git" ["-C", directory, "add", "README.md"]
    callProcess "git"
      ["-C", directory, "-c", "user.name=Gremlin Test", "-c", "user.email=test@localhost",
       "commit", "-q", "-m", "initial"]
    let keyPath = directory </> "identity"
        options = GlobalOptions (Just directory) (Just keyPath) (Just "test-agent") (Just Json) 2 False
    generateIdentity keyPath
    assertEqual "command initialization" 0 =<< runGremlin (GremlinRequest options (Init False False))
    let unsafeBodies =
          [ "/tmp/outside.txt"
          , "/account"
          , "[absolute](/etc/passwd)"
          , "[root](/)"
          , "[traversal](../outside.hs)"
          , "[drive](C:\\Users\\someone\\file.hs)"
          , "[UNC](\\\\server\\share\\file.hs)"
          , "JSON pointer coordinates are prose, but [absolute](/account) is a file link."
          , "Counts allow /166 in prose, but [absolute](/166) is a file link."
          , "JSON coordinates do not allow /tmp/private.txt as a raw file path."
          ]
    mapM_ (\body -> assertEqual "portable issue path rejection" 6 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Unsafe path")
        (Just body) Nothing [] Nothing False Nothing)))) unsafeBodies
    assertEqual "valid issue creation" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Workflow") (Just "body") Nothing [] Nothing False Nothing)))
    assertEqual "source anchor with line and fragment is accepted" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Anchored")
        (Just "Passage: “Gremlin source canary” [source](README.md:1#overview)") Nothing [] Nothing False Nothing)))
    repo <- discoverRepository (Just directory)
    context <- loadTrust repo =<< loadIdentity keyPath
    key <- deriveDatabaseKey context
    (identifier, anchoredIdentifier) <- withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just key) $ \database -> do
      rows <- query database "SELECT id,title,creation_branch,creation_commit,creation_dirty FROM issues ORDER BY title" []
      headCommit <- Text.strip <$> gitText repo ["rev-parse", "HEAD"]
      case rows of
        [ [SqlText anchored, SqlText "Anchored", SqlText _, SqlText commitA, SqlInteger 1]
          , [SqlText workflow, SqlText "Workflow", SqlText _, SqlText commitB, SqlInteger 1]
          ] | commitA == headCommit && commitB == headCommit -> pure (workflow, anchored)
        _ -> ioError (userError "test issue was not projected")
    let safeBodies =
          [ "The root / concept is distinct from a filesystem path."
          , "TeX references such as \\cref{sec:model}, \\partial_t, and \\nabla\\cdot must remain ordinary prose."
          , "The compiler reported `../artifacts/generated/output.txt` while explaining a diagnostic."
          , "Python code such as `range(1, count // 2)` is not a filesystem path."
          , "The derived historical witness is explicitly evidenced at /account and actual /rows/N coordinates, not misrepresented as printed bank account/ownership evidence."
          , "Exact reconstruction matches all 2,864 tables /4,286,767 rows, including 64 card identities /166 edges."
          , "The JSON pointer `/account` and JSON-pointer `/rows/N` identify values."
          ]
    mapM_ (\body -> assertEqual "non-path prose is accepted" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Portable prose")
        (Just body) Nothing [] Nothing False Nothing)))) safeBodies
    assertEqual "observed coordinate and count prose also survives edits" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueEdit identifier Nothing
        (Just (Text.intercalate "\n" safeBodies)) Nothing Nothing False)))
    let structuredReport = Text.unlines
          [ "## Scope"
          , "One coherent review was completed."
          , ""
          , "## Findings"
          , "1. child-a — The first linked finding remains open."
          , "2. child-b — The second linked finding remains open."
          , ""
          , "## Verdict"
          , "The review fails until both linked findings are resolved."
          ]
    assertEqual "structured single-issue reports are accepted" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Structured report")
        (Just structuredReport) Nothing ["review", "report"] Nothing False Nothing)))
    let compoundBody = Text.unlines
          [ "First independent problem — This needs one repair."
          , ""
          , "Second independent problem — This needs another repair."
          ]
    assertEqual "compound issue rejection is a validation error" 6 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Compound input")
        (Just compoundBody) Nothing [] Nothing False Nothing)))
    assertEqual "tag-filter fixture issue" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Urgent bug")
        (Just "Filter fixture") Nothing ["bug", "urgent"] Nothing False Nothing)))
    let tagExpression = TagAnd (TagName "bug")
          (TagOr (TagName "urgent") (TagName "documentation"))
        tagFilterValue = TagFilter [] (Just tagExpression)
    assertEqual "Boolean tag-filtered issue list executes" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueList Nothing tagFilterValue ExcludeArchived (Just 10) SortUpdated)))
    assertEqual "tag-only issue grep executes" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueGrep [] tagFilterValue Nothing ExcludeArchived 10)))
    assertEqual "tag-only global grep executes" 0 =<< runGremlin
      (GremlinRequest options (Grep [] Nothing tagFilterValue ExcludeArchived 10))
    let documentFile = directory </> "filter-document.md"
    writeFile documentFile "# Filter fixture\n"
    assertEqual "tag-filter fixture document" 0 =<< runGremlin
      (GremlinRequest options (Doc (DocAdd "gremlin:/notes/filter.md"
        (Just "Filter document") (Just documentFile) ["bug", "documentation"])))
    assertEqual "Boolean tag-filtered document list executes" 0 =<< runGremlin
      (GremlinRequest options (Doc (DocList tagFilterValue (Just 10))))
    assertEqual "line-plus-fragment anchor still blocks resolution" 6 =<< runGremlin
      (GremlinRequest options (Issue (IssueResolve anchoredIdentifier False Nothing)))
    before <- listRefTips repo "refs/gremlin/data/"
    assertEqual "generic edit cannot bypass resolution" 6 =<< runGremlin
      (GremlinRequest options (Issue (IssueEdit identifier Nothing Nothing Nothing (Just "done") False)))
    assertEqual "rejected edit does not move refs" before =<< listRefTips repo "refs/gremlin/data/"
    assertEqual "agent comment records caller provenance" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueComment identifier (Just "Attribution check") Nothing)))
    assertEqual "agent resolution records caller provenance" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueResolve identifier False Nothing)))
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just key) $ \database -> do
      assertEqual "comment projection retains agent ID" [[SqlText "test-agent"]] =<<
        query database "SELECT agent_id FROM issue_comments WHERE issue_id=?" [SqlText identifier]
      assertEqual "resolution projection retains agent ID" [[SqlText "test-agent"]] =<<
        query database "SELECT agent_id FROM issue_resolutions WHERE issue_id=?" [SqlText identifier]
      unattributed <- query database
        "SELECT count(*) FROM applied_events WHERE agent_id IS NULL" []
      assertEqual "all option-driven mutations retain agent ID" [[SqlInteger 0]] unattributed
    assertEqual "an empty ready queue is a coordination result, not an internal failure" 5 =<<
      runGremlin (GremlinRequest options (Issue (IssueClaim Nothing 7200)))
    assertEqual "secret argv requires explicit acknowledgement" 6 =<< runGremlin
      (GremlinRequest options (Secret (SecretSet "token" (Just "plaintext-canary") Nothing False Nothing)))
    afterResolution <- listRefTips repo "refs/gremlin/data/"
    assertEqual "rejected secret does not move refs" afterResolution =<< listRefTips repo "refs/gremlin/data/"
    let staged = directory </> ".gremlin" </> "should-not-be-committed"
    writeFile staged ""
    callProcess "git" ["-C", directory, "add", "-f", ".gremlin/should-not-be-committed"]
    assertEqual "pre-commit doctor rejects staged runtime files" 5 =<<
      runGremlin (GremlinRequest options (Doctor True False))
    assertEqual "full doctor ignores the source-index-only hook check" 0 =<<
      runGremlin (GremlinRequest options (Doctor False False))
    let backup = directory </> "gremlin.bundle"
    assertEqual "backup creation" 0 =<< runGremlin
      (GremlinRequest options (Backup (BackupCreate backup)))
    assertEqual "backup performs full Gremlin verification" 0 =<< runGremlin
      (GremlinRequest options (Backup (BackupVerify backup)))
    let outside = directory </> "outside"
    createDirectory outside
    assertEqual "backup verification is repository-independent" 0 =<<
      withCurrentDirectory outside (runGremlin
        (GremlinRequest options {globalRepo = Nothing} (Backup (BackupVerify backup))))
    assertEqual "out-of-range serve port is rejected" 6 =<< runGremlin
      (GremlinRequest options (Serve ServeAdd 70000 True))
    anchoredData <- listRefTips repo "refs/gremlin/data/"
    mapM_ (\(refName, oid) -> void (gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack oid])) anchoredData
    assertEqual "data rewind is rejected by rollback anchor" 4 =<<
      runGremlin (GremlinRequest options Status)
    mapM_ (\(refName, oid) -> void (gitText repo ["update-ref", Text.unpack refName, Text.unpack oid])) anchoredData

testIssueLifecycle :: IO ()
testIssueLifecycle = withScratch "issue-lifecycle" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    let keyPath = directory </> "identity"
        options = GlobalOptions (Just directory) (Just keyPath) (Just "lifecycle-agent") (Just Json) 2 False
    generateIdentity keyPath
    assertEqual "lifecycle initialization" 0 =<<
      runGremlin (GremlinRequest options (Init False False))
    let addIssue :: Text.Text -> Text.Text -> IO Text.Text
        addIssue title status = do
          assertEqual ("add lifecycle issue " <> Text.unpack title) 0 =<< runGremlin
            (GremlinRequest options (Issue (IssueAdd (Just title) (Just "body") Nothing ["stale-tag"] Nothing False Nothing)))
          repo <- discoverRepository (Just directory)
          context <- loadTrust repo =<< loadIdentity keyPath
          key <- deriveDatabaseKey context
          identifier <- withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just key) $ \database -> do
            rows <- query database "SELECT id FROM issues WHERE title=?" [SqlText title]
            case rows of
              [[SqlText value]] -> pure value
              _ -> ioError (userError "lifecycle issue was not projected")
          case status of
            "done" -> assertEqual "resolve lifecycle issue" 0 =<< runGremlin
              (GremlinRequest options (Issue (IssueResolve identifier False Nothing)))
            "cancelled" -> assertEqual "cancel lifecycle issue" 0 =<< runGremlin
              (GremlinRequest options (Issue (IssueEdit identifier Nothing Nothing Nothing (Just "cancelled") False)))
            "backlog" -> pure ()
            _ -> ioError (userError "unsupported lifecycle test status")
          pure identifier
    doneIssue <- addIssue "Done lifecycle issue" "done"
    cancelledIssue <- addIssue "Cancelled lifecycle issue" "cancelled"
    openIssue <- addIssue "Open lifecycle issue" "backlog"
    let documentFile = directory </> "lifecycle-document.md"
    writeFile documentFile "# Lifecycle document\n"
    assertEqual "add tagged lifecycle document" 0 =<< runGremlin
      (GremlinRequest options (Doc (DocAdd "gremlin:/notes/lifecycle.md"
        (Just "Lifecycle document") (Just documentFile) ["stale-tag"])))
    beforeDryRun <- discoverRepository (Just directory) >>= \repo -> listRefTips repo "refs/gremlin/data/"
    assertEqual "bulk archive dry-run" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueArchive True [] (Just "done") Nothing True)))
    assertEqual "archive cutoff accepts an uppercase UTC timestamp" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueArchive True [] (Just "done")
        (Just "2099-01-01T00:00:00Z") True)))
    afterDryRun <- discoverRepository (Just directory) >>= \repo -> listRefTips repo "refs/gremlin/data/"
    assertEqual "archive dry-run does not move refs" beforeDryRun afterDryRun
    assertEqual "archive terminal issues" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueArchive True [doneIssue, cancelledIssue] Nothing Nothing False)))
    assertEqual "default archived filtering executes" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueList Nothing (TagFilter [] Nothing) ExcludeArchived Nothing SortUpdated)))
    assertEqual "archived-only filtering executes" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueList Nothing (TagFilter [] Nothing) OnlyArchived Nothing SortUpdated)))
    assertEqual "default tag rename excludes archived issues" 0 =<< runGremlin
      (GremlinRequest options (Tag (TagRename "stale-tag" "current-tag" False False)))
    repo <- discoverRepository (Just directory)
    context <- loadTrust repo =<< loadIdentity keyPath
    key <- deriveDatabaseKey context
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just key) $ \database -> do
      archivedTagRows <- query database
        "SELECT issue_id FROM issue_tags WHERE tag='stale-tag'" []
      assertEqual "only archived issues retain the old tag"
        (Set.fromList [cancelledIssue, doneIssue])
        (Set.fromList [identifier | [SqlText identifier] <- archivedTagRows])
      assertEqual "current issue receives renamed tag" [[SqlText openIssue]] =<< query database
        "SELECT issue_id FROM issue_tags WHERE tag='current-tag'" []
      assertEqual "document receives renamed tag" [[SqlText "current-tag"]] =<< query database
        "SELECT tag FROM document_tags" []
    assertEqual "tag rename can include archived issues" 0 =<< runGremlin
      (GremlinRequest options (Tag (TagRename "stale-tag" "current-tag" True False)))
    assertEqual "global tag removal" 0 =<< runGremlin
      (GremlinRequest options (Tag (TagRemove "current-tag" True False)))
    assertEqual "unarchive one issue" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueArchive False [doneIssue] Nothing Nothing False)))
    assertEqual "reopening implicitly unarchives" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueReopen cancelledIssue False)))
    assertEqual "remove a terminal issue" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueRemove doneIssue "duplicate test record" False)))
    assertEqual "removed issue remains directly inspectable" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueShow doneIssue)))
    assertEqual "open issues cannot be removed" 6 =<< runGremlin
      (GremlinRequest options (Issue (IssueRemove openIssue "not terminal" False)))
    assertEqual "invalid archive age is rejected" 6 =<< runGremlin
      (GremlinRequest options (Issue (IssueArchive True [] Nothing (Just "eventually") True)))
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just key) $ \database -> do
      tombstone <- query database
        "SELECT removal_reason,removal_actor,removed_at FROM issues WHERE id=?" [SqlText doneIssue]
      assert "removed issue has a minimal projected tombstone" $ case tombstone of
        [[SqlText "duplicate test record", SqlText _, SqlText _]] -> True
        _ -> False
      assertEqual "removed issue has no tags" [] =<< query database
        "SELECT tag FROM issue_tags WHERE issue_id=?" [SqlText doneIssue]
      assertEqual "removed issue is absent from full-text search" [] =<< query database
        "SELECT entity_id FROM search_index WHERE entity_type='issue' AND entity_id=?" [SqlText doneIssue]
      assertEqual "all tag cleanup targets are gone" [] =<< query database
        "SELECT tag FROM issue_tags UNION SELECT tag FROM document_tags" []
      assertEqual "reopened issue is unarchived" [[SqlNull, SqlText "ready"]] =<< query database
        "SELECT archived_at,status FROM issues WHERE id=?" [SqlText cancelledIssue]

testIssueRemovalConcurrency :: IO ()
testIssueRemovalConcurrency = withScratch "issue-remove-conflict" $ \directory -> do
  (repo, identity, context) <- initializedRepository directory "identity"
  baseRevision <- appendTestPayload repo identity context (issueAdd "removed-issue" "Original" "body")
  terminalRevision <- appendTestPayload repo identity context (object
    [ "operation" .= ("issue.resolve" :: Text.Text)
    , "id" .= ("removed-issue" :: Text.Text)
    , "base_revision" .= baseRevision
    , "updated_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  let repoA = testWritableReplica repo "replica-a"
      repoB = testWritableReplica repo "replica-b"
  _ <- appendPayload repoA identity context (object
    [ "operation" .= ("issue.edit" :: Text.Text)
    , "id" .= ("removed-issue" :: Text.Text)
    , "title" .= ("Concurrent edit" :: Text.Text)
    , "base_revision" .= terminalRevision
    , "updated_at" .= ("2026-01-01T00:00:02Z" :: Text.Text)
    ])
  [(refA, oidA)] <- listRefTips repo "refs/gremlin/data/replica-a"
  void (gitText repo ["update-ref", "-d", Text.unpack refA, Text.unpack oidA])
  _ <- appendPayload repoB identity context (object
    [ "operation" .= ("issue.remove" :: Text.Text)
    , "id" .= ("removed-issue" :: Text.Text)
    , "base_revision" .= terminalRevision
    , "removed_at" .= ("2026-01-01T00:00:03Z" :: Text.Text)
    , "reason" .= ("obsolete duplicate" :: Text.Text)
    ])
  void (gitText repo ["update-ref", Text.unpack refA, Text.unpack oidA])
  withProjection directory repo context "issue-remove" $ \database -> do
    assertEqual "concurrent removal leaves a tombstone"
      [[SqlText "2026-01-01T00:00:03Z", SqlText "obsolete duplicate"]] =<< query database
        "SELECT removed_at,removal_reason FROM issues WHERE id='removed-issue'" []
    assertEqual "concurrent edit is suppressed by removal"
      [[SqlText "issue.edit", SqlText "concurrent issue removal supersedes this mutation"]] =<<
        query database "SELECT operation,detail FROM conflicts WHERE entity_id='removed-issue'" []
    assertEqual "removed issue is not searchable" [] =<< query database
      "SELECT entity_id FROM search_index WHERE entity_id='removed-issue'" []

testDeinitialization :: IO ()
testDeinitialization = withScratch "deinitialization" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let repository = directory </> "repo"
        linked = directory </> "linked"
        remote = directory </> "remote.git"
        home = directory </> "home"
        options path = GlobalOptions (Just path) Nothing Nothing (Just Json) 2 False
        identityPathValue = home </> ".gremlin" </> "keys" </> "id_default"
    createDirectory repository
    callProcess "git" ["-C", repository, "init", "-q"]
    callProcess "git" ["-C", repository, "config", "user.name", "Gremlin Test"]
    callProcess "git" ["-C", repository, "config", "user.email", "gremlin@example.invalid"]
    callProcess "git" ["-C", repository, "config", "core.logAllRefUpdates", "always"]
    writeFile (repository </> "README.md") "# Source repository\n"
    callProcess "git" ["-C", repository, "add", "README.md"]
    callProcess "git" ["-C", repository, "commit", "-qm", "source root"]
    assertEqual "deinit fixture initialization" 0 =<<
      runGremlin (GremlinRequest (options repository) (Init False False))
    assertEqual "deinit fixture issue" 0 =<< runGremlin
      (GremlinRequest (options repository)
        (Issue (IssueAdd (Just "Disposable Gremlin record") (Just "Removed by deinit.") Nothing [] Nothing False Nothing)))
    callProcess "git" ["init", "--bare", "-q", remote]
    callProcess "git" ["-C", repository, "remote", "add", "origin", remote]
    assertEqual "publish deinit fixture" 0 =<<
      runGremlin (GremlinRequest (options repository) (Sync (SyncPush "origin")))
    remoteRefsBefore <- readProcess "git"
      ["--git-dir", remote, "for-each-ref", "--format=%(refname) %(objectname)", "refs/gremlin/"] ""
    assertEqual "enable roles for deinit authorization" 0 =<<
      runGremlin (GremlinRequest (options repository) (Admin AdminRolesEnable))
    let memberIdentity = directory </> "member-identity"
    generateIdentity memberIdentity
    assertEqual "trust non-admin deinit fixture identity" 0 =<< runGremlin
      (GremlinRequest (options repository)
        (Admin (AdminTrust (memberIdentity <> ".pub") (Just RoleMember))))
    repo <- discoverRepository (Just repository)
    identity <- loadIdentity identityPathValue
    context <- loadTrust repo identity
    let repositoryId = trustStateRepository (trustContextState context)
        commonState = repositoryCommonGitDir repo </> "gremlin"
        userState = home </> ".gremlin" </> "repos" </> Text.unpack repositoryId
        excludePath = repositoryCommonGitDir repo </> "info" </> "exclude"
    callProcess "git" ["-C", repository, "worktree", "add", "-q", "-b", "deinit-linked", linked]
    assertEqual "linked worktree builds its own cache" 0 =<<
      runGremlin (GremlinRequest (options linked) Status)
    headOid <- Text.strip . Text.pack <$> readProcess "git" ["-C", repository, "rev-parse", "HEAD"] ""
    forM_ [ "refs/gremlin-remotes/origin/data/stale"
          , "refs/gremlin-incoming/stale"
          , "refs/gremlin-staging/stale"
          , "refs/custom/keep"
          ] $ \refName -> void (gitText repo ["update-ref", refName, Text.unpack headOid])
    appendFile excludePath "keep-this-entry\n"
    refsBefore <- listRefTips repo "refs/gremlin/"
    assert "deinit fixture has canonical refs" (not (null refsBefore))
    assertEqual "deinit dry run" 0 =<< runGremlin
      (GremlinRequest (options repository) (Admin (AdminDeinit True Nothing)))
    assert "dry run preserves main cache" =<< doesDirectoryExist (repository </> ".gremlin")
    assert "dry run preserves linked cache" =<< doesDirectoryExist (linked </> ".gremlin")
    assertEqual "dry run preserves refs" refsBefore =<< listRefTips repo "refs/gremlin/"
    assertEqual "deinit requires confirmation" 6 =<< runGremlin
      (GremlinRequest (options repository) (Admin (AdminDeinit False Nothing)))
    assertEqual "deinit rejects wrong confirmation" 6 =<< runGremlin
      (GremlinRequest (options repository) (Admin (AdminDeinit False (Just "wrong-repository"))))
    let memberOptions = (options repository) {globalIdentity = Just memberIdentity}
    assertEqual "role mode requires an administrator to deinitialize" 4 =<<
      runGremlin (GremlinRequest memberOptions (Admin (AdminDeinit True Nothing)))
    assertEqual "confirmed deinit" 0 =<< runGremlin
      (GremlinRequest (options repository) (Admin (AdminDeinit False (Just repositoryId))))
    forM_ ["refs/gremlin/", "refs/gremlin-remotes/", "refs/gremlin-incoming/", "refs/gremlin-staging/"] $ \prefix ->
      assertEqual ("deinit removes " <> Text.unpack prefix) [] =<< listRefTips repo prefix
    assertEqual "deinit preserves unrelated refs" [("refs/custom/keep", headOid)] =<<
      listRefTips repo "refs/custom/keep"
    assert "deinit removes main cache" . not =<< doesPathExist (repository </> ".gremlin")
    assert "deinit removes linked cache" . not =<< doesPathExist (linked </> ".gremlin")
    assert "deinit removes common Git state" . not =<< doesPathExist commonState
    forM_ ["gremlin", "gremlin-remotes", "gremlin-incoming", "gremlin-staging"] $ \namespace ->
      assert ("deinit removes reflog namespace " <> namespace) . not =<<
        doesPathExist (repositoryCommonGitDir repo </> "logs" </> "refs" </> namespace)
    assert "deinit removes per-user repository state" . not =<< doesPathExist userState
    assert "deinit preserves shared identity" =<< doesFileExist identityPathValue
    exclude <- lines <$> readFile excludePath
    assert "deinit removes managed exclude entry" (all (`notElem` [".gremlin/", "/.gremlin/"]) exclude)
    assert "deinit preserves unrelated exclude entries" ("keep-this-entry" `elem` exclude)
    assertEqual "source commit remains unchanged" headOid =<<
      fmap (Text.strip . Text.pack) (readProcess "git" ["-C", repository, "rev-parse", "HEAD"] "")
    assertEqual "deinit never changes remote Gremlin refs" remoteRefsBefore =<< readProcess "git"
      ["--git-dir", remote, "for-each-ref", "--format=%(refname) %(objectname)", "refs/gremlin/"] ""
    assertEqual "deinitialized repository reports not initialized" 3 =<<
      runGremlin (GremlinRequest (options repository) Status)

    -- Simulate a kill after the atomic ref deletion but before local cleanup.
    assertEqual "reinitialize interrupted-cleanup fixture" 0 =<<
      runGremlin (GremlinRequest (options repository) (Init False False))
    resumedRepo <- discoverRepository (Just repository)
    resumedContext <- loadTrust resumedRepo identity
    let resumedId = trustStateRepository (trustContextState resumedContext)
        markerPath = repositoryCommonGitDir resumedRepo </> "gremlin" </> "deinit.json"
        marker = LBS.toStrict (Aeson.encode (object
          [ "format" .= (1 :: Int)
          , "repository_id" .= resumedId
          , "repository_root" .= repositoryRoot resumedRepo
          , "common_git_dir" .= repositoryCommonGitDir resumedRepo
          ]))
    BS.writeFile markerPath marker
    allGremlinRefs <- concat <$> traverse (listRefTips resumedRepo)
      ["refs/gremlin/", "refs/gremlin-remotes/", "refs/gremlin-incoming/", "refs/gremlin-staging/"]
    void (updateRefsAtomically resumedRepo allGremlinRefs [])
    assertEqual "confirmed deinit resumes after ref deletion" 0 =<<
      runGremlin (GremlinRequest (options repository) (Admin (AdminDeinit False (Just resumedId))))
    assert "resumed deinit removes marker and common state" . not =<<
      doesPathExist (repositoryCommonGitDir resumedRepo </> "gremlin")
    assert "resumed deinit removes runtime cache" . not =<< doesPathExist (repository </> ".gremlin")
    let invalidMarkerDirectory = repositoryCommonGitDir resumedRepo </> "gremlin"
        invalidMarker = invalidMarkerDirectory </> "deinit.json"
        sentinel = home </> "must-not-be-removed"
    createDirectoryIfMissing True invalidMarkerDirectory
    writeFile sentinel "safe"
    BS.writeFile invalidMarker (LBS.toStrict (Aeson.encode (object
      [ "format" .= (1 :: Int)
      , "repository_id" .= ("../../must-not-be-removed" :: Text.Text)
      , "repository_root" .= repositoryRoot resumedRepo
      , "common_git_dir" .= repositoryCommonGitDir resumedRepo
      ])))
    assertEqual "invalid resumption marker cannot escape repository state" 6 =<<
      runGremlin (GremlinRequest (options repository)
        (Admin (AdminDeinit False (Just "../../must-not-be-removed"))))
    assert "invalid marker cannot remove an outside path" =<< doesFileExist sentinel

testHistoricalMutations :: IO ()
testHistoricalMutations = withScratch "historical" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    let options = GlobalOptions (Just directory) Nothing Nothing (Just Json) 1 True
    assertEqual "historical init is rejected" 6 =<<
      runGremlin (GremlinRequest options (Init True False))
    assertEqual "historical init creates no Gremlin refs" [] =<<
      (discoverRepository (Just directory) >>= \repo -> listRefTips repo "refs/gremlin/")
    assert "historical init creates no runtime directory" =<<
      fmap not (doesDirectoryExist (directory </> ".gremlin"))

testSyncIsolation :: IO ()
testSyncIsolation = withScratch "sync-isolation" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let local = directory </> "local"
        remote = directory </> "remote.git"
        keyPath = directory </> "identity"
    createDirectory local
    callProcess "git" ["-C", local, "init", "-q"]
    writeFile (local </> "README.md") "sync fixture\n"
    callProcess "git" ["-C", local, "add", "README.md"]
    callProcess "git"
      ["-C", local, "-c", "user.name=Gremlin Test", "-c", "user.email=test@localhost",
       "commit", "-q", "-m", "fixture"]
    generateIdentity keyPath
    callProcess "git" ["init", "--bare", "-q", remote]
    callProcess "git" ["-C", local, "remote", "add", "origin", remote]
    callProcess "git" ["-C", local, "push", "-q", "origin", "HEAD:refs/heads/main"]
    let options = GlobalOptions (Just local) (Just keyPath) Nothing (Just Json) 2 False
    assertEqual "sync fixture initialization" 0 =<< runGremlin (GremlinRequest options (Init True False))
    assertEqual "sync fixture issue" 0 =<< runGremlin
      (GremlinRequest options (Issue (IssueAdd (Just "Synced") (Just "body") Nothing [] Nothing False Nothing)))
    assertEqual "initial Gremlin push" 0 =<< runGremlin
      (GremlinRequest options (Sync (SyncPush "origin")))
    let peer = directory </> "peer"
    createDirectory peer
    callProcess "git" ["-C", peer, "init", "-q"]
    callProcess "git" ["-C", peer, "fetch", "-q", remote,
      "+refs/gremlin/*:refs/gremlin/*"]
    peerRepo0 <- discoverRepository (Just peer)
    peerRepo <- ensureReplica peerRepo0 "peer-replica"
    peerIdentity <- loadIdentity keyPath
    peerContext <- loadTrust (writableRepository peerRepo) peerIdentity
    _ <- appendPayload peerRepo peerIdentity peerContext
      (issueAdd "remote-issue" "Remote issue" "from peer")
    _ <- syncPushRefs (writableRepository peerRepo) (Text.pack remote)
    assertEqual "validated pull installs a remote replica atomically" 0 =<<
      runGremlin (GremlinRequest options (Sync (SyncPull "origin")))
    repo <- discoverRepository (Just local)
    context <- loadTrust repo =<< loadIdentity keyPath
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") Nothing $ \database -> do
      initializeSchema database
      _ <- ensureProjection repo context database
      assertEqual "pulled event is projected" [[SqlText "Remote issue"]] =<<
        query database "SELECT title FROM issues WHERE id='remote-issue'" []
    before <- listRefTips repo "refs/gremlin/"
    ordinaryCommit <- Text.strip <$> gitText repo ["rev-parse", "HEAD"]
    callProcess "git" ["--git-dir", remote, "update-ref", "refs/gremlin/data/invalid", Text.unpack ordinaryCommit]
    result <- runGremlin (GremlinRequest options (Sync (SyncPull "origin")))
    assert "invalid remote state is rejected" (result /= 0)
    assertEqual "invalid pull leaves canonical refs unchanged" before =<< listRefTips repo "refs/gremlin/"
    assertEqual "sync leaves no persistent incoming refs" [] =<< listRefTips repo "refs/gremlin-incoming/"
    assertEqual "sync leaves no staging refs" [] =<< listRefTips repo "refs/gremlin-staging/"

testVersionIsReadOnly :: IO ()
testVersionIsReadOnly = withScratch "version" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let options = GlobalOptions Nothing Nothing Nothing (Just Human) 1 False
    assertEqual "version command" 0 =<< runGremlin (GremlinRequest options Version)
    initialized <- doesDirectoryExist (directory </> "home" </> ".gremlin")
    assert "version does not create ~/.gremlin" (not initialized)
    let repository = directory </> "repository"
        repositoryOptions = GlobalOptions (Just repository) Nothing Nothing (Just Json) 1 False
    createDirectory repository
    callProcess "git" ["-C", repository, "init", "-q"]
    assertEqual "uninitialized status code" 3 =<< runGremlin (GremlinRequest repositoryOptions Status)
    runtimeCreated <- doesDirectoryExist (repository </> ".gremlin")
    identityCreated <- doesDirectoryExist (directory </> "home" </> ".gremlin")
    assert "uninitialized status leaves repository untouched" (not runtimeCreated)
    assert "uninitialized status does not create an identity" (not identityCreated)

testOutsideRepository :: IO ()
testOutsideRepository = withScratch "outside-repository" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    let outside = directory </> "ordinary-directory"
        options = GlobalOptions (Just outside) Nothing Nothing (Just Json) 1 False
    createDirectory outside
    assertEqual "a non-repository is a repository-selection error" 3 =<<
      runGremlin (GremlinRequest options Status)
    initialized <- doesDirectoryExist (outside </> ".gremlin")
    identityCreated <- doesDirectoryExist (directory </> "home" </> ".gremlin")
    assert "repository discovery leaves an ordinary directory untouched" (not initialized)
    assert "repository discovery does not create an identity" (not identityCreated)

issueAdd :: Text.Text -> Text.Text -> Text.Text -> Value
issueAdd identifier title body = object
  [ "operation" .= ("issue.add" :: Text.Text)
  , "id" .= identifier
  , "title" .= title
  , "body" .= body
  , "tags" .= ([] :: [Text.Text])
  , "anchors" .= ([] :: [Text.Text])
  , "created_at" .= ("2026-01-01T00:00:00Z" :: Text.Text)
  ]

issueEdit :: Text.Text -> Text.Text -> Text.Text -> Value
issueEdit identifier baseRevision status = object
  [ "operation" .= ("issue.edit" :: Text.Text)
  , "id" .= identifier
  , "status" .= status
  , "base_revision" .= baseRevision
  , "updated_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
  ]

initializedRepository :: FilePath -> FilePath -> IO (Repository, Identity, TrustContext)
initializedRepository directory keyName = do
  callProcess "git" ["-C", directory, "init", "-q"]
  let keyPath = directory </> keyName
  generateIdentity keyPath
  identity <- loadIdentity keyPath
  repo0 <- discoverRepository (Just directory)
  ensureRuntimeLayout repo0
  wrepo <- ensureReplica repo0 "test-replica"
  context <- initializeTrust wrepo identity Private False
  pure (writableRepository wrepo, identity, context)

testWritableReplica :: Repository -> Text.Text -> WritableRepository
testWritableReplica repo raw =
  either (error . Text.unpack) (asWritableRepository repo) (mkReplicaId raw)

appendTestPayload :: Repository -> Identity -> TrustContext -> Value -> IO Text.Text
appendTestPayload repo identity context payload = do
  wrepo <- requireWritableRepository repo
  appendPayload wrepo identity context payload

withProjection
  :: FilePath -> Repository -> TrustContext -> String -> (Database -> IO a) -> IO a
withProjection directory repo context label action = do
  key <- deriveDatabaseKey context
  withDatabase (directory </> (label <> ".sqlite3")) (Just key) $ \database -> do
    initializeSchema database
    _ <- rebuildProjection repo context database
    action database

hex :: String -> BS.ByteString
hex [] = BS.empty
hex (high : low : rest) = BS.cons
  (fromIntegral (digitToInt high * 16 + digitToInt low)) (hex rest)
hex _ = error "odd hexadecimal test fixture"

assertProjection :: Repository -> TrustContext -> Text.Text -> IO ()
assertProjection repo context issueId = do
  key <- deriveDatabaseKey context
  let epoch = trustStateEpoch (trustContextState context)
      path = repositoryRuntimeDir repo </> ("test-" <> show epoch <> ".sqlite3")
  withDatabase path (Just key) $ \database -> do
    initializeSchema database
    count <- rebuildProjection repo context database
    assert "event replay count" (count >= 1)
    rows <- query database "SELECT title FROM issues WHERE id=?" [SqlText issueId]
    assertEqual "issue projection" [[SqlText "Test issue"]] rows
    revision <- query database "SELECT value FROM metadata WHERE key='projection_revision'" []
    case revision of
      [[SqlText value]] -> assert "projection revision marker" (not (Text.null value))
      _ -> ioError (userError ("unexpected projection revision: " <> show revision))

withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch label = bracket create removePathForcibly
 where
  create = do
    temporary <- getTemporaryDirectory
    suffix <- Text.unpack <$> newEntityId
    let directory = temporary </> ("gremlin-test-" <> label <> "-" <> suffix)
    createDirectory directory
    pure directory

withTemporaryHome :: FilePath -> IO a -> IO a
withTemporaryHome path action = do
  originalHome <- lookupEnv "HOME"
  originalProfile <- lookupEnv "USERPROFILE"
  createDirectoryIfMissing True path
  let install = setEnv "HOME" path >> setEnv "USERPROFILE" path
      restore = do
        maybe (unsetEnv "HOME") (setEnv "HOME") originalHome
        maybe (unsetEnv "USERPROFILE") (setEnv "USERPROFILE") originalProfile
  bracket_ install restore action

generateIdentity :: FilePath -> IO ()
generateIdentity path = callProcess "ssh-keygen"
  ["-q", "-t", "ed25519", "-N", "", "-C", "gremlin test", "-f", path]

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError (label <> " failed")))

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual = unless (expected == actual) $
  ioError (userError (label <> ": expected " <> show expected <> ", got " <> show actual))

assertThrows :: String -> IO a -> IO ()
assertThrows label action = do
  result <- try action
  case result of
    Left (_ :: SomeException) -> pure ()
    Right _ -> ioError (userError (label <> ": expected failure"))

runGremlinCapture :: GlobalOptions -> GremlinCommand -> IO (Int, BS.ByteString, BS.ByteString)
runGremlinCapture options command = withScratch "capture-output" $ \directory -> do
  let outPath = directory </> "stdout.bin"
      errPath = directory </> "stderr.bin"
  code <- bracket (hDuplicate stdout) hClose $ \origOut ->
    bracket (hDuplicate stderr) hClose $ \origErr ->
      withFile outPath WriteMode $ \outH ->
        withFile errPath WriteMode $ \errH -> do
          hFlush stdout
          hFlush stderr
          hDuplicateTo outH stdout
          hDuplicateTo errH stderr
          runGremlin (GremlinRequest options command) `finally` do
            hFlush stdout
            hFlush stderr
            hDuplicateTo origOut stdout
            hDuplicateTo origErr stderr
  outBytes <- BS.readFile outPath
  errBytes <- BS.readFile errPath
  pure (code, outBytes, errBytes)

jsonField :: Aeson.Key -> Value -> Maybe Value
jsonField key (Aeson.Object obj) = KeyMap.lookup key obj
jsonField _ _ = Nothing

testConfigAndVersioning :: IO ()
testConfigAndVersioning = withScratch "config-versioning" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    let keyPath = directory </> "identity"
        memberKey = directory </> "member-identity"
        jsonOpts = GlobalOptions (Just directory) (Just keyPath) (Just "cfg-agent") (Just Json) 2 False
        defaultOpts = GlobalOptions (Just directory) (Just keyPath) (Just "cfg-agent") Nothing 2 False
    generateIdentity keyPath
    generateIdentity memberKey
    void (runGremlinJson jsonOpts (Init False True))
    -- Role mode: non-admin cannot change config
    assertEqual "trust non-admin member" 0 =<< runGremlin
      (GremlinRequest jsonOpts (Admin (AdminTrust (memberKey <> ".pub") (Just RoleMember))))
    let memberOpts = jsonOpts {globalIdentity = Just memberKey}
    assertEqual "non-admin config set rejected" 4 =<< runGremlin
      (GremlinRequest memberOpts (Config (ConfigSet "output.message_format" "json")))
    -- Admin sets output.message_format = json
    _ <- runGremlinJson jsonOpts (Config (ConfigSet "output.message_format" "json"))
    (codeStatus, statusOut, _) <- runGremlinCapture defaultOpts Status
    assertEqual "status with repo json default succeeds" 0 codeStatus
    parsedStatus <- either (ioError . userError) pure (decodeJsonStrict statusOut :: Either String Value)
    _ <- jsonText "repository_id" parsedStatus
    -- Secret get still emits raw bytes even when repo default format is json
    assertEqual "set secret" 0 =<< runGremlin
      (GremlinRequest jsonOpts (Secret (SecretSet "api_key" (Just "super-secret-value") Nothing True Nothing)))
    (codeSec, secOut, _) <- runGremlinCapture defaultOpts (Secret (SecretGet "api_key"))
    assertEqual "secret get ignores repo json default" 0 codeSec
    assertEqual "secret get emits exact raw bytes" ("super-secret-value" :: BS.ByteString) secOut
    -- Explicit CLI --json on secret get is still rejected
    assertEqual "explicit --json secret get rejected" 6 =<< runGremlin
      (GremlinRequest jsonOpts (Secret (SecretGet "api_key")))
    -- Decision tag opt-out via 'none' vs unset restoring 'decision'
    optOut <- runGremlinJson jsonOpts (Config (ConfigSet "health.decision_tag" "none"))
    assertEqual "decision tag set to null" (Just Aeson.Null) (jsonField "value" optOut)
    fetchedOptOut <- runGremlinJson jsonOpts (Config (ConfigGet "health.decision_tag"))
    assertEqual "decision tag reads back as null" (Just Aeson.Null) (jsonField "value" fetchedOptOut)
    restored <- runGremlinJson jsonOpts (Config (ConfigUnset "health.decision_tag"))
    assertEqual "unset reverts decision tag to default" (Just (Aeson.String "decision")) (jsonField "value" restored)
    -- Disjoint alias validation rejects collision
    assertEqual "conflicting relation alias rejected" 6 =<< runGremlin
      (GremlinRequest jsonOpts (Config (ConfigSet "relations.depends_on_aliases" "depends-on,blocks")))
    -- Custom relation alias works in issue batch alongside blocked-by and status
    _ <- runGremlinJson jsonOpts (Config (ConfigSet "relations.depends_on_aliases" "depends-on,blocked-by,requires"))
    let batchPath = directory </> "batch.json"
    LBS.writeFile batchPath (Aeson.encode (object
      [ "version" .= (1 :: Int)
      , "issues" .=
          [ object ["name" .= ("a" :: Text.Text), "title" .= ("Task A" :: Text.Text), "status" .= ("ready" :: Text.Text), "tags" .= (["task"] :: [Text.Text])]
          , object ["name" .= ("b" :: Text.Text), "title" .= ("Task B" :: Text.Text), "status" .= ("ready" :: Text.Text), "tags" .= (["task"] :: [Text.Text])]
          , object ["name" .= ("c" :: Text.Text), "title" .= ("Task C" :: Text.Text), "status" .= ("ready" :: Text.Text), "tags" .= (["task"] :: [Text.Text])]
          ]
      , "relations" .=
          [ object ["source" .= ("a" :: Text.Text), "kind" .= ("blocked-by" :: Text.Text), "target" .= ("b" :: Text.Text)]
          , object ["source" .= ("b" :: Text.Text), "kind" .= ("requires" :: Text.Text), "target" .= ("c" :: Text.Text)]
          ]
      ]))
    batchRes <- runGremlinJson jsonOpts (Issue (IssueBatch batchPath False))
    assertEqual "batch created 3 issues" (Just (Aeson.Number 3)) (jsonField "created" batchRes)
    -- Unknown key_version fails closed on replay
    repo <- discoverRepository (Just directory)
    identity <- loadIdentity keyPath
    context <- loadTrust repo identity
    _ <- appendTestPayload repo identity context (object
      [ "operation" .= ("config.set" :: Text.Text)
      , "key" .= ("health.decision_tag" :: Text.Text)
      , "key_version" .= (99 :: Int)
      , "reset" .= False
      , "value" .= ("future" :: Text.Text)
      , "base_revision" .= Aeson.Null
      , "updated_at" .= ("2026-11-28T00:00:00Z" :: Text.Text)
      ])
    assertThrows "unknown config key_version fails closed"
      (withProjection directory repo context "future-config-version" (const (pure ())))

testDependencyHealthAndMutations :: IO ()
testDependencyHealthAndMutations = withScratch "dep-health" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    callProcess "git" ["-C", directory, "init", "-q"]
    let keyPath = directory </> "identity"
        opts = GlobalOptions (Just directory) (Just keyPath) (Just "health-agent") (Just Json) 2 False
        run = runGremlinJson opts
        addIssue title status tags = do
          res <- run (Issue (IssueAdd (Just title) (Just "fixture") Nothing tags (Just status) False Nothing))
          jsonText "id" res
    generateIdentity keyPath
    void (run (Init False False))

    -- 1 & 2: X blocked -> Y backlog unclaimed => dead-end.parked; claim clears; release restores
    x1 <- addIssue "X1 blocked" "blocked" ["task"]
    y1 <- addIssue "Y1 parked" "backlog" ["task"]
    (linkCode, linkOut, linkErr) <- runGremlinCapture opts (Issue (IssueLink True x1 "depends-on" y1 False))
    assertEqual "link succeeds in warn mode" 0 linkCode
    assertEqual "JSON mode emits no human stderr warnings" BS.empty linkErr
    linkVal <- either (ioError . userError) pure (decodeJsonStrict linkOut :: Either String Value)
    linkWarns <- jsonArray "warnings" linkVal
    assert "link JSON carries dead-end.parked warning" (any (hasCode "dead-end.parked") linkWarns)

    h1 <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    h1Findings <- jsonArray "findings" h1
    assert "health reports dead-end.parked on Y1" (any (\f -> hasCode "dead-end.parked" f && hasRoot y1 f) h1Findings)

    -- Claim Y1 => finding disappears
    void (run (Issue (IssueClaim (Just y1) 7200)))
    h1Claimed <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    h1ClaimedFindings <- jsonArray "findings" h1Claimed
    assert "claiming parked Y1 clears dead-end.parked" (not (any (hasRoot y1) h1ClaimedFindings))

    -- Release Y1 => finding returns and release emits warning
    (relCode, relOut, _) <- runGremlinCapture opts (Issue (IssueRelease y1 False))
    assertEqual "release succeeds in warn mode" 0 relCode
    relVal <- either (ioError . userError) pure (decodeJsonStrict relOut :: Either String Value)
    relWarns <- jsonArray "warnings" relVal
    assert "release of parked prereq warns dead-end.parked" (any (hasCode "dead-end.parked") relWarns)

    -- 3: X ready -> Z ready -> Y cancelled => dead-end.cancelled + path X->Z->Y, and X NOT in issue ready!
    x3 <- addIssue "X3 ready" "ready" ["task"]
    z3 <- addIssue "Z3 ready" "ready" ["task"]
    y3 <- addIssue "Y3 cancelled" "cancelled" ["task"]
    void (run (Issue (IssueLink True x3 "depends-on" z3 False)))
    void (run (Issue (IssueLink True z3 "depends-on" y3 False)))
    readyNow <- run (Issue (IssueReady (TagFilter [] Nothing) Nothing SortUpdated)) >>= jsonRows >>= traverse (jsonText "id")
    assert "cancelled prereq keeps dependent out of issue ready" (z3 `notElem` readyNow && x3 `notElem` readyNow)
    h3 <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    h3Findings <- jsonArray "findings" h3
    assert "dead-end.cancelled reported with root Y3" (any (\f -> hasCode "dead-end.cancelled" f && hasRoot y3 f) h3Findings)

    -- 4: X blocked -> D (decision, blocked) => no error, D in waiting_on_user; impact sort works
    dLow <- addIssue "Decision low impact" "blocked" ["decision"]
    dHigh <- addIssue "Decision high impact" "blocked" ["decision"]
    wA <- addIssue "Waiter A" "blocked" ["task"]
    wB <- addIssue "Waiter B" "blocked" ["task"]
    wC <- addIssue "Waiter C" "blocked" ["task"]
    void (run (Issue (IssueLink True wA "blocked-by" dLow False)))
    void (run (Issue (IssueLink True dHigh "blocks" wB False)))
    void (run (Issue (IssueLink True wC "depends-on" wB False)))
    h4 <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    wUsers <- jsonArray "waiting_on_user" h4
    assert "dHigh in waiting_on_user with 2 waiters"
      (any (\w -> hasRoot dHigh w && jsonField "count" w == Just (Aeson.Number 2)) wUsers)
    inbox <- run (Issue (IssueList (Just "blocked") (TagFilter ["decision"] Nothing) ExcludeArchived Nothing SortImpact)) >>= jsonRows
    inboxIds <- traverse (jsonText "id") inbox
    assertEqual "impact sort puts higher-impact decision first" [dHigh, dLow] (take 2 inboxIds)
    -- Verify bulk JSON carries tags, relations, claims, unblocks_count
    case inbox of
      firstObj : _ -> do
        assert "bulk issue list has tags" (isJust (jsonField "tags" firstObj))
        assert "bulk issue list has relations" (isJust (jsonField "relations" firstObj))
        assert "bulk issue list has claims" (isJust (jsonField "claims" firstObj))
        assertEqual "dHigh unblocks_count is 2" (Just (Aeson.Number 2)) (jsonField "unblocks_count" firstObj)
      [] -> ioError (userError "expected decision inbox items")

    -- 5: X blocked -> D (decision, ready) => dead-end.misfiled-question + decision.outside-inbox
    dMis <- addIssue "Misfiled decision" "ready" ["decision"]
    xMis <- addIssue "Waiting on misfiled" "blocked" ["task"]
    void (run (Issue (IssueLink True xMis "depends-on" dMis False)))
    h5 <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    h5Findings <- jsonArray "findings" h5
    assert "dead-end.misfiled-question fires" (any (\f -> hasCode "dead-end.misfiled-question" f && hasRoot dMis f) h5Findings)
    assert "decision.outside-inbox fires" (any (\f -> hasCode "decision.outside-inbox" f && hasRoot dMis f) h5Findings)

    -- 7: X blocked, all prereqs done (archived done too!) => status.blocked-satisfied
    pDone <- addIssue "Archived done prereq" "ready" ["task"]
    void (run (Issue (IssueResolve pDone False Nothing)))
    void (run (Issue (IssueArchive True [pDone] Nothing Nothing False)))
    xSat <- addIssue "Blocked but satisfied" "blocked" ["task"]
    void (run (Issue (IssueLink True xSat "depends-on" pDone False)))
    -- 8: X done -> Y backlog => status.done-with-open-prerequisite
    xDone <- addIssue "Done with open dep" "ready" ["task"]
    void (run (Issue (IssueLink True xDone "depends-on" y1 False)))
    void (run (Issue (IssueResolve xDone False Nothing)))
    -- in_progress unclaimed
    xProg <- addIssue "Unclaimed in_progress" "in_progress" ["task"]
    h78 <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    h78Findings <- jsonArray "findings" h78
    assert "status.blocked-satisfied fires (archived done satisfies)"
      (any (\f -> hasCode "status.blocked-satisfied" f && hasRoot xSat f) h78Findings)
    assert "status.done-with-open-prerequisite fires"
      (any (\f -> hasCode "status.done-with-open-prerequisite" f && hasRoot xDone f) h78Findings)
    assert "status.in-progress-unclaimed fires"
      (any (\f -> hasCode "status.in-progress-unclaimed" f && hasRoot xProg f) h78Findings)

    -- Tombstone dead-end.missing + unlink cleanup
    pRem <- addIssue "Soon removed" "ready" ["task"]
    void (run (Issue (IssueResolve pRem False Nothing)))
    xRem <- addIssue "Depends on soon removed" "ready" ["task"]
    void (run (Issue (IssueLink True xRem "depends-on" pRem False)))
    void (run (Issue (IssueRemove pRem "cleaning up" False)))
    hRem <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    hRemFindings <- jsonArray "findings" hRem
    assert "removed prereq fires dead-end.missing"
      (any (\f -> hasCode "dead-end.missing" f && hasRoot pRem f) hRemFindings)
    -- Unlink on tombstoned target must succeed!
    void (run (Issue (IssueLink False xRem "depends-on" pRem False)))
    hAfterUnlink <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    hAfterUnlinkFindings <- jsonArray "findings" hAfterUnlink
    assert "unlinking tombstoned target clears dead-end.missing"
      (not (any (\f -> hasCode "dead-end.missing" f && hasRoot pRem f) hAfterUnlinkFindings))

    -- issue why
    whyX1 <- run (Issue (IssueWhy x1))
    assertEqual "why X1 is not ready" (Just (Aeson.Bool False)) (jsonField "ready" whyX1)
    whyXRem <- run (Issue (IssueWhy xRem))
    assertEqual "why XRem is now ready after unlinking tombstone" (Just (Aeson.Bool True)) (jsonField "ready" whyXRem)

    -- issue health --check exits 1 when errors exist
    (chkCode, _, _) <- runGremlinCapture opts (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived True))
    assertEqual "issue health --check exits 1 on errors" 1 chkCode

    -- 9 & 10: on_mutation = refuse blocks link & edit-to-backlog without --force, succeeds with --force
    void (run (Config (ConfigSet "health.on_mutation" "refuse")))
    xRef <- addIssue "Refuse dependent" "ready" ["task"]
    yRef <- addIssue "Refuse parked" "backlog" ["task"]
    assertEqual "refuse mode blocks link to parked without --force" 6 =<< runGremlin
      (GremlinRequest opts (Issue (IssueLink True xRef "depends-on" yRef False)))
    assertEqual "refuse mode allows link with --force" 0 =<< runGremlin
      (GremlinRequest opts (Issue (IssueLink True xRef "depends-on" yRef True)))

    xEd <- addIssue "Edit dependent" "ready" ["task"]
    yEd <- addIssue "Edit prereq" "ready" ["task"]
    void (run (Issue (IssueLink True xEd "depends-on" yEd False)))
    assertEqual "refuse mode blocks edit Y --status backlog without --force" 6 =<< runGremlin
      (GremlinRequest opts (Issue (IssueEdit yEd Nothing Nothing Nothing (Just "backlog") False)))
    assertEqual "refuse mode allows edit with --force" 0 =<< runGremlin
      (GremlinRequest opts (Issue (IssueEdit yEd Nothing Nothing Nothing (Just "backlog") True)))

    -- Export JSON includes tags, relations, claims, unblocks_count
    let exportPath = directory </> "export.json"
    assertEqual "export json succeeds" 0 =<< runGremlin
      (GremlinRequest opts (Export OutputJson (Just exportPath)))
    expBytes <- BS.readFile exportPath
    expVal <- either (ioError . userError) pure (decodeJsonStrict expBytes :: Either String Value)
    expIssues <- jsonArray "issues" expVal
    case expIssues of
      firstExp : _ -> do
        assert "export json issue has tags" (isJust (jsonField "tags" firstExp))
        assert "export json issue has relations" (isJust (jsonField "relations" firstExp))
        assert "export json issue has claims" (isJust (jsonField "claims" firstExp))
        assert "export json issue has unblocks_count" (isJust (jsonField "unblocks_count" firstExp))
      [] -> ioError (userError "expected exported issues")

    -- Lease-ref bloat warning fires when threshold reached (1 lease ref exists from y1 claim/release)
    void (run (Config (ConfigSet "health.lease_ref_warning_threshold" "1")))
    hBloat <- run (Issue (IssueHealth (TagFilter [] Nothing) Nothing ExcludeArchived False))
    hBloatFindings <- jsonArray "findings" hBloat
    assert "leases.ref-bloat warning fires at threshold" (any (hasCode "leases.ref-bloat") hBloatFindings)

    -- Defensive pure cycle detection test
    let mkPure iid st deps = HealthIssue iid iid st False False Set.empty deps Nothing []
        cycGraph = HealthGraph
          (Map.fromList [("a", mkPure "a" "ready" ["b"]), ("b", mkPure "b" "ready" ["a"])]) 0 0
        cycRep = analyzeHealth defaultRepoConfig cycGraph
    assert "pure analyzer catches defensive cycles"
      (any ((== "cycle") . findingCode) (reportFindings cycRep))
 where
  jsonArray :: Aeson.Key -> Value -> IO [Value]
  jsonArray key val = case jsonField key val of
    Just (Aeson.Array arr) -> pure (foldr (:) [] arr)
    _ -> ioError (userError ("expected JSON array field: " <> show key))
  hasCode expected val = jsonField "code" val == Just (Aeson.String expected)
  hasRoot expected val = jsonField "root" val == Just (Aeson.String expected)

testDependencyHealthScale :: IO ()
testDependencyHealthScale = do
  let nIssues = 2000 :: Int
      issueId :: Int -> Text.Text
      issueId i = Text.pack ("issue-" <> show i)
      mkIssue i =
        let st
              | i == 0 = "backlog"
              | i `mod` 250 == 0 = "blocked"
              | i `mod` 10 == 0 = "done"
              | otherwise = "ready"
            tags = if i `mod` 250 == 0 && i > 0 then Set.singleton "decision" else Set.singleton "task"
            -- ~3000 forward DAG edges (each node > 0 gets 1-2 prerequisites with lower index)
            deps =
              [ issueId (i - 1) | i > 0 ] <>
              [ issueId (i `div` 2) | i > 1, even i ]
        in (issueId i, HealthIssue (issueId i) (issueId i) st False False tags deps Nothing [])
      graph = HealthGraph (Map.fromList [mkIssue i | i <- [0 .. nIssues - 1]]) 0 0
  t0 <- getCurrentTime
  let report = analyzeHealth defaultRepoConfig graph
      impacts = computeUnblocksCounts graph
  _ <- evaluate (length (reportFindings report) + Map.size impacts)
  t1 <- getCurrentTime
  let graphAfter = virtLink True (issueId 1999) (issueId 0) graph
      delta = diffHealthFindings
        (analyzeHealthFiltered defaultRepoConfig Nothing False False graph)
        (analyzeHealthFiltered defaultRepoConfig Nothing False False graphAfter)
  _ <- evaluate (length delta)
  t2 <- getCurrentTime
  let fullMs = realToFrac (diffUTCTime t1 t0) * (1000 :: Double)
      mutMs = realToFrac (diffUTCTime t2 t1) * (1000 :: Double)
  assert ("2000-issue health analysis under 500ms (got " <> show fullMs <> "ms)") (fullMs < 500)
  assert ("2000-issue mutation check under 100ms (got " <> show mutMs <> "ms)") (mutMs < 100)

testWebAutolinksAndCommits :: IO ()
testWebAutolinksAndCommits = withScratch "web-autolinks" $ \directory -> do
  -- 1. Commit resolution on a scratch Git repo (includes real commits, excludes Gremlin internal event commits & missing hashes)
  callProcess "git" ["-C", directory, "init", "-q"]
  callProcess "git" ["-C", directory, "config", "user.name", "Tester"]
  callProcess "git" ["-C", directory, "config", "user.email", "tester@example.com"]
  writeFile (directory </> "README.md") "# Demo\n"
  callProcess "git" ["-C", directory, "add", "README.md"]
  callProcess "git" ["-C", directory, "commit", "-q", "-m", "Add demo readme"]
  repo <- discoverRepository (Just directory)
  realFullSha <- Text.strip <$> gitText repo ["rev-parse", "HEAD"]
  let realShortSha = Text.take 8 realFullSha
  internalSha <- writeRefDocument repo "refs/gremlin/data/test" "{}"
  let internalShort = Text.take 8 internalSha
  resolved <- resolveCommitSummaries repo [realShortSha, realFullSha, internalShort, internalSha, "deadbeef"]
  assertEqual "short real commit resolves" (Just (CommitSummary realFullSha "Add demo readme")) (Map.lookup realShortSha resolved)
  assertEqual "full real commit resolves" (Just (CommitSummary realFullSha "Add demo readme")) (Map.lookup realFullSha resolved)
  assertEqual "internal gremlin event commit is excluded" Nothing (Map.lookup internalShort resolved)
  assertEqual "internal gremlin event full SHA is excluded" Nothing (Map.lookup internalSha resolved)
  assertEqual "missing hex token is excluded" Nothing (Map.lookup "deadbeef" resolved)

  -- 2. Markdown autolink rendering for bare URLs, issue/doc hashes, gremlin:/ paths, repo Markdown files, and commits
  let issueId = "29eb6475111122223333444455556666"
      docId = "888a9a5af765008a0e8da971c1d84818"
      resolver = defaultMarkdownLink
        { mdRefPrefixes = Map.fromList
            [ (Text.take 8 issueId, IssueRef issueId "Auth middleware")
            , (Text.take 8 docId, DocRef docId "Access Control" "gremlin:/research/access-control.md")
            ]
        , mdDocPaths = Map.fromList
            [ ("gremlin:/research/access-control.md", (docId, "Access Control"))
            ]
        , mdRepoMarkdown = Set.fromList ["docs/guide.md", "README.md"]
        , mdCommits = resolved
        , mdAutolinks = True
        }
      sample = Text.unlines
        [ "Saved comparison in gremlin:/research/access-control.md (document 888a9a5af765008a0e8da971c1d84818)."
        , "Also check `gremlin:/research/access-control.md#enforcement`, `888a9a5a`, `29eb6475`, and gremlin:29eb6475."
        , "See docs/guide.md#install and `README.md`, but not src/Main.hs:42."
        , "External URLs: https://example.test/docs. (and https://en.wikipedia.org/wiki/Foo_(bar))."
        , "Implemented in " <> realShortSha <> " and `" <> realFullSha <> "`; ignore deadbeef and " <> internalShort <> "."
        , "No nested links: [see 29eb6475 and https://example.test](https://outer.test)."
        ]
      rendered = renderMarkdownWith resolver sample
      has needle = Text.isInfixOf needle rendered
  assert ("bare gremlin:/ path links to doc: " <> Text.unpack rendered)
    (has ("<a class='doc-ref-link' href='/doc/" <> docId <> "' title='Document: Access Control'><code>gremlin:/research/access-control.md</code></a>"))
  assert "bare doc full hash links to doc"
    (has ("href='/doc/" <> docId <> "' title='Document: Access Control (gremlin:/research/access-control.md)'><code>888a9a5af765008a0e8da971c1d84818</code></a>"))
  assert "backticked gremlin:/ path with fragment links to doc"
    (has ("href='/doc/" <> docId <> "#enforcement' title='Document: Access Control'><code>gremlin:/research/access-control.md#enforcement</code></a>"))
  assert "backticked short doc hash links to doc"
    (has ("href='/doc/" <> docId <> "' title='Document: Access Control (gremlin:/research/access-control.md)'><code>888a9a5a</code></a>"))
  assert "backticked short issue hash links to issue"
    (has ("href='/issue/" <> issueId <> "' title='Issue: Auth middleware'><code>29eb6475</code></a>"))
  assert "bare gremlin:<hash> links to issue"
    (has ("href='/issue/" <> issueId <> "' title='Issue: Auth middleware'><code>gremlin:29eb6475</code></a>"))
  assert "bare repo Markdown path with fragment links to /file"
    (has "href='/file?path=docs%2Fguide.md#install' title='Repository file: docs/guide.md'><code>docs/guide.md#install</code></a>")
  assert "backticked repo Markdown path links to /file"
    (has "href='/file?path=README.md' title='Repository file: README.md'><code>README.md</code></a>")
  assert "non-Markdown source path is not autolinked"
    (not (has "href='/file?path=src"))
  assert "bare URL trims trailing period"
    (has "<a href='https://example.test/docs' rel='noreferrer' target='_blank'>https://example.test/docs</a>.")
  assert "bare URL preserves balanced parens and trims outer paren+period"
    (has "<a href='https://en.wikipedia.org/wiki/Foo_(bar)' rel='noreferrer' target='_blank'>https://en.wikipedia.org/wiki/Foo_(bar)</a>).")
  assert "bare verified commit SHA links to /commit"
    (has ("<a class='commit-ref-link' href='/commit/" <> realFullSha <> "' title='Commit: Add demo readme'><code>" <> realShortSha <> "</code></a>"))
  assert "backticked verified commit SHA links to /commit"
    (has ("<a class='commit-ref-link' href='/commit/" <> realFullSha <> "' title='Commit: Add demo readme'><code>" <> realFullSha <> "</code></a>"))
  assert "unknown hex token stays plain text"
    (not (has "/commit/deadbeef") && has "ignore deadbeef")
  assert "internal gremlin commit SHA stays plain text"
    (not (has ("/commit/" <> internalSha)))
  assert "no nested <a> inside explicit Markdown link label"
    (has "<a href='https://outer.test' rel='noreferrer' target='_blank'>see 29eb6475 and https://example.test</a>")

  -- 3. Gremlin path fallback without scheme & missing-file-link styling
  let resolverMissing = resolver
        { mdLink = \t -> if t == "README.md" then Just "/file?path=README.md" else Nothing
        , mdMissingFileLink = \t -> if t == "docs/missing.md" then Just ("/file?path=docs%2Fmissing.md", t) else Nothing
        }
      renderedMissing = renderMarkdownWith resolverMissing
        "Check research/access-control.md and [plan](docs/missing.md)."
  assert "bare path without gremlin:/ falls back to matching gremlin doc"
    (Text.isInfixOf ("href='/doc/" <> docId <> "' title='Document: Access Control'><code>research/access-control.md</code></a>") renderedMissing)
  assert "missing explicit markdown link gets missing-file-link class"
    (Text.isInfixOf "<a class='missing-file-link' href='/file?path=docs%2Fmissing.md'" renderedMissing)

  -- 4. Smart /file fallbacks: other local branch, git rename/delete history, and linked worktree discovery
  -- 4a. File committed only on another local branch
  callProcess "git" ["-C", directory, "checkout", "-q", "-b", "feat/plans"]
  createDirectoryIfMissing True (directory </> "docs" </> "plans")
  writeFile (directory </> "docs" </> "plans" </> "scalarization.md") "# Scalarization plan\n"
  callProcess "git" ["-C", directory, "add", "docs/plans/scalarization.md"]
  callProcess "git" ["-C", directory, "commit", "-q", "-m", "Add scalarization plan"]
  callProcess "git" ["-C", directory, "checkout", "-q", "-"]
  branchHits <- findPathInLocalBranches repo "docs/plans/scalarization.md"
  assertEqual "file found on other local branch" ["feat/plans"] (map fst branchHits)

  -- 4b. File renamed in Git history
  writeFile (directory </> "old_note.md") "# Old Note\nLine 1\nLine 2\nLine 3\n"
  callProcess "git" ["-C", directory, "add", "old_note.md"]
  callProcess "git" ["-C", directory, "commit", "-q", "-m", "Add old note"]
  callProcess "git" ["-C", directory, "mv", "old_note.md", "new_note.md"]
  callProcess "git" ["-C", directory, "commit", "-q", "-m", "Rename old note"]
  renameHist <- findPathInGitHistory repo "old_note.md"
  case renameHist of
    Just (HistoryRenamed _ _ _ newPath) -> assertEqual "rename target detected" "new_note.md" newPath
    other -> ioError (userError ("expected HistoryRenamed, got: " <> show other))

  -- 4c. File deleted in Git history
  writeFile (directory </> "ephemeral.md") "# Ephemeral\n"
  callProcess "git" ["-C", directory, "add", "ephemeral.md"]
  callProcess "git" ["-C", directory, "commit", "-q", "-m", "Add ephemeral"]
  callProcess "git" ["-C", directory, "rm", "-q", "ephemeral.md"]
  callProcess "git" ["-C", directory, "commit", "-q", "-m", "Delete ephemeral"]
  delHist <- findPathInGitHistory repo "ephemeral.md"
  case delHist of
    Just (HistoryDeleted _ _ _ subj) -> assertEqual "delete commit detected" "Delete ephemeral" subj
    other -> ioError (userError ("expected HistoryDeleted, got: " <> show other))

  -- 4d. Linked sibling worktree discovery (excludes current checkout, uses opaque key)
  withScratch "web-worktree" $ \wtParent -> do
    let wtDir = wtParent </> "wt-agent"
    callProcess "git" ["-C", directory, "worktree", "add", "-q", wtDir, "feat/plans"]
    wts <- listLinkedWorktrees repo
    assertEqual "one sibling worktree discovered" 1 (length wts)
    case wts of
      [wt] -> do
        assertEqual "worktree label" "wt-agent" (worktreeLabel wt)
        assertEqual "worktree branch" (Just "feat/plans") (worktreeBranch wt)
        assert "worktree key does not expose absolute path" (not ("/" `Text.isInfixOf` worktreeKey wt))
      _ -> pure ()
    callProcess "git" ["-C", directory, "worktree", "remove", "--force", wtDir]

  -- 5. Backlinks ("Mentioned in") and global quick-jump search (/api/search)
  withDatabase (directory </> "backlinks-search.sqlite3") Nothing $ \db -> do
    initializeSchema db
    let issueA = "aaaa1111222233334444555566667777"
        issueB = "bbbb1111222233334444555566667777"
        docA = "cccc1111222233334444555566667777"
        docB = "dddd1111222233334444555566667777"
        docAPath = "gremlin:/research/access-control.md"
        docBPath = "gremlin:/plans/overview.md"
    execute db
      "INSERT INTO issues(id,title,body,status,revision,created_at,updated_at) VALUES (?,?,?,?,?,?,?)"
      [SqlText issueA, SqlText "Add auth middleware", SqlText ("See " <> docAPath <> " and self aaaa1111."), SqlText "ready", SqlText "r1", SqlText "2026-11-29T10:00:00Z", SqlText "2026-11-29T12:00:00Z"]
    execute db
      "INSERT INTO issues(id,title,body,status,revision,created_at,updated_at) VALUES (?,?,?,?,?,?,?)"
      [SqlText issueB, SqlText "Scalarization runtime pass", SqlText "Follow-up on aaaa1111 after review.", SqlText "in_progress", SqlText "r2", SqlText "2026-11-29T11:00:00Z", SqlText "2026-11-29T13:00:00Z"]
    execute db "INSERT INTO issue_tags(issue_id,tag) VALUES (?,?)" [SqlText issueA, SqlText "security"]
    execute db "INSERT INTO issue_tags(issue_id,tag) VALUES (?,?)" [SqlText issueB, SqlText "runtime"]
    execute db
      "INSERT INTO issue_comments(id,issue_id,body,actor,created_at) VALUES (?,?,?,?,?)"
      [SqlText "c1", SqlText issueA, SqlText ("Confirmed details in " <> docA <> "."), SqlText "agent", SqlText "2026-11-29T12:30:00Z"]
    execute db
      "INSERT INTO issue_comments(id,issue_id,body,actor,created_at) VALUES (?,?,?,?,?)"
      [SqlText "c2", SqlText issueB, SqlText ("Not a real match: xcccc1111y, real match: gremlin:cccc1111."), SqlText "agent", SqlText "2026-11-29T13:30:00Z"]
    execute db
      "INSERT INTO documents(id,path,title,content,revision,updated_at) VALUES (?,?,?,?,?,?)"
      [SqlText docA, SqlText docAPath, SqlText "Access Control", SqlText "Spec for auth middleware.", SqlText "d1", SqlText "2026-11-29T09:00:00Z"]
    execute db
      "INSERT INTO documents(id,path,title,content,revision,updated_at) VALUES (?,?,?,?,?,?)"
      [SqlText docB, SqlText docBPath, SqlText "Runtime Overview", SqlText ("References " <> docAPath <> " and issue " <> Text.take 8 issueA <> "."), SqlText "d2", SqlText "2026-11-29T14:00:00Z"]
    execute db "INSERT INTO search_index(entity_type,entity_id,title,body) VALUES ('issue',?,?,?)"
      [SqlText issueA, SqlText "Add auth middleware", SqlText ("See " <> docAPath <> " and self aaaa1111.")]
    execute db "INSERT INTO search_index(entity_type,entity_id,title,body) VALUES ('issue',?,?,?)"
      [SqlText issueB, SqlText "Scalarization runtime pass", SqlText "Follow-up on aaaa1111 after review."]
    execute db "INSERT INTO search_index(entity_type,entity_id,title,body) VALUES ('doc',?,?,?)"
      [SqlText docA, SqlText "Access Control", SqlText "Spec for auth middleware."]
    execute db "INSERT INTO search_index(entity_type,entity_id,title,body) VALUES ('doc',?,?,?)"
      [SqlText docB, SqlText "Runtime Overview", SqlText ("References " <> docAPath <> " and issue " <> Text.take 8 issueA <> ".")]

    -- Backlinks for docA: mentioned by issueA (description & 1 comment), issueB (comment), and docB (document); excludes docA itself
    docBacklinks <- findBacklinks db "doc" docA (Just docAPath)
    assertEqual "doc backlink count" 3 (length docBacklinks)
    assert "issueA deduplicates body + comment mention"
      (any (\case IssueBacklink iid _ _ _ orig _ _ -> iid == issueA && issueBacklinkOriginText orig == "description & comment"; _ -> False) docBacklinks)
    assert "issueB comment mention found"
      (any (\case IssueBacklink iid _ _ _ orig _ _ -> iid == issueB && issueBacklinkOriginText orig == "comment"; _ -> False) docBacklinks)
    assert "docB document mention found"
      (any (\case DocBacklink did _ _ _ _ _ -> did == docB; _ -> False) docBacklinks)

    -- Backlinks for issueA: mentioned by issueB and docB, NOT by issueA itself
    issueBacklinks <- findBacklinks db "issue" issueA Nothing
    assertEqual "issue backlink count (self excluded)" 2 (length issueBacklinks)
    assert "issueA does not self-backlink"
      (not (any (\case IssueBacklink iid _ _ _ _ _ _ -> iid == issueA; _ -> False) issueBacklinks))

    -- Global quick-jump search (/api/search)
    let repoMd = ["README.md", "docs/plans/scalarization_review.md"]
    emptyRes <- searchWorkspaceResults repo db repoMd ""
    assert "empty search returns default jump suggestions" (length emptyRes >= 4)
    scalarRes <- searchWorkspaceResults repo db repoMd "scalar"
    assert "search finds matching issue" (any (\v -> jsonField "kind" v == Just (Aeson.String "issue") && jsonField "id" v == Just (Aeson.String issueB)) scalarRes)
    assert "search finds matching repo markdown file" (any (\v -> jsonField "kind" v == Just (Aeson.String "file") && jsonField "id" v == Just (Aeson.String "docs/plans/scalarization_review.md")) scalarRes)
    tagRes <- searchWorkspaceResults repo db repoMd "#sec"
    assert "search finds matching tag with leading #" (any (\v -> jsonField "kind" v == Just (Aeson.String "tag") && jsonField "id" v == Just (Aeson.String "security")) tagRes)
    docRes <- searchWorkspaceResults repo db repoMd "access-control"
    assert "search finds matching gremlin doc" (any (\v -> jsonField "kind" v == Just (Aeson.String "doc") && jsonField "id" v == Just (Aeson.String docA)) docRes)
    commitRes <- searchWorkspaceResults repo db repoMd realShortSha
    assert "search resolves verified commit SHA" (any (\v -> jsonField "kind" v == Just (Aeson.String "commit") && jsonField "id" v == Just (Aeson.String realFullSha)) commitRes)

    -- 6. Phase A: Repo file indexing (TierProse docs + TierCode source code) & commit backlinks
    assertEqual "classify .md as TierProse" (Just TierProse) (classifyRepoFile "docs/notes.md")
    assertEqual "classify .txt as TierProse" (Just TierProse) (classifyRepoFile "TODO.txt")
    assertEqual "classify .hs as TierCode" (Just TierCode) (classifyRepoFile "src/Auth.hs")
    assertEqual "classify Makefile as TierCode" (Just TierCode) (classifyRepoFile "Makefile")
    assertEqual "skip lockfile" Nothing (classifyRepoFile "package-lock.json")
    assertEqual "skip minified js" Nothing (classifyRepoFile "web/app.min.js")
    assertEqual "skip node_modules" Nothing (classifyRepoFile "node_modules/pkg/index.js")
    assertEqual "skip binary png" Nothing (classifyRepoFile "img/logo.png")

    -- Commit backlinks via Gremlin issues/comments/docs + creation_commit
    let commit7 = Text.take 7 realFullSha
    execute db
      "UPDATE issues SET creation_commit=? WHERE id=?"
      [SqlText realFullSha, SqlText issueA]
    execute db
      "INSERT INTO issue_comments(id,issue_id,body,actor,created_at) VALUES (?,?,?,?,?)"
      [SqlText "c3", SqlText issueB, SqlText ("Landed fix in commit " <> commit7 <> "."), SqlText "agent", SqlText "2026-11-29T14:30:00Z"]
    commitBls <- findBacklinks db "commit" realFullSha Nothing
    assert "commit backlink includes creation_commit issue"
      (any (\case IssueBacklink iid _ _ _ orig _ _ -> iid == issueA && issueBacklinkOriginText orig == "creation commit"; _ -> False) commitBls)
    assert "commit backlink includes 7-char SHA mention in comment"
      (any (\case IssueBacklink iid _ _ _ orig _ _ -> iid == issueB && issueBacklinkOriginText orig == "comment"; _ -> False) commitBls)

    -- Repo file index: Tier 1 (.md, .txt) + Tier 2 (.hs), skipping lockfile & binary
    createDirectoryIfMissing True (directory </> "docs")
    createDirectoryIfMissing True (directory </> "src")
    writeFile (directory </> "docs" </> "notes.md")
      ("# Notes\nSee " <> Text.unpack docAPath <> " and issue aaaa1111 and commit " <> Text.unpack commit7 <> ".\n")
    writeFile (directory </> "TODO.txt")
      ("TODO: follow up on gremlin:" <> Text.unpack (Text.take 8 issueA) <> "\n")
    writeFile (directory </> "src" </> "Auth.hs")
      ("-- TODO(gremlin:aaaa1111): verify commit " <> Text.unpack commit7 <> "\nmodule Auth where\n")
    writeFile (directory </> "package-lock.json") ("{\"note\": \"aaaa1111\"}\n")
    BS.writeFile (directory </> "src" </> "fake.hs") (BS.pack [0, 1, 2, 3] <> "aaaa1111")
    callProcess "git" ["-C", directory, "add", "docs/notes.md", "TODO.txt", "src/Auth.hs", "package-lock.json", "src/fake.hs"]
    callProcess "git" ["-C", directory, "commit", "-q", "-m", "Add indexed files"]

    scanned1 <- refreshRepoFileIndex repo db
    assert "initial refresh scans tier 1 & tier 2 files" (scanned1 >= 3)
    issueFileHits <- queryFileMentions repo "issue" issueA
    assert "issue mention found in docs/notes.md" (any ((== "docs/notes.md") . fileMentionPath) issueFileHits)
    assert "issue mention found in TODO.txt" (any ((== "TODO.txt") . fileMentionPath) issueFileHits)
    assert "issue mention found in src/Auth.hs" (any ((== "src/Auth.hs") . fileMentionPath) issueFileHits)
    assert "lockfile is not indexed" (not (any ((== "package-lock.json") . fileMentionPath) issueFileHits))
    assert "binary NUL file is not indexed" (not (any ((== "src/fake.hs") . fileMentionPath) issueFileHits))
    docFileHits <- queryFileMentions repo "doc" docA
    assert "doc gremlin:/ path mention found in docs/notes.md" (any ((== "docs/notes.md") . fileMentionPath) docFileHits)
    commitFileHits <- queryFileMentions repo "commit" realFullSha
    assert "commit 7-char mention normalized to full SHA in docs/notes.md" (any ((== "docs/notes.md") . fileMentionPath) commitFileHits)
    assert "commit 7-char mention found in src/Auth.hs" (any ((== "src/Auth.hs") . fileMentionPath) commitFileHits)

    -- Incremental no-op: second run scans 0 files
    scanned2 <- refreshRepoFileIndex repo db
    assertEqual "unchanged repo rescans 0 files" 0 scanned2

    -- Dirty file edit rescans only that file
    writeFile (directory </> "src" </> "Auth.hs")
      ("-- updated: mentions bbbb1111 now\nmodule Auth where\n")
    scanned3 <- refreshRepoFileIndex repo db
    assertEqual "dirty edit rescans only 1 file" 1 scanned3
    issueBHits <- queryFileMentions repo "issue" issueB
    assert "dirty edit picked up new issueB mention" (any ((== "src/Auth.hs") . fileMentionPath) issueBHits)

    -- File removal prunes mentions
    callProcess "git" ["-C", directory, "rm", "-q", "TODO.txt"]
    callProcess "git" ["-C", directory, "commit", "-q", "-m", "Remove TODO.txt"]
    _ <- refreshRepoFileIndex repo db
    issueHitsAfterDel <- queryFileMentions repo "issue" issueA
    assert "deleted TODO.txt pruned from file mentions" (not (any ((== "TODO.txt") . fileMentionPath) issueHitsAfterDel))

    -- Commit-dump noise guard (> 15 distinct commits on a single line skipped, Gremlin ref kept)
    let fakeCommits = [Text.pack (show (1000000 + i) <> replicate 33 'a') | i <- [1 .. 20 :: Int]]
    noisyMatcher <- buildRepoRefMatcher [("issue", issueA)] [] fakeCommits
    let noisyLine = "git log dump: " <> Text.unwords (map (Text.take 8) fakeCommits) <> " and aaaa1111"
        noisyHits = scanLineMentions noisyMatcher noisyLine
    assert "noise guard drops commits from 20-commit dump line" (not (any (\(t, _, _) -> t == "commit") noisyHits))
    assert "noise guard preserves Gremlin issue hit on same line" (any (\(t, tid, _) -> t == "issue" && tid == issueA) noisyHits)

    -- 7. Phase B: Local conversation indexer (Codex + Claude Code, byte-offset tailing, subagent folding, self-healing peek)
    assert "default config enables repo conversations" (isRepoConversationsEnabled defaultConversationConfig "repo-1")
    assert "global opt-out disables repo conversations"
      (not (isRepoConversationsEnabled (defaultConversationConfig {convEnabled = False}) "repo-1"))
    assert "per-repo opt-out disables only that repo"
      (not (isRepoConversationsEnabled (defaultConversationConfig {convDisabledRepos = ["repo-1"]}) "repo-1") &&
       isRepoConversationsEnabled (defaultConversationConfig {convDisabledRepos = ["repo-1"]}) "repo-2")
    assertEqual "encodeClaudeProjectDir matches Claude convention"
      "-Users-wabbit-ws-app-gremlin" (encodeClaudeProjectDir "/Users/wabbit/ws/app-gremlin")
    assertEqual "encodeClaudeProjectDir encodes Windows drive colons and backslashes"
      "C--Users-dev-repo" (encodeClaudeProjectDir "C:\\Users\\dev\\repo")

    withScratch "conv-phase-b" $ \convRoot -> withTemporaryHome (convRoot </> "home") $ do
      canonRepoRoot <- canonicalizePath directory
      let idxPath = convRoot </> "conversations-index.sqlite3"
          codexDir = convRoot </> "codex"
          claudeDir = convRoot </> "claude"
          testRepoId = "test-repo-conv-1"
          srcPaths = ConversationSourcePaths idxPath codexDir claudeDir (convRoot </> "ag") (convRoot </> "t3") 0
      createDirectoryIfMissing True codexDir
      createDirectoryIfMissing True claudeDir

      -- 7a. Codex fixture: state_5.sqlite + interactive parent + spawned subagent + excluded exec/guardian/other-repo threads
      let cxParentRollout = codexDir </> "parent.jsonl"
          cxSubRollout = codexDir </> "sub.jsonl"
          cxExecRollout = codexDir </> "exec.jsonl"
          cxGuardRollout = codexDir </> "guardian.jsonl"
          cxOtherRollout = codexDir </> "other.jsonl"
      writeFile cxParentRollout $ unlines
        [ "{\"type\":\"session_meta\",\"timestamp\":\"2026-11-29T10:00:00Z\",\"payload\":{\"cwd\":" <> show canonRepoRoot <> "}}"
        , "{\"type\":\"response_item\",\"ordinal\":0,\"timestamp\":\"2026-11-29T10:00:05Z\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"<environment_context><cwd>/tmp</cwd><note>bbbb1111</note></environment_context>\"}]}}"
        , "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-29T10:04:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Please investigate auth middleware.\"}]}}"
        , "{\"type\":\"response_item\",\"ordinal\":2,\"timestamp\":\"2026-11-29T10:04:30Z\",\"payload\":{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Thinking privately about bbbb1111 while checking auth.\"}]}}"
        , "{\"type\":\"response_item\",\"ordinal\":3,\"timestamp\":\"2026-11-29T10:04:45Z\",\"payload\":{\"type\":\"function_call\",\"name\":\"exec_command\",\"arguments\":\"{\\\"cmd\\\":\\\"git status\\\"}\"}}"
        , "{\"type\":\"response_item\",\"ordinal\":4,\"timestamp\":\"2026-11-29T10:05:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"Investigated issue aaaa1111 and commit " <> Text.unpack commit7 <> ".\"}}"
        ]
      writeFile cxSubRollout $ unlines
        [ "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-29T10:06:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"Subagent verified aaaa1111.\"}}"
        ]
      writeFile cxExecRollout $ unlines
        [ "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-29T10:06:30Z\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"Headless codex exec review mentioning aaaa1111.\"}}"
        ]
      writeFile cxGuardRollout $ unlines
        [ "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-29T10:06:45Z\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"Guardian review mentioning aaaa1111.\"}}"
        ]
      writeFile cxOtherRollout $ unlines
        [ "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-29T10:07:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"Other repo aaaa1111.\"}}"
        ]
      withDatabase (codexDir </> "state_5.sqlite") Nothing $ \cxDb -> do
        initializeCodexThreads cxDb
        execute cxDb
          "CREATE TABLE thread_spawn_edges (parent_thread_id TEXT, child_thread_id TEXT, status TEXT)" []
        execute cxDb
          "INSERT INTO threads VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
          [ SqlText "cx-parent", SqlText (Text.pack cxParentRollout), SqlInteger 1795946400, SqlInteger 1795946400000
          , SqlInteger 1795946700, SqlInteger 1795946700000, SqlInteger 1795946800000, SqlText (Text.pack canonRepoRoot)
          , SqlText "Auth middleware work", SqlNull, SqlText "fix auth", SqlInteger 0, SqlInteger 1
          , SqlText "feat/auth", SqlNull, SqlNull, SqlText "gpt-5", SqlInteger 4200, SqlNull, SqlNull
          , SqlText "vscode", SqlText "user"
          ]
        execute cxDb
          "INSERT INTO threads VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
          [ SqlText "cx-sub", SqlText (Text.pack cxSubRollout), SqlInteger 1795946460, SqlInteger 1795946460000
          , SqlInteger 1795946760, SqlInteger 1795946760000, SqlNull, SqlText (Text.pack canonRepoRoot)
          , SqlText "Worker subagent", SqlNull, SqlText "check tests", SqlInteger 0, SqlInteger 0
          , SqlText "feat/auth", SqlNull, SqlNull, SqlText "gpt-5", SqlInteger 900, SqlText "cx-parent", SqlText "worker"
          , SqlText "{\"subagent\":{\"thread_spawn\":{\"parent_thread_id\":\"cx-parent\",\"depth\":1}}}", SqlText "subagent"
          ]
        execute cxDb
          "INSERT INTO threads VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
          [ SqlText "cx-exec", SqlText (Text.pack cxExecRollout), SqlInteger 1795946460, SqlInteger 1795946460000
          , SqlInteger 1795946760, SqlInteger 1795946760000, SqlNull, SqlText (Text.pack canonRepoRoot)
          , SqlText "Headless review", SqlNull, SqlText "review", SqlInteger 0, SqlInteger 0
          , SqlText "master", SqlNull, SqlNull, SqlText "gpt-5", SqlInteger 100, SqlNull, SqlNull
          , SqlText "exec", SqlText "user"
          ]
        execute cxDb
          "INSERT INTO threads VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
          [ SqlText "cx-guard", SqlText (Text.pack cxGuardRollout), SqlInteger 1795946460, SqlInteger 1795946460000
          , SqlInteger 1795946760, SqlInteger 1795946760000, SqlNull, SqlText (Text.pack canonRepoRoot)
          , SqlText "Guardian", SqlNull, SqlText "guard", SqlInteger 0, SqlInteger 0
          , SqlText "master", SqlNull, SqlNull, SqlText "gpt-5", SqlInteger 100, SqlNull, SqlNull
          , SqlText "{\"subagent\":{\"other\":\"guardian\"}}", SqlText "guardian_review"
          ]
        execute cxDb
          "INSERT INTO threads VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
          [ SqlText "cx-other", SqlText (Text.pack cxOtherRollout), SqlInteger 1795946460, SqlInteger 1795946460000
          , SqlInteger 1795946760, SqlInteger 1795946760000, SqlNull, SqlText "/tmp/totally-unrelated-repo"
          , SqlText "Unrelated", SqlNull, SqlText "hi", SqlInteger 0, SqlInteger 0
          , SqlNull, SqlNull, SqlNull, SqlNull, SqlNull, SqlNull, SqlNull
          , SqlText "vscode", SqlText "user"
          ]
        execute cxDb "INSERT INTO thread_spawn_edges VALUES ('cx-parent','cx-sub','completed')" []

      -- 7b. Claude Code fixture: live session (UUID for claude://resume) + nested interactive session (separate) + sidechain subagent (folded)
      let claudeMainUuid = "11111111-2222-3333-4444-555555555555"
          claudeProjDir = claudeDir </> "projects" </> Text.unpack (encodeClaudeProjectDir canonRepoRoot)
          claudeSubDir = claudeProjDir </> Text.unpack claudeMainUuid </> "subagents"
          claudeSessDir = claudeDir </> "sessions"
      createDirectoryIfMissing True claudeSubDir
      createDirectoryIfMissing True claudeSessDir
      writeFile (claudeProjDir </> Text.unpack claudeMainUuid <> ".jsonl") $ unlines
        [ "{\"type\":\"custom-title\",\"customTitle\":\"Access control design\",\"timestamp\":\"2026-11-29T11:00:00Z\"}"
        , "{\"type\":\"user\",\"uuid\":\"u0\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"isMeta\":true,\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:00:10Z\",\"message\":{\"role\":\"user\",\"content\":\"<local-command-caveat>Injected caveat mentioning bbbb1111</local-command-caveat>\"}}"
        , "{\"type\":\"user\",\"uuid\":\"u0b\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:00:20Z\",\"message\":{\"role\":\"user\",\"content\":\"<system-reminder>Linked sessions reminder mentioning bbbb1111</system-reminder>\"}}"
        , "{\"type\":\"user\",\"uuid\":\"u1\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"gitBranch\":\"main\",\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:01:00Z\",\"message\":{\"role\":\"user\",\"content\":\"Review " <> Text.unpack docAPath <> " and issue aaaa1111\"}}"
        , "{\"type\":\"assistant\",\"uuid\":\"a0\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:01:30Z\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"Internal thought mentioning bbbb1111 should not be indexed.\"},{\"type\":\"tool_use\",\"name\":\"Read\",\"input\":{\"file_path\":\"src/Auth.hs\"}},{\"type\":\"text\",\"text\":\"Reviewed access control and verified aaaa1111.\"}]}}"
        , "{\"type\":\"user\",\"uuid\":\"u2n\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:01:45Z\",\"message\":{\"role\":\"user\",\"content\":\"<task-notification><task-id>b1xc7n9zv</task-id><status>completed</status><summary>Background command finished (exit code 0)</summary></task-notification>\"}}"
        , "{\"type\":\"assistant\",\"uuid\":\"a0b\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:01:55Z\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Background job succeeded for aaaa1111.\"}]}}"
        , "{\"type\":\"last-prompt\",\"lastPrompt\":\"tell me more\",\"timestamp\":\"2026-11-29T11:02:00Z\"}"
        ]
      writeFile (claudeProjDir </> "cl-nested.jsonl") $ unlines
        [ "{\"type\":\"user\",\"uuid\":\"u2\",\"sessionId\":\"cl-nested\",\"gitBranch\":\"main\",\"isSidechain\":false,\"timestamp\":\"2026-11-29T11:10:00Z\",\"message\":{\"role\":\"user\",\"content\":\"Interactive follow-up session on aaaa1111\"}}"
        ]
      writeFile (claudeSubDir </> "agent-side1.jsonl") $ unlines
        [ "{\"type\":\"assistant\",\"uuid\":\"a1\",\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"isSidechain\":true,\"timestamp\":\"2026-11-29T11:05:00Z\",\"message\":{\"role\":\"assistant\",\"content\":\"Sidechain checked aaaa1111\"}}"
        ]
      writeFile (claudeSessDir </> "12345.json")
        ("{\"sessionId\":\"" <> Text.unpack claudeMainUuid <> "\",\"status\":\"running\",\"updatedAt\":\"2026-11-29T11:15:00Z\"}\n")

      scannedConv1 <- refreshRepoConversationsWith defaultConversationConfig srcPaths repo db testRepoId []
      assert "initial conversation refresh scanned codex & claude files" (scannedConv1 >= 4)

      -- Verify issueA conversation mentions: cx-parent (with 1 folded subagent, cx-other excluded), claudeMainUuid (running, 1 folded sidechain), cl-nested (separate!)
      issueConvs <- queryConversationMentions (Just idxPath) testRepoId "issue" issueA
      assertEqual "3 top-level conversation mentions (subagents folded, unrelated excluded)" 3 (length issueConvs)
      assert "Codex parent folded its spawned subagent and exposes codex:// deeplink"
        (any (\cm -> cmSource cm == "codex" && cmConvId cm == "cx-parent" && cmSubagentCount cm == 1 && cmPinned cm && cmGitBranch cm == Just "feat/auth" && cmDeepLink cm == Just "codex://threads/cx-parent") issueConvs)
      assert "a parent's own mention stays the destination even when its subagent is more recent"
        (any (\cm -> cmConvId cm == "cx-parent" && cmMatchConvId cm == "cx-parent" && map clConvId (cmSubagents cm) == ["cx-sub"]) issueConvs)
      assert "Claude live session marked running with 1 folded sidechain and claude://resume deeplink"
        (any (\cm -> cmSource cm == "claude" && cmConvId cm == claudeMainUuid && cmStatus cm == "running" && cmSubagentCount cm == 1 && cmTitle cm == "Access control design" && cmDeepLink cm == Just ("claude://resume?session=" <> claudeMainUuid)) issueConvs)
      assert "Claude non-sidechain nested session stays separate"
        (any (\cm -> cmSource cm == "claude" && cmConvId cm == "cl-nested" && cmSubagentCount cm == 0 && cmDeepLink cm == Nothing) issueConvs)
      assert "Unrelated repo Codex thread excluded"
        (not (any ((== "cx-other") . cmConvId) issueConvs))
      assert "Headless codex exec thread excluded"
        (not (any ((== "cx-exec") . cmConvId) issueConvs))
      assert "Guardian review subagent excluded"
        (not (any ((== "cx-guard") . cmConvId) issueConvs))

      -- Verify thinking/reasoning blocks are NOT indexed as mentions
      thoughtOnlyConvs <- queryConversationMentions (Just idxPath) testRepoId "issue" issueB
      assertEqual "thinking and reasoning blocks do not create mentions" [] thoughtOnlyConvs

      -- Verify docA & commit mentions from conversations
      docConvs <- queryConversationMentions (Just idxPath) testRepoId "doc" docA
      assert "Claude mention of gremlin:/ doc path indexed" (any ((== claudeMainUuid) . cmConvId) docConvs)
      commitConvs <- queryConversationMentions (Just idxPath) testRepoId "commit" realFullSha
      assert "Codex mention of 7-char commit SHA normalized to full SHA" (any ((== "cx-parent") . cmConvId) commitConvs)

      -- Verify structured conversation turn loading (/conversation/<source>/<id>) for Codex and Claude
      cxDetailRes <- loadConversationDetail (Just idxPath) testRepoId "codex" "cx-parent" (Just ("issue", issueA)) False
      case cxDetailRes of
        Right d -> do
          assertEqual "Codex detail deeplink" (Just "codex://threads/cx-parent") (cdDeepLink d)
          assert "Codex detail has structured turn with prompt, thoughts, tool call, answer, and target match" $
            any (\t -> ctMatchesTarget t
              && maybe False ("Please investigate auth middleware." `Text.isInfixOf`) (ctUserPrompt t)
              && not (null (ctThoughts t))
              && any ((== "exec_command") . fst) (ctToolCalls t)
              && maybe False ("Investigated issue aaaa1111" `Text.isInfixOf`) (ctAssistantAnswer t)) (cdTurns d)
        Left err -> ioError (userError ("expected Codex detail Right, got: " <> Text.unpack err))

      clDetailRes <- loadConversationDetail (Just idxPath) testRepoId "claude" claudeMainUuid (Just ("issue", issueA)) False
      case clDetailRes of
        Right d -> do
          assertEqual "Claude detail deeplink" (Just ("claude://resume?session=" <> claudeMainUuid)) (cdDeepLink d)
          assertEqual "Claude skips isMeta and system-reminder, leaving 2 real turns" 2 (length (cdTurns d))
          assert "Claude detail turn 1 has user prompt, thoughts, tool call, answer, and target match" $
            any (\t -> ctTriggerKind t == "user" && ctMatchesTarget t
              && maybe False ("Review gremlin:/" `Text.isInfixOf`) (ctUserPrompt t)
              && any ("Internal thought" `Text.isInfixOf`) (ctThoughts t)
              && any ((== "Read") . fst) (ctToolCalls t)
              && maybe False ("Reviewed access control" `Text.isInfixOf`) (ctAssistantAnswer t)) (cdTurns d)
          assert "Claude task-notification decoded as task-notification trigger instead of raw XML user prompt" $
            any (\t -> ctTriggerKind t == "task-notification"
              && ctTriggerMeta t == Just "completed · task b1xc7n9zv"
              && ctUserPrompt t == Just "Background command finished (exit code 0)"
              && maybe False ("Background job succeeded" `Text.isInfixOf`) (ctAssistantAnswer t)) (cdTurns d)
        Left err -> ioError (userError ("expected Claude detail Right, got: " <> Text.unpack err))

      -- Incremental no-op: second refresh scans 0 files
      scannedConv2 <- refreshRepoConversationsWith defaultConversationConfig srcPaths repo db testRepoId []
      assertEqual "unchanged conversation files rescan 0 files" 0 scannedConv2

      -- Append a new line to Codex parent rollout -> incremental tail scans 1 file and increments mentionCount
      appendFile cxParentRollout
        "{\"type\":\"response_item\",\"ordinal\":3,\"timestamp\":\"2026-11-29T10:09:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":\"Double-checked aaaa1111 again.\"}}\n"
      scannedConv3 <- refreshRepoConversationsWith defaultConversationConfig srcPaths repo db testRepoId []
      assertEqual "appended rollout rescans only 1 file" 1 scannedConv3
      issueConvsAfterAppend <- queryConversationMentions (Just idxPath) testRepoId "issue" issueA
      assert "Codex mention count incremented via byte-offset tailing"
        (any (\cm -> cmConvId cm == "cx-parent" && cmMentionCount cm == 3) issueConvsAfterAppend)

      let refresh = refreshRepoConversationsWith defaultConversationConfig srcPaths repo db testRepoId []
          parentCount = do
            mentions <- queryConversationMentions (Just idxPath) testRepoId "issue" issueA
            pure [cmMentionCount m | m <- mentions, cmConvId m == "cx-parent"]
      -- The body is written before the closing braces and its line delimiter.
      appendFile cxParentRollout
        "{\"type\":\"response_item\",\"ordinal\":5,\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":\"Interrupted aaaa1111"
      void refresh
      assertEqual "an incomplete JSON record is invisible" [3] =<< parentCount
      assertEqual "unchanged incomplete tail is not rescanned" 0 =<< refresh
      appendFile cxParentRollout "\"}}"
      void refresh
      assertEqual "JSON without its line delimiter remains pending" [3] =<< parentCount
      appendFile cxParentRollout "\n"
      void refresh
      assertEqual "the completed record is indexed once" [4] =<< parentCount

      appendFile cxParentRollout
        "{\"type\":\"response_item\",\"ordinal\":6,\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":\"Concurrent refresh of aaaa1111.\"}}\n"
      start <- newEmptyMVar
      done <- newEmptyMVar
      let refreshFromAnotherConnection = do
            readMVar start
            withReadOnlyDatabase (directory </> "backlinks-search.sqlite3") $ \projection ->
              refreshRepoConversationsWith defaultConversationConfig srcPaths repo projection testRepoId []
      _ <- forkFinally refreshFromAnotherConnection (putMVar done)
      _ <- forkFinally refreshFromAnotherConnection (putMVar done)
      putMVar start ()
      first <- takeMVar done >>= either throwIO pure
      second <- takeMVar done >>= either throwIO pure
      assertEqual "only one concurrent refresh scans the appended record" 1 (first + second)
      assertEqual "concurrent refreshes count the record once" [5] =<< parentCount

      -- Fast O(1) peek + self-healing invalidation when file is shifted/compacted
      peek1 <- peekConversationMentionWith srcPaths repo db testRepoId "codex" "cx-parent" "issue" issueA
      case peek1 of
        Right p -> do
          assert "initial O(1) peek did not require healing" (not (peekHealed p))
          assert "initial peek content matches exact turn" ("Investigated issue aaaa1111" `Text.isInfixOf` peekContent p)
        Left err -> ioError (userError ("expected peek1 Right, got: " <> Text.unpack err))

      -- Shift offsets by prepending a new header line (simulates file rewrite/compaction)
      oldCxBody <- BS.readFile cxParentRollout
      BS.writeFile cxParentRollout ("{\"type\":\"world_state\",\"timestamp\":\"2026-11-29T09:59:00Z\",\"payload\":{}}\n" <> oldCxBody)
      let peek = peekConversationMentionWith srcPaths repo db testRepoId "codex" "cx-parent" "issue" issueA
          watermarks = withReadOnlyDatabase idxPath $ \indexDb ->
            query indexDb "SELECT * FROM source_watermarks WHERE source='codex'" []
      cursorsBefore <- watermarks
      -- In the same process, a writer handle prevents the repair from opening the file.
      withBinaryFile cxParentRollout ReadWriteMode $ \_ -> do
        failedPeek <- peek
        assert "temporary read failure leaves Peek unavailable" (either (const True) (const False) failedPeek)
        assertEqual "failed repair preserves mention counts" [5] =<< parentCount
        assertEqual "failed repair preserves existing cursors" cursorsBefore =<< watermarks
      peek2 <- peekConversationMentionWith srcPaths repo db testRepoId "codex" "cx-parent" "issue" issueA
      case peek2 of
        Right p -> do
          assert "shifted rollout triggers self-healing rescan" (peekHealed p)
          assert "healed peek returns exact turn content" ("Investigated issue aaaa1111" `Text.isInfixOf` peekContent p)
        Left err -> ioError (userError ("expected healed peek2 Right, got: " <> Text.unpack err))

      let detail = loadConversationDetail (Just idxPath) testRepoId "codex" "cx-parent" Nothing False
          assertHidden = do
            assertEqual "disabled Codex rows are hidden from cached backlinks" [] =<< parentCount
            assert "disabled direct conversation detail is unavailable" . either (const True) (const False) =<< detail
            assert "disabled Peek is unavailable" . either (const True) (const False) =<< peek
      saveConversationConfig defaultConversationConfig {convCodex = False}
      assertHidden
      mentionsWithoutCodex <- queryConversationMentions (Just idxPath) testRepoId "issue" issueA
      assert "source opt-out keeps the other source visible" (any ((== "claude") . cmSource) mentionsWithoutCodex)
      saveConversationConfig defaultConversationConfig {convDisabledRepos = [testRepoId]}
      assertHidden
      saveConversationConfig defaultConversationConfig {convEnabled = False}
      assertHidden
      configPath <- conversationConfigPath
      BS.writeFile configPath "{\"sources\": false}"
      assertHidden
      removeFile configPath
      createDirectory configPath
      assertHidden
      removeDirectory configPath
      saveConversationConfig defaultConversationConfig
      assertEqual "re-enabling restores cached entries" [5] =<< parentCount

      withDatabase (codexDir </> "state_5.sqlite") Nothing $ \cxDb ->
        execute cxDb "INSERT INTO threads(id,cwd,title,git_sha,source,thread_source) VALUES (?,?,?,?,'vscode','user')"
          [SqlText "cx-metadata-only", SqlText (Text.pack canonRepoRoot), SqlText "Session without rollout", SqlText realFullSha]
      assertEqual "a new metadata-only backlink reports an index change" 1 =<< refresh
      metadataOnly <- queryConversationMentions (Just idxPath) testRepoId "commit" realFullSha
      assert "session-start metadata is visible as a backlink" (any ((== "cx-metadata-only") . cmConvId) metadataOnly)
      assertEqual "unchanged metadata does not republish the backlink" 0 =<< refresh

initializeCodexThreads :: Database -> IO ()
initializeCodexThreads cxDb =
  execute cxDb
    ("CREATE TABLE threads (id TEXT PRIMARY KEY, rollout_path TEXT, created_at INTEGER, created_at_ms INTEGER, " <>
     "updated_at INTEGER, updated_at_ms INTEGER, recency_at_ms INTEGER, cwd TEXT, title TEXT, name TEXT, " <>
     "first_user_message TEXT, archived INTEGER, is_pinned INTEGER, git_branch TEXT, git_sha TEXT, " <>
     "git_origin_url TEXT, model TEXT, tokens_used INTEGER, attached_thread_parent_id TEXT, agent_role TEXT, " <>
     "source TEXT, thread_source TEXT)") []

testConversationRepositoryScope :: IO ()
testConversationRepositoryScope = withScratch "conversation-scope" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    root <- canonicalizePath directory
    let repoAPath = root </> "project"
        repoBPath = root </> "project-other"
        buildPath = repoAPath </> "build"
        collisionPath = root </> "project-build"
        agentWorktreePath = root </> ".codex" </> "worktrees" </> "agent"
        retiredPath = root </> "retired-worktree"
        origin = "https://example.invalid/project.git"
        codexDir = root </> "codex"
        claudeDir = root </> "claude"
        idxPath = root </> "conversations.sqlite3"
        paths = ConversationSourcePaths idxPath codexDir claudeDir (root </> "ag") (root </> "t3") 0
        issue = "aaaa1111222233334444555566667777"
        codexRecord content = Aeson.encode (object
          ["type" .= ("response_item" :: Text.Text), "payload" .= object
            ["type" .= ("message" :: Text.Text), "role" .= ("user" :: Text.Text), "content" .= (content :: Text.Text)]]) <> "\n"
        claudeProject cwd = claudeDir </> "projects" </> Text.unpack (encodeClaudeProjectDir cwd)
        writeClaude cwd name transcriptCwd = do
          let transcript = claudeProject cwd </> name <> ".jsonl"
          createDirectoryIfMissing True (takeDirectory transcript)
          LBS.writeFile transcript (Aeson.encode (object
            ["type" .= ("user" :: Text.Text), "cwd" .= (transcriptCwd :: FilePath), "message" .= object
              ["role" .= ("user" :: Text.Text), "content" .= ("See " <> issue)]]) <> "\n")
    mapM_ (createDirectoryIfMissing True) [buildPath, repoBPath, collisionPath, agentWorktreePath, codexDir]
    forM_ [repoAPath, repoBPath] $ \path -> do
      callProcess "git" ["-C", path, "init", "-q"]
      callProcess "git" ["-C", path, "remote", "add", "origin", Text.unpack origin]
    repoA <- discoverRepository (Just repoAPath)
    repoB <- discoverRepository (Just repoBPath)
    assertEqual "build and sibling path encode identically" (encodeClaudeProjectDir buildPath)
      (encodeClaudeProjectDir collisionPath)
    writeClaude repoBPath "claude-sibling" repoBPath
    writeClaude collisionPath "claude-collision" collisionPath
    writeClaude buildPath "claude-build" buildPath
    writeClaude buildPath ("claude-build" </> "subagents" </> "claude-temporary-child") retiredPath
    writeClaude agentWorktreePath "claude-worktree" agentWorktreePath

    let rollout name = codexDir </> Text.unpack name <> ".jsonl"
    withDatabase (codexDir </> "state_5.sqlite") Nothing $ \codexDb -> do
      initializeCodexThreads codexDb
      forM_ [("codex-a", buildPath, SqlText origin), ("codex-b", repoBPath, SqlText origin),
             ("codex-worktree", agentWorktreePath, SqlNull), ("codex-old-worktree", retiredPath, SqlText origin)] $
        \(sid, cwd, remote) -> do
          LBS.writeFile (rollout sid) (codexRecord ("See " <> issue))
          execute codexDb
            "INSERT INTO threads(id,rollout_path,cwd,title,git_origin_url,source,thread_source) VALUES (?,?,?,?,?,'vscode','user')"
            [SqlText sid, SqlText (Text.pack (rollout sid)), SqlText (Text.pack cwd), SqlText sid, remote]

    -- Rebuild an older disposable index that had a global watermark key.
    withDatabase idxPath Nothing $ \idxDb -> do
      execute idxDb "CREATE TABLE meta(key TEXT PRIMARY KEY, value TEXT NOT NULL)" []
      execute idxDb "INSERT INTO meta VALUES ('schema_version','6')" []
      execute idxDb "CREATE TABLE source_watermarks(source TEXT,source_key TEXT,PRIMARY KEY(source,source_key))" []

    withDatabase (root </> "projection.sqlite3") Nothing $ \projection -> do
      execute projection "CREATE TABLE issues(id TEXT,removed_at TEXT)" []
      execute projection "CREATE TABLE documents(id TEXT,path TEXT)" []
      execute projection "INSERT INTO issues VALUES (?,NULL)" [SqlText issue]
      let refresh repo repoId worktrees =
            void (refreshRepoConversationsWith defaultConversationConfig paths repo projection repoId worktrees)
          refreshA = refresh repoA "repo-a" [agentWorktreePath]
          refreshB = refresh repoB "repo-b" []
          mentions repoId = queryConversationMentions (Just idxPath) repoId "issue" issue
          ids repoId = Set.fromList . map cmConvId <$> mentions repoId
          count repoId sid = map cmMentionCount . filter ((== sid) . cmConvId) <$> mentions repoId
          detail repoId sid = loadConversationDetail (Just idxPath) repoId "codex" sid (Just ("issue", issue)) False
          peek repo repoId sid = peekConversationMentionWith paths repo projection repoId "codex" sid "issue" issue
          available = either (const False) (const True)
          expectedA = Set.fromList ["claude-build", "claude-worktree", "codex-a", "codex-worktree", "codex-old-worktree"]
          expectedB = Set.fromList ["claude-sibling", "codex-b", "codex-old-worktree"]
      refreshA
      refreshB
      assertEqual "first repo keeps build and temporary worktree conversations" expectedA =<< ids "repo-a"
      assertEqual "second repo only includes its own checkout and unresolved origin fallback" expectedB =<< ids "repo-b"
      assertEqual "Claude subagent inherits project scope while working outside Git" [2] =<< count "repo-a" "claude-build"
      assert "refreshing the second repo preserves first repo detail" . available =<< detail "repo-a" "codex-a"
      assert "same-origin checkout cannot open another checkout's detail" . not . available =<< detail "repo-b" "codex-a"
      assert "same-origin checkout cannot Peek another checkout's mention" . not . available =<< peek repoB "repo-b" "codex-a"
      forM_ [(repoA,"repo-a"), (repoB,"repo-b")] $ \(repo, repoId) -> do
        assert "both repos can open a legitimate shared fallback" . available =<< detail repoId "codex-old-worktree"
        assert "both repos can Peek a legitimate shared fallback" . available =<< peek repo repoId "codex-old-worktree"

      LBS.appendFile (rollout "codex-old-worktree") (codexRecord ("Follow up " <> issue))
      refreshB
      assertEqual "refresh only advances the second repo's cursor" [1] =<< count "repo-a" "codex-old-worktree"
      assertEqual "second repo indexed the appended mention" [2] =<< count "repo-b" "codex-old-worktree"
      refreshA
      assertEqual "first repo can independently index the same append" [2] =<< count "repo-a" "codex-old-worktree"

      -- Once Codex has a concrete checkout for a previously unresolved row, retire the weaker match.
      withDatabase (codexDir </> "state_5.sqlite") Nothing $ \codexDb ->
        execute codexDb "UPDATE threads SET cwd=? WHERE id='codex-old-worktree'" [SqlText (Text.pack repoBPath)]
      refreshA
      refreshB
      assertEqual "first repo drops the stale origin-only match" [] =<< count "repo-a" "codex-old-worktree"
      assertEqual "checkout retains the now-resolved conversation" [2] =<< count "repo-b" "codex-old-worktree"
      assert "old origin-only direct route disappears" . not . available =<< detail "repo-a" "codex-old-worktree"

      writeClaude buildPath "claude-build" collisionPath
      staleClaude <- peekConversationMentionWith paths repoA projection "repo-a" "claude" "claude-build" "issue" issue
      assert "Claude Peek repair rejects a replacement whose cwd is outside the repo" (not (available staleClaude))
      assertEqual "rejecting a replacement removes the old Claude conversation row" [] =<< count "repo-a" "claude-build"

testConversationSubagentLineage :: IO ()
testConversationSubagentLineage = withScratch "conversation-lineage" $ \directory ->
  withTemporaryHome (directory </> "home") $ do
    root <- canonicalizePath directory
    let repoPath = root </> "project"
        codexDir = root </> "codex"
        claudeDir = root </> "claude"
        idxPath = root </> "conversations.sqlite3"
        paths = ConversationSourcePaths idxPath codexDir claudeDir (root </> "ag") (root </> "t3") 0
        repoId = "repo-lineage"
        issue = "aaaa1111222233334444555566667777"
        line :: Value -> LBS.ByteString
        line v = Aeson.encode v <> "\n"
        codexMessage role content = line (object
          [ "type" .= ("response_item" :: Text.Text), "timestamp" .= ("2026-11-29T10:00:00Z" :: Text.Text)
          , "payload" .= object
              ["type" .= ("message" :: Text.Text), "role" .= (role :: Text.Text), "content" .= (content :: Text.Text)]])
        codexSpawned child = line (object
          [ "type" .= ("event_msg" :: Text.Text), "timestamp" .= ("2026-11-29T10:00:01Z" :: Text.Text)
          , "payload" .= object
              [ "type" .= ("item_completed" :: Text.Text)
              , "item" .= object
                  [ "type" .= ("SubAgentActivity" :: Text.Text), "kind" .= ("started" :: Text.Text)
                  , "agent_thread_id" .= (child :: Text.Text)]]])
        rollout name = codexDir </> Text.unpack name <> ".jsonl"
        subagentSource parent = "{\"subagent\":{\"thread_spawn\":{\"parent_thread_id\":\"" <> parent <> "\",\"depth\":1}}}"
    mapM_ (createDirectoryIfMissing True) [repoPath, codexDir]
    callProcess "git" ["-C", repoPath, "init", "-q"]
    repo <- discoverRepository (Just repoPath)

    -- Codex: cx-root launches cx-mid and cx-sib; cx-mid launches cx-leaf. Only cx-leaf and cx-sib mention the issue.
    LBS.writeFile (rollout "cx-root") $ mconcat
      [ codexMessage "user" "Audit the release pipeline."
      , codexSpawned "cx-mid"
      , codexMessage "assistant" ("Delegated the pipeline audit. " <> Text.replicate 9000 "padding ")
      , codexMessage "user" "Also check the docs."
      , codexSpawned "cx-sib"
      , codexMessage "assistant" "Delegated the docs check."
      ]
    LBS.writeFile (rollout "cx-mid") $ mconcat
      [ codexMessage "user" "Audit the pipeline stages."
      , codexSpawned "cx-leaf"
      , codexMessage "assistant" "Asked a worker to inspect the build stage."
      ]
    LBS.writeFile (rollout "cx-leaf") (codexMessage "assistant" ("The build stage is tracked in " <> issue <> "."))
    LBS.writeFile (rollout "cx-sib") (codexMessage "assistant" ("Docs reference " <> issue <> " too."))
    withDatabase (codexDir </> "state_5.sqlite") Nothing $ \codexDb -> do
      initializeCodexThreads codexDb
      execute codexDb "CREATE TABLE thread_spawn_edges (parent_thread_id TEXT, child_thread_id TEXT, status TEXT)" []
      forM_ [ ("cx-root", "Release pipeline audit", "vscode", "user", Nothing, 100)
            , ("cx-mid", "Pipeline stages", subagentSource "cx-root", "subagent", Just "cx-root", 200)
            , ("cx-leaf", "Build stage worker", subagentSource "cx-mid", "subagent", Just "cx-mid", 300)
            , ("cx-sib", "Docs check", subagentSource "cx-root", "subagent", Just "cx-root", 150)
            ] $ \(sid, title, src, threadSrc, parent, updated) -> do
        execute codexDb
          "INSERT INTO threads(id,rollout_path,cwd,title,updated_at,source,thread_source) VALUES (?,?,?,?,?,?,?)"
          [ SqlText sid, SqlText (Text.pack (rollout sid)), SqlText (Text.pack repoPath), SqlText title
          , SqlInteger (1795946400 + updated), SqlText src, SqlText threadSrc ]
        forM_ parent $ \p ->
          execute codexDb "INSERT INTO thread_spawn_edges VALUES (?,?,'completed')" [SqlText p, SqlText sid]

    -- Claude: the session launches agent abc123 through the Agent tool. Only the subagent mentions the issue.
    let session = "11111111-2222-3333-4444-555555555555"
        projectDir = claudeDir </> "projects" </> Text.unpack (encodeClaudeProjectDir repoPath)
        subagentDir = projectDir </> Text.unpack session </> "subagents"
        claudeRecord :: Text.Text -> Bool -> Value -> LBS.ByteString
        claudeRecord kind sidechain message = line (object
          [ "type" .= kind, "sessionId" .= session, "isSidechain" .= sidechain, "cwd" .= repoPath
          , "timestamp" .= ("2026-11-29T11:00:00Z" :: Text.Text), "message" .= message ])
    createDirectoryIfMissing True subagentDir
    LBS.writeFile (projectDir </> Text.unpack session <> ".jsonl") $ mconcat
      [ claudeRecord "user" False (object ["role" .= ("user" :: Text.Text), "content" .= ("Audit the encoders." :: Text.Text)])
      , claudeRecord "assistant" False (object ["role" .= ("assistant" :: Text.Text), "content" .=
          [object ["type" .= ("tool_use" :: Text.Text), "id" .= ("toolu_1" :: Text.Text), "name" .= ("Agent" :: Text.Text),
                   "input" .= object ["description" .= ("Audit encoders" :: Text.Text)]]]])
      , claudeRecord "user" False (object ["role" .= ("user" :: Text.Text), "content" .=
          [object ["type" .= ("tool_result" :: Text.Text), "tool_use_id" .= ("toolu_1" :: Text.Text),
                   "content" .= ("Async agent launched successfully. agentId: abc123" :: Text.Text)]]])
      , claudeRecord "assistant" False (object ["role" .= ("assistant" :: Text.Text), "content" .= ("Waiting on the audit." :: Text.Text)])
      ]
    LBS.writeFile (subagentDir </> "agent-abc123.jsonl") $ mconcat
      [ claudeRecord "user" True (object ["role" .= ("user" :: Text.Text), "content" .= ("Read-only audit of every text encoder in the repository." :: Text.Text)])
      , claudeRecord "assistant" True (object ["role" .= ("assistant" :: Text.Text), "content" .= ("Encoder bug filed as " <> issue)])
      ]
    LBS.writeFile (subagentDir </> "agent-abc123.meta.json")
      (Aeson.encode (object ["description" .= ("Audit encoders" :: Text.Text), "toolUseId" .= ("toolu_1" :: Text.Text)]))

    withDatabase (root </> "projection.sqlite3") Nothing $ \projection -> do
      execute projection "CREATE TABLE issues(id TEXT,removed_at TEXT)" []
      execute projection "CREATE TABLE documents(id TEXT,path TEXT)" []
      execute projection "INSERT INTO issues VALUES (?,NULL)" [SqlText issue]
      void (refreshRepoConversationsWith defaultConversationConfig paths repo projection repoId [])

    mentions <- queryConversationMentions (Just idxPath) repoId "issue" issue
    let rowFor src = filter ((== src) . cmSource) mentions
        detail src convId launched = do
          result <- loadConversationDetailFocused (Just idxPath) repoId src convId (Just ("issue", issue)) launched False
          either (\err -> ioError (userError ("expected detail for " <> Text.unpack convId <> ": " <> Text.unpack err))) pure result
        launchedIn d = [(ctIndex t, ctLaunched t) | t <- cdTurns d, not (null (ctLaunched t))]
    case (rowFor "codex", rowFor "claude") of
      ([codexRow], [claudeRow]) -> do
        assertEqual "Codex subagent hits group under the interactive root" "cx-root" (cmConvId codexRow)
        assertEqual "Claude sidechain hit groups under its session" session (cmConvId claudeRow)
        assertEqual "Codex row points at the most recent subagent that mentioned the issue" "cx-leaf" (cmMatchConvId codexRow)
        assertEqual "Codex row names that subagent" "Build stage worker" (cmMatchTitle codexRow)
        assertEqual "Codex row lists every mentioning subagent, nested ones included"
          ["cx-leaf", "cx-sib"] (map clConvId (cmSubagents codexRow))
        assertEqual "Codex mention count sums the subagents" 2 (cmMentionCount codexRow)
        assertEqual "Claude row points at the sidechain transcript" "agent-abc123" (cmMatchConvId claudeRow)
        assertEqual "Claude subagent is titled by its Agent description" "Audit encoders" (cmMatchTitle claudeRow)
        forM_ [codexRow, claudeRow] $ \row -> do
          parentDetail <- detail (cmSource row) (cmConvId row) Nothing
          assertEqual ("the parent alone has no matching turn for " <> Text.unpack (cmSource row)) [] (cdMatchedTurnIndices parentDetail)
          matchDetail <- detail (cmSource row) (cmMatchConvId row) Nothing
          assert ("backlink destination for " <> Text.unpack (cmSource row) <> " lands on a matching turn")
            (not (null (cdMatchedTurnIndices matchDetail)))
          assert "subagent detail is marked as a subagent" (cdIsSubagent matchDetail)

        let html = backlinksSection "issue" issue [] [] mentions
        assert "row links the subagent title to its mention"
          ("/conversation/codex/cx-leaf?target_type=issue" `Text.isInfixOf` html)
        assert "row links the parent title to the launch of the mentioning branch"
          ("/conversation/codex/cx-root?target_type=issue" `Text.isInfixOf` html && "launched=cx-leaf" `Text.isInfixOf` html)
        assert "row offers the other mentioning subagent" ("/conversation/codex/cx-sib?target_type=issue" `Text.isInfixOf` html)
        assert "Claude row links the sidechain transcript" ("/conversation/claude/agent-abc123?target_type=issue" `Text.isInfixOf` html)
      other -> ioError (userError ("expected one Codex and one Claude row, got " <> show other))

    leaf <- detail "codex" "cx-leaf" Nothing
    assertEqual "nested subagent lineage runs from the root through its launcher"
      ["cx-root", "cx-mid"] (map clConvId (cdLineage leaf))
    root' <- detail "codex" "cx-root" Nothing
    assertEqual "root is not a subagent and has no lineage" (False, []) (cdIsSubagent root', cdLineage root')
    assertEqual "root lists the subagents it launched directly"
      (Set.fromList ["cx-mid", "cx-sib"]) (Set.fromList (map clConvId (cdChildren root')))
    assertEqual "each launch is marked on the turn that started it" [(1, ["cx-mid"]), (2, ["cx-sib"])] (launchedIn root')
    mid <- detail "codex" "cx-mid" Nothing
    assertEqual "intermediate subagent lists its own child" ["cx-leaf"] (map clConvId (cdChildren mid))
    assertEqual "intermediate subagent lineage stops at the root" ["cx-root"] (map clConvId (cdLineage mid))

    towardLeaf <- detail "codex" "cx-root" (Just "cx-leaf")
    assertEqual "a descendant focuses the root's launch of that branch" (Just "cx-mid") (cdLaunchFocus towardLeaf)
    assertEqual "launch focus lands on the first turn" [1] (cdMatchedTurnIndices towardLeaf)
    towardSibling <- detail "codex" "cx-root" (Just "cx-sib")
    assertEqual "launch past a 64 KiB record lands on the second turn" [2] (cdMatchedTurnIndices towardSibling)
    unrelated <- detail "codex" "cx-mid" (Just "cx-sib")
    assertEqual "a subagent from another branch has no launch point here" (Nothing, []) (cdLaunchFocus unrelated, cdMatchedTurnIndices unrelated)

    sidechain <- detail "claude" "agent-abc123" Nothing
    assertEqual "Claude sidechain lineage is its session" [session] (map clConvId (cdLineage sidechain))
    sessionLaunch <- detail "claude" session (Just "agent-abc123")
    assertEqual "Claude session lists its sidechain" ["agent-abc123"] (map clConvId (cdChildren sessionLaunch))
    assertEqual "Claude launch point is the turn with the Agent call" [1] (cdMatchedTurnIndices sessionLaunch)
    assertEqual "Claude launch is marked on that turn" [(1, ["agent-abc123"])] (launchedIn sessionLaunch)

    -- The offset search must find a needle that straddles its 64 KiB read boundary.
    let probe = root </> "probe.jsonl"
        firstLine = BS.replicate 65530 97 <> "\n"
        needle = "needle-0123456789"
    BS.writeFile probe (firstLine <> "zzz" <> needle <> "\n")
    assertEqual "needle across a chunk boundary reports its line start"
      (Just (fromIntegral (BS.length firstLine))) =<< findFirstLineContaining probe needle
    assertEqual "needle on the first line reports offset zero" (Just 0) =<< findFirstLineContaining probe "aaaa"
    assertEqual "missing needle reports nothing" Nothing =<< findFirstLineContaining probe "absent-needle"

testPhaseCConversations :: IO ()
testPhaseCConversations = withScratch "phase-c-conversations" $ \root ->
  withTemporaryHome (root </> "home") $ do
    let repoDir = root </> "repo"
        idxPath = root </> "conversations-index.sqlite3"
        codexDir = root </> "codex"
        claudeDir = root </> "claude"
        agDir = root </> "antigravity"
        t3Dir = root </> "t3"
        repoId = "repo-phase-c"
        issueA = "3b13ccfd111122223333444455556666"
        issueB = "99998888777766665555444433332222"
        paths = ConversationSourcePaths idxPath codexDir claudeDir agDir t3Dir 0
    createDirectoryIfMissing True repoDir
    createDirectoryIfMissing True codexDir
    createDirectoryIfMissing True claudeDir
    createDirectoryIfMissing True (agDir </> "brain" </> "ag-parent" </> ".system_generated" </> "logs")
    createDirectoryIfMissing True (agDir </> "brain" </> "ag-sub" </> ".system_generated" </> "logs")
    createDirectoryIfMissing True (agDir </> "brain" </> "ag-other" </> ".system_generated" </> "logs")
    createDirectoryIfMissing True (t3Dir </> "userdata")
    callProcess "git" ["-C", repoDir, "init", "-q"]
    writeFile (repoDir </> "README.md") "hello\n"
    callProcess "git" ["-C", repoDir, "add", "README.md"]
    callProcess "git" ["-C", repoDir, "-c", "user.name=T", "-c", "user.email=t@t", "commit", "-qm", "init"]
    repo <- discoverRepository (Just repoDir)
    canonRepo <- canonicalizePath repoDir

    -- 1. Antigravity fixture: conversation_summaries.db + transcript.jsonl (parent + subagent + other repo)
    let agParentLog = agDir </> "brain" </> "ag-parent" </> ".system_generated" </> "logs" </> "transcript.jsonl"
        agSubLog = agDir </> "brain" </> "ag-sub" </> ".system_generated" </> "logs" </> "transcript.jsonl"
        agOtherLog = agDir </> "brain" </> "ag-other" </> ".system_generated" </> "logs" </> "transcript.jsonl"
    writeFile agParentLog $ unlines
      [ "{\"step_index\":0,\"source\":\"USER_EXPLICIT\",\"type\":\"USER_INPUT\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:00:00Z\",\"content\":\"<USER_REQUEST>\\nWork on issue 3b13ccfd please.\\n</USER_REQUEST>\\n<ADDITIONAL_METADATA>ignored 99998888</ADDITIONAL_METADATA>\"}"
      , "{\"step_index\":1,\"source\":\"MODEL\",\"type\":\"PLANNER_RESPONSE\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:01:00Z\",\"model\":\"gemini-4-neon-high\",\"thinking\":\"Private thinking mentioning 99998888 should never be indexed.\",\"tool_calls\":[{\"name\":\"read_file\",\"arguments\":\"{\\\"Path\\\":\\\"README.md\\\"}\"}]}"
      , "{\"step_index\":2,\"source\":\"MODEL\",\"type\":\"GENERIC\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:01:05Z\",\"content\":\"Read README.md successfully\"}"
      , "{\"step_index\":3,\"source\":\"MODEL\",\"type\":\"PLANNER_RESPONSE\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:02:00Z\",\"model\":\"gemini-4-neon-high\",\"content\":\"Implemented fix for 3b13ccfd and verified tests.\"}"
      , "{\"step_index\":4,\"source\":\"SYSTEM\",\"type\":\"CHECKPOINT\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:03:00Z\",\"content\":\"Checkpoint mentioning 99998888\"}"
      ]
    writeFile agSubLog $ unlines
      [ "{\"step_index\":0,\"source\":\"MODEL\",\"type\":\"PLANNER_RESPONSE\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:02:30Z\",\"content\":\"Subagent confirmed 3b13ccfd edge cases.\"}"
      ]
    writeFile agOtherLog $ unlines
      [ "{\"step_index\":0,\"source\":\"MODEL\",\"type\":\"PLANNER_RESPONSE\",\"status\":\"DONE\",\"created_at\":\"2026-11-28T08:02:30Z\",\"content\":\"Unrelated workspace mentioning 3b13ccfd.\"}"
      ]
    withDatabase (agDir </> "conversation_summaries.db") Nothing $ \agDb -> do
      execute agDb
        ("CREATE TABLE conversation_summaries (conversation_id TEXT PRIMARY KEY, title TEXT, preview TEXT, " <>
         "step_count INTEGER, last_modified_time TEXT, workspace_uris TEXT, status TEXT, source TEXT, " <>
         "project_id TEXT, agent_name TEXT, parent_conversation_id TEXT, nesting_depth INTEGER, " <>
         "not_fully_idle INTEGER, killed INTEGER, last_user_input_time TEXT, app_data_dir TEXT)") []
      execute agDb "CREATE TABLE conversation_parents (conversation_id TEXT PRIMARY KEY, parent_id TEXT NOT NULL)" []
      let uriPath =
            let slashPath = Text.replace "\\" "/" (Text.pack canonRepo)
            in if "/" `Text.isPrefixOf` slashPath then "file://" <> slashPath else "file:///" <> slashPath
          repoUriJson = TextEncoding.decodeUtf8 (LBS.toStrict (Aeson.encode [uriPath]))
      execute agDb "INSERT INTO conversation_summaries VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
        [ SqlText "ag-parent", SqlText "I/O Steward", SqlText "", SqlInteger 24
        , SqlText "2026-11-28 08:57:42.791902+00:00", SqlText repoUriJson
        , SqlText "CASCADE_RUN_STATUS_IDLE", SqlText "", SqlText "", SqlText ""
        , SqlText "", SqlInteger 0, SqlInteger 0, SqlInteger 0
        , SqlText "2026-11-28 08:00:00+00:00", SqlText "antigravity"
        ]
      execute agDb "INSERT INTO conversation_summaries VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
        [ SqlText "ag-sub", SqlText "I/O Subagent", SqlText "", SqlInteger 5
        , SqlText "2026-11-28 08:55:00+00:00", SqlText "[]"
        , SqlText "CASCADE_RUN_STATUS_IDLE", SqlText "", SqlText "", SqlText ""
        , SqlText "ag-parent", SqlInteger 1, SqlInteger 0, SqlInteger 0
        , SqlText "2026-11-28 08:02:00+00:00", SqlText "antigravity"
        ]
      execute agDb "INSERT INTO conversation_summaries VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
        [ SqlText "ag-other", SqlText "Other Repo", SqlText "", SqlInteger 2
        , SqlText "2026-11-28 08:56:00+00:00", SqlText "[\"file:///tmp/other-unrelated-repo\"]"
        , SqlText "CASCADE_RUN_STATUS_IDLE", SqlText "", SqlText "", SqlText ""
        , SqlText "", SqlInteger 0, SqlInteger 0, SqlInteger 0
        , SqlText "2026-11-28 08:02:00+00:00", SqlText (Text.pack agDir)
        ]
      execute agDb "INSERT INTO conversation_parents VALUES ('ag-sub','ag-parent')" []

    -- 2. Codex thread + T3 Code statev2.sqlite (one T3 thread wrapping that Codex thread, plus one standalone T3 thread)
    let cxRollout = codexDir </> "cx-shared.jsonl"
    writeFile cxRollout $ unlines
      [ "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-28T09:00:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":\"Investigate 3b13ccfd in Codex via T3\"}}"
      , "{\"type\":\"response_item\",\"ordinal\":2,\"timestamp\":\"2026-11-28T09:01:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":\"Found root cause for 3b13ccfd.\"}}"
      ]
    withDatabase (codexDir </> "state_5.sqlite") Nothing $ \cxDb -> do
      execute cxDb
        ("CREATE TABLE threads (id TEXT PRIMARY KEY, rollout_path TEXT, created_at INTEGER, created_at_ms INTEGER, " <>
         "updated_at INTEGER, updated_at_ms INTEGER, recency_at_ms INTEGER, cwd TEXT, title TEXT, name TEXT, " <>
         "first_user_message TEXT, archived INTEGER, is_pinned INTEGER, git_branch TEXT, git_sha TEXT, " <>
         "git_origin_url TEXT, model TEXT, tokens_used INTEGER, attached_thread_parent_id TEXT, agent_role TEXT, " <>
         "source TEXT, thread_source TEXT)") []
      execute cxDb "CREATE TABLE thread_spawn_edges (parent_thread_id TEXT, child_thread_id TEXT, status TEXT)" []
      execute cxDb "INSERT INTO threads VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
        [ SqlText "cx-shared", SqlText (Text.pack cxRollout), SqlInteger 1795856400, SqlInteger 1795856400000
        , SqlInteger 1795856460, SqlInteger 1795856460000, SqlInteger 1795856460000, SqlText (Text.pack canonRepo)
        , SqlText "Shared Codex Thread", SqlNull, SqlText "Investigate", SqlInteger 0, SqlInteger 0
        , SqlText "master", SqlNull, SqlNull, SqlText "gpt-5", SqlInteger 1000, SqlNull, SqlNull
        , SqlText "vscode", SqlText "user"
        ]

    writeFile (t3Dir </> "userdata" </> "environment-id") "env-test-123\n"
    withDatabase (t3Dir </> "userdata" </> "statev2.sqlite") Nothing $ \t3Db -> do
      execute t3Db "CREATE TABLE projection_projects (project_id TEXT PRIMARY KEY, title TEXT, workspace_root TEXT, deleted_at TEXT)" []
      execute t3Db
        ("CREATE TABLE orchestration_v2_projection_threads (thread_id TEXT PRIMARY KEY, project_id TEXT, title TEXT, " <>
         "default_provider TEXT, active_provider_thread_id TEXT, created_at TEXT, updated_at TEXT, archived_at TEXT, " <>
         "deleted_at TEXT, payload_json TEXT)") []
      execute t3Db
        ("CREATE TABLE orchestration_v2_projection_messages (message_id TEXT PRIMARY KEY, thread_id TEXT, role TEXT, " <>
         "created_at TEXT, payload_json TEXT, search_text TEXT)") []
      execute t3Db
        ("CREATE TABLE provider_session_runtime (thread_id TEXT PRIMARY KEY, provider_name TEXT, status TEXT, " <>
         "resume_cursor_json TEXT)") []
      execute t3Db "INSERT INTO projection_projects VALUES ('proj-1','Repo',?,NULL)" [SqlText (Text.pack canonRepo)]
      execute t3Db "INSERT INTO orchestration_v2_projection_threads VALUES (?,?,?,?,?,?,?,?,?,?)"
        [ SqlText "t3-wrapped", SqlText "proj-1", SqlText "T3 Wrapped Codex", SqlText "codex", SqlNull
        , SqlText "2026-11-28T09:00:00Z", SqlText "2026-11-28T09:05:00Z", SqlNull, SqlNull
        , SqlText "{\"branch\":\"master\"}"
        ]
      execute t3Db "INSERT INTO provider_session_runtime VALUES ('t3-wrapped','codex','stopped','{\"threadId\":\"cx-shared\"}')" []
      execute t3Db "INSERT INTO orchestration_v2_projection_messages VALUES (?,?,?,?,?,?)"
        [ SqlText "m1", SqlText "t3-wrapped", SqlText "user", SqlText "2026-11-28T09:00:00Z"
        , SqlText "{\"text\":\"Investigate 3b13ccfd in T3\"}", SqlText ""
        ]
      execute t3Db "INSERT INTO orchestration_v2_projection_threads VALUES (?,?,?,?,?,?,?,?,?,?)"
        [ SqlText "t3-solo", SqlText "proj-1", SqlText "Standalone T3 Thread", SqlText "codex", SqlNull
        , SqlText "2026-11-28T10:00:00Z", SqlText "2026-11-28T10:05:00Z", SqlNull, SqlNull
        , SqlText "{\"branch\":\"feat/t3\"}"
        ]
      execute t3Db "INSERT INTO orchestration_v2_projection_messages VALUES (?,?,?,?,?,?)"
        [ SqlText "m2", SqlText "t3-solo", SqlText "user", SqlText "2026-11-28T10:00:00Z"
        , SqlText "{\"text\":\"Check issue 3b13ccfd in standalone T3\"}", SqlText ""
        ]
      execute t3Db "INSERT INTO orchestration_v2_projection_messages VALUES (?,?,?,?,?,?)"
        [ SqlText "m3", SqlText "t3-solo", SqlText "assistant", SqlText "2026-11-28T10:01:00Z"
        , SqlText "{\"text\":\"All checks passed for 3b13ccfd.\"}", SqlText ""
        ]

    withDatabase (root </> "projection.sqlite3") Nothing $ \projection -> do
      execute projection "CREATE TABLE issues(id TEXT,removed_at TEXT)" []
      execute projection "CREATE TABLE documents(id TEXT,path TEXT)" []
      execute projection "INSERT INTO issues VALUES (?,NULL)" [SqlText issueA]
      execute projection "INSERT INTO issues VALUES (?,NULL)" [SqlText issueB]
      scanned <- refreshRepoConversationsWith defaultConversationConfig paths repo projection repoId []
      assert "Phase C refresh scanned Antigravity, Codex, and T3 conversations" (scanned >= 4)

    -- Verify issueA mentions: 1 Antigravity (subagent folded), 1 merged Codex+T3, 1 standalone T3 = 3 total!
    mentionsA <- queryConversationMentions (Just idxPath) repoId "issue" issueA
    assertEqual "3 merged conversation rows (Antigravity + merged Codex/T3 + standalone T3)" 3 (length mentionsA)
    assert "Antigravity parent folded subagent and excluded other workspace"
      (any (\cm -> cmSource cm == "antigravity" && cmConvId cm == "ag-parent" && cmTitle cm == "I/O Steward"
        && cmSubagentCount cm == 1 && cmResumeCommand cm == Just "agy --conversation ag-parent") mentionsA)
    assert "Antigravity other workspace excluded" (not (any ((== "ag-other") . cmConvId) mentionsA))

    -- Verify merged Codex+T3 row carries BOTH Open in T3 Code and Open in Codex links!
    assert "Merged Codex+T3 row exposes BOTH T3 Code and Codex deeplinks" $
      any (\cm -> cmConvId cm == "cx-shared"
        && cmAppLinks cm == [("T3 Code", "t3code://threads/env-test-123/t3-wrapped"), ("Codex", "codex://threads/cx-shared")]) mentionsA
    assert "Wrapped T3 thread is deduplicated (not duplicated as a separate row)"
      (not (any ((== "t3-wrapped") . cmConvId) mentionsA))
    assert "Standalone T3 thread exposes t3code://threads/<env>/<id> deeplink" $
      any (\cm -> cmSource cm == "t3" && cmConvId cm == "t3-solo"
        && cmAppLinks cm == [("T3 Code", "t3code://threads/env-test-123/t3-solo")]) mentionsA

    -- Verify Antigravity thinking & CHECKPOINT & ADDITIONAL_METADATA did NOT create false mentions for issueB
    mentionsB <- queryConversationMentions (Just idxPath) repoId "issue" issueB
    assertEqual "Antigravity thinking/checkpoint/metadata do not create mentions" [] mentionsB

    -- Verify Antigravity structured turns
    agDetailRes <- loadConversationDetail (Just idxPath) repoId "antigravity" "ag-parent" (Just ("issue", issueA)) False
    case agDetailRes of
      Right d -> do
        assertEqual "Antigravity CLI resume command" (Just "agy --conversation ag-parent") (cdResumeCommand d)
        assert "Antigravity structured turn unwraps USER_REQUEST, captures thought/tool/answer, and matches target" $
          any (\t -> ctMatchesTarget t
            && ctUserPrompt t == Just "Work on issue 3b13ccfd please."
            && any ("Private thinking" `Text.isInfixOf`) (ctThoughts t)
            && any ((== "read_file") . fst) (ctToolCalls t)
            && maybe False ("Implemented fix for 3b13ccfd" `Text.isInfixOf`) (ctAssistantAnswer t)) (cdTurns d)
      Left err -> ioError (userError ("expected Antigravity detail Right, got: " <> Text.unpack err))

    -- Verify Codex detail also carries BOTH T3 Code & Codex buttons on /conversation page!
    cxDetailRes <- loadConversationDetail (Just idxPath) repoId "codex" "cx-shared" (Just ("issue", issueA)) False
    case cxDetailRes of
      Right d ->
        assertEqual "Merged Codex detail header exposes BOTH T3 Code and Codex buttons"
          [("T3 Code", "t3code://threads/env-test-123/t3-wrapped"), ("Codex", "codex://threads/cx-shared")]
          (cdAppLinks d)
      Left err -> ioError (userError ("expected Codex detail Right, got: " <> Text.unpack err))

    -- Verify standalone T3 structured turns loaded read-only from statev2.sqlite
    t3DetailRes <- loadConversationDetail (Just idxPath) repoId "t3" "t3-solo" (Just ("issue", issueA)) False
    case t3DetailRes of
      Right d -> do
        assertEqual "T3 detail deeplink" [("T3 Code", "t3code://threads/env-test-123/t3-solo")] (cdAppLinks d)
        assert "T3 structured turn has user prompt, assistant answer, and target match" $
          any (\t -> ctMatchesTarget t
            && maybe False ("Check issue 3b13ccfd" `Text.isInfixOf`) (ctUserPrompt t)
            && maybe False ("All checks passed for 3b13ccfd." `Text.isInfixOf`) (ctAssistantAnswer t)) (cdTurns d)
      Left err -> ioError (userError ("expected T3 detail Right, got: " <> Text.unpack err))

    -- Verify stats exclude subagents and match top-level conversations, plus CTE listing & filters
    stats1 <- loadConversationStats (Just idxPath) repoId
    assertEqual "loadConversationStats counts top-level conversations only (excluding ag-sub)"
      4 (cisTotalConversations stats1)
    assertEqual "loadConversationStats per-tool counts exclude subagents"
      (Just 1) (lookup "antigravity" (cisBySource stats1))
    assertEqual "loadConversationStats counts unique top-level conversations with mentions"
      4 (cisMentionedConversations stats1)
    assert "loadConversationStats reports total mention rows"
      (cisTotalMentions stats1 >= 4)
    (pageStats, pageConvs) <- loadRepoConversationsPageWithConfig defaultConversationConfig (Just idxPath) repoId noConversationListFilter
    assertEqual "loadRepoConversationsPageWithConfig stats match loadConversationStats" stats1 pageStats
    assertEqual "loadRepoConversationsPageWithConfig lists all 4 top-level conversations" 4 (length pageConvs)
    assert "CTE listing rolls up subagent mentions and subagent count onto ag-parent" $
      any (\cs -> csSource cs == "antigravity" && csConvId cs == "ag-parent"
        && csSubagentCount cs == 1 && csMentionCount cs == 3) pageConvs
    (_, codexOnly) <- loadRepoConversationsPageWithConfig defaultConversationConfig (Just idxPath) repoId
      (ConversationListFilter (Just "codex") Nothing Nothing)
    assertEqual "SQL source filter returns only codex conversations" ["cx-shared"] (map csConvId codexOnly)
    (_, queryOnly) <- loadRepoConversationsPageWithConfig defaultConversationConfig (Just idxPath) repoId
      (ConversationListFilter Nothing Nothing (Just "steward"))
    assertEqual "SQL query filter matches title substring case-insensitively" ["ag-parent"] (map csConvId queryOnly)

    -- Verify tail-windowing for large (>4 MiB) transcripts when opening without target focus
    let bigPath = root </> "large-codex.jsonl"
        fillerLine = "{\"type\":\"response_item\",\"ordinal\":2,\"timestamp\":\"2026-11-28T09:01:00Z\",\"payload\":{\"type\":\"reasoning\",\"summary\":\"" <> replicate 4000 'x' <> "\"}}\n"
    writeFile bigPath $ concat
      ( "{\"type\":\"response_item\",\"ordinal\":1,\"timestamp\":\"2026-11-28T09:00:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":\"Early prompt alpha\"}}\n"
      : replicate 1200 fillerLine
      <> ["{\"type\":\"response_item\",\"ordinal\":1202,\"timestamp\":\"2026-11-28T10:00:00Z\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":\"Final prompt omega\"}}\n"]
      )
    (tailTurns, tailClippedBefore, tailClippedAfter) <- parseStructuredTurns "codex" bigPath Nothing Nothing [] [] False
    assertEqual "Large transcript default view clips earlier bytes" (True, False) (tailClippedBefore, tailClippedAfter)
    assert "Large transcript default view shows final turn" (any (\t -> ctUserPrompt t == Just "Final prompt omega") tailTurns)
    assert "Large transcript default view omits early turn" (not (any (\t -> ctUserPrompt t == Just "Early prompt alpha") tailTurns))
    (allTurns, allClippedBefore, allClippedAfter) <- parseStructuredTurns "codex" bigPath Nothing Nothing [] [] True
    assertEqual "Large transcript ?all=1 view does not clip" (False, False) (allClippedBefore, allClippedAfter)
    assert "Large transcript ?all=1 view includes both early and final turns"
      (any (\t -> ctUserPrompt t == Just "Early prompt alpha") allTurns
        && any (\t -> ctUserPrompt t == Just "Final prompt omega") allTurns)

    clearRepoConversationIndex (Just idxPath) repoId
    stats2 <- loadConversationStats (Just idxPath) repoId
    assertEqual "clearRepoConversationIndex wipes stats for that repo" (0, 0) (cisTotalConversations stats2, cisTotalMentions stats2)

testLayerA2SecurityAndStorage :: IO ()
testLayerA2SecurityAndStorage = withScratch "layer-a2" $ \directory -> do
  -- 1. Canonical base64url rejects +, /, =, and non-zero trailing bits
  assert "decodeBase64Url rejects standard base64 +" (case decodeBase64Url "ab+c" of Left _ -> True; Right _ -> False)
  assert "decodeBase64Url rejects standard base64 /" (case decodeBase64Url "ab/c" of Left _ -> True; Right _ -> False)
  assert "decodeBase64Url rejects padding =" (case decodeBase64Url "YQ==" of Left _ -> True; Right _ -> False)
  assert "decodeBase64Url rejects non-canonical trailing bits" (case decodeBase64Url "AB" of Left _ -> True; Right _ -> False)
  assertEqual "decodeBase64Url accepts canonical unpadded base64url" (Right "a") (decodeBase64Url "YQ")

  -- 2. parsePublicIdentityText performs zero filesystem I/O (rejects existing file path)
  let keyPath = directory </> "id_a2"
  generateIdentity keyPath
  identity <- loadIdentity keyPath
  pathParsed <- parsePublicIdentityText (Text.pack (keyPath <> ".pub"))
  assert "parsePublicIdentityText rejects file path instead of reading disk"
    (case pathParsed of Left _ -> True; Right _ -> False)
  inlineParsed <- parsePublicIdentityText (publicIdentityText (identityPublic identity))
  assertEqual "parsePublicIdentityText parses inline ssh-ed25519 key"
    (Right (identityPublic identity)) inlineParsed

  -- 3. Private repository rejects plaintext ("mode": "public") data events, and Public rejects encrypted
  (repo, id1, ctxPriv) <- initializedRepository directory "priv"
  let state = trustContextState ctxPriv
  plaintextDoc <- createDataEvent id1 (trustStateRepository state) PublicEvent [] (trustStateId state) 0
    (issueAdd "plaintext-in-private" "Should be rejected" "")
  privRes <- openDataEvent Private
    (\fp -> if fp == publicIdentityFingerprint (identityPublic id1) then Just (identityPublic id1) else Nothing)
    (const Nothing)
    (unverifyDocument plaintextDoc)
  assert "openDataEvent rejects plaintext payload in Private repo"
    (case privRes of Left _ -> True; Right _ -> False)
  eventKey <- deriveEventKey ctxPriv 0
  encDoc <- createDataEvent id1 (trustStateRepository state) (PrivateEvent eventKey) [] (trustStateId state) 0
    (issueAdd "encrypted-in-public" "Should be rejected" "")
  pubRes <- openDataEvent Public
    (\fp -> if fp == publicIdentityFingerprint (identityPublic id1) then Just (identityPublic id1) else Nothing)
    (const (Just eventKey))
    (unverifyDocument encDoc)
  assert "openDataEvent rejects encrypted payload in Public repo"
    (case pubRes of Left _ -> True; Right _ -> False)

  -- 4. Lease ref-path forgery rejection & parentless lease snapshots + sync counter comparison
  let view = trustVerificationView ctxPriv
  _ <- claimIssue repo view id1 "agent-a2" "issue-a2" 60
  renewed <- claimIssue repo view id1 "agent-a2" "issue-a2" 60
  assertEqual "renewed lease counter is 1" 1 (liveLeaseCounter renewed)
  [(leaseRefName, leaseOid)] <- listRefTips repo "refs/gremlin/leases/"
  commitCount <- Text.strip <$> gitText repo ["rev-list", "--count", Text.unpack leaseOid]
  assertEqual "parentless lease ref has commit depth 1 (no history bloat)" "1" commitCount
  -- Copy valid signed lease commit to a forged issue path
  let forgedRef = "refs/gremlin/leases/other-issue/forged-claimant"
  void (gitText repo ["update-ref", Text.unpack forgedRef, Text.unpack leaseOid])
  assertThrows "activeLeases rejects lease at forged ref path" (activeLeases repo view)
  cache <- newLeaseCache
  assertThrows "activeLeasesCached rejects lease at forged ref path" (activeLeasesCached cache repo view)
  void (gitText repo ["update-ref", "-d", Text.unpack forgedRef, Text.unpack leaseOid])

  -- Sync parentless lease push + renew + push + pull onto peer without divergence
  let bareRemote = directory </> "lease-remote.git"
      peerDir = directory </> "lease-peer"
  callProcess "git" ["init", "--bare", "-q", bareRemote]
  _ <- syncPushRefs repo (Text.pack bareRemote)
  createDirectory peerDir
  callProcess "git" ["-C", peerDir, "init", "-q"]
  peerRepo0 <- discoverRepository (Just peerDir)
  _ <- syncPullRefsWith compareLeaseRefDocuments peerRepo0 (Text.pack bareRemote)
  -- Renew again on local (counter 2) and push parentless lease snapshot to remote
  renewed2 <- claimIssue repo view id1 "agent-a2" "issue-a2" 60
  assertEqual "second renewal counter is 2" 2 (liveLeaseCounter renewed2)
  _ <- syncPushRefs repo (Text.pack bareRemote)
  -- Peer pulls counter 2 over counter 1 cleanly via compareLeaseRefDocuments
  pulledCount <- syncPullRefsWith compareLeaseRefDocuments peerRepo0 (Text.pack bareRemote)
  assert "peer pulls renewed parentless lease ref" (pulledCount >= 1)
  peerCtx <- loadTrust peerRepo0 id1
  peerLeases <- activeLeases peerRepo0 (trustVerificationView peerCtx)
  assertEqual "peer sees updated lease counter 2" [2] (map liveLeaseCounter peerLeases)
  -- Verify compareLeaseRefDocuments keeps higher local counter (no downgrade)
  [(_, _, c2Bytes)] <- readRefDocuments repo leaseRefName
  [(_, _, c1Bytes)] <- readRefDocumentsAt repo [(leaseRefName, leaseOid)]
  assertEqual "higher local counter wins KeepLocal" KeepLocal =<< compareLeaseRefDocuments leaseRefName c2Bytes c1Bytes
  assertEqual "higher remote counter wins TakeRemote" TakeRemote =<< compareLeaseRefDocuments leaseRefName c1Bytes c2Bytes

  -- 5. Trust transition rejects unverified/forged tip on refs/gremlin/data/
  forgedOid <- writeParentlessRefDocument repo "refs/gremlin/data/forged"
    "{\"format\":1,\"signed\":{\"format\":2,\"repository\":\"fake\",\"parents\":[],\"trust\":\"fake\",\"actor\":\"fake\",\"epoch\":0,\"payload\":{\"mode\":\"public\",\"value\":{}}},\"signature\":\"AAAA\",\"canonicalization\":\"rfc8785\",\"signature_suite\":\"ed25519-v1\"}"
  wrepoPriv <- requireWritableRepository repo
  assertThrows "rotateTrust rejects forged tip in refs/gremlin/data/" (rotateTrust wrepoPriv id1 ctxPriv)
  void (gitText repo ["update-ref", "-d", "refs/gremlin/data/forged", Text.unpack forgedOid])

  -- 6. ConfigKey closes reviews.enabled bug (never parsed as relation alias)
  assertEqual "parseConfigCliValue CfgReviewsEnabled true" (Right (Aeson.Bool True))
    (parseConfigCliValue CfgReviewsEnabled "true")
  assert "parseConfigCliValue CfgReviewsEnabled rejects alias list"
    (case parseConfigCliValue CfgReviewsEnabled "foo,bar" of Left _ -> True; Right _ -> False)

testLayerBProjectionAndAnchors :: IO ()
testLayerBProjectionAndAnchors = withScratch "layer-b" $ \directory -> do
  -- 1. PathSafety: portable path checks & dangling-symlink rejection
  assertEqual "normalizePortableRelPath rejects Windows drive letter" Nothing (normalizePortableRelPath "C:\\secret.md")
  assertEqual "normalizePortableRelPath rejects .git" Nothing (normalizePortableRelPath ".git/config")
  assertEqual "normalizePortableRelPath rejects parent traversal" Nothing (normalizePortableRelPath "docs/../secret.md")
  assert "isRepoMarkdownPath accepts clean markdown" (isRepoMarkdownPath "docs/design.md")
  assert "isRepoMarkdownPath rejects .gremlin markdown" (not (isRepoMarkdownPath ".gremlin/notes.md"))

  (repo, identity, context) <- initializedRepository directory "b"
  let root = repositoryRoot repo
  -- Dangling symlink at assets/ MUST be rejected by ensureSafeSubdirectory
  createdDangling <- tryCreateSymlink (directory </> "nonexistent-escape-target") (root </> "assets")
  when createdDangling $ do
    subRes <- ensureSafeSubdirectory root ["assets", "images"]
    assert "ensureSafeSubdirectory rejects dangling symlink"
      (case subRes of Left _ -> True; Right _ -> False)
    removeFile (root </> "assets")

  -- 2. Anchors: :10-20 line-range stripping + fail-closed on symlink escape / unsafe path
  writeFile (root </> "sample.txt") "line one\nbuggy snippet here\nline three\n"
  assertEqual "stripAnchorLineSuffix strips :10-20 range" "sample.txt" (stripAnchorLineSuffix "sample.txt:2-3")
  assertEqual "checkSourceAnchor detects snippet through :2-3 range"
    AnchorStillPresent =<< checkSourceAnchor repo "sample.txt:2-3" "buggy snippet"
  assertEqual "checkSourceAnchor reports satisfied when snippet absent"
    AnchorSatisfied =<< checkSourceAnchor repo "sample.txt:2-3" "no-such-text"
  escapeCheck <- checkSourceAnchor repo "../outside.txt" "anything"
  assert "checkSourceAnchor fails closed on parent traversal"
    (case escapeCheck of AnchorInvalid _ -> True; _ -> False)
  winCheck <- checkSourceAnchor repo "C:\\Windows\\win.ini" "anything"
  assert "checkSourceAnchor fails closed on Windows absolute path"
    (case winCheck of AnchorInvalid _ -> True; _ -> False)
  let outsideFile = directory </> "outside-secret.txt"
  writeFile outsideFile "top secret"
  createdEscape <- tryCreateSymlink outsideFile (root </> "escape-link.txt")
  when createdEscape $ do
    symCheck <- checkSourceAnchor repo "escape-link.txt" "anything"
    assert "checkSourceAnchor fails closed on escaping symlink"
      (case symCheck of AnchorInvalid _ -> True; _ -> False)
    assertThrows "failingAnchorPaths throws on invalid anchor instead of returning []"
      (failingAnchorPaths repo [("escape-link.txt", "anything")])
  assertThrows "failingAnchorPaths throws on parent traversal anchor"
    (failingAnchorPaths repo [("../outside.txt", "anything")])

  -- 3. Projection: review.reply/resolve/reopen on missing review record explicit conflicts
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("review.reply" :: Text.Text)
    , "id" .= ("reply-orphan" :: Text.Text)
    , "review_id" .= ("missing-review-1" :: Text.Text)
    , "body" .= ("orphan reply" :: Text.Text)
    , "created_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("review.resolve" :: Text.Text)
    , "id" .= ("missing-review-2" :: Text.Text)
    , "resolution_note" .= (Nothing :: Maybe Text.Text)
    , "resolved_at" .= ("2026-01-01T00:00:02Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("review.reopen" :: Text.Text)
    , "id" .= ("missing-review-3" :: Text.Text)
    , "reopened_at" .= ("2026-01-01T00:00:03Z" :: Text.Text)
    ])

  -- 4. Projection: wildcard-character doc IDs do not clobber unrelated reference search_index rows
  revWild <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.add" :: Text.Text)
    , "id" .= ("doc_%" :: Text.Text)
    , "path" .= ("docs/wild.md" :: Text.Text)
    , "title" .= ("Wild" :: Text.Text)
    , "content" .= ("body" :: Text.Text)
    , "tags" .= ([] :: [Text.Text])
    , "updated_at" .= ("2026-01-01T00:00:04Z" :: Text.Text)
    ])
  revOther <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.add" :: Text.Text)
    , "id" .= ("doc_other" :: Text.Text)
    , "path" .= ("docs/other.md" :: Text.Text)
    , "title" .= ("Other" :: Text.Text)
    , "content" .= ("body" :: Text.Text)
    , "tags" .= ([] :: [Text.Text])
    , "updated_at" .= ("2026-01-01T00:00:05Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.link" :: Text.Text)
    , "id" .= ("doc_%" :: Text.Text)
    , "add" .= True
    , "kind" .= ("references" :: Text.Text)
    , "target" .= ("target-wild" :: Text.Text)
    , "base_revision" .= revWild
    , "updated_at" .= ("2026-01-01T00:00:06Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.link" :: Text.Text)
    , "id" .= ("doc_other" :: Text.Text)
    , "add" .= True
    , "kind" .= ("references" :: Text.Text)
    , "target" .= ("target-keep" :: Text.Text)
    , "base_revision" .= revOther
    , "updated_at" .= ("2026-01-01T00:00:07Z" :: Text.Text)
    ])
  _ <- appendTestPayload repo identity context (object
    [ "operation" .= ("doc.remove" :: Text.Text)
    , "id" .= ("doc_%" :: Text.Text)
    , "base_revision" .= revWild
    , "updated_at" .= ("2026-01-01T00:00:08Z" :: Text.Text)
    ])

  withProjection directory repo context "layer-b-proj" $ \database -> do
    reviewConflicts <- query database
      "SELECT operation,entity_id FROM conflicts WHERE entity_type='review' ORDER BY operation" []
    assertEqual "missing-review mutations materialize explicit conflicts"
      [ [SqlText "review.reopen", SqlText "missing-review-3"]
      , [SqlText "review.reply", SqlText "missing-review-1"]
      , [SqlText "review.resolve", SqlText "missing-review-2"]
      ]
      reviewConflicts
    keptRefs <- query database
      "SELECT entity_id FROM search_index WHERE entity_type='reference'" []
    assertEqual "removing wildcard doc ID preserves unrelated reference index row"
      [[SqlText "[\"doc\",\"doc_other\",\"references\",\"target-keep\"]"]]
      keptRefs
    -- Single canonical projection_revision key (no duplicate projection_refs)
    rev <- projectionRevision database
    assert "projectionRevision returns revision" (isJust rev)
    dupRefs <- query database "SELECT value FROM metadata WHERE key='projection_refs'" []
    assertEqual "duplicate projection_refs metadata key removed" [] dupRefs

testLayerCCommandsAndHealth :: IO ()
testLayerCCommandsAndHealth = withScratch "layer-c" $ \directory -> do
  withTemporaryHome (directory </> "home") $ do
    (repo, identity, context) <- initializedRepository directory "c"
    writeFile (repositoryRoot repo </> "src.txt") "legacy_marker\n"

    -- 1. cmdCreateIssue + ActResolve + cmdSaveIssueBody on a DONE issue must succeed
    (issueId, _) <- cmdCreateIssue 5 repo identity Nothing "Done issue edit test"
      "Initial body" "ready" ["core"] Nothing False
    cmdIssueAction 5 repo identity issueId (ActResolve False Nothing)
    revDone <- withProjection directory repo context "layer-c-done" $ \database -> do
      rows <- query database "SELECT revision,status FROM issues WHERE id=?" [SqlText issueId]
      case rows of
        [[SqlText r, SqlText st]] -> do
          assertEqual "issue resolved to done" "done" st
          pure r
        other -> fail ("unexpected issue row: " <> show other)
    saveRes <- cmdSaveIssueBody 5 repo identity issueId revDone (Just "Done issue updated title") "Edited body on done issue"
    case saveRes of
      IssueBodySaved newTitle newRev _ -> do
        assertEqual "done issue title updated" "Done issue updated title" newTitle
        assert "done issue got new revision" (newRev /= revDone)
        -- Stale base revision must return IssueBodyConflict
        staleRes <- cmdSaveIssueBody 5 repo identity issueId revDone Nothing "Stale write"
        case staleRes of
          IssueBodyConflict curTitle curBody curRev _ -> do
            assertEqual "conflict reports current title" "Done issue updated title" curTitle
            assertEqual "conflict reports current body" "Edited body on done issue" curBody
            assertEqual "conflict reports current revision" newRev curRev
          other -> fail ("expected IssueBodyConflict, got " <> show other)
      other -> fail ("expected IssueBodySaved on done issue, got " <> show other)

    -- 2. cmdCreateDoc + cmdSaveDoc clean save + stale conflict
    docId <- cmdCreateDoc 5 repo identity Nothing "gremlin:/notes/layer-c.md" (Just "Layer C") "v1" ["design"]
    docRev1 <- withProjection directory repo context "layer-c-doc" $ \database -> do
      rows <- query database "SELECT revision FROM documents WHERE id=?" [SqlText docId]
      case rows of
        [[SqlText r]] -> pure r
        other -> fail ("unexpected doc row: " <> show other)
    docSaved <- cmdSaveDoc 5 repo identity docId docRev1 "v2"
    case docSaved of
      DocSaved docRev2 _ -> do
        docConflict <- cmdSaveDoc 5 repo identity docId docRev1 "v3-stale"
        case docConflict of
          DocSaveConflict curRev curContent _ -> do
            assertEqual "doc conflict returns latest rev" docRev2 curRev
            assertEqual "doc conflict returns latest content" "v2" curContent
          other -> fail ("expected DocSaveConflict, got " <> show other)
      other -> fail ("expected DocSaved, got " <> show other)

    -- 3. cmdIssueAction honors configured relation aliases and fails closed on source anchors
    (issueA, _) <- cmdCreateIssue 5 repo identity Nothing "Issue A"
      "See [src.txt](src.txt). Passage: \"legacy_marker\"" "ready" [] Nothing False
    (issueB, _) <- cmdCreateIssue 5 repo identity Nothing "Issue B" "Dep" "ready" [] Nothing False
    -- Configure a custom depends-on alias
    _ <- appendTestPayload repo identity context (object
      [ "operation" .= ("config.set" :: Text.Text)
      , "key" .= ("relations.depends_on_aliases" :: Text.Text)
      , "key_version" .= (1 :: Int)
      , "reset" .= False
      , "value" .= (["needs"] :: [Text.Text])
      , "updated_at" .= ("2026-01-01T00:00:00Z" :: Text.Text)
      ])
    cmdIssueAction 5 repo identity issueA (ActLinkAdd "needs" issueB)
    withProjection directory repo context "layer-c-alias" $ \database -> do
      rels <- query database
        "SELECT source_id,kind,target_id FROM issue_relations WHERE source_id=?" [SqlText issueA]
      assertEqual "cmdIssueAction resolved configured relation alias"
        [[SqlText issueA, SqlText "depends-on", SqlText issueB]] rels
    -- Resolve must fail while snippet still exists in src.txt
    assertThrows "cmdIssueAction ActResolve fails while anchor snippet exists"
      (cmdIssueAction 5 repo identity issueA (ActResolve False Nothing))

    -- 4. Typed Health FindingKind + WhyReason (WhyClaimed carries UTCTime)
    lease <- claimIssue repo (trustVerificationView context) identity "agent-c" issueB 600
    withProjection directory repo context "layer-c-why" $ \database -> do
      graph <- loadHealthGraph repo (trustVerificationView context) database
      cfg <- loadRepoConfig database
      case explainWhy cfg graph issueB of
        Nothing -> fail "expected WhyReport for issueB"
        Just rep -> do
          assert "claimed issue is not ready" (not (whyReady rep))
          assert "whyReasons includes typed WhyClaimed with UTCTime"
            (WhyClaimed "agent-c" (liveLeaseExpiresAt lease) `elem` whyReasons rep)
      -- Verify FindingKind <-> findingCode alignment
      assertEqual "FindingCycle code" "cycle" (findingKindCode FindingCycle)
      assertEqual "FindingLeaseRefBloat code" "leases.ref-bloat" (findingKindCode FindingLeaseRefBloat)

testLayerD1FileIndexAndConversations :: IO ()
testLayerD1FileIndexAndConversations = withScratch "layer-d1" $ \directory -> do
  -- 1. Escape-aware JSON byte prefilter + colliding 8-char prefix preserves full 32-char IDs
  let id1 = "deadbeef000000000000000000000001"
      id2 = "deadbeef000000000000000000000002"
      uniqueId = "cafe1234000000000000000000000099"
      sha1 = "a1b2c3d4e5f60718293a4b5c6d7e8f9012345678"
      docId = "d0c01234000000000000000000000001"
  matcher <- buildRepoRefMatcher
    [("issue", id1), ("issue", id2), ("issue", uniqueId), ("doc", docId)]
    [("gremlin:/notes/plan.md", docId)]
    [sha1]
  -- JSON-escaped \n, \t, \b preceding bare hex IDs and escaped \/ in doc paths
  assert "lineMightMatchJsonBytes matches SHA after \\n"
    (lineMightMatchJsonBytes matcher "{\"text\":\"Commits:\\na1b2c3d fix\"}")
  assert "lineMightMatchJsonBytes matches ref after \\b (hex escape letter)"
    (lineMightMatchJsonBytes matcher "{\"text\":\"prefix\\bcafe1234 suffix\"}")
  assert "lineMightMatchJsonBytes matches JSON-escaped gremlin:\\/ path"
    (lineMightMatchJsonBytes matcher "{\"text\":\"see gremlin:\\/notes\\/plan.md\"}")
  assert "lineMightMatchJsonBytes matches full 32-char ID even when 8-char prefix collides"
    (lineMightMatchJsonBytes matcher (TextEncoding.encodeUtf8 ("{\"text\":\"check " <> id1 <> "\"}")))
  assertEqual "lookupGremlinRef resolves full 32-char ID on 8-char prefix collision"
    (Just ("issue", id1)) (lookupGremlinRef matcher id1)
  assertEqual "lookupGremlinRef rejects ambiguous 8-char prefix"
    Nothing (lookupGremlinRef matcher "deadbeef")

  -- 2. scanBlockMentions applies commit noise guard per-line (not across multi-line turn)
  let manyCommits = [Text.pack (show (2000000 + i) <> replicate 33 'b') | i <- [1 .. 20 :: Int]]
  multiMatcher <- buildRepoRefMatcher [] [] manyCommits
  let multiLineTurn = Text.unlines (map (Text.take 8) manyCommits)
  assertEqual "scanBlockMentions keeps 20 commits across 20 separate lines"
    20 (length (scanBlockMentions multiMatcher multiLineTurn))

  -- 3. XML prompt scraper safety (never truncates unclosed tags or hijacks prose)
  assertEqual "stripXmlBlock preserves unclosed <system-reminder> prose"
    "Fix parsing of <system-reminder> in logs"
    (stripXmlBlock "system-reminder" "Fix parsing of <system-reminder> in logs")
  assertEqual "classifyUserMessage keeps prose mentioning <command-name>"
    (UserPrompt "We should escape <command-name> in the renderer")
    (classifyUserMessage "We should escape <command-name> in the renderer")

  -- 4. Claude updateClaudeMeta keeps updating last_messaged_at & gitBranch past turn 2
  let turn1 = "{\"type\":\"user\",\"sessionId\":\"s1\",\"cwd\":\"/repo\",\"gitBranch\":\"main\",\"timestamp\":\"2026-12-01T10:00:00Z\",\"message\":{\"role\":\"user\",\"content\":\"First prompt\"}}"
      turn2 = "{\"type\":\"assistant\",\"timestamp\":\"2026-12-01T10:01:00Z\",\"message\":{\"role\":\"assistant\",\"model\":\"claude-opus\",\"content\":\"Reply 1\"}}"
      turn3 = "{\"type\":\"user\",\"gitBranch\":\"feat/d1\",\"timestamp\":\"2026-12-01T10:05:00Z\",\"message\":{\"role\":\"user\",\"content\":\"Second prompt\"}}"
      turn4 = "{\"type\":\"assistant\",\"timestamp\":\"2026-12-01T10:09:00Z\",\"message\":{\"role\":\"assistant\",\"content\":\"Reply 2\"}}"
      metaAcc = foldl' updateClaudeMeta emptyClaudeMetaAcc [turn1, turn2, turn3, turn4]
  assertEqual "Claude last_messaged_at updates on turn 4" (Just "2026-12-01T10:09:00Z") (cmaLastMessagedAt metaAcc)
  assertEqual "Claude branch updates on turn 3" (Just "feat/d1") (cmaBranch metaAcc)
  assertEqual "Claude turn count counts all 4 turns" 4 (cmaTurnCount metaAcc)

  -- 5. Antigravity PLANNER_RESPONSE indexes tool_calls even when content is non-empty
  let agLine = "{\"type\":\"PLANNER_RESPONSE\",\"created_at\":\"2026-12-01T12:00:00Z\",\"step_index\":2,\"content\":\"Working on it\",\"tool_calls\":[{\"name\":\"read_file\",\"args\":\"cafe1234\"}]}"
      (agRole, _, _, agBody) = parseAntigravityJsonlLine agLine
  assertEqual "Antigravity combined content+tool_calls keeps assistant role" "assistant" agRole
  assert "Antigravity combined content+tool_calls retains tool_calls payload" ("cafe1234" `Text.isInfixOf` agBody)

  -- 6. FileIndex matcher_digest invalidation + T3 real peek + Claude step_count reset + confinement
  let repoDir = directory </> "repo"
      t3Dir = directory </> "t3"
      t3UserData = t3Dir </> "userdata"
      claudeDir = directory </> "claude"
      codexDir = directory </> "codex"
      agDir = directory </> "antigravity"
      idxPath = directory </> "conv.sqlite3"
      outsideFile = directory </> "outside-secret.jsonl"
  createDirectoryIfMissing True repoDir
  createDirectoryIfMissing True t3UserData
  createDirectoryIfMissing True claudeDir
  createDirectoryIfMissing True codexDir
  createDirectoryIfMissing True agDir
  writeFile outsideFile "{\"secret\":\"nope\"}\n"
  callProcess "git" ["init", "-q", repoDir]
  callProcess "git" ["-C", repoDir, "config", "user.email", "test@example.com"]
  callProcess "git" ["-C", repoDir, "config", "user.name", "Test"]
  writeFile (repoDir </> "README.md") "References cafe1234 and later new99999.\n"
  callProcess "git" ["-C", repoDir, "add", "README.md"]
  callProcess "git" ["-C", repoDir, "commit", "-q", "-m", "init"]
  repo <- discoverRepository (Just repoDir)
  canonRepo <- canonicalizePath repoDir

  -- Confinement rejects symlink escape outside codexDir
  createdCodexEscape <- tryCreateSymlink outsideFile (codexDir </> "escape.jsonl")
  when createdCodexEscape $
    assert "isConfinedUnder rejects symlink escaping tool root" . not =<< isConfinedUnder codexDir (codexDir </> "escape.jsonl")

  -- FileIndex: initial scan finds cafe1234; adding new99999 to matcher invalidates digest & rescans unchanged README.md!
  m1 <- buildRepoRefMatcher [("issue", uniqueId)] [] []
  scannedA <- refreshRepoFileIndexWithMatcher repo m1
  assert "initial FileIndex scan scans README.md" (scannedA >= 1)
  assertEqual "initial scan finds cafe1234" 1 . length =<< queryFileMentions repo "issue" uniqueId
  let newHexIssue = "9999aaaa000000000000000000000001"
  writeFile (repoDir </> "NOTES.md") "Mentions 9999aaaa cleanly.\n"
  callProcess "git" ["-C", repoDir, "add", "NOTES.md"]
  callProcess "git" ["-C", repoDir, "commit", "-q", "-m", "add notes"]
  _ <- refreshRepoFileIndexWithMatcher repo m1
  assertEqual "before matcher update, 9999aaaa is not indexed" 0 . length =<< queryFileMentions repo "issue" newHexIssue
  m2 <- buildRepoRefMatcher [("issue", uniqueId), ("issue", newHexIssue)] [] []
  scannedB <- refreshRepoFileIndexWithMatcher repo m2
  assert "matcher_digest change rescans unchanged NOTES.md" (scannedB >= 1)
  assertEqual "after matcher update, 9999aaaa is backlinked in unchanged NOTES.md" 1 . length
    =<< queryFileMentions repo "issue" newHexIssue

  -- T3 real peek (returns real T3 message text, NOT "Recorded via session metadata.", with zero HOME mutation!)
  let t3DbFile = t3UserData </> "statev2.sqlite"
  withDatabase t3DbFile Nothing $ \t3Db -> do
    execute t3Db "CREATE TABLE projection_projects (project_id TEXT, workspace_root TEXT, deleted_at TEXT)" []
    execute t3Db "CREATE TABLE projection_threads (thread_id TEXT, project_id TEXT, title TEXT, branch TEXT, worktree_path TEXT, created_at TEXT, updated_at TEXT, archived_at TEXT, deleted_at TEXT)" []
    execute t3Db "CREATE TABLE projection_thread_messages (message_id TEXT, thread_id TEXT, role TEXT, created_at TEXT, text TEXT)" []
    execute t3Db "INSERT INTO projection_projects VALUES ('p1', ?, NULL)" [SqlText (Text.pack canonRepo)]
    execute t3Db "INSERT INTO projection_threads VALUES ('t3-real-peek', 'p1', 'T3 Peek Thread', 'main', ?, '2026-12-01T09:00:00Z', '2026-12-01T09:05:00Z', NULL, NULL)"
      [SqlText (Text.pack canonRepo)]
    execute t3Db "INSERT INTO projection_thread_messages VALUES ('msg-42', 't3-real-peek', 'assistant', '2026-12-01T09:05:00Z', 'Fixed root cause in cafe1234 directly.')" []
  let projDbPath = directory </> "proj.sqlite3"
  withDatabase projDbPath Nothing $ \projDb -> do
    execute projDb "CREATE TABLE issues (id TEXT, removed_at TEXT)" []
    execute projDb "CREATE TABLE documents (id TEXT, path TEXT)" []
    execute projDb "INSERT INTO issues VALUES (?, NULL)" [SqlText uniqueId]
    let convPaths = ConversationSourcePaths idxPath codexDir claudeDir agDir t3Dir 0
        cfg = defaultConversationConfig
    nT3 <- refreshRepoConversationsWith cfg convPaths repo projDb "repo-d1" []
    assert "T3 refresh indexed thread" (nT3 >= 1)
    peekRes <- peekConversationMentionWithConfig cfg convPaths repo projDb "repo-d1" "t3" "t3-real-peek" "issue" uniqueId
    case peekRes of
      Right PeekTurnResult {..} -> do
        assertEqual "T3 peek returns real message body" "Fixed root cause in cafe1234 directly." peekContent
        assertEqual "T3 peek returns real message id" (Just "msg-42") peekRecordId
      Left err -> fail ("expected real T3 peek, got error: " <> Text.unpack err)
    -- Pruning vanished T3 thread when deleted from statev2.sqlite
    withDatabase t3DbFile Nothing $ \t3Db ->
      execute t3Db "UPDATE projection_threads SET deleted_at='2026-12-01T10:00:00Z' WHERE thread_id='t3-real-peek'" []
    _ <- refreshRepoConversationsWith cfg convPaths repo projDb "repo-d1" []
    remaining <- queryConversationMentionsWithConfig cfg (Just idxPath) "repo-d1" "issue" uniqueId
    assertEqual "deleted T3 thread pruned from conversation_mentions" [] remaining

testLayerD2WebRoutesDaemonMarkdown :: IO ()
testLayerD2WebRoutesDaemonMarkdown = do
  -- 1. Structural route parsing: handles short/overlapping paths cleanly without negative slices
  assertEqual "short /api/reviews/reply is MethodNotAllowed, not slice panic"
    MethodNotAllowed (parseRepoRoute methodPost ["api", "reviews", "reply"])
  assertEqual "valid /api/reviews/<id>/reply parses review ID"
    (PostApiReviewReply "rev-42") (parseRepoRoute methodPost ["api", "reviews", "rev-42", "reply"])
  assertEqual "valid /api/doc/<id>/history parses doc ID"
    (GetApiDocHistory "doc-99") (parseRepoRoute methodGet ["api", "doc", "doc-99", "history"])
  assertEqual "DELETE on repo route returns MethodNotAllowed"
    MethodNotAllowed (parseRepoRoute methodDelete ["issue", "abc"])
  assertEqual "katex font asset parses structurally"
    (TopStatic (AssetKatexFont "KaTeX_Main-Regular.woff2"))
    (parseTopRoute methodGet ["assets", "fonts", "katex", "KaTeX_Main-Regular.woff2"])
  assertEqual "nested conversation path joins segments"
    (GetConversation "claude/agent-abc123")
    (parseRepoRoute methodGet ["conversation", "claude", "agent-abc123"])
  assertEqual "GET /secrets parses GetSecrets"
    GetSecrets (parseRepoRoute methodGet ["secrets"])
  assertEqual "POST /secrets parses PostSecretSet"
    PostSecretSet (parseRepoRoute methodPost ["secrets"])
  assertEqual "POST /secrets/remove parses PostSecretRemove"
    PostSecretRemove (parseRepoRoute methodPost ["secrets", "remove"])
  assertEqual "POST /api/secret/reveal parses PostApiSecretReveal"
    PostApiSecretReveal (parseRepoRoute methodPost ["api", "secret", "reveal"])
  assertEqual "GET /commits parses GetCommits"
    GetCommits (parseRepoRoute methodGet ["commits"])
  assertEqual "GET /conversations parses GetConversations"
    GetConversations (parseRepoRoute methodGet ["conversations"])
  assertEqual "GET /settings aliases GetRepo"
    GetRepo (parseRepoRoute methodGet ["settings"])

  -- 2. Typed Daemon HTTP response parser (retiring "404" `isInfixOf` show failure)
  assertEqual "parses 200 JSON response"
    (Right (DaemonHttpResponse 200 "HTTP/1.1 200 OK" "{\"ok\":true}"))
    (parseHttpResponse "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n{\"ok\":true}")
  assertEqual "parses 404 response status code"
    (Right (DaemonHttpResponse 404 "HTTP/1.1 404 Not Found" "Unknown"))
    (parseHttpResponse "HTTP/1.1 404 Not Found\r\nContent-Length: 7\r\n\r\nUnknown")
  assert "rejects malformed status line" (isLeft (parseHttpResponse "GARBAGE\r\n\r\n"))

  -- 3. Pure markdownPlainText without HTML round-trip or leaked tags
  let sampleMd = Text.unlines
        [ "# Heading **Bold** `code`"
        , ""
        , "> [!NOTE] Heads up"
        , "> Check [Spec](gremlin:/spec.md) and `a < b & c`."
        , ""
        , "| Col A | Col B |"
        , "| --- | --- |"
        , "| 1 | ~~old~~ *new* |"
        ]
      plainTxt = markdownPlainText sampleMd
  assert "plain text keeps heading words" ("Heading Bold code" `Text.isInfixOf` plainTxt)
  assert "plain text keeps callout title & link label" ("Heads up Check Spec" `Text.isInfixOf` plainTxt)
  assert "plain text preserves literal < and & unescaped" ("a < b & c" `Text.isInfixOf` plainTxt)
  assert "plain text strips HTML tags completely" (not ("<strong>" `Text.isInfixOf` plainTxt))

  -- 4. Typed IssueBacklinkOrigin href routing (retiring blWhere substring scraping)
  assertEqual "comment-only backlink links to #comments"
    "/issue/abc12345#comments"
    (issueBacklinkHref "abc12345" (IssueBacklinkOrigin False 2 False))
  assertEqual "description + comment backlink links to issue root"
    "/issue/abc12345"
    (issueBacklinkHref "abc12345" (IssueBacklinkOrigin True 1 False))
  assertEqual "creation commit only links to issue root"
    "/issue/abc12345"
    (issueBacklinkHref "abc12345" (IssueBacklinkOrigin False 0 True))

testPass1TypedErrors :: IO ()
testPass1TypedErrors = withScratch "pass1a-errors" $ \directory -> do
  -- 1. CryptoError is thrown structurally (not IOException/userError)
  cryptoRes <- try (randomBytes (-1)) :: IO (Either CryptoError BS.ByteString)
  assert "randomBytes (-1) throws typed CryptoError" (isLeft cryptoRes)

  -- 2. DatabaseError distinguishes auth failures and general SQL faults
  let dbPath = directory </> "keyed.sqlite3"
  key1 <- randomBytes 32
  key2 <- randomBytes 32
  withDatabase dbPath (Just key1) $ \db ->
    execute db "CREATE TABLE t (x INTEGER)" []
  authRes <- try (withDatabase dbPath (Just key2) (\_ -> pure ())) :: IO (Either DatabaseError ())
  case authRes of
    Left (DatabaseAuthFailed _) -> pure ()
    other -> fail ("expected DatabaseAuthFailed, got: " <> show other)
  faultRes <- try (withDatabase dbPath (Just key1) (\db -> execute db "SELECT * FROM nonexistent_table" []))
    :: IO (Either DatabaseError ())
  case faultRes of
    Left (DatabaseFault _ _) -> pure ()
    other -> fail ("expected DatabaseFault, got: " <> show other)

  -- 3. Agent ID containing 'busy' does NOT trigger ErrBusy (no classifyFailure string matching)
  let repoDir = directory </> "repo"
  createDirectoryIfMissing True repoDir
  callProcess "git" ["-C", repoDir, "init", "-q"]
  callProcess "git" ["-C", repoDir, "config", "user.email", "test@example.com"]
  callProcess "git" ["-C", repoDir, "config", "user.name", "Test User"]
  let keyPath = directory </> "keys" </> "id_ed25519"
  createDirectoryIfMissing True (takeDirectory keyPath)
  generateIdentity keyPath
  let baseOpts = GlobalOptions
        { globalRepo = Just repoDir
        , globalIdentity = Just keyPath
        , globalAgentId = Just "agent-busy-worker"
        , globalMessageFormat = Just Json
        , globalLockTimeoutSeconds = 5
        , globalHistorical = False
        }
  rcInit <- runGremlin (GremlinRequest baseOpts (Init False False))
  assertEqual "init succeeds" 0 rcInit
  rcAdd <- runGremlin (GremlinRequest baseOpts
    (Issue (IssueAdd (Just "Test claim error") (Just "Body") Nothing [] (Just "ready") False Nothing)))
  assertEqual "issue add succeeds" 0 rcAdd
  rcClaim1 <- runGremlin (GremlinRequest baseOpts (Issue (IssueClaim Nothing 600)))
  assertEqual "first claim succeeds" 0 rcClaim1
  -- Second claim by a different agent when no ready issue remains must exit 5 (ErrClaimUnavailable),
  -- NOT 7 (ErrBusy), even though the agent ID contains "busy".
  let opts2 = baseOpts { globalAgentId = Just "database is locked busy agent" }
  rcClaim2 <- runGremlin (GremlinRequest opts2 (Issue (IssueClaim Nothing 600)))
  assertEqual "claim unavailable returns exit code 5 (not ErrBusy 7)" 5 rcClaim2

testPass1bEventPayload :: IO ()
testPass1bEventPayload = withScratch "pass1b-payload" $ \directory -> do
  -- 1. Valid payload parses into typed EventPayload
  let validDoc = object
        [ "schema" .= (1 :: Int)
        , "operation" .= ("doc.add" :: Text.Text)
        , "agent_id" .= ("agent-1b" :: Text.Text)
        , "id" .= ("doc-1" :: Text.Text)
        , "path" .= ("/notes/spec.md" :: Text.Text)
        , "title" .= ("Spec" :: Text.Text)
        , "content" .= ("# Hello" :: Text.Text)
        , "tags" .= (["rfc"] :: [Text.Text])
        , "updated_at" .= ("2026-12-12T00:00:00Z" :: Text.Text)
        ]
  case parseEventPayload validDoc of
    Right (EventPayload (Just "agent-1b") (OpDocAdd DocAddPayload {..})) -> do
      assertEqual "parsed doc id" "doc-1" daId
      assertEqual "parsed doc content" "# Hello" daContent
    other -> fail ("expected typed OpDocAdd, got: " <> show other)

  -- 2. Unknown fields & unsupported operations are rejected inside openDataEvent
  (repo, id1, ctxPub) <- initializedRepository directory "pub-1b"
  let state = trustContextState ctxPub
      findActor fp = if fp == publicIdentityFingerprint (identityPublic id1)
        then Just (identityPublic id1) else Nothing
      badPayload = object
        [ "schema" .= (1 :: Int)
        , "operation" .= ("doc.add" :: Text.Text)
        , "id" .= ("doc-bad" :: Text.Text)
        , "path" .= ("/bad.md" :: Text.Text)
        , "content" .= ("x" :: Text.Text)
        , "updated_at" .= ("2026-12-12T00:00:00Z" :: Text.Text)
        , "unexpected_field" .= True
        ]
  signedBad <- createDataEvent id1 (trustStateRepository state) PublicEvent [] (trustStateId state) 0 badPayload
  openedBad <- openDataEvent Public findActor (const Nothing) (unverifyDocument signedBad)
  assert "openDataEvent rejects payload with unknown fields" (isLeft openedBad)
  signedGood <- createDataEvent id1 (trustStateRepository state) PublicEvent [] (trustStateId state) 0 validDoc
  openedGood <- openDataEvent Public findActor (const Nothing) (unverifyDocument signedGood)
  case openedGood of
    Right ev -> case eventPayloadOp (dataEventPayload ev) of
      OpDocAdd d -> assertEqual "openDataEvent yields typed DocAddPayload" "doc-1" (daId d)
      other -> fail ("unexpected op: " <> show other)
    Left err -> fail ("expected Right DataEvent, got Left: " <> err)
  void (pure repo)

testPass3HostEnvAndLowFixes :: IO ()
testPass3HostEnvAndLowFixes = withScratch "pass3-hostenv-low" $ \directory -> do
  -- 1. Explicit HostEnv injection: custom home dir & movable clock with ZERO setEnv
  let fakeHome = directory </> "fake-home"
  createDirectoryIfMissing True fakeHome
  baseTime <- getCurrentTime
  clockRef <- newIORef baseTime
  let testEnv = defaultHostEnv
        { hostHomeDir = pure fakeHome
        , hostNow = readIORef clockRef
        }
  idPath <- defaultIdentityPathWithEnv testEnv
  assertEqual "defaultIdentityPathWithEnv uses injected home"
    (fakeHome </> ".gremlin" </> "keys" </> "id_default") idPath
  daemonPath <- daemonStatePathWithEnv testEnv
  assertEqual "daemonStatePathWithEnv uses injected home"
    (fakeHome </> ".gremlin" </> "serve" </> "daemon.json") daemonPath
  let sampleDaemon = DaemonFile 43210 "ctrl-tok" "browser-tok"
  writeDaemonFileWithEnv testEnv sampleDaemon
  readBack <- readDaemonFileWithEnv testEnv
  assert "daemon file round-trips under injected home" (readBack == Just sampleDaemon)
  writeFile daemonPath "{corrupt json"
  repaired <- repairGremlinDaemonStateWithEnv testEnv
  assert "repairGremlinDaemonStateWithEnv quarantines corrupt daemon file" repaired
  afterRepair <- readDaemonFileWithEnv testEnv
  assert "corrupt daemon file moved aside" (afterRepair == Nothing)

  -- Movable clock expires leases deterministically without sleeping
  (repo, id1, ctx) <- initializedRepository directory "clock-lease"
  let view = trustVerificationView ctx
  _ <- claimIssueWithEnv testEnv repo view id1 "agent-clock" "issue-123" 60
  liveBefore <- activeLeasesWithEnv testEnv repo view
  assertEqual "lease is active before injected clock expires it" 1 (length liveBefore)
  writeIORef clockRef (addUTCTime 61 baseTime)
  liveAfter <- activeLeasesWithEnv testEnv repo view
  assertEqual "lease expires immediately when injected clock advances" 0 (length liveAfter)

  -- Anchor & Conversations paths respect HostEnv with ZERO setEnv
  aPath <- anchorPathWithEnv testEnv repo ctx
  assert "anchorPathWithEnv lives under injected home" (take (length fakeHome) aPath == fakeHome)
  gPath <- governanceHeadPathWithEnv testEnv ctx
  assert "governanceHeadPathWithEnv lives under injected home" (take (length fakeHome) gPath == fakeHome)
  saveConversationConfigWithEnv testEnv (defaultConversationConfig { convEnabled = True })
  loadedConvCfg <- loadConversationConfigWithEnv testEnv
  assert "conversation config round-trips under injected HostEnv" (convEnabled loadedConvCfg)
  convPaths <- defaultConversationSourcePathsWithEnv testEnv
  assertEqual "conversationsIndexPathWithEnv uses injected home"
    (fakeHome </> ".gremlin" </> "conversations-index.sqlite3") (pathsIndexDb convPaths)

  -- Concurrent runGremlinWithEnv across two isolated repos & homes without setEnv
  let runIsolatedWorker label = do
        let wHome = directory </> ("concurrent-home-" <> label)
            wRepo = directory </> ("concurrent-repo-" <> label)
        createDirectoryIfMissing True wHome
        createDirectoryIfMissing True wRepo
        callProcess "git" ["-C", wRepo, "init", "-q"]
        let wEnv = defaultHostEnv { hostHomeDir = pure wHome }
            wOpts = GlobalOptions (Just wRepo) Nothing (Just ("agent-" <> Text.pack label)) (Just Json) 5 False
        rc1 <- runGremlinWithEnv wEnv (GremlinRequest wOpts (Init False False))
        rc2 <- runGremlinWithEnv wEnv (GremlinRequest wOpts
          (Issue (IssueAdd (Just ("Concurrent " <> Text.pack label)) (Just "Body") Nothing [] (Just "ready") False Nothing)))
        rc3 <- runGremlinWithEnv wEnv (GremlinRequest wOpts (Issue (IssueClaim Nothing 300)))
        keyExists <- doesFileExist (wHome </> ".gremlin" </> "keys" </> "id_default")
        reposExists <- doesDirectoryExist (wHome </> ".gremlin" </> "repos")
        pure (rc1 == 0 && rc2 == 0 && rc3 == 0 && keyExists && reposExists)
  doneA <- newEmptyMVar
  doneB <- newEmptyMVar
  void $ forkFinally (runIsolatedWorker "a") (putMVar doneA)
  void $ forkFinally (runIsolatedWorker "b") (putMVar doneB)
  resA <- takeMVar doneA >>= either (throwIO :: SomeException -> IO Bool) pure
  resB <- takeMVar doneB >>= either (throwIO :: SomeException -> IO Bool) pure
  assert "concurrent runGremlinWithEnv worker A succeeded in isolated home" resA
  assert "concurrent runGremlinWithEnv worker B succeeded in isolated home" resB

  -- 2. Watch.hs fallback inventory TTL when native watch is inactive vs active
  let watchRoot = directory </> "watch-fallback"
      watchCommon = watchRoot </> ".git"
  createDirectoryIfMissing True watchCommon
  let watchRepo = Repository watchRoot watchCommon watchCommon (watchRoot </> ".gremlin") Nothing
  watch <- newRepositoryWatch
  assertEqual "newRepositoryWatch starts with nativeActive = False" False =<< watchNativeActive watch
  fetches <- newIORef (0 :: Int)
  let fetch = modifyIORef' fetches (+ 1) >> pure ["README.md"]
  _ <- cachedMarkdownInventoryWithTtl 0 watch fetch
  _ <- cachedMarkdownInventoryWithTtl 0 watch fetch
  assertEqual "inactive watch with 0s fallback TTL refreshes every call" 2 =<< readIORef fetches
  FS.withManager $ \manager -> bracket (startRepositoryWatch manager watchRepo watch) id $ \_ -> do
    assertEqual "active native watch sets watchNativeActive = True" True =<< watchNativeActive watch
    _ <- cachedMarkdownInventoryWithTtl 0 watch fetch
    _ <- cachedMarkdownInventoryWithTtl 0 watch fetch
    assertEqual "active native watch reuses cached inventory even with 0s fallback TTL" 3 =<< readIORef fetches
  assertEqual "stopping watch resets watchNativeActive = False" False =<< watchNativeActive watch

  -- 3. TagExpression.hs returns structured TagParseError ADT
  assertEqual "empty tag expression" (Left EmptyTagExpression) (parseTagExpression "   ")
  assertEqual "empty quoted tag" (Left EmptyQuotedTagName) (parseTagExpression "\"\"")
  assertEqual "unterminated quote" (Left UnterminatedQuotedTagName) (parseTagExpression "'unclosed")
  assertEqual "missing closing paren" (Left MissingClosingParen) (parseTagExpression "(bug AND ui")
  assertEqual "missing operand" (Left ExpectedTagOrOpenParen) (parseTagExpression "bug AND")
  assertEqual "unexpected token"
    (Left (UnexpectedToken "AND" "a tag name or opening parenthesis"))
    (parseTagExpression "AND bug")
  assertEqual "renderTagParseError preserves exact message"
    "missing closing parenthesis" (renderTagParseError MissingClosingParen)

  -- 4. mermaidScript checks Accept-Encoding per RFC 9110
  let mkReq hdrs = defaultRequest { requestHeaders = hdrs }
      gzipReq = mkReq [("Accept-Encoding", "gzip, deflate, br")]
      weightedReq = mkReq [("Accept-Encoding", "br, gzip;q=0.5")]
      rejectedWildcardReq = mkReq [("Accept-Encoding", "gzip;q=0, *;q=1")]
      identityReq = mkReq [("Accept-Encoding", "identity")]
      missingReq = mkReq []
  assert "acceptsGzip matches gzip token" (acceptsGzip gzipReq)
  assert "acceptsGzip matches positive q-value" (acceptsGzip weightedReq)
  assert "acceptsGzip honors explicit gzip;q=0 over wildcard" (not (acceptsGzip rejectedWildcardReq))
  assert "acceptsGzip rejects identity-only" (not (acceptsGzip identityReq))
  assert "acceptsGzip rejects missing Accept-Encoding" (not (acceptsGzip missingReq))
  let okResp = mermaidScript gzipReq
      naResp = mermaidScript identityReq
  assertEqual "mermaidScript returns 200 when gzip accepted" status200 (responseStatus okResp)
  assertEqual "mermaidScript sets Content-Encoding: gzip" (Just "gzip") (lookup hContentEncoding (responseHeaders okResp))
  assertEqual "mermaidScript sets Vary: Accept-Encoding on 200" (Just "Accept-Encoding") (lookup "Vary" (responseHeaders okResp))
  assertEqual "mermaidScript returns 406 when gzip not accepted" status406 (responseStatus naResp)
  assertEqual "mermaidScript sets Vary: Accept-Encoding on 406" (Just "Accept-Encoding") (lookup "Vary" (responseHeaders naResp))

  -- 5. Unified Markdown AST drives Web HTML, Web plain text, and TUI rendering identically
  let sharedMd = Text.unlines
        [ "# Shared AST"
        , ""
        , "> [!WARNING] Watch out"
        , "> Keep `one` parser for **Web** and *TUI*."
        , ""
        , "| Col A | Col B |"
        , "| --- | --- |"
        , "| `x | y` | escaped \\| pipe |"
        ]
      ast = parseMarkdownDocument sharedMd
      tuiRendered = Text.intercalate "\n" . map (Text.concat . map (\(Terminal.Span _ t) -> t))
        . Terminal.terminalLines 60 $ Terminal.parseMarkdown sharedMd
      webHtml = renderMarkdown sharedMd
      webPlain = markdownPlainText sharedMd
  assertEqual "shared AST has heading, callout, and table" 3 (length ast)
  case ast of
    [MdHeading 1 "Shared AST" _, MdCallout CalloutWarning Nothing "Watch out" _, MdTable _ _ _] -> pure ()
    other -> fail ("unexpected shared AST: " <> show other)
  assert "Web HTML renders callout from shared AST" ("callout-warning" `Text.isInfixOf` webHtml)
  assert "Web plain text renders callout title & cell from shared AST"
    ("Watch out" `Text.isInfixOf` webPlain && "escaped | pipe" `Text.isInfixOf` webPlain)
  assert "TUI renders callout title & cell from shared AST"
    ("Watch out" `Text.isInfixOf` tuiRendered && "escaped | pipe" `Text.isInfixOf` tuiRendered)

testPhaseTypesAndHtml :: IO ()
testPhaseTypesAndHtml = do
  -- 1. Sealed Gremlin.Web.Html escapes text and attributes by construction
  let rendered = Html.renderHtml $
        Html.doctype <>
        Html.el "div"
          [ Html.class_ "card"
          , Html.attr "data-x" "a'b\"<>&"
          , Html.boolAttr "hidden" False
          , Html.boolAttr "open" True
          ]
          ( Html.text "<script>alert('x') & \"y\"</script>" <>
            Html.voidEl "input" [Html.type_ "checkbox", Html.boolAttr "disabled" True, Html.boolAttr "checked" False] <>
            Html.intercalateHtml (Html.text " · ") [Html.text "one", Html.text "two"] <>
            Html.rawHtml "<b>trusted</b>"
          )
  assertEqual "Gremlin.Web.Html renders escaped text, escaped attrs, bool attrs, void tags, and rawHtml"
    ("<!doctype html><div class='card' data-x='a&#39;b&quot;&lt;&gt;&amp;' open>" <>
     "&lt;script&gt;alert(&#39;x&#39;) &amp; &quot;y&quot;&lt;/script&gt;" <>
     "<input type='checkbox' disabled>one · two<b>trusted</b></div>")
    rendered
  assertEqual "renderHtmlUtf8 encodes rendered HTML as UTF-8"
    (TextEncoding.encodeUtf8 "<span>α</span>")
    (Html.renderHtmlUtf8 (Html.el "span" [] (Html.text "α")))

  -- 2. Sealed ReplicaId and WritableRepository
  assert "mkReplicaId rejects empty string" (isLeft (mkReplicaId ""))
  assert "mkReplicaId rejects path traversal" (isLeft (mkReplicaId "../escape"))
  assert "mkReplicaId rejects control chars" (isLeft (mkReplicaId "abc\ndef"))
  assert "mkReplicaId accepts valid replica identifier" (either (const False) (const True) (mkReplicaId "replica_01-abc"))

  withScratch "phase-types" $ \directory -> do
    let freshDir = directory </> "fresh"
        initDir = directory </> "init"
    createDirectoryIfMissing True freshDir
    createDirectoryIfMissing True initDir
    callProcess "git" ["-C", freshDir, "init", "-q"]
    freshRepo <- discoverRepository (Just freshDir)
    assertEqual "fresh repo has no replicaId" Nothing (repositoryReplicaId freshRepo)
    missingErr <- try @GremlinError (requireWritableRepository freshRepo)
    assert "requireWritableRepository fails before replica initialization" (isLeft missingErr)

    (repo, identity, context) <- initializedRepository initDir "phase_key"
    let otherKeyPath = directory </> "other_key"
    generateIdentity otherKeyPath
    otherIdentity <- loadIdentity otherKeyPath

    -- 3. SignedDocument Unverified vs Verified phase separation
    let payload = object ["kind" .= ("probe" :: Text.Text), "n" .= (1 :: Int)]
    verifiedDoc <- signDocument identity DomainDataEvent payload
    let encoded = encodeSignedDocument verifiedDoc
    unverifiedDoc <- either fail pure (decodeSignedDocument encoded)
    reVerified <- verifyDocument (identityPublic identity) DomainDataEvent unverifiedDoc
    assert "verifyDocument promotes valid Unverified document to Verified" (isJust reVerified)
    wrongVerify <- verifyDocument (identityPublic otherIdentity) DomainDataEvent unverifiedDoc
    assertEqual "verifyDocument rejects mismatched signer key" Nothing wrongVerify
    let tampered = BS.take (BS.length encoded - 3) encoded <> "XX}"
    case decodeSignedDocument tampered of
      Left _ -> pure ()
      Right badUnverified -> do
        badVerify <- verifyDocument (identityPublic identity) DomainDataEvent badUnverified
        assertEqual "verifyDocument rejects tampered signature bytes" Nothing badVerify

    -- 4. WritableRepository + LiveLease vs released Lease
    wRepo <- requireWritableRepository repo
    assert "writableReplicaId is non-empty" (not (Text.null (replicaIdText (writableReplicaId wRepo))))
    let vView = trustVerificationView context
    live <- claimIssue repo vView identity "agent-phase" "issue-phase-1" 300
    assertEqual "claimIssue returns LiveLease for issue" "issue-phase-1" (liveLeaseIssue live)
    active1 <- activeLeases repo vView
    assertEqual "activeLeases returns LiveLease list with 1 claim" 1 (length active1)
    released <- releaseIssue repo vView identity "agent-phase" "issue-phase-1"
    case leaseStatus released of
      LeaseStatusReleased _ -> pure ()
      LeaseStatusActive _ -> fail "expected released lease to carry LeaseStatusReleased"
    active2 <- activeLeases repo vView
    assertEqual "activeLeases excludes released lease" 0 (length active2)

    -- 5. cmdSetSecret / cmdRemoveSecret round-trip via Web query models
    epochSet <- cmdSetSecret 10 repo identity Nothing "WEB_API_KEY" (Just "Demo key") "s3cr3t-value"
    assertEqual "cmdSetSecret uses current trust epoch" 0 epochSet
    dbKey <- deriveDatabaseKey context
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just dbKey) $ \db -> do
      secretList <- loadWebSecrets db
      assertEqual "loadWebSecrets lists stored secret metadata"
        [WebSecretSummary "WEB_API_KEY" "Demo key" 0] secretList
      cipher <- loadWebSecretCipher db "WEB_API_KEY"
      assert "loadWebSecretCipher returns encrypted payload" (isJust cipher)
    cmdRemoveSecret 10 repo identity Nothing "WEB_API_KEY"
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") (Just dbKey) $ \db -> do
      secretList2 <- loadWebSecrets db
      assertEqual "cmdRemoveSecret removes secret from projection" [] secretList2

-- | Create a native file symlink via 'System.Directory.createFileLink'.
-- On POSIX this always succeeds and fails the test loudly if it cannot.
-- On Windows, native symlinks require developer mode or elevated privilege;
-- if the OS refuses symlink creation, returns 'False' so symlink-specific
-- sub-assertions are skipped rather than crashing on MSYS2 @ln -s@ copy-fallback.
tryCreateSymlink :: FilePath -> FilePath -> IO Bool
#ifndef mingw32_HOST_OS
tryCreateSymlink target linkPath = createFileLink target linkPath >> pure True
#else
tryCreateSymlink target linkPath = do
  res <- try (createFileLink target linkPath) :: IO (Either SomeException ())
  case res of
    Right () -> pathIsSymbolicLink linkPath
    Left _ -> pure False
#endif
