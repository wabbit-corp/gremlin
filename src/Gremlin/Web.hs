module Gremlin.Web
  ( serveGremlin
  , renderMarkdown
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (filterM, when)
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Gremlin.Crypto (randomBytes)
import Gremlin.Database
import Gremlin.Identity (encodeBase64Url)
import Gremlin.Lease (Lease (..), activeLeases)
import Gremlin.Repository (Repository (..), listRefTips)
import Gremlin.Trust (TrustContext)
import Gremlin.WebAssets (gremlinIcon, pagellaBold, pagellaItalic, pagellaRegular)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import System.Directory (doesFileExist, pathIsSymbolicLink)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), isAbsolute, takeExtension, takeFileName)
import System.Info (os)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import System.IO.Error (tryIOError)
import System.Process (callProcess, readProcessWithExitCode)

serveGremlin :: Repository -> TrustContext -> Database -> Int -> Bool -> Bool -> IO ()
serveGremlin repo context database requestedPort noOpen writeEnabled = do
  when writeEnabled $ ioError (userError
    "the browser UI is read-only in this release; omit --write")
  token <- encodeBase64Url <$> randomBytes 32
  exchanged <- newIORef False
  if requestedPort == 0
    then do
      (port, socket) <- openFreePort
      announce port token
      runSettingsSocket (serverSettings port) socket
        (application repo context database token exchanged)
    else do
      announce requestedPort token
      runSettings (serverSettings requestedPort)
        (application repo context database token exchanged)
 where
  serverSettings port = setHost "127.0.0.1" (setPort port defaultSettings)
  announce port token = do
    let url = "http://127.0.0.1:" <> show port <> "/auth?token=" <> Text.unpack token
    putStrLn ("Gremlin is serving " <> repositoryRoot repo <> " at " <> url)
    if noOpen then pure () else openBrowser url

application :: Repository -> TrustContext -> Database -> Text -> IORef Bool -> Application
application repo context database token exchanged request respond
  | not (validHost request) = respond (plain status400 "Invalid Host header.")
  | rawPathInfo request == "/auth" = case lookup "token" (queryString request) of
      Just (Just candidate) | constantTimeEquals (Text.encodeUtf8 token) candidate -> do
        accepted <- atomicModifyIORef' exchanged (\used -> (True, not used))
        if accepted then respond $ responseLBS status303
          [(hLocation, "/"), (hSetCookie, cookie token)] ""
        else respond (plain status403 "Browser token has already been exchanged.")
      _ -> respond (plain status403 "Invalid or expired browser token.")
  | not (authenticated token request) = respond (plain status401
      "Authenticate using the URL printed by gremlin serve.")
  | requestMethod request /= methodGet = respond (plain status405 "Read-only server.")
  | rawPathInfo request == "/events" = liveEvents repo database request >>= respond
  | rawPathInfo request == "/live.js" = respond liveScript
  | rawPathInfo request == "/assets/gremlin-icon.png" = respond (png gremlinIcon)
  | rawPathInfo request == "/assets/pagella-regular.woff2" = respond (font pagellaRegular)
  | rawPathInfo request == "/assets/pagella-bold.woff2" = respond (font pagellaBold)
  | rawPathInfo request == "/assets/pagella-italic.woff2" = respond (font pagellaItalic)
  | rawPathInfo request == "/file" =
      repositoryDocumentPage repo context database (queryText "path" request) >>= respond
  | rawPathInfo request == "/" = dashboard repo context database request >>= respond
  | "/issue/" `BS.isPrefixOf` rawPathInfo request =
      issuePage repo context database (decodeRoutePath 7 request) >>= respond
  | "/doc/" `BS.isPrefixOf` rawPathInfo request =
      documentPage repo context database (decodeRoutePath 5 request) >>= respond
  | otherwise = respond (plain status404 "Not found.")
 where
  decodeRoutePath prefix = Text.decodeUtf8 . BS.drop prefix . rawPathInfo

dashboard :: Repository -> TrustContext -> Database -> Request -> IO Response
dashboard repo context database request = do
  revision <- browserRevision repo database
  let selectedTag = queryText "tag" request
      showAll = queryText "view" request == Just "all"
  issues <- query database
    "SELECT id,title,body,status,updated_at FROM issues WHERE (?=1 OR status NOT IN ('done','cancelled')) AND (? IS NULL OR EXISTS (SELECT 1 FROM issue_tags t WHERE t.issue_id=issues.id AND t.tag=?)) ORDER BY CASE status WHEN 'in_progress' THEN 0 WHEN 'blocked' THEN 1 WHEN 'ready' THEN 2 WHEN 'backlog' THEN 3 ELSE 4 END,updated_at DESC,id LIMIT 300"
    [ SqlInteger (if showAll then 1 else 0)
    , maybe SqlNull SqlText selectedTag
    , maybe SqlNull SqlText selectedTag
    ]
  issueTags <- query database "SELECT issue_id,tag FROM issue_tags ORDER BY tag" []
  workspace <- loadWorkspace repo context database
  let heading = if showAll then "All issues" else "Open work"
      qualifier = maybe "" (\tag -> " tagged “" <> tag <> "”") selectedTag
      emptyText = maybe "No open issues." (\tag -> "No open issues tagged “" <> tag <> "”.") selectedTag
      content =
        "<div class='workspace-heading'><div><p class='eyebrow'>Repository workspace</p><h1>" <>
        escape (heading <> qualifier) <> "</h1></div>" <> viewTabs showAll selectedTag <> "</div>" <>
        summaryStrip workspace <>
        (if null issues then emptyState emptyText else issueCards issueTags issues)
  pure (html status200 (page revision heading repo workspace selectedTag content))

issuePage :: Repository -> TrustContext -> Database -> Text -> IO Response
issuePage repo context database identifier = do
  revision <- browserRevision repo database
  rows <- query database
    "SELECT id,title,body,status,created_at,updated_at FROM issues WHERE id=?"
    [SqlText identifier]
  tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag"
    [SqlText identifier]
  comments <- query database
    "SELECT body,actor,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id"
    [SqlText identifier]
  outgoing <- query database
    "SELECT kind,target_id FROM issue_relations WHERE source_id=? ORDER BY kind,target_id"
    [SqlText identifier]
  incoming <- query database
    "SELECT kind,source_id FROM issue_relations WHERE target_id=? ORDER BY kind,source_id"
    [SqlText identifier]
  anchors <- query database
    "SELECT path,snippet,predicate FROM issue_anchors WHERE issue_id=? ORDER BY path,snippet"
    [SqlText identifier]
  claims <- filter ((== identifier) . leaseIssue) <$> activeLeases repo context
  workspace <- loadWorkspace repo context database
  pure $ case rows of
    [[SqlText issueId, SqlText title, SqlText body, SqlText status,
      SqlText created, SqlText updated]] -> html status200
        (page revision title repo workspace Nothing $
          breadcrumb "/" "Issues" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue</p><h1>" <>
          escape title <> "</h1></div><span class='status status-" <> statusClass status <> "'>" <>
          escape status <> "</span>" <> tagLinks tags <> "<p class='record-id'><code>" <>
          escape issueId <> "</code></p></header>" <>
          "<article class='markdown paper'>" <> renderMarkdown body <> "</article>" <>
          recordGrid claims comments outgoing incoming anchors <>
          "<p class='record-meta'>Created " <> escape created <> " · Updated " <> escape updated <> "</p>")
    _ -> plain status404 "Unknown issue."

documentPage :: Repository -> TrustContext -> Database -> Text -> IO Response
documentPage repo context database identifier = do
  revision <- browserRevision repo database
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE id=?"
    [SqlText identifier]
  workspace <- loadWorkspace repo context database
  pure $ case rows of
    [[SqlText _, SqlText path, SqlText title, SqlText content, SqlText updated]] ->
      let displayTitle = if Text.null title then lastPathPart path else title
      in html status200 (page revision displayTitle repo workspace Nothing $
          breadcrumb "/" "Project memory" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Document</p><h1>" <>
          escape displayTitle <> "</h1><p class='document-path'>" <> escape path <>
          "</p></div></header><article class='markdown paper'>" <> renderMarkdown content <>
          "</article><p class='record-meta'>Updated " <> escape updated <> "</p>")
    _ -> plain status404 "Unknown document."

repositoryDocumentPage :: Repository -> TrustContext -> Database -> Maybe Text -> IO Response
repositoryDocumentPage repo context database requestedPath = do
  revision <- browserRevision repo database
  workspace <- loadWorkspace repo context database
  case requestedPath of
    Just path | path `elem` workspaceRepositoryMarkdown workspace -> do
      result <- readRepositoryMarkdown repo path
      pure $ case result of
        Right content -> html status200 (page revision (lastPathPart path) repo workspace Nothing $
          breadcrumb "/" "Repository Markdown" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Repository file</p><h1>" <>
          escape (lastPathPart path) <> "</h1><p class='document-path'>" <> escape path <>
          "</p></div></header><article class='markdown paper'>" <> renderMarkdown content <>
          "</article>")
        Left message -> plain status422 (Text.encodeUtf8 message)
    _ -> pure (plain status404 "Unknown repository Markdown file.")

data Workspace = Workspace
  { workspaceDocuments :: ![[SqlValue]]
  , workspaceRepositoryMarkdown :: ![Text]
  , workspaceTagCounts :: ![[SqlValue]]
  , workspaceClaims :: ![Lease]
  , workspaceOpenIssues :: !Int
  , workspaceTotalIssues :: !Int
  }

loadWorkspace :: Repository -> TrustContext -> Database -> IO Workspace
loadWorkspace repo context database = do
  documents <- query database
    "SELECT id,path,COALESCE(title,'') FROM documents ORDER BY path" []
  repositoryMarkdown <- repositoryMarkdownFiles repo
  tagCounts <- query database
    "SELECT t.tag,COUNT(*) FROM issue_tags t JOIN issues i ON i.id=t.issue_id WHERE i.status NOT IN ('done','cancelled') GROUP BY t.tag ORDER BY COUNT(*) DESC,t.tag" []
  claims <- activeLeases repo context
  counts <- query database
    "SELECT SUM(CASE WHEN status NOT IN ('done','cancelled') THEN 1 ELSE 0 END),COUNT(*) FROM issues" []
  let (openCount, totalCount) = case counts of
        [[SqlInteger openValue, SqlInteger totalValue]] ->
          (fromIntegral openValue, fromIntegral totalValue)
        [[SqlNull, SqlInteger totalValue]] -> (0, fromIntegral totalValue)
        _ -> (0, 0)
  pure Workspace
    { workspaceDocuments = documents
    , workspaceRepositoryMarkdown = repositoryMarkdown
    , workspaceTagCounts = tagCounts
    , workspaceClaims = claims
    , workspaceOpenIssues = openCount
    , workspaceTotalIssues = totalCount
    }

repositoryMarkdownFiles :: Repository -> IO [Text]
repositoryMarkdownFiles repo = do
  (exitCode, output, _) <- readProcessWithExitCode "git"
    ["-C", repositoryRoot repo, "ls-files", "--cached", "--others", "--exclude-standard", "-z"] ""
  case exitCode of
    ExitFailure _ -> pure []
    ExitSuccess -> filterM available
      (filter validRepositoryMarkdown (Text.splitOn "\0" (Text.pack output)))
 where
  available path = do
    let fullPath = repositoryRoot repo </> Text.unpack path
    exists <- doesFileExist fullPath
    if not exists then pure False else not <$> pathIsSymbolicLink fullPath

validRepositoryMarkdown :: Text -> Bool
validRepositoryMarkdown path =
  let parts = Text.splitOn "/" path
      extension = Text.toLower (Text.pack (takeExtension (Text.unpack path)))
  in not (Text.null path) && not (isAbsolute (Text.unpack path)) &&
    all (\part -> not (Text.null part) && part /= "." && part /= "..") parts &&
    ".git" `notElem` parts && ".gremlin" `notElem` parts &&
    extension `elem` [".md", ".markdown", ".mdown", ".mkd"]

readRepositoryMarkdown :: Repository -> Text -> IO (Either Text Text)
readRepositoryMarkdown repo path = do
  let fullPath = repositoryRoot repo </> Text.unpack path
  result <- tryIOError $ withBinaryFile fullPath ReadMode $ \handle -> do
    size <- hFileSize handle
    when (size > maxMarkdownBytes) $ ioError
      (userError "Repository Markdown files larger than 2 MiB are not rendered.")
    bytes <- BS.hGet handle (fromIntegral size)
    either (const (ioError (userError "Repository Markdown must be UTF-8."))) pure
      (Text.decodeUtf8' bytes)
  pure (either (Left . Text.pack . show) Right result)
 where
  maxMarkdownBytes = 2 * 1024 * 1024

page :: Text -> Text -> Repository -> Workspace -> Maybe Text -> Text -> Text
page revision title repo workspace selectedTag content =
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>" <>
  escape title <> " · Gremlin</title><link rel='icon' href='/assets/gremlin-icon.png'>" <>
  "<style>" <> styles <>
  "</style><script src='/live.js' data-revision='" <> escape revision <>
  "' defer></script></head><body><a class='skip-link' href='#main'>Skip to workspace</a>" <>
  topbar repo <> "<div class='app-layout'>" <>
  sidebar workspace selectedTag <> "<main id='main' class='workspace'>" <> content <>
  "</main></div></body></html>"

topbar :: Repository -> Text
topbar repo =
  "<header class='topbar'><a class='brand' href='/'><span class='brand-mark'>" <>
  "<img src='/assets/gremlin-icon.png' alt=''></span>" <>
  "<span><strong>Gremlin</strong><small>" <> escape repoName <> "</small></span></a>" <>
  "<p class='repo-path'>" <> escape (Text.pack (repositoryRoot repo)) <> "</p>" <>
  "<div class='topbar-actions'><button class='theme-toggle' type='button' " <>
  "aria-label='Use dark theme' title='Use dark theme'>☾</button>" <>
  "<p class='live-indicator'><span></span> Local live view</p></div></header>"
 where
  repoName = Text.pack (takeFileName (repositoryRoot repo))

sidebar :: Workspace -> Maybe Text -> Text
sidebar workspace selectedTag =
  "<aside class='sidebar' aria-label='Repository navigation'>" <>
  "<nav class='primary-nav'><a class='nav-link' href='/'><span>Open work</span><b>" <>
  tshow (workspaceOpenIssues workspace) <> "</b></a>" <>
  "<a class='nav-link' href='/?view=all'><span>All issues</span><b>" <>
  tshow (workspaceTotalIssues workspace) <> "</b></a></nav>" <>
  "<section class='side-section'><div class='side-heading'><h2>Work by tag</h2>" <>
  maybe "" (const "<a href='/'>clear</a>") selectedTag <> "</div>" <>
  tagCloud (workspaceTagCounts workspace) selectedTag <> "</section>" <>
  "<section class='side-section documents'><div class='side-heading'><h2>Project memory</h2><span>" <>
  tshow (length (workspaceDocuments workspace)) <> "</span></div>" <>
  documentTree "/doc/" (workspaceDocuments workspace) <> "</section>" <>
  "<section class='side-section documents'><div class='side-heading'><h2>Repository Markdown</h2><span>" <>
  tshow (length (workspaceRepositoryMarkdown workspace)) <> "</span></div>" <>
  documentTree "/file?path=" (repositoryMarkdownRows (workspaceRepositoryMarkdown workspace)) <>
  "</section>" <>
  "<section class='side-section claims'><div class='side-heading'><h2>Active claims</h2><span>" <>
  tshow (length (workspaceClaims workspace)) <> "</span></div>" <>
  compactClaims (workspaceClaims workspace) <> "</section></aside>"

summaryStrip :: Workspace -> Text
summaryStrip workspace =
  "<section class='summary-strip' aria-label='Repository summary'>" <>
  metric (workspaceOpenIssues workspace) "open issues" <>
  metric (length (workspaceClaims workspace)) "active claims" <>
  metric (length (workspaceDocuments workspace) + length (workspaceRepositoryMarkdown workspace))
    "documents" <> "</section>"
 where
  metric value label = "<div><strong>" <> tshow value <> "</strong><span>" <> label <> "</span></div>"

viewTabs :: Bool -> Maybe Text -> Text
viewTabs showAll selectedTag = "<nav class='view-tabs' aria-label='Issue view'>" <>
  tab (not showAll) (withTag "/") "Open" <> tab showAll (withTag "/?view=all") "All" <> "</nav>"
 where
  withTag base = case selectedTag of
    Nothing -> base
    Just tag -> base <> (if "?" `Text.isInfixOf` base then "&tag=" else "?tag=") <> urlComponent tag
  tab active href label = "<a" <> (if active then " aria-current='page'" else "") <>
    " href='" <> href <> "'>" <> label <> "</a>"

issueCards :: [[SqlValue]] -> [[SqlValue]] -> Text
issueCards tagRows rows = "<section class='issue-list'>" <> foldMap issueCard rows <> "</section>"
 where
  byIssue = Map.fromListWith (<>)
    [(identifier, [tag]) | [SqlText identifier, SqlText tag] <- tagRows]
  issueCard [SqlText identifier, SqlText title, SqlText body, SqlText status, SqlText updated] =
    "<article class='issue-card'><div class='issue-card-main'><div class='issue-card-heading'>" <>
    "<span class='status status-" <> statusClass status <> "'>" <> escape status <> "</span>" <>
    "<a href='/issue/" <> escape identifier <> "'><h2>" <> escape title <> "</h2></a></div>" <>
    "<p>" <> escape (summarize body) <> "</p><div class='tag-row'>" <>
    foldMap tagPill (Map.findWithDefault [] identifier byIssue) <> "</div></div>" <>
    "<div class='issue-card-meta'><code>" <> escape (Text.take 8 identifier) <>
    "</code><time>" <> escape (shortDate updated) <> "</time></div></article>"
  issueCard _ = ""
  summarize body =
    let compact = Text.unwords (Text.words body)
        prefix = Text.take 220 compact
        wholeWords = Text.stripEnd (Text.dropWhileEnd (/= ' ') prefix)
        clipped = if Text.null wholeWords then prefix else wholeWords
    in if Text.length compact > 220 then clipped <> "…" else compact

tagCloud :: [[SqlValue]] -> Maybe Text -> Text
tagCloud [] _ = "<p class='empty compact'>No tags on open work.</p>"
tagCloud rows selected = "<div class='tag-cloud'>" <> foldMap tag rows <> "</div>"
 where
  tag [SqlText name, SqlInteger count] = "<a class='tag-filter" <>
    (if selected == Just name then " selected" else "") <> "' href='/?tag=" <>
    urlComponent name <> "'><span>" <> escape name <> "</span><b>" <> tshow count <> "</b></a>"
  tag _ = ""

tagLinks :: [[SqlValue]] -> Text
tagLinks [] = ""
tagLinks rows = "<div class='tag-row record-tags'>" <>
  foldMap (\case [SqlText tag] -> tagPill tag; _ -> "") rows <> "</div>"

tagPill :: Text -> Text
tagPill tag = "<a class='tag-pill' href='/?tag=" <> urlComponent tag <> "'>" <> escape tag <> "</a>"

compactClaims :: [Lease] -> Text
compactClaims [] = "<p class='empty compact'>Nothing claimed right now.</p>"
compactClaims leases = "<ul class='claim-list'>" <> foldMap claim leases <> "</ul>"
 where
  claim lease = "<li><span class='claim-dot'></span><a href='/issue/" <> escape (leaseIssue lease) <>
    "'><strong>" <> escape (leaseAgentId lease) <> "</strong><small>" <>
    escape (Text.take 8 (leaseIssue lease)) <> " · until " <>
    escape (timePart (Text.pack (show (leaseExpiresAt lease)))) <> "</small></a></li>"

recordGrid :: [Lease] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> Text
recordGrid claims comments outgoing incoming anchors =
  "<div class='record-grid'>" <>
  detailSection "Active claims" (claimDetails claims) <>
  detailSection "Relations" (relationList outgoing incoming) <> "</div>" <>
  detailSection "Comments" (commentList comments) <>
  detailSection "Source anchors" (anchorList anchors)

detailSection :: Text -> Text -> Text
detailSection title content = "<section class='detail-section'><h2>" <> escape title <> "</h2>" <> content <> "</section>"

claimDetails :: [Lease] -> Text
claimDetails [] = "<p class='empty'>No active claim.</p>"
claimDetails leases = "<ul class='detail-list'>" <> foldMap claim leases <> "</ul>"
 where
  claim lease = "<li><strong>" <> escape (leaseAgentId lease) <> "</strong><span>Expires " <>
    escape (Text.pack (show (leaseExpiresAt lease))) <> "</span></li>"

commentList :: [[SqlValue]] -> Text
commentList [] = "<p class='empty'>No comments yet.</p>"
commentList rows = "<div class='comment-list'>" <> foldMap comment rows <> "</div>"
 where
  comment [SqlText body, SqlText actor, SqlText created] =
    "<article class='comment'><div class='markdown'>" <> renderMarkdown body <>
    "</div><footer><code>" <> escape (Text.take 18 actor) <> "…</code><time>" <>
    escape created <> "</time></footer></article>"
  comment _ = ""

relationList :: [[SqlValue]] -> [[SqlValue]] -> Text
relationList outgoing incoming
  | null outgoing && null incoming = "<p class='empty'>No relations.</p>"
  | otherwise = "<ul class='detail-list'>" <> foldMap (relation "Outgoing") outgoing <>
      foldMap (relation "Incoming") incoming <> "</ul>"
 where
  relation direction [SqlText kind, SqlText other] = "<li><span>" <> direction <> " · " <>
    escape kind <> "</span><a href='/issue/" <> escape other <> "'><code>" <>
    escape (Text.take 10 other) <> "…</code></a></li>"
  relation _ _ = ""

anchorList :: [[SqlValue]] -> Text
anchorList [] = "<p class='empty'>No source anchors.</p>"
anchorList rows = "<div class='anchor-list'>" <> foldMap anchor rows <> "</div>"
 where
  anchor [SqlText path, SqlText snippet, SqlText predicate] =
    "<article><header><code>" <> escape path <> "</code><span>must be " <>
    escape predicate <> "</span></header><pre>" <> escape snippet <> "</pre></article>"
  anchor _ = ""

breadcrumb :: Text -> Text -> Text
breadcrumb href label = "<nav class='breadcrumb'><a href='" <> href <> "'>← " <> escape label <> "</a></nav>"

emptyState :: Text -> Text
emptyState message = "<section class='empty-state'><span>✓</span><h2>Clear for now</h2><p>" <>
  escape message <> "</p></section>"

data DocumentLeaf = DocumentLeaf !Text !Text
data DocumentTree = DocumentTree !(Maybe DocumentLeaf) !(Map.Map Text DocumentTree)

repositoryMarkdownRows :: [Text] -> [[SqlValue]]
repositoryMarkdownRows = map $ \path ->
  [SqlText path, SqlText path, SqlText (Text.pack (takeFileName (Text.unpack path)))]

documentTree :: Text -> [[SqlValue]] -> Text
documentTree _ [] = "<p class='empty compact'>No documents yet.</p>"
documentTree route rows = "<nav class='document-tree' aria-label='Document tree'>" <>
  renderTree route (foldl insertRow emptyTree rows) <> "</nav>"
 where
  emptyTree = DocumentTree Nothing Map.empty
  insertRow tree [SqlText identifier, SqlText path, SqlText title] =
    insertDocument (pathParts path) (DocumentLeaf identifier title) tree
  insertRow tree _ = tree

insertDocument :: [Text] -> DocumentLeaf -> DocumentTree -> DocumentTree
insertDocument [] leaf (DocumentTree _ children) = DocumentTree (Just leaf) children
insertDocument (part : rest) leaf (DocumentTree current children) =
  let child = Map.findWithDefault (DocumentTree Nothing Map.empty) part children
  in DocumentTree current (Map.insert part (insertDocument rest leaf child) children)

renderTree :: Text -> DocumentTree -> Text
renderTree route (DocumentTree _ children) =
  "<ul>" <> foldMap (uncurry renderNode) (Map.toAscList children) <> "</ul>"
 where
  renderNode name (DocumentTree leaf nested)
    | Map.null nested = "<li class='file'>" <> maybe (escape name) (leafLink name) leaf <> "</li>"
    | otherwise = "<li class='folder'><details open><summary>" <> escape name <> "</summary>" <>
        maybe "" (\value -> "<div class='folder-index'>" <> leafLink name value <> "</div>") leaf <>
        renderTree route (DocumentTree Nothing nested) <> "</details></li>"
  leafLink name (DocumentLeaf identifier title) = "<a href='" <> route <> urlComponent identifier <> "' title='" <>
    escape title <> "'>" <> escape name <> "</a>"

pathParts :: Text -> [Text]
pathParts path = filter (not . Text.null) (Text.splitOn "/" withoutScheme)
 where
  withoutScheme = fromMaybe path (Text.stripPrefix "gremlin:/" path)

lastPathPart :: Text -> Text
lastPathPart path = case reverse (pathParts path) of
  value : _ -> value
  [] -> path

renderMarkdown :: Text -> Text
renderMarkdown input = renderBlocks (Text.lines input)

renderBlocks :: [Text] -> Text
renderBlocks [] = ""
renderBlocks (line : rest)
  | Text.null (Text.strip line) = renderBlocks rest
  | "```" `Text.isPrefixOf` Text.stripStart line =
      let language = Text.strip (Text.drop 3 (Text.stripStart line))
          (codeLines, remaining) = break
            (\candidate -> "```" `Text.isPrefixOf` Text.stripStart candidate) rest
          afterFence = case remaining of [] -> []; _ : more -> more
          languageAttr = if Text.null language then "" else " data-language='" <> escape language <> "'"
      in "<pre><code" <> languageAttr <> ">" <> escape (Text.intercalate "\n" codeLines) <>
         "</code></pre>" <> renderBlocks afterFence
  | Just (level, heading) <- markdownHeading line =
      "<h" <> tshow level <> ">" <> renderInline heading <> "</h" <> tshow level <> ">" <>
      renderBlocks rest
  | isRule line = "<hr>" <> renderBlocks rest
  | "> " `Text.isPrefixOf` Text.stripStart line =
      let (quoted, remaining) = span
            (\candidate -> "> " `Text.isPrefixOf` Text.stripStart candidate) (line : rest)
          textValue = Text.unlines (map (Text.drop 2 . Text.stripStart) quoted)
      in "<blockquote>" <> renderBlocks (Text.lines textValue) <> "</blockquote>" <> renderBlocks remaining
  | isBullet line =
      let (items, remaining) = span isBullet (line : rest)
      in "<ul>" <> foldMap (\item -> "<li>" <> renderInline (Text.drop 2 (Text.stripStart item)) <> "</li>") items <>
         "</ul>" <> renderBlocks remaining
  | isOrdered line =
      let (items, remaining) = span isOrdered (line : rest)
      in "<ol>" <> foldMap (\item -> "<li>" <> renderInline (orderedBody item) <> "</li>") items <>
         "</ol>" <> renderBlocks remaining
  | otherwise =
      let (paragraph, remaining) = span (not . startsBlock) (line : rest)
      in "<p>" <> renderInline (Text.unwords (map Text.strip paragraph)) <> "</p>" <>
         renderBlocks remaining

markdownHeading :: Text -> Maybe (Int, Text)
markdownHeading line =
  let stripped = Text.stripStart line
      marks = Text.takeWhile (== '#') stripped
      remainder = Text.drop (Text.length marks) stripped
      level = Text.length marks
  in if level >= 1 && level <= 6 && " " `Text.isPrefixOf` remainder
      then Just (level, Text.strip remainder) else Nothing

startsBlock :: Text -> Bool
startsBlock line = Text.null (Text.strip line) ||
  "```" `Text.isPrefixOf` Text.stripStart line ||
  maybe False (const True) (markdownHeading line) || isRule line || isBullet line ||
  isOrdered line || "> " `Text.isPrefixOf` Text.stripStart line

isRule :: Text -> Bool
isRule line = Text.strip line `elem` ["---", "***", "___"]

isBullet :: Text -> Bool
isBullet line = any (`Text.isPrefixOf` Text.stripStart line) ["- ", "* ", "+ "]

isOrdered :: Text -> Bool
isOrdered line = case Text.breakOn ". " (Text.stripStart line) of
  (digits, suffix) -> not (Text.null digits) && Text.all isDigit digits && not (Text.null suffix)

orderedBody :: Text -> Text
orderedBody line = Text.drop 2 (snd (Text.breakOn ". " (Text.stripStart line)))

renderInline :: Text -> Text
renderInline value
  | Text.null value = ""
  | Just rest <- Text.stripPrefix "`" value = delimited "`" "code" rest
  | Just rest <- Text.stripPrefix "**" value = delimited "**" "strong" rest
  | Just rest <- Text.stripPrefix "*" value = delimited "*" "em" rest
  | Just rest <- Text.stripPrefix "[" value = case Text.breakOn "](" rest of
      (label, afterLabel) | not (Text.null afterLabel) ->
        let (target, afterTarget) = Text.breakOn ")" (Text.drop 2 afterLabel)
        in if Text.null afterTarget then "[" <> renderInline rest
           else renderLink label target <> renderInline (Text.drop 1 afterTarget)
      _ -> "[" <> renderInline rest
  | otherwise =
      let (plainText, remainder) = Text.span (`notElem` ("`*[" :: String)) value
      in if Text.null plainText
          then escape (Text.take 1 value) <> renderInline (Text.drop 1 value)
          else escape plainText <> renderInline remainder
 where
  delimited delimiter element rest = case Text.breakOn delimiter rest of
    (inside, after) | not (Text.null after) -> "<" <> element <> ">" <> escape inside <>
      "</" <> element <> ">" <> renderInline (Text.drop (Text.length delimiter) after)
    _ -> escape delimiter <> renderInline rest

renderLink :: Text -> Text -> Text
renderLink label target
  | any (`Text.isPrefixOf` target) ["https://", "http://"] =
      "<a href='" <> escape target <> "' rel='noreferrer' target='_blank'>" <> renderInline label <> "</a>"
  | otherwise = "<span class='source-link'>" <> renderInline label <> " <code>" <>
      escape target <> "</code></span>"

databaseRevision :: Database -> IO Text
databaseRevision database = query database
  "SELECT value FROM metadata WHERE key='projection_revision'" [] >>= \case
    [[SqlText revision]] -> pure revision
    _ -> ioError (userError "Gremlin projection has no revision marker")

browserRevision :: Repository -> Database -> IO Text
browserRevision repo database = do
  revision <- databaseRevision database
  leaseTips <- listRefTips repo "refs/gremlin/leases/"
  pure (revision <> ":" <> Text.intercalate "," (map snd leaseTips))

liveEvents :: Repository -> Database -> Request -> IO Response
liveEvents repo database request = do
  current <- browserRevision repo database
  let since = fromMaybe current (requestedRevision request)
  pure $ responseStream status200 eventStreamHeaders $ \write flush -> do
    _ <- write (Builder.byteString ": connected\n\n")
    _ <- flush
    if current /= since then notify write flush current
      else waitForChange write flush current (0 :: Int)
 where
  waitForChange write flush previous ticks = do
    threadDelay 250000
    current <- browserRevision repo database
    if current /= previous
      then notify write flush current
      else if ticks >= 59
        then do
          _ <- write (Builder.byteString ": keepalive\n\n")
          _ <- flush
          waitForChange write flush previous 0
        else waitForChange write flush previous (ticks + 1)
  notify write flush revision = do
    _ <- write (Builder.byteString "event: change\ndata: " <>
      Builder.byteString (Text.encodeUtf8 revision) <> Builder.byteString "\n\n")
    _ <- flush
    pure ()

requestedRevision :: Request -> Maybe Text
requestedRevision request = do
  encoded <- lookup "since" (queryString request)
  bytes <- encoded
  either (const Nothing) Just (Text.decodeUtf8' bytes)

queryText :: BS.ByteString -> Request -> Maybe Text
queryText name request = do
  encoded <- lookup name (queryString request)
  bytes <- encoded
  either (const Nothing) Just (Text.decodeUtf8' bytes)

liveScript :: Response
liveScript = javascript status200
  "(()=>{const root=document.documentElement;const button=document.querySelector('.theme-toggle');const stored=localStorage.getItem('gremlin-theme');if(stored==='light'||stored==='dark')root.dataset.theme=stored;const dark=()=>root.dataset.theme?root.dataset.theme==='dark':matchMedia('(prefers-color-scheme:dark)').matches;const sync=()=>{if(!button)return;const isDark=dark();button.textContent=isDark?'☀':'☾';const label=isDark?'Use light theme':'Use dark theme';button.setAttribute('aria-label',label);button.title=label;};if(button)button.addEventListener('click',()=>{const next=dark()?'light':'dark';root.dataset.theme=next;localStorage.setItem('gremlin-theme',next);sync();});sync();const node=document.querySelector('script[data-revision]');if(!node)return;const source=new EventSource('/events?since='+encodeURIComponent(node.dataset.revision));source.addEventListener('change',()=>{source.close();window.location.reload();});})();"

styles :: Text
styles = Text.unlines
  [ "@font-face{font-family:'Pagella';src:url('/assets/pagella-regular.woff2') format('woff2');font-style:normal;font-weight:400;font-display:swap}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-bold.woff2') format('woff2');font-style:normal;font-weight:700;font-display:swap}"
  , "@font-face{font-family:'Pagella';src:url('/assets/pagella-italic.woff2') format('woff2');font-style:italic;font-weight:400;font-display:swap}"
  , ":root,:root[data-theme='light']{color-scheme:light;--paper:#f6f1e7;--paper-deep:#eee6d7;--surface:#fffdf8;--ink:#231f20;--muted:#6d655f;--faint:#948b82;--rule:#d7cdbc;--accent:#8f2d24;--accent-soft:#ead7d0;--focus:#126b83;--green:#2e6a4f;--amber:#8b5b12;--blue:#315d83;--topbar-fill:color-mix(in srgb,var(--paper) 92%,transparent);--mark-fill:var(--accent);--mark-ink:#fff;--mark-shadow:none;--live-halo:#45a06f22;--nav-hover:var(--surface);--tag-active-border:var(--accent);--tag-active-bg:var(--accent-soft);--tag-active-ink:var(--accent);--selected-shadow:0 1px 2px #30180d18;--card-shadow:0 2px 10px #49311a08;--card-hover-border:#b9aa93;--card-hover-shadow:0 7px 24px #49311a10;--tag-hover-bg:var(--accent-soft);--tag-hover-ink:var(--accent);--status-progress-bg:#dce8f2;--status-progress-ink:var(--blue);--status-ready-bg:#dfece3;--status-ready-ink:var(--green);--status-blocked-bg:#f3e4c9;--status-blocked-ink:var(--amber);--status-backlog-bg:#e8e3dc;--status-backlog-ink:var(--muted);--status-done-bg:#e1e7df;--status-done-ink:#4f6553;--status-cancelled-bg:#eee1df;--status-cancelled-ink:#80544d;--empty-bg:#dfece3;--empty-ink:var(--green);--quote-rule:var(--accent);--sans:Inter,'Helvetica Neue',Arial,sans-serif;--serif:'Pagella',Palatino,'Book Antiqua',Georgia,serif;--mono:'SFMono-Regular',Consolas,'Liberation Mono',monospace}"
  , "*{box-sizing:border-box}html{background:var(--paper);scroll-behavior:smooth}body{margin:0;color:var(--ink);font:16px/1.5 var(--sans);text-rendering:optimizeLegibility}a{color:inherit}.skip-link{position:fixed;z-index:100;left:1rem;top:.5rem;transform:translateY(-160%);background:var(--ink);color:var(--paper);padding:.6rem 1rem}.skip-link:focus{transform:none}:focus-visible{outline:3px solid var(--focus);outline-offset:3px}"
  , ".topbar{position:sticky;top:0;z-index:20;height:68px;display:grid;grid-template-columns:280px minmax(0,1fr) auto;align-items:center;gap:1.5rem;padding:0 1.5rem;border-bottom:1px solid var(--rule);background:var(--topbar-fill);backdrop-filter:blur(16px)}.brand{display:flex;align-items:center;gap:.7rem;text-decoration:none}.brand-mark{display:grid;place-items:center;width:42px;height:42px;overflow:hidden;border-radius:10px;background:var(--mark-fill);color:var(--mark-ink);box-shadow:var(--mark-shadow)}.brand-mark img{display:block;width:40px;height:40px;object-fit:contain}.brand strong,.brand small{display:block}.brand strong{font:700 1rem var(--serif);letter-spacing:.01em}.brand small{max-width:190px;color:var(--muted);font-size:.72rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.repo-path{margin:0;color:var(--muted);font:12px var(--mono);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.topbar-actions{display:flex;align-items:center;gap:.8rem}.theme-toggle{display:grid;place-items:center;width:30px;height:30px;padding:0;border:1px solid var(--rule);border-radius:50%;background:var(--surface);color:var(--muted);font:1rem/1 var(--sans);cursor:pointer}.theme-toggle:hover{border-color:var(--amber);color:var(--amber)}.live-indicator{display:flex;align-items:center;gap:.45rem;margin:0;color:var(--muted);font-size:.78rem}.live-indicator span{width:8px;height:8px;border-radius:50%;background:var(--green);box-shadow:0 0 0 4px var(--live-halo)}"
  , ".app-layout{display:grid;grid-template-columns:280px minmax(0,1fr);min-height:calc(100vh - 68px)}.sidebar{position:sticky;top:68px;align-self:start;height:calc(100vh - 68px);overflow:auto;padding:1.35rem 1rem 3rem 1.5rem;border-right:1px solid var(--rule);background:var(--paper-deep)}.workspace{min-width:0;width:min(1100px,100%);margin:0 auto;padding:clamp(1.5rem,4vw,4rem)}"
  , ".primary-nav{display:grid;gap:.25rem}.nav-link{display:flex;justify-content:space-between;align-items:center;padding:.6rem .7rem;border-radius:7px;text-decoration:none;font-weight:650}.nav-link:hover{background:var(--nav-hover)}.nav-link b,.side-heading span{min-width:1.65rem;padding:.1rem .4rem;border:1px solid var(--rule);border-radius:999px;background:var(--surface);text-align:center;font-size:.7rem}.side-section{margin-top:1.75rem}.side-heading{display:flex;align-items:center;justify-content:space-between;margin-bottom:.65rem}.side-heading h2{margin:0;color:var(--muted);font-size:.7rem;letter-spacing:.11em;text-transform:uppercase}.side-heading a{color:var(--accent);font-size:.72rem}.tag-cloud{display:flex;flex-wrap:wrap;gap:.38rem}.tag-filter{display:inline-flex;gap:.4rem;align-items:center;padding:.28rem .48rem;border:1px solid var(--rule);border-radius:5px;background:color-mix(in srgb,var(--surface) 55%,transparent);text-decoration:none;font-size:.75rem}.tag-filter b{color:var(--muted);font-size:.65rem}.tag-filter:hover,.tag-filter.selected{border-color:var(--tag-active-border);background:var(--tag-active-bg);color:var(--tag-active-ink)}"
  , ".document-tree ul{list-style:none;margin:0;padding:0 0 0 .65rem}.document-tree>ul{padding:0}.document-tree li{margin:.18rem 0}.document-tree summary{cursor:pointer;color:var(--muted);font-size:.78rem;font-weight:650}.document-tree summary::marker{color:var(--faint)}.document-tree a{display:block;padding:.22rem .35rem;color:var(--ink);text-decoration:none;font-size:.78rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.document-tree a:hover{color:var(--accent);background:var(--nav-hover)}.folder-index{padding-left:.55rem}.file{padding-left:.3rem}.claim-list,.detail-list{list-style:none;margin:0;padding:0}.claim-list li{display:flex;gap:.5rem;align-items:flex-start;margin:.65rem 0}.claim-list a{text-decoration:none;min-width:0}.claim-list strong,.claim-list small{display:block}.claim-list strong{font-size:.76rem}.claim-list small{color:var(--muted);font:10px var(--mono);white-space:nowrap}.claim-dot{flex:0 0 auto;width:7px;height:7px;margin-top:.35rem;border-radius:50%;background:var(--green)}"
  , ".workspace-heading{display:flex;justify-content:space-between;align-items:end;gap:1rem;margin-bottom:1.5rem}.eyebrow{margin:0 0 .45rem;color:var(--accent);font-size:.69rem;font-weight:750;letter-spacing:.12em;text-transform:uppercase}.workspace-heading h1,.record-header h1{margin:0;font:700 clamp(2rem,4vw,3.25rem)/1.02 var(--serif);letter-spacing:-.035em;text-wrap:balance}.view-tabs{display:flex;padding:.2rem;border:1px solid var(--rule);border-radius:8px;background:var(--paper-deep)}.view-tabs a{padding:.4rem .75rem;border-radius:5px;text-decoration:none;font-size:.8rem}.view-tabs a[aria-current='page']{background:var(--surface);box-shadow:var(--selected-shadow);font-weight:700}.summary-strip{display:grid;grid-template-columns:repeat(3,1fr);margin-bottom:1.5rem;border-block:1px solid var(--rule)}.summary-strip div{display:flex;align-items:baseline;gap:.55rem;padding:.8rem 1rem;border-right:1px solid var(--rule)}.summary-strip div:last-child{border:0}.summary-strip strong{font:700 1.55rem var(--serif)}.summary-strip span{color:var(--muted);font-size:.75rem;text-transform:uppercase;letter-spacing:.06em}"
  , ".issue-list{display:grid;gap:.7rem}.issue-card{display:grid;grid-template-columns:minmax(0,1fr) auto;gap:1rem;padding:1.1rem 1.2rem;border:1px solid var(--rule);border-radius:10px;background:var(--surface);box-shadow:var(--card-shadow)}.issue-card:hover{border-color:var(--card-hover-border);box-shadow:var(--card-hover-shadow)}.issue-card-heading{display:flex;align-items:baseline;gap:.65rem}.issue-card-heading a{text-decoration:none}.issue-card h2{margin:0;font:700 1.25rem/1.2 var(--serif)}.issue-card p{max-width:76ch;margin:.45rem 0 .7rem;color:var(--muted);font:1rem/1.45 var(--serif)}.issue-card-meta{display:flex;flex-direction:column;align-items:end;justify-content:space-between;color:var(--faint);font-size:.7rem}.issue-card-meta code{font-family:var(--mono)}.tag-row{display:flex;flex-wrap:wrap;gap:.35rem}.tag-pill{padding:.17rem .45rem;border-radius:999px;background:var(--paper-deep);color:var(--muted);text-decoration:none;font-size:.68rem}.tag-pill:hover{background:var(--tag-hover-bg);color:var(--tag-hover-ink)}.status{display:inline-flex;align-items:center;width:max-content;padding:.14rem .42rem;border-radius:4px;font-size:.62rem;font-weight:750;letter-spacing:.055em;text-transform:uppercase}.status-in-progress{background:var(--status-progress-bg);color:var(--status-progress-ink)}.status-ready{background:var(--status-ready-bg);color:var(--status-ready-ink)}.status-blocked{background:var(--status-blocked-bg);color:var(--status-blocked-ink)}.status-backlog{background:var(--status-backlog-bg);color:var(--status-backlog-ink)}.status-done{background:var(--status-done-bg);color:var(--status-done-ink)}.status-cancelled{background:var(--status-cancelled-bg);color:var(--status-cancelled-ink)}"
  , ".breadcrumb{margin-bottom:2rem}.breadcrumb a{color:var(--muted);text-decoration:none;font-size:.8rem}.breadcrumb a:hover{color:var(--accent)}.record-header{display:grid;grid-template-columns:minmax(0,1fr) auto;align-items:start;gap:.75rem 1rem;margin-bottom:1.5rem}.record-title{min-width:0}.record-header h1{font-size:clamp(2rem,4vw,3rem)}.record-header>.status{margin-top:.3rem}.record-id,.document-path{grid-column:1/-1;margin:.1rem 0 0;color:var(--muted);font:12px var(--mono)}.record-tags{grid-column:1/-1}.paper{padding:clamp(1.4rem,3.5vw,3rem);border:1px solid var(--rule);border-radius:11px;background:var(--surface);box-shadow:0 12px 40px #49311a0b}.record-grid{display:grid;grid-template-columns:1fr 1fr;gap:1rem}.detail-section{margin-top:1rem;padding:1.1rem 1.2rem;border:1px solid var(--rule);border-radius:9px;background:color-mix(in srgb,var(--surface) 72%,transparent)}.detail-section>h2{margin:0 0 .85rem;color:var(--muted);font-size:.72rem;letter-spacing:.1em;text-transform:uppercase}.detail-list li{display:flex;justify-content:space-between;gap:1rem;margin:.45rem 0;font-size:.78rem}.detail-list span{color:var(--muted)}.record-meta{margin:1.2rem 0;color:var(--muted);font-size:.72rem}"
  , ".markdown{font:1.08rem/1.72 var(--serif)}.markdown>*:first-child{margin-top:0}.markdown>*:last-child{margin-bottom:0}.markdown h1,.markdown h2,.markdown h3,.markdown h4{font-family:var(--sans);line-height:1.16;letter-spacing:-.025em}.markdown h1{font-size:2rem}.markdown h2{margin:2.2rem 0 .8rem;padding-top:.4rem;border-top:1px solid var(--rule);font-size:1.48rem}.markdown h3{margin:1.7rem 0 .6rem;font-size:1.16rem}.markdown p{margin:.85rem 0}.markdown ul,.markdown ol{padding-left:1.35rem}.markdown li{margin:.3rem 0}.markdown blockquote{margin:1.3rem 0;padding:.1rem 0 .1rem 1.1rem;border-left:3px solid var(--quote-rule);color:var(--muted)}.markdown pre{overflow:auto;margin:1.15rem 0;padding:1rem 1.1rem;border:1px solid var(--rule);border-radius:7px;background:var(--paper-deep);font:13px/1.55 var(--mono);tab-size:2}.markdown code{font:.82em var(--mono)}.markdown p code,.markdown li code{padding:.08em .28em;border:1px solid var(--rule);border-radius:3px;background:var(--paper-deep)}.markdown a{color:var(--accent);text-underline-offset:.14em}.markdown hr{margin:2rem 0;border:0;border-top:1px solid var(--rule)}.source-link{border-bottom:1px dotted var(--rule)}.source-link code{color:var(--muted)}.comment-list{display:grid;gap:.65rem}.comment{padding:.85rem 1rem;border-left:3px solid var(--rule);background:var(--surface)}.comment .markdown{font-size:.95rem}.comment footer{display:flex;justify-content:space-between;gap:1rem;margin-top:.65rem;color:var(--faint);font-size:.68rem}.comment footer code{font-family:var(--mono)}.anchor-list{display:grid;gap:.7rem}.anchor-list article{padding:.8rem;border:1px solid var(--rule);background:var(--surface)}.anchor-list header{display:flex;justify-content:space-between;gap:1rem;color:var(--muted);font-size:.7rem}.anchor-list pre{overflow:auto;white-space:pre-wrap;font:12px/1.45 var(--mono)}"
  , ".empty{margin:.5rem 0;color:var(--muted);font:italic .95rem var(--serif)}.empty.compact{font-size:.8rem}.empty-state{display:grid;place-items:center;padding:4rem 1rem;border:1px dashed var(--rule);border-radius:10px;text-align:center}.empty-state span{display:grid;place-items:center;width:42px;height:42px;border-radius:50%;background:var(--empty-bg);color:var(--empty-ink);font-size:1.2rem}.empty-state h2{margin:.8rem 0 .2rem;font:700 1.4rem var(--serif)}.empty-state p{margin:0;color:var(--muted)}"
  , ":root[data-theme='dark']{color-scheme:dark;--paper:#151719;--paper-deep:#1b1e20;--surface:#24282b;--ink:#f1ede4;--muted:#bbb7ae;--faint:#8e8b84;--rule:#3c4246;--accent:#d55348;--accent-soft:#472522;--focus:#dfb657;--green:#58b99b;--amber:#d6aa50;--blue:#55aaa3;--topbar-fill:color-mix(in srgb,var(--paper) 90%,transparent);--mark-fill:linear-gradient(145deg,#b72f2c,var(--accent));--mark-ink:#fff2d2;--mark-shadow:inset 0 0 0 1px #f0c86742,0 3px 14px #08050566;--live-halo:color-mix(in srgb,var(--green) 20%,transparent);--nav-hover:color-mix(in srgb,var(--surface) 78%,var(--paper));--tag-active-border:var(--amber);--tag-active-bg:color-mix(in srgb,var(--amber) 14%,var(--surface));--tag-active-ink:#f0cc74;--selected-shadow:inset 0 -2px var(--accent),0 1px 5px #08050566;--card-shadow:0 3px 16px #08050533;--card-hover-border:#646a6e;--card-hover-shadow:0 10px 30px #08050566;--tag-hover-bg:color-mix(in srgb,var(--accent) 20%,var(--surface));--tag-hover-ink:#f08d7e;--status-progress-bg:#213b3b;--status-progress-ink:#83d5cd;--status-ready-bg:#203b32;--status-ready-ink:#7ed0b3;--status-blocked-bg:#44361d;--status-blocked-ink:#e2bb66;--status-backlog-bg:#303438;--status-backlog-ink:#c7c3ba;--status-done-bg:#273a32;--status-done-ink:#7dc5a9;--status-cancelled-bg:#472725;--status-cancelled-ink:#e88c82;--empty-bg:#203b32;--empty-ink:#7ed0b3;--quote-rule:var(--amber)}"
  , "@media(prefers-color-scheme:dark){:root:not([data-theme='light']){color-scheme:dark;--paper:#151719;--paper-deep:#1b1e20;--surface:#24282b;--ink:#f1ede4;--muted:#bbb7ae;--faint:#8e8b84;--rule:#3c4246;--accent:#d55348;--accent-soft:#472522;--focus:#dfb657;--green:#58b99b;--amber:#d6aa50;--blue:#55aaa3;--topbar-fill:color-mix(in srgb,var(--paper) 90%,transparent);--mark-fill:linear-gradient(145deg,#b72f2c,var(--accent));--mark-ink:#fff2d2;--mark-shadow:inset 0 0 0 1px #f0c86742,0 3px 14px #08050566;--live-halo:color-mix(in srgb,var(--green) 20%,transparent);--nav-hover:color-mix(in srgb,var(--surface) 78%,var(--paper));--tag-active-border:var(--amber);--tag-active-bg:color-mix(in srgb,var(--amber) 14%,var(--surface));--tag-active-ink:#f0cc74;--selected-shadow:inset 0 -2px var(--accent),0 1px 5px #08050566;--card-shadow:0 3px 16px #08050533;--card-hover-border:#646a6e;--card-hover-shadow:0 10px 30px #08050566;--tag-hover-bg:color-mix(in srgb,var(--accent) 20%,var(--surface));--tag-hover-ink:#f08d7e;--status-progress-bg:#213b3b;--status-progress-ink:#83d5cd;--status-ready-bg:#203b32;--status-ready-ink:#7ed0b3;--status-blocked-bg:#44361d;--status-blocked-ink:#e2bb66;--status-backlog-bg:#303438;--status-backlog-ink:#c7c3ba;--status-done-bg:#273a32;--status-done-ink:#7dc5a9;--status-cancelled-bg:#472725;--status-cancelled-ink:#e88c82;--empty-bg:#203b32;--empty-ink:#7ed0b3;--quote-rule:var(--amber)}}"
  , "@media(max-width:800px){.topbar{grid-template-columns:1fr auto;padding:0 1rem}.repo-path{display:none}.app-layout{display:block}.sidebar{position:relative;top:auto;width:auto;height:auto;padding:1rem;border-right:0;border-bottom:1px solid var(--rule)}.documents,.claims{display:none}.workspace{padding:1.25rem 1rem 3rem}.workspace-heading{align-items:start;flex-direction:column}.summary-strip div{padding:.65rem .45rem;flex-direction:column;gap:0}.issue-card{grid-template-columns:1fr}.issue-card-meta{flex-direction:row}.record-grid{grid-template-columns:1fr}.record-header{grid-template-columns:1fr}.record-header>.status{grid-row:2}.live-indicator{font-size:0}.live-indicator span{margin-right:.2rem}}"
  ]

escape :: Text -> Text
escape = Text.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '\"' -> "&quot;"
  '\'' -> "&#39;"
  character -> Text.singleton character

urlComponent :: Text -> Text
urlComponent = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8

tshow :: Show a => a -> Text
tshow = Text.pack . show

shortDate :: Text -> Text
shortDate = Text.take 10

timePart :: Text -> Text
timePart value = case Text.words value of
  _date : time : _ -> Text.take 5 time <> " UTC"
  _ -> value

statusClass :: Text -> Text
statusClass = Text.map (\character -> if character == '_' then '-' else character)

validHost :: Request -> Bool
validHost request = case requestHeaderHost request of
  Nothing -> False
  Just host -> any (`BS8.isPrefixOf` host) ["127.0.0.1:", "localhost:", "[::1]:"] ||
    host `elem` ["127.0.0.1", "localhost", "[::1]"]

authenticated :: Text -> Request -> Bool
authenticated token request = maybe False (constantTimeEquals (Text.encodeUtf8 token)) tokenCookie
 where
  tokenCookie = do
    header <- lookup hCookie (requestHeaders request)
    value <- find ("gremlin_token=" `BS.isPrefixOf`) (map stripSpace (BS8.split ';' header))
    pure (BS.drop (BS.length "gremlin_token=") value)
  stripSpace = BS8.dropWhile (== ' ')

constantTimeEquals :: BS.ByteString -> BS.ByteString -> Bool
constantTimeEquals expected actual = BS.length expected == BS.length actual &&
  foldl' (.|.) 0 (BS.zipWith xor expected actual) == 0

cookie :: Text -> BS.ByteString
cookie token = "gremlin_token=" <> Text.encodeUtf8 token <> "; HttpOnly; SameSite=Strict; Path=/"

securityHeaders :: ResponseHeaders
securityHeaders =
  [ ("Content-Security-Policy", "default-src 'none'; style-src 'unsafe-inline'; script-src 'self'; connect-src 'self'; font-src 'self'; img-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'")
  , ("X-Content-Type-Options", "nosniff")
  , ("Referrer-Policy", "no-referrer")
  , ("Cache-Control", "no-store")
  ]

eventStreamHeaders :: ResponseHeaders
eventStreamHeaders =
  [ (hContentType, "text/event-stream; charset=utf-8")
  , (hCacheControl, "no-store")
  , ("X-Accel-Buffering", "no")
  , ("X-Content-Type-Options", "nosniff")
  ]

html :: Status -> Text -> Response
html status body = responseBuilder status ((hContentType, "text/html; charset=utf-8") : securityHeaders)
  (Builder.byteString (Text.encodeUtf8 body))

plain :: Status -> BS.ByteString -> Response
plain status body = responseBuilder status ((hContentType, "text/plain; charset=utf-8") : securityHeaders)
  (Builder.byteString body)

javascript :: Status -> Text -> Response
javascript status body = responseBuilder status ((hContentType, "text/javascript; charset=utf-8") : securityHeaders)
  (Builder.byteString (Text.encodeUtf8 body))

font :: BS.ByteString -> Response
font body = responseBuilder status200
  [(hContentType, "font/woff2"), (hCacheControl, "public, max-age=31536000, immutable"),
   ("X-Content-Type-Options", "nosniff")]
  (Builder.byteString body)

png :: BS.ByteString -> Response
png body = responseBuilder status200
  [(hContentType, "image/png"), (hCacheControl, "public, max-age=31536000, immutable"),
   ("X-Content-Type-Options", "nosniff")]
  (Builder.byteString body)

openBrowser :: String -> IO ()
openBrowser url = case os of
  "darwin" -> callProcess "open" [url]
  "linux" -> callProcess "xdg-open" [url]
  "mingw32" -> callProcess "cmd" ["/c", "start", "", url]
  _ -> pure ()
