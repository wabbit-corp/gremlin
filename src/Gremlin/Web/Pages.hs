module Gremlin.Web.Pages
  ( IssueView (..)
  , IssueSortMode (..)
  , IssueFilters (..)
  , NavLocation (..)
  , Workspace (..)
  , noRepositoriesPage
  , dashboard
  , issuePage
  , newIssuePage
  , newDocumentPage
  , decisionsPage
  , healthPage
  , repoPage
  , documentPage
  , repositoryDocumentPage
  , commitPage
  , conversationPage
  , documentsPage
  , notFoundPage
  , backlinksSection
  , styles
  ) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, mfilter)
import Data.Aeson (Value, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isHexDigit)
import Data.IORef (IORef)
import Data.List (find, groupBy, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import Gremlin.Anchors (AnchorCheckResult (..), checkSourceAnchor)
import Gremlin.Config
  ( ConfigEntry (..)
  , RepoConfig
  , configKeyText
  , configReviewsEnabled
  , loadConfigEntries
  , loadRepoConfig
  )
import Gremlin.Conversations
  ( ConversationConfig (..)
  , ConversationDetail (..)
  , ConversationIndexStats (..)
  , ConversationLink (..)
  , ConversationMention (..)
  , ConversationTurn (..)
  , conversationConfigPath
  , loadConversationConfig
  , loadConversationDetailFocused
  , loadConversationStats
  , queryConversationMentions
  )
import Gremlin.Crypto (randomBytes, sha256)
import Gremlin.Database (Database)
import Gremlin.FileIndex (FileIndexTier (..), FileMention (..), loadFileIndexStats, queryFileMentions)
import Gremlin.Health
  ( HealthFinding (..)
  , HealthGraph (..)
  , HealthIssue (..)
  , HealthReport (..)
  , HealthSummary (..)
  , WaitingOnUser (..)
  , WhyDependency (..)
  , WhyReason (..)
  , WhyReport (..)
  , analyzeHealth
  , computeUnblocksCounts
  , explainWhy
  , findingCode
  , loadHealthGraphWithLeases
  , renderWhyReasonText
  , severityText
  )
import Gremlin.Identity (encodeBase64Url)
import Gremlin.Lease (LiveLease, claimState, liveLeaseAgentId, liveLeaseExpiresAt, liveLeaseFingerprint, liveLeaseIssue)
import Gremlin.PathSafety (isRepoMarkdownPath)
import Gremlin.Query
  ( WebDocRecord (..)
  , WebDocSummary (..)
  , WebIssueActiveRecord (..)
  , WebIssueAnchor (..)
  , WebIssueBundle (..)
  , WebIssueComment (..)
  , WebIssueCountSummary (..)
  , WebIssueDetail (..)
  , WebIssueFilterParams (..)
  , WebIssueRelation (..)
  , WebIssueRemovedRecord (..)
  , WebIssueRow (..)
  , WebIssueScope (..)
  , WebWorkspaceBase (..)
  , loadWebAllIssueTags
  , loadWebDecisionIssueBodies
  , loadWebDocById
  , loadWebFilteredIssues
  , loadWebFilteredStatusCounts
  , loadWebIssueBundle
  , loadWebIssueCounts
  , loadWebIssueStatusFlags
  , loadWebWorkspaceBase
  )
import Gremlin.Repository (Repository (..), gitText, isInternalEventCommit)
import Gremlin.TagExpression (TagExpression, matchesTagExpression, parseTagExpression, renderTagParseError)
import Gremlin.Trust
  ( TrustContext
  , protocolGeneration
  , protocolMinimumReader
  , protocolMinimumWriter
  , trustContextState
  , trustMemberFingerprint
  , trustMemberPublicKey
  , trustMemberRole
  , trustStateEpoch
  , trustStateMembers
  , trustStateProtocol
  , trustStateRepository
  , trustStateRolesEnabled
  , trustStateVisibility
  )
import Gremlin.Types
  ( ClaimState (..)
  , HealthSeverity (..)
  , ReviewTargetKind (..)
  , Role (..)
  , VisibilityMode (..)
  , claimStateText
  )
import Gremlin.Web.Api
  ( BacklinkItem (..)
  , findBacklinks
  , issueBacklinkHref
  , issueBacklinkWherePhrase
  , loadMarginReviewsJson
  , queryUnlinkedMentions
  )
import Gremlin.Web.Daemon (Revisions, pageRevision)
import Gremlin.Web.GitFiles
import Gremlin.Web.Markdown
  ( CommitSummary (..)
  , MarkdownLinkResolver (..)
  , RefTarget (..)
  , escape
  , extractHexCandidates
  , extractMarkdownCandidates
  , extractMarkdownHeadings
  , fragmentHref
  , isExternalLink
  , isLowerHexChar
  , lookupRefTarget
  , markdownPlainText
  , normalizePortablePath
  , orElse
  , renderCodeSpan
  , renderMarkdownWithOffset
  , renderPlainWithAutolinks
  , resolveCommitSummaries
  , resolveMarkdownPath
  , splitLinkFragment
  , stripDuplicateLeadingHeading
  , textBuilder
  , tshow
  , urlComponent
  )
import Gremlin.Web.Routes (queryText)
import Gremlin.WebAssets (appStylesheet)
import Network.HTTP.Types
import Network.Wai (Request, Response)
import System.FilePath (takeFileName)

data IssueView = OpenIssues | CurrentIssues | ArchivedIssues | StateIssues !Text !Bool
  deriving stock (Eq)

data IssueSortMode = SortByUpdated | SortByImpact
  deriving stock (Eq)

data IssueFilters = IssueFilters
  { filterTag :: !(Maybe Text)
  , filterQuery :: !(Maybe Text)
  , filterSort :: !IssueSortMode
  , filterQuick :: !(Maybe Text)
  }

data NavLocation
  = NavIssues !IssueView
  | NavDecisions
  | NavHealth
  | NavDocuments
  | NavRepo
  | NavRecord
  deriving stock (Eq)

-- A rejected browser response. The issue page is rendered again with the
-- user's unsent text and the same action ID instead of a bare error page.

safeJsonForScriptTag :: Value -> Text
safeJsonForScriptTag value =
  Text.replace "\x2029" "\\u2029"
    . Text.replace "\x2028" "\\u2028"
    . Text.replace "&" "\\u0026"
    . Text.replace ">" "\\u003e"
    . Text.replace "<" "\\u003c"
    . Text.decodeUtf8
    . LBS.toStrict
    $ encode value

editorRefsJson :: Text -> Workspace -> Value
editorRefsJson repositoryId workspace =
  let repoQuery = "?repo=" <> urlComponent repositoryId
      issueEntries = take 500 $ concat
        [ let href = "/issue/" <> iid <> repoQuery
              status = maybe "" healthIssueStatus (Map.lookup iid (healthGraphIssues (workspaceHealthGraph workspace)))
              val = object ["title" .= title, "status" .= status, "href" .= href]
          in (Key.fromText (Text.toLower iid), val) :
             [ (Key.fromText prefix, val)
             | let prefix = Text.toLower (Text.take 8 iid)
             , Just (IssueRef targetId _) <- [Map.lookup prefix (workspaceRefPrefixes workspace)]
             , targetId == iid
             ]
        | (iid, title) <- Map.toList (workspaceIssueTitles workspace)
        ]
      docPathEntries = take 500
        [ ( Key.fromText docPath
          , object ["title" .= docTitle, "href" .= ("/doc/" <> docId <> repoQuery)]
          )
        | (docPath, (docId, docTitle)) <- Map.toList (workspaceDocPaths workspace)
        ]
      docIdEntries = take 500 $ concat
        [ let href = "/doc/" <> docId <> repoQuery
              val = object ["title" .= docTitle, "href" .= href]
          in (Key.fromText (Text.toLower docId), val) :
             [ (Key.fromText prefix, val)
             | let prefix = Text.toLower (Text.take 8 docId)
             , Just (DocRef targetId _ _) <- [Map.lookup prefix (workspaceRefPrefixes workspace)]
             , targetId == docId
             ]
        | (_, (docId, docTitle)) <- Map.toList (workspaceDocPaths workspace)
        ]
      fileBaseCounts = Map.fromListWith (+)
        [(lastPathPart path, (1 :: Int)) | path <- workspaceRepositoryMarkdown workspace]
      fileEntries = take 500 $ concat
        [ let href = "/file?path=" <> urlComponent path <> "&repo=" <> urlComponent repositoryId
              base = lastPathPart path
              val = object ["title" .= base, "path" .= path, "href" .= href]
          in (Key.fromText path, val) :
             [ (Key.fromText base, val)
             | base /= path
             , Map.findWithDefault 0 base fileBaseCounts == 1
             ]
        | path <- workspaceRepositoryMarkdown workspace
        ]
  in object
      [ "issues" .= object issueEntries
      , "docPaths" .= object docPathEntries
      , "docIds" .= object docIdEntries
      , "files" .= object fileEntries
      ]

editorBootstrapScript :: Value -> Text
editorBootstrapScript cfg =
  "<script type='application/json' class='editor-bootstrap'>" <> safeJsonForScriptTag cfg <> "</script>"

-- Extracts outbound links/mentions inside Markdown prose (issues, docs, repo .md)
-- and merges them with explicit relations & backlinks for the Local Graph widget.
localGraphJson :: Text -> (Text, Text, Text) -> [(Text, Text, Text, Text, Text, Text)] -> Value
localGraphJson repositoryId (centerKind, centerId, centerTitle) extraEdges =
  let repoQuery = "?repo=" <> urlComponent repositoryId
      dedup [] _ = []
      dedup ((nid, val) : rest) seen
        | nid == centerId || Set.member nid seen = dedup rest seen
        | otherwise = val : dedup rest (Set.insert nid seen)
      neighborVals = take 14 $ dedup
        [ ( nid
          , object
              [ "id" .= nid
              , "kind" .= nkind
              , "label" .= nlabel
              , "title" .= ntitle
              , "relation" .= nrel
              , "relationLabel" .= nrelLabel
              , "href" .= (nhref <> (if "?" `Text.isInfixOf` nhref then "&repo=" <> urlComponent repositoryId else repoQuery))
              ]
          )
        | (nid, nkind, nlabel, ntitle, nrel, nrelLabel, nhref) <- map expandEdge extraEdges
        ] Set.empty
  in object
      [ "center" .= object ["id" .= centerId, "kind" .= centerKind, "title" .= centerTitle]
      , "neighbors" .= neighborVals
      ]
 where
  expandEdge (nid, nkind, nlabel, ntitle, nrel, nrelLabel) =
    let href = case nkind of
          "issue" -> "/issue/" <> urlComponent nid
          "doc" -> "/doc/" <> urlComponent nid
          "file" -> "/file?path=" <> urlComponent nid
          _ -> "/"
    in (nid, nkind, nlabel, ntitle, nrel, nrelLabel, href)

bodyOutboundGraphEdges :: Workspace -> Text -> [(Text, Text, Text, Text, Text, Text)]
bodyOutboundGraphEdges workspace content =
  let lowerContent = Text.toLower content
      docHits =
        [ (docId, "doc", lastPathPart docPath, docTitle, "mention", "links to")
        | (docPath, (docId, docTitle)) <- Map.toList (workspaceDocPaths workspace)
        , docPath `Text.isInfixOf` content || Text.take 8 (Text.toLower docId) `Text.isInfixOf` lowerContent
        ]
      issueHits =
        [ (iid, "issue", Text.take 8 iid, title, "mention", "mentions")
        | (iid, title) <- Map.toList (workspaceIssueTitles workspace)
        , Text.length iid >= 8
        , Text.take 8 (Text.toLower iid) `Text.isInfixOf` lowerContent
        ]
      fileHits =
        [ (path, "file", lastPathPart path, path, "mention", "references")
        | path <- workspaceRepositoryMarkdown workspace
        , path `Text.isInfixOf` content
        ]
  in take 16 (docHits <> issueHits <> fileHits)

backlinkGraphEdges :: [BacklinkItem] -> [FileMention] -> [(Text, Text, Text, Text, Text, Text)]
backlinkGraphEdges items fileMentions =
  [ case item of
      IssueBacklink iid title _ _ _ _ _ -> (iid, "issue", Text.take 8 iid, title, "backlink", "mentioned in")
      DocBacklink did path title _ _ _ -> (did, "doc", lastPathPart path, title, "backlink", "mentioned in")
  | item <- items
  ] <>
  [ (fileMentionPath fm, "file", lastPathPart (fileMentionPath fm), fileMentionPath fm, "backlink", "mentioned in")
  | fm <- fileMentions
  , isRepoMarkdownPath (fileMentionPath fm)
  ]


noRepositoriesPage :: IORef Revisions -> [WatchedRepoView] -> IO Response
noRepositoriesPage revisionRef repos = do
  revision <- pageRevision revisionRef Nothing
  pure $ html status200 $ "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
    "<meta name='viewport' content='width=device-width,initial-scale=1'><title>Gremlin</title>" <>
    "<script src='/theme.js'></script><style>" <>
    styles <> "</style><script src='/live.js' data-revision='" <> escape revision <> "' data-repository='" <>
    "' defer></script></head><body><main class='empty-daemon'><img src='/assets/gremlin-icon.png' alt=''>" <>
    (if null repos then
      "<h1>No repositories watched</h1><p>Run <code>gremlin serve</code> in a repository to add it.</p>"
    else "<h1>Repository no longer watched</h1><p>Choose another repository:</p><nav>" <>
      foldMap (\watched -> "<p><a href='/select?repo=" <> urlComponent (watchedViewId watched) <> "'>" <>
        escape (Text.pack (repositoryRoot (watchedViewRepository watched))) <> "</a></p>") repos <> "</nav>") <>
    "<p>The daemon will stop after 15 minutes without an attached browser.</p></main></body></html>"


dashboard :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
dashboard repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  let filters = requestFilters request
      issueView = case queryText "view" request of
        Just "all" -> CurrentIssues
        Just "archived" -> ArchivedIssues
        Just state | state `elem` workflowStates -> StateIssues state False
        Just value | Just state <- Text.stripPrefix "archived-" value, state `elem` workflowStates -> StateIssues state True
        _ -> OpenIssues
      tagExprResult = parseQueryTagExpression (filterQuery filters)
      sqlFilters = case tagExprResult of
        Just _ -> filters {filterQuery = Nothing}
        Nothing -> filters
      queryScope = toWebIssueScope issueView
      queryFilter = toWebIssueFilter sqlFilters
      requestedPage = fromMaybe 1 (queryText "page" request >>= readPositivePage)
  workspace <- loadWorkspace database leases refs markdown filters
  tagMap <- loadWebAllIssueTags database
  let unblocksMap = workspaceUnblocks workspace
      claimedSet = Set.fromList (map liveLeaseIssue (workspaceClaims workspace))
      matchesQuick row = case filterQuick filters of
        Just "claimed" -> Set.member (wiId row) claimedSet
        Just "unclaimed" -> not (Set.member (wiId row) claimedSet)
        Just "blocking" -> Map.findWithDefault 0 (wiId row) unblocksMap > 0
        _ -> True
      needsHaskellFilter = isJust tagExprResult || isJust (filterQuick filters) || filterSort filters == SortByImpact
  (issues, finalTotal, finalPage, finalStatusCounts, filterNotice) <- case tagExprResult of
    Just (Left err) -> pure ([], 0, 1, [], Just err)
    _ | needsHaskellFilter -> do
      rows <- loadWebFilteredIssues database queryScope queryFilter Nothing
      let afterTag = case tagExprResult of
            Just (Right expr) -> filter (rowMatchesTagExpr tagMap expr) rows
            _ -> rows
          matched = filter matchesQuick afterTag
          ordered = orderIssues (filterSort filters) unblocksMap matched
          matchedTotal = length ordered
          pNum = min requestedPage (max 1 ((matchedTotal + issueLimit - 1) `div` issueLimit))
          sliced = take issueLimit (drop ((pNum - 1) * issueLimit) ordered)
          counts = countRowStatuses ordered
      pure (sliced, matchedTotal, pNum, counts, Nothing)
    _ -> do
      counts <- loadWebFilteredStatusCounts database queryScope queryFilter
      let matchedTotal = sum (map snd counts)
          pNum = min requestedPage (max 1 ((matchedTotal + issueLimit - 1) `div` issueLimit))
      rows <- loadWebFilteredIssues database queryScope queryFilter
        (Just (issueLimit, (pNum - 1) * issueLimit))
      pure (rows, matchedTotal, pNum, counts, Nothing)
  let title = viewName issueView <> filterQualifier filters
      hidden = [("view", value) | Just value <- [viewParameter issueView]] <>
        [("tag", tag) | Just tag <- [filterTag filters]] <>
        [("quick", quick) | Just quick <- [filterQuick filters]] <>
        [("sort", "impact") | filterSort filters == SortByImpact]
      showGroupHeadings = case issueView of
        StateIssues _ _ -> False
        _ -> True
      listHtml = if null issues
        then issueEmptyState issueView filters
        else case filterSort filters of
          SortByImpact -> issueFlatList workspace tagMap issues
          SortByUpdated -> issueGroups workspace showGroupHeadings tagMap issues
      content =
        "<div class='workspace-heading workspace-heading-row'><div><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>" <> escape title <> "</h1></div><a class='btn-primary new-issue-btn' href='/new'>+ New issue</a></div>" <>
        "<div class='filter-toolbar'>" <>
        listFilter repositoryId "/" hidden (filterQuery filters) "Filter by text, ID, tag, or tags:(a AND b)" <>
        sortToggle issueView filters <> "</div>" <>
        quickFilterBar issueView filters <>
        maybe "" (\err -> "<p class='form-error filter-error' role='alert'>Invalid tag expression: " <> escape err <> "</p>") filterNotice <>
        resultSummary issueView filters finalTotal (length issues) finalPage <>
        (case issueView of
          StateIssues _ _ -> ""
          _ -> statusSummary issueView filters finalStatusCounts) <>
        listHtml <>
        issuePagination issueView filters finalTotal finalPage
  pure (html status200 (page revision repositoryId title repos repo workspace (NavIssues issueView) content))
 where
  rowMatchesTagExpr tagMap expr row =
    matchesTagExpression (Set.fromList (Map.findWithDefault [] (wiId row) tagMap)) expr
  orderIssues SortByUpdated _ rows = rows
  orderIssues SortByImpact unblocks rows =
    sortOn (\row -> (Down (Map.findWithDefault 0 (wiId row) unblocks), statusRank (wiStatus row), Down (wiUpdatedAt row), wiId row)) rows
  countRowStatuses rows =
    Map.toList $ Map.fromListWith (+) [(wiStatus row, 1 :: Int) | row <- rows]

quickFilterBar :: IssueView -> IssueFilters -> Text
quickFilterBar view filters =
  "<div class='quick-filters' aria-label='Quick filters'>" <>
  chip "claimed" "Claimed" <> chip "unclaimed" "Unclaimed" <> chip "blocking" "Blocking others" <>
  "</div>"
 where
  chip key label =
    let active = filterQuick filters == Just key
        href = issuesHref view (filters {filterQuick = if active then Nothing else Just key})
    in "<a class='quick-chip" <> (if active then " selected" else "") <> "'" <>
       (if active then " aria-current='true'" else "") <> " href='" <> escape href <>
       "'>" <> label <> "</a>"

parseQueryTagExpression :: Maybe Text -> Maybe (Either Text TagExpression)
parseQueryTagExpression Nothing = Nothing
parseQueryTagExpression (Just raw) =
  let stripped = Text.strip raw
  in if "tags:" `Text.isPrefixOf` Text.toLower stripped
       then Just (either (Left . renderTagParseError) Right (parseTagExpression (Text.strip (Text.drop 5 stripped))))
       else Nothing

sortToggle :: IssueView -> IssueFilters -> Text
sortToggle view filters =
  "<nav class='sort-toggle' aria-label='Sort issues'>" <>
  sortLink SortByUpdated "Updated" <> sortLink SortByImpact "Impact" <> "</nav>"
 where
  sortLink mode label =
    let active = filterSort filters == mode
        href = issuesHref view (filters {filterSort = mode})
    in "<a href='" <> escape href <> "'" <> (if active then " aria-current='true'" else "") <>
       ">" <> label <> "</a>"

issueLimit :: Int
issueLimit = 300

workflowStates :: [Text]
workflowStates = ["backlog", "ready", "in_progress", "blocked", "done", "cancelled"]

readPositivePage :: Text -> Maybe Int
readPositivePage value = case reads (Text.unpack value) of
  [(number, "")] | number > (0 :: Integer) && number <= 1000000000 -> Just (fromInteger number)
  _ -> Nothing

issuePagination :: IssueView -> IssueFilters -> Int -> Int -> Text
issuePagination view filters total current
  | total <= issueLimit = ""
  | otherwise = "<nav class='pagination result-summary' aria-label='Issue pages'>" <>
      (if current > 1 then link (current - 1) "← Previous" else "") <>
      " <span>Page " <> tshow current <> " of " <> tshow pages <> "</span> " <>
      (if current < pages then link (current + 1) "Next →" else "") <> "</nav>"
 where
  pages = (total + issueLimit - 1) `div` issueLimit
  base = issuesHref view filters
  link number label = "<a href='" <> escape (base <> (if "?" `Text.isInfixOf` base then "&" else "?") <>
    "page=" <> tshow number) <> "'>" <> label <> "</a>"

topPaginationInline :: IssueView -> IssueFilters -> Int -> Int -> Text
topPaginationInline view filters total current
  | total <= issueLimit = ""
  | otherwise =
      " <span class='top-pagination'>" <>
      (if current > 1 then link (current - 1) "← Prev" else "<span class='page-disabled'>← Prev</span>") <>
      " <span>" <> tshow current <> "/" <> tshow pages <> "</span> " <>
      (if current < pages then link (current + 1) "Next →" else "<span class='page-disabled'>Next →</span>") <>
      "</span>"
 where
  pages = (total + issueLimit - 1) `div` issueLimit
  base = issuesHref view filters
  link number label = "<a href='" <> escape (base <> (if "?" `Text.isInfixOf` base then "&" else "?") <>
    "page=" <> tshow number) <> "'>" <> label <> "</a>"

toWebIssueScope :: IssueView -> WebIssueScope
toWebIssueScope = \case
  OpenIssues -> WebScopeOpen
  CurrentIssues -> WebScopeCurrent
  ArchivedIssues -> WebScopeArchived
  StateIssues state archived -> WebScopeState state archived

toWebIssueFilter :: IssueFilters -> WebIssueFilterParams
toWebIssueFilter IssueFilters {..} = WebIssueFilterParams
  { wifTag = filterTag
  , wifNeedle = case parseQueryTagExpression filterQuery of
      Just _ -> Nothing
      Nothing -> filterQuery
  }

requestFilters :: Request -> IssueFilters
requestFilters request = IssueFilters (parameter "tag") (parameter "q") sortMode quickMode
 where
  parameter name = mfilter (not . Text.null) (Text.strip <$> queryText name request)
  sortMode = case parameter "sort" of
    Just "impact" -> SortByImpact
    _ -> SortByUpdated
  quickMode = mfilter (`elem` ["claimed", "unclaimed", "blocking"]) (parameter "quick")

noFilters :: IssueFilters
noFilters = IssueFilters Nothing Nothing SortByUpdated Nothing

filtered :: IssueFilters -> Bool
filtered filters = isJust (filterTag filters) || isJust (filterQuery filters) || isJust (filterQuick filters)

filterQualifier :: IssueFilters -> Text
filterQualifier IssueFilters {..} =
  maybe "" (\tag -> " tagged “" <> tag <> "”") filterTag <>
  maybe "" (\needle -> " matching “" <> needle <> "”") filterQuery <>
  case filterQuick of
    Just "claimed" -> " (claimed)"
    Just "unclaimed" -> " (unclaimed)"
    Just "blocking" -> " (blocking others)"
    _ -> ""

viewName :: IssueView -> Text
viewName issueView = case issueView of
  OpenIssues -> "Open work"
  CurrentIssues -> "All issues"
  ArchivedIssues -> "Archived issues"
  StateIssues state archived -> (if archived then "Archived " else "") <> statusLabel state <> " issues"

viewParameter :: IssueView -> Maybe Text
viewParameter issueView = case issueView of
  OpenIssues -> Nothing
  CurrentIssues -> Just "all"
  ArchivedIssues -> Just "archived"
  StateIssues state archived -> Just ((if archived then "archived-" else "") <> state)

issuesHref :: IssueView -> IssueFilters -> Text
issuesHref issueView IssueFilters {..} = "/" <> queryHref
  ([("view", value) | Just value <- [viewParameter issueView]] <>
   [("tag", tag) | Just tag <- [filterTag]] <>
   [("q", needle) | Just needle <- [filterQuery]] <>
   [("quick", quick) | Just quick <- [filterQuick]] <>
   [("sort", "impact") | filterSort == SortByImpact])

queryHref :: [(Text, Text)] -> Text
queryHref [] = ""
queryHref parameters = "?" <> Text.intercalate "&"
  [name <> "=" <> urlComponent value | (name, value) <- parameters]

-- A plain GET form, so filtering works without JavaScript; live.js applies it
-- while typing. The repository selector is a field because a GET submission
-- replaces the action's query string.
listFilter :: Text -> Text -> [(Text, Text)] -> Maybe Text -> Text -> Text
listFilter repositoryId action hidden current label =
  "<form class='list-filter' role='search' method='get' action='" <> action <> "'>" <>
  foldMap (uncurry hiddenField) (("repo", repositoryId) : hidden) <>
  "<label class='visually-hidden' for='list-filter-q'>" <> label <> "</label>" <>
  "<input id='list-filter-q' type='search' name='q' value='" <> escape (fromMaybe "" current) <>
  "' placeholder='" <> label <> "…' autocomplete='off' spellcheck='false'>" <>
  "<button type='submit'>Filter</button></form>"

hiddenField :: Text -> Text -> Text
hiddenField name value = "<input type='hidden' name='" <> name <> "' value='" <> escape value <> "'>"

resultSummary :: IssueView -> IssueFilters -> Int -> Int -> Int -> Text
resultSummary issueView filters total shown pageNumber
  | not (filtered filters) && shown >= total = ""
  | otherwise = "<div class='result-summary-row'><p class='result-summary'>" <> count <>
      (if filtered filters
        then " · <a href='" <> escape (issuesHref issueView noFilters) <> "'>Clear filters</a>"
        else "") <> "</p>" <> topPaginationInline issueView filters total pageNumber <> "</div>"
 where
  count
    | shown < total = "Showing " <> tshow ((pageNumber - 1) * issueLimit + 1) <> "–" <>
        tshow ((pageNumber - 1) * issueLimit + shown) <> " of " <> tshow total <> " issues"
    | total == 1 = "1 matching issue"
    | otherwise = tshow total <> " matching issues"

statusSummary :: IssueView -> IssueFilters -> [(Text, Int)] -> Text
statusSummary view filters counts
  | null present = ""
  | otherwise = "<nav class='status-summary' aria-label='Issues by status'>" <>
      foldMap item present <> "</nav>"
 where
  present = sortOn (statusRank . fst) (filter ((> 0) . snd) counts)
  archived = case view of ArchivedIssues -> True; StateIssues _ value -> value; _ -> False
  item (status, count) = "<a href='" <> escape (issuesHref (StateIssues status archived) filters) <> "'><strong>" <> tshow count <>
    "</strong><span><i class='status-dot status-" <> statusClass status <> "'></i>" <>
    escape (statusLabel status) <> "</span></a>"

issueEmptyState :: IssueView -> IssueFilters -> Text
issueEmptyState issueView filters
  | filtered filters = emptyState False "No matching issues"
      ("Nothing in " <> Text.toLower (viewName issueView) <> " matches these filters. <a href='" <>
       escape (issuesHref issueView noFilters) <> "'>Clear filters</a>")
  | otherwise = case issueView of
      OpenIssues -> emptyState True "Clear for now" "No open work."
      CurrentIssues -> emptyState False "No issues yet" "Create one with <code>gremlin issue add</code>."
      ArchivedIssues -> emptyState False "Nothing archived"
        "Issues archived with <code>gremlin issue archive</code> appear here."
      StateIssues state _ -> emptyState False ("No " <> Text.toLower (statusLabel state) <> " issues")
        "Choose Open work or All issues to see other states."

issuePage :: [WatchedRepoView] -> Text -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Text -> Maybe (Status, FormFailure) -> IO Response
issuePage repos csrfToken localFingerprint repo database leases refs markdown revisionRef repositoryId identifier failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  commentAction <- encodeBase64Url <$> randomBytes 16
  rejectAction <- encodeBase64Url <$> randomBytes 16
  maybeBundle <- loadWebIssueBundle database identifier
  let tags = maybe [] wibTags maybeBundle
      comments = maybe [] wibComments maybeBundle
      outgoing = maybe [] wibOutgoing maybeBundle
      incoming = maybe [] wibIncoming maybeBundle
      anchors = maybe [] wibAnchors maybeBundle
  anchorStatuses <- traverse (\WebIssueAnchor {..} -> do
    statusRes <- if wiaAnchorPredicate == "absent"
      then checkSourceAnchor repo wiaAnchorPath wiaAnchorSnippet
      else pure AnchorSatisfied
    pure (wiaAnchorPath, wiaAnchorSnippet, wiaAnchorPredicate, statusRes)) anchors
  let claims = filter ((== identifier) . liveLeaseIssue) leases
      pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      failingAnchorCount = length [() | (_, _, "absent", res) <- anchorStatuses, res /= AnchorSatisfied]
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let commitTexts = case wibDetail <$> maybeBundle of
        Just (WebIssueActive WebIssueActiveRecord {..}) ->
          wiaBody : map wicBody comments
        _ -> []
  workspace <- withResolvedCommits repo workspace0 commitTexts
  (backlinks, fileMentions, convMentions) <- case wibDetail <$> maybeBundle of
    Just (WebIssueActive WebIssueActiveRecord {..}) ->
      (,,) <$> findBacklinks database "issue" wiaId Nothing
           <*> queryFileMentions repo "issue" wiaId
           <*> queryConversationMentions Nothing repositoryId "issue" wiaId
    _ -> pure ([], [], [])
  unlinkedMentions <- case wibDetail <$> maybeBundle of
    Just (WebIssueActive WebIssueActiveRecord {..}) ->
      let linkedIds = Set.fromList $
            [ case b of IssueBacklink iid _ _ _ _ _ _ -> iid; DocBacklink did _ _ _ _ _ -> did | b <- backlinks ] <>
            map wirOtherId outgoing <>
            map wirOtherId incoming
      in queryUnlinkedMentions database repositoryId ("issue", wiaId, wiaTitle, Nothing, "/issue/" <> wiaId) linkedIds
    _ -> pure []
  let reviewsEnabled = configReviewsEnabled (workspaceConfig workspace)
  marginReviews <- case wibDetail <$> maybeBundle of
    Just (WebIssueActive WebIssueActiveRecord {..}) | reviewsEnabled ->
      loadMarginReviewsJson database ReviewTargetIssue wiaId
    _ -> pure []
  let totalBacklinks = length backlinks + length fileMentions + length convMentions
      render status title = html status . page revision repositoryId title repos repo workspace NavRecord
  pure $ case wibDetail <$> maybeBundle of
    Just (WebIssueRemoved WebIssueRemovedRecord {..}) ->
        render pageStatus "Removed issue" $
          breadcrumb "/" "Open work" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue tombstone</p>" <>
          "<h1>Removed issue</h1></div><div class='record-status'><span class='status status-cancelled'>Removed</span></div>" <>
          "<p class='record-meta'><code>" <> escape wirId <> "</code><span>Removed " <>
          timeElement displayTimestamp wirRemovedAt <> " by " <> escape wirActor <>
          maybe "" (\value -> " (" <> escape value <> ")") wirAgentId <> "</span></p></header>" <>
          "<article class='markdown paper'><p>" <> escape wirReason <> "</p></article>" <>
          maybe "" unsentResponse formFailure
    Just (WebIssueActive WebIssueActiveRecord {..}) ->
        let issueId = wiaId
            title = wiaTitle
            body = wiaBody
            status = wiaStatus
            created = wiaCreatedAt
            updated = wiaUpdatedAt
            branch = wiaBranch
            commit = wiaCommit
            dirty = wiaDirty
            archived = wiaArchived
            issueRevision = wiaRevision
            blockerCount = Map.findWithDefault 0 issueId (workspaceBlockerCounts workspace)
            whyHtml = if archived || status `elem` ["done", "cancelled"]
              then ""
              else maybe "" (whyPanel workspace) (explainWhy (workspaceConfig workspace) (workspaceHealthGraph workspace) issueId)
            waitingBadge = if status == "ready" && blockerCount > 0 && not archived
              then "<span class='status status-waiting' title='Status is ready, but " <> tshow blockerCount <>
                   " prerequisite(s) are not done yet'>Waiting on " <> tshow blockerCount <> "</span>"
              else ""
            unblocksCount = Map.findWithDefault 0 issueId (workspaceUnblocks workspace)
            unblocksBadge = if unblocksCount > 0
              then "<span class='status status-impact' title='Unblocks " <> tshow unblocksCount <>
                   " downstream issue(s) including transitive dependents'>Unblocks " <> tshow unblocksCount <> "</span>"
              else ""
            showJumpBar = length comments >= 3 || Text.length body > 1500
            jumpBar = if showJumpBar
              then "<nav class='jump-bar' aria-label='Issue sections'>" <>
                   "<a href='#triage'>Triage</a>" <>
                   (if null outgoing && null incoming then "" else "<a href='#relations'>Relations (" <> tshow (length outgoing + length incoming) <> ")</a>") <>
                   (if totalBacklinks == 0 then "" else "<a href='#backlinks'>Mentioned in (" <> tshow totalBacklinks <> ")</a>") <>
                   "<a href='#comments'>Comments (" <> tshow (length comments) <> ")</a>" <>
                   (if archived then "" else "<a href='#respond'>Respond</a>") <> "</nav>"
              else ""
            repoQuery = "?repo=" <> urlComponent repositoryId
            relOutEdges =
              [ (wirOtherId, "issue", Text.take 8 wirOtherId, if Text.null wirOtherTitle then Text.take 8 wirOtherId else wirOtherTitle, wirRelKind, wirRelKind)
              | WebIssueRelation {..} <- outgoing
              ]
            relInEdges =
              [ (wirOtherId, "issue", Text.take 8 wirOtherId, if Text.null wirOtherTitle then Text.take 8 wirOtherId else wirOtherTitle, wirRelKind, "incoming " <> wirRelKind)
              | WebIssueRelation {..} <- incoming
              ]
            issueLocalGraph = localGraphJson repositoryId ("issue", issueId, title)
              (relOutEdges <> relInEdges <> backlinkGraphEdges backlinks fileMentions <> bodyOutboundGraphEdges workspace body)
            issueEditorCfg = object
              [ "kind" .= ("issue" :: Text)
              , "repoId" .= repositoryId
              , "key" .= ("issue:" <> issueId)
              , "content" .= body
              , "title" .= title
              , "baseRevision" .= issueRevision
              , "csrf" .= csrfToken
              , "readUrl" .= ("/api/issue/" <> issueId <> repoQuery)
              , "saveUrl" .= ("/api/issue/" <> issueId <> "/body" <> repoQuery)
              , "historyUrl" .= ("/api/issue/" <> issueId <> "/history" <> repoQuery)
              , "createIssueUrl" .= ("/api/issues" <> repoQuery)
              , "searchUrl" .= ("/api/search" <> repoQuery)
              , "assetBaseUrl" .= ("/api/file/asset" <> repoQuery)
              , "sourceLabel" .= ("issue " <> Text.take 8 issueId)
              , "editable" .= not archived
              , "placeholder" .= ("Describe the problem, context, math, or acceptance criteria…" :: Text)
              , "refs" .= editorRefsJson repositoryId workspace
              , "localGraph" .= issueLocalGraph
              , "unlinkedMentions" .= unlinkedMentions
              , "linkUnlinkedUrl" .= ("/api/unlinked/link" <> repoQuery)
              , "reviewsEnabled" .= reviewsEnabled
              , "reviews" .= marginReviews
              , "reviewsUrl" .= ("/api/reviews" <> repoQuery)
              , "reviewTargetKind" .= ("issue" :: Text)
              , "reviewTargetId" .= issueId
              ]
            bodyPaper = if archived
              then "<article class='markdown paper'>" <> renderWorkspaceMarkdownAt 1 workspace Nothing body <> "</article>"
              else "<div class='paper ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-issue-" <>
                   escape issueId <> "'>" <> editorBootstrapScript issueEditorCfg <>
                   "<article class='markdown' data-gremlin-ssr='true'>" <>
                   renderWorkspaceMarkdownAt 1 workspace Nothing body <> "</article></div>"
        in render pageStatus title $
          "<div class='doc-layout'><div class='doc-main'>" <>
          breadcrumb "/" "Open work" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Issue</p><h1>" <>
          escape title <> "</h1></div><div class='record-status'>" <> statusBadge status <> waitingBadge <> unblocksBadge <>
          (if archived then "<span class='status status-archived'>Archived</span>" else "") <> "</div>" <>
          editableTagRow csrfToken archived (workspaceAllTags workspace) tags <>
          "<p class='record-meta'><span class='id-with-copy'><code>" <> escape issueId <> "</code>" <>
          copyButton issueId "Copy full issue ID" <> "</span><span>Created " <>
          timeElement displayTimestamp created <> "</span><span>Updated " <>
          timeElement displayTimestamp updated <> "</span>" <> renderRepositoryState branch commit dirty <>
          "</p>" <> claimSummary csrfToken localFingerprint claims formFailure <> jumpBar <> "</header>" <>
          whyHtml <>
          bodyPaper <>
          triageSection csrfToken title body status archived (not (null claims)) failingAnchorCount formFailure <>
          relationSection csrfToken archived outgoing incoming formFailure <>
          backlinksSection "issue" issueId backlinks fileMentions convMentions <>
          (if null anchors then "" else detailSection "Source anchors" (anchorStatusList anchorStatuses)) <>
          commentSection workspace comments <>
          issueActions csrfToken commentAction rejectAction status archived formFailure <>
          "</div><aside class='outline-rail' data-gremlin-outline='true' aria-label='On this page' hidden></aside></div>"
    _ -> render status404 "Issue not found" $
      breadcrumb "/" "Open work" <>
      emptyState False "Issue not found"
        ("No issue with ID <code>" <> escape identifier <> "</code> exists in this repository.") <>
      maybe "" unsentResponse formFailure

copyButton :: Text -> Text -> Text
copyButton value label =
  "<button type='button' class='copy-btn' data-copy='" <> escape value <>
  "' title='" <> escape label <> "' aria-label='" <> escape label <> "'>⧉</button>"

tagDatalist :: [Text] -> Text
tagDatalist tags =
  "<datalist id='repo-tags-list'>" <>
  foldMap (\t -> "<option value='" <> escape t <> "'></option>") tags <> "</datalist>"

newIssuePage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Maybe (Status, FormFailure) -> IO Response
newIssuePage repos csrfToken repo database leases refs markdown revisionRef repositoryId failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialTitle = fromMaybe "" (formFailure >>= failureTitle)
      initialBody = maybe "" failureBody formFailure
      initialStatus = fromMaybe "ready" (formFailure >>= failureStatus)
      initialTags = fromMaybe "" (formFailure >>= failureTags)
      initialDependsOn = fromMaybe "" (formFailure >>= failureDependsOn)
      statusOption value label =
        "<option value='" <> value <> "'" <> (if initialStatus == value then " selected" else "") <>
        ">" <> label <> "</option>"
      content =
        breadcrumb "/" "Open work" <>
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>New issue</h1></div>" <>
        "<section class='paper create-issue-panel'>" <>
        maybe "" failureNotice formFailure <>
        "<form method='post' action='/issues' class='create-issue-form' data-live-key='create-issue-form'>" <>
        hiddenField "csrf" csrfToken <>
        "<div class='form-field'><label for='new-issue-title'>Title</label>" <>
        "<input id='new-issue-title' type='text' name='title' required maxlength='300' value='" <> escape initialTitle <>
        "' placeholder='Short, specific summary of the issue or decision…'></div>" <>
        "<div class='form-row'>" <>
        "<div class='form-field'><label for='new-issue-status'>Initial status</label>" <>
        "<select id='new-issue-status' name='status'>" <>
        statusOption "ready" "Ready" <> statusOption "backlog" "Backlog" <>
        statusOption "blocked" "Blocked" <> statusOption "in_progress" "In progress" <>
        "</select></div>" <>
        "<div class='form-field'><label for='new-issue-tags'>Tags</label>" <>
        "<input id='new-issue-tags' type='text' name='tags' list='repo-tags-list' value='" <> escape initialTags <>
        "' placeholder='e.g. bug, ui, decision'></div>" <>
        "<div class='form-field'><label for='new-issue-dep'>Depends on (optional)</label>" <>
        "<input id='new-issue-dep' type='text' name='depends_on' value='" <> escape initialDependsOn <>
        "' placeholder='Issue ID or 8-char prefix…'></div></div>" <>
        tagDatalist (workspaceAllTags workspace) <>
        "<div class='form-field'><label for='new-issue-body'>Description (Markdown)</label>" <>
        "<div class='ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-new-issue'>" <>
        editorBootstrapScript (object
          [ "kind" .= ("new-issue" :: Text)
          , "repoId" .= repositoryId
          , "key" .= ("new-issue" :: Text)
          , "content" .= initialBody
          , "editable" .= True
          , "searchUrl" .= ("/api/search?repo=" <> urlComponent repositoryId)
          , "assetBaseUrl" .= ("/api/file/asset?repo=" <> urlComponent repositoryId)
          , "formFieldSelector" .= ("#new-issue-body" :: Text)
          , "placeholder" .= ("Context, acceptance criteria, math, tables, or links to files…" :: Text)
          , "refs" .= editorRefsJson repositoryId workspace
          ]) <>
        "<textarea id='new-issue-body' name='body' maxlength='65536' placeholder='Context, acceptance criteria, or links to files…'>\n" <>
        escape initialBody <> "</textarea></div></div>" <>
        "<div class='form-actions'><button type='submit' class='btn-primary'>Create issue</button>" <>
        "<a class='btn-secondary' href='/'>Cancel</a></div></form></section>"
  pure (html pageStatus (page revision repositoryId "New issue" repos repo workspace NavRecord content))

newDocumentPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Maybe (Status, DocFormFailure) -> IO Response
newDocumentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialPath = maybe "" docFailurePath formFailure
      initialTitle = maybe "" docFailureTitle formFailure
      initialTags = maybe "" docFailureTags formFailure
      initialContent = maybe "" docFailureContent formFailure
      errBanner = maybe "" (\f -> "<p class='form-error' role='alert'>" <> escape (docFailureMessage f) <> "</p>") formFailure
      docEditorCfg = object
        [ "kind" .= ("new-doc" :: Text)
        , "repoId" .= repositoryId
        , "key" .= ("new-doc" :: Text)
        , "content" .= initialContent
        , "editable" .= True
        , "searchUrl" .= ("/api/search?repo=" <> urlComponent repositoryId)
        , "assetBaseUrl" .= ("/api/file/asset?repo=" <> urlComponent repositoryId)
        , "formFieldSelector" .= ("#new-doc-content" :: Text)
        , "placeholder" .= ("Write project notes, design docs, math ($E=mc^2$), or tables…" :: Text)
        , "refs" .= editorRefsJson repositoryId workspace
        ]
      content =
        breadcrumb "/docs" "Documents" <>
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>New document</h1></div>" <>
        "<section class='paper create-issue-panel'>" <>
        errBanner <>
        "<form method='post' action='/docs' class='create-issue-form' data-live-key='create-doc-form'>" <>
        hiddenField "csrf" csrfToken <>
        "<div class='form-field'><label for='new-doc-path'>Virtual path</label>" <>
        "<input id='new-doc-path' type='text' name='path' required maxlength='300' value='" <> escape initialPath <>
        "' placeholder='gremlin:/notes/architecture.md'></div>" <>
        "<div class='form-row'>" <>
        "<div class='form-field'><label for='new-doc-title'>Title (optional)</label>" <>
        "<input id='new-doc-title' type='text' name='title' maxlength='300' value='" <> escape initialTitle <>
        "' placeholder='Defaults to filename'></div>" <>
        "<div class='form-field'><label for='new-doc-tags'>Tags (optional)</label>" <>
        "<input id='new-doc-tags' type='text' name='tags' list='repo-tags-list' value='" <> escape initialTags <>
        "' placeholder='e.g. design, architecture'></div></div>" <>
        tagDatalist (workspaceAllTags workspace) <>
        "<div class='form-field'><label for='new-doc-content'>Content (Markdown)</label>" <>
        "<div class='ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-new-doc'>" <>
        editorBootstrapScript docEditorCfg <>
        "<textarea id='new-doc-content' name='content' placeholder='Write project memory Markdown…'>\n" <>
        escape initialContent <> "</textarea></div></div>" <>
        "<div class='form-actions'><button type='submit' class='btn-primary'>Create document</button>" <>
        "<a class='btn-secondary' href='/docs'>Cancel</a></div></form></section>"
  pure (html pageStatus (page revision repositoryId "New document" repos repo workspace NavDocuments content))

decisionsPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
decisionsPage repos csrfToken repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let waiting = sortOn (\w -> (Down (length (waitingIssues w)), Down (Map.findWithDefault 0 (waitingDecisionId w) (workspaceUnblocks workspace0)), waitingDecisionTitle w))
        (reportWaitingOnUser (workspaceHealthReport workspace0))
      totalBlocked = summaryIssuesWaitingOnUser (reportSummary (workspaceHealthReport workspace0))
      autoExpand = length waiting <= 3
  issueInfo <- loadWebDecisionIssueBodies database
  let decisionBodies =
        [ body
        | WaitingOnUser {..} <- waiting
        , Just (body, _, _) <- [Map.lookup waitingDecisionId issueInfo]
        ]
  workspace <- withResolvedCommits repo workspace0 decisionBodies
  cards <- traverse (renderDecisionCard workspace csrfToken autoExpand issueInfo) waiting
  let summaryLine = if null waiting
        then ""
        else "<p class='result-summary'>" <> tshow (length waiting) <>
          (if length waiting == 1 then " decision" else " decisions") <>
          " waiting on your input · blocking " <> tshow totalBlocked <>
          (if totalBlocked == 1 then " downstream task" else " downstream tasks") <> "</p>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Decisions waiting on you</h1></div>" <>
        summaryLine <>
        (if null waiting
          then emptyState True "No pending decisions"
            "No agents or tasks are currently blocked on a human decision."
          else "<div class='decision-list'>" <> mconcat cards <> "</div>")
  pure (html status200 (page revision repositoryId "Decisions" repos repo workspace NavDecisions content))
 where
  renderDecisionCard workspace csrf autoExpand issueInfo WaitingOnUser {..} = do
    actionId <- encodeBase64Url <$> randomBytes 16
    let (body, st, upd) = Map.findWithDefault ("", "blocked", "") waitingDecisionId issueInfo
        unblocks = Map.findWithDefault (length waitingIssues) waitingDecisionId (workspaceUnblocks workspace)
        excerpt = summarize (markdownPlainText body)
        waitingLinks = foldMap (\wid ->
          let wTitle = Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)
              (_, wStatus, _) = Map.findWithDefault ("", "ready", "") wid issueInfo
          in "<li><a href='/issue/" <> escape wid <> "'>" <> statusBadge wStatus <> "<span>" <>
             escape wTitle <> "</span><code>" <> escape (Text.take 8 wid) <> "</code></a></li>") waitingIssues
    pure $
      "<article class='decision-card' data-live-key='decision:" <> escape waitingDecisionId <> "'>" <>
      "<header class='decision-top'><div class='decision-badges'>" <> statusBadge st <>
      "<span class='status status-impact' title='Unblocks " <> tshow unblocks <> " downstream issue(s)'>Unblocks " <> tshow unblocks <> "</span>" <>
      "<span class='id-with-copy'><code>" <> escape (Text.take 8 waitingDecisionId) <> "</code>" <>
      copyButton waitingDecisionId "Copy issue ID" <> "</span></div>" <>
      (if Text.null upd then "" else timeElement displayDate upd) <> "</header>" <>
      "<h2 class='decision-title'><a href='/issue/" <> escape waitingDecisionId <> "'>" <> escape waitingDecisionTitle <> "</a></h2>" <>
      (if Text.null excerpt then "" else "<p class='decision-excerpt'>" <> escape excerpt <> "</p>") <>
      "<details class='decision-expand' data-live-key='decision-expand:" <> escape waitingDecisionId <> "'" <>
      (if autoExpand then " open" else "") <> "><summary>Details &amp; answer" <>
      (if null waitingIssues then "" else " · " <> tshow (length waitingIssues) <>
        (if length waitingIssues == 1 then " waiting task" else " waiting tasks")) <> "</summary>" <>
      (if Text.null (Text.strip body) then "" else "<div class='decision-body markdown'>" <> renderWorkspaceMarkdownAt 2 workspace Nothing body <> "</div>") <>
      (if null waitingIssues then "" else
        "<div class='decision-waiting'><h3>Waiting on this decision <b>" <> tshow (length waitingIssues) <>
        "</b></h3><ul>" <> waitingLinks <> "</ul></div>") <>
      "<form method='post' action='/issue/" <> escape waitingDecisionId <> "' class='decision-answer-form' data-live-key='decision-form:" <>
      escape waitingDecisionId <> "'>" <>
      hiddenField "csrf" csrf <> hiddenField "action_id" actionId <>
      hiddenField "action" "answer" <> hiddenField "return_to" "/decisions" <>
      "<label for='answer-" <> escape waitingDecisionId <> "'>Record your decision &amp; mark ready</label>" <>
      "<textarea id='answer-" <> escape waitingDecisionId <> "' name='body' required maxlength='65536' placeholder='Write your decision so blocked agents can proceed…'></textarea>" <>
      "<div class='form-actions'><button type='submit' class='btn-primary'>Answer &amp; mark ready</button>" <>
      "<a class='btn-secondary' href='/issue/" <> escape waitingDecisionId <> "'>Open full issue</a></div></form></details></article>"

healthPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
healthPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let report = workspaceHealthReport workspace
      summary = reportSummary report
      graph = workspaceHealthGraph workspace
      allFindings = sortOn (\f -> (severityRank (findingSeverity f), findingCode f, findingRoot f)) (reportFindings report)
      codeCounts = sortOn (\(c, n) -> (Down n, c)) $ Map.toList $
        Map.fromListWith (+) [(findingCode f, 1 :: Int) | f <- allFindings]
      activeCode = mfilter (not . Text.null) (Text.strip <$> queryText "code" request)
      findings = case activeCode of
        Nothing -> allFindings
        Just code -> filter ((== code) . findingCode) allFindings
      codeFilterBar = if length codeCounts <= 1 then "" else
        "<nav class='rule-filter-bar' aria-label='Filter findings by rule'>" <>
        "<a class='quick-chip" <> (if activeCode == Nothing then " selected" else "") <> "' href='/health'>All <b>" <>
        tshow (length allFindings) <> "</b></a>" <>
        foldMap (\(c, n) ->
          let sel = activeCode == Just c
              href = if sel then "/health" else "/health?code=" <> urlComponent c
          in "<a class='quick-chip" <> (if sel then " selected" else "") <> "'" <>
             (if sel then " aria-current='true'" else "") <> " href='" <> escape href <>
             "'><code>" <> escape c <> "</code> <b>" <> tshow n <> "</b></a>") codeCounts <> "</nav>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Dependency health</h1></div>" <>
        "<div class='health-summary'>" <>
        metricCard (if summaryErrors summary > 0 then "metric-error" else "") (tshow (summaryErrors summary)) "Errors" <>
        metricCard (if summaryWarnings summary > 0 then "metric-warn" else "") (tshow (summaryWarnings summary)) "Warnings" <>
        metricLinkCard "/decisions" (if summaryDecisionsWaitingOnUser summary > 0 then "metric-warn" else "")
          (tshow (summaryDecisionsWaitingOnUser summary)) ("Decisions waiting (" <> tshow (summaryIssuesWaitingOnUser summary) <> " tasks)") <>
        metricCard "" (tshow (healthGraphActiveLeases graph)) ("Active claims (" <> tshow (healthGraphTotalLeaseRefs graph) <> " refs)") <>
        "</div>" <>
        codeFilterBar <>
        (if null findings
          then if isJust activeCode
            then emptyState False "No findings for this rule" "Select <a href='/health'>All findings</a> to view other checks."
            else emptyState True "Dependency graph is healthy"
              "No cycles, deadlocks, orphaned claims, or invalid dependency links detected."
          else "<section class='finding-list' aria-label='Health findings'>" <>
            foldMap (renderFinding workspace) findings <> "</section>")
  pure (html status200 (page revision repositoryId "Dependency health" repos repo workspace NavHealth content))
 where
  severityRank SeverityError = 0 :: Int
  severityRank SeverityWarning = 1
  metricCard cls val label =
    "<div class='health-metric " <> cls <> "'><strong>" <> escape val <> "</strong><span>" <> escape label <> "</span></div>"
  metricLinkCard href cls val label =
    "<a class='health-metric " <> cls <> "' href='" <> href <> "'><strong>" <> escape val <> "</strong><span>" <> escape label <> "</span></a>"
  renderFinding workspace finding@HealthFinding {..} =
    let sevCls = case findingSeverity of
          SeverityError -> "sev-error"
          SeverityWarning -> "sev-warn"
        rootLink = case Map.lookup findingRoot (workspaceIssueTitles workspace) of
          Just t -> "<div class='finding-root-row'><a class='finding-root' href='/issue/" <> escape findingRoot <> "'><strong>" <>
            escape t <> "</strong></a><span class='id-with-copy'><code>" <> escape (Text.take 8 findingRoot) <> "</code>" <>
            copyButton findingRoot "Copy issue ID" <> "</span></div>"
          Nothing -> case findingRootTitle of
            Just t -> "<div class='finding-root-row'><span class='finding-root'><strong>" <> escape t <>
              "</strong></span><code>" <> escape (Text.take 8 findingRoot) <> "</code></div>"
            Nothing -> "<div class='finding-root-row'><code>" <> escape findingRoot <> "</code></div>"
        otherWaiting = filter (/= findingRoot) findingWaiting
        waitingHtml = if null otherWaiting then "" else
          "<div class='finding-waiting'><span>Affected tasks:</span> " <>
          Text.intercalate " · " (map (\wid ->
            "<a href='/issue/" <> escape wid <> "'>" <>
            escape (Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)) <> "</a>") otherWaiting) <>
          "</div>"
        hintHtml = maybe "" (\h -> "<p class='finding-hint'><strong>Hint:</strong> " <> renderDiagnosticTextWith workspace h <> "</p>") findingHint
    in "<article class='finding-card " <> sevCls <> "'><header><span class='sev-badge " <> sevCls <> "'>" <>
       escape (severityText findingSeverity) <> "</span><code class='finding-code'>" <> escape (findingCode finding) <>
       "</code></header>" <> rootLink <> "<p class='finding-message'>" <> renderDiagnosticTextWith workspace findingMessage <> "</p>" <>
       waitingHtml <> hintHtml <> "</article>"

repoPage :: [WatchedRepoView] -> Text -> Repository -> TrustContext -> [(Text, Text)] -> Database -> [LiveLease] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> IO Response
repoPage repos csrfToken repo context refs database leases markdown revisionRef repositoryId maybeNotice = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  configEntries <- loadConfigEntries database
  convCfg <- loadConversationConfig
  cfgPath <- conversationConfigPath
  convStats <- loadConversationStats Nothing repositoryId
  (fileScanCount, fileMentionCount) <- loadFileIndexStats repo
  let state = trustContextState context
      proto = trustStateProtocol state
      members = sortOn (\m -> (roleSort (trustMemberRole m), trustMemberFingerprint m))
        (Map.elems (trustStateMembers state))
      visibilityText = case trustStateVisibility state of
        Private -> "Private (encrypted SQLCipher cache + XChaCha20-Poly1305 refs)"
        Public -> "Public (signed plaintext refs)"
      countPrefix prefix = length (filter ((prefix `Text.isPrefixOf`) . fst) refs)
      repoConvEnabled = repositoryId `notElem` convDisabledRepos convCfg
      noticeHtml = case maybeNotice of
        Just "saved" -> "<p class='notice-banner'>Saved local indexing settings to <code>" <> escape (Text.pack cfgPath) <> "</code>.</p>"
        Just "reindexing" -> "<p class='notice-banner'>Cleared local index caches for this repository; background reindexing has started.</p>"
        _ -> ""
      sourceBreakdownHtml = if null (cisBySource convStats)
        then "<span class='muted-cell'>None indexed yet</span>"
        else Text.intercalate " · "
          [ "<span class='conv-badge conv-src-" <> escape src <> "'>" <> escape (conversationSourceLabel src) <>
            "</span> " <> tshow cnt
          | (src, cnt) <- cisBySource convStats
          ]
      checkboxRow name label checked =
        "<label class='idx-check'><input type='checkbox' name='" <> name <> "' value='1'" <>
        (if checked then " checked" else "") <> "><span>" <> label <> "</span></label>"
      indexingSection =
        "<section class='detail-section'><h2>Local search &amp; conversation indexing</h2>" <>
        noticeHtml <>
        "<p class='section-note'>Machine-local settings stored in <code>" <> escape (Text.pack cfgPath) <>
        "</code> and <code>~/.gremlin/conversations-index.sqlite3</code>. Never written to <code>.gremlin/</code> or Git refs.</p>" <>
        "<div class='health-summary ref-inventory'>" <>
        refStat fileScanCount "Indexed repo files" <>
        refStat fileMentionCount "Repo file mentions" <>
        refStat (cisTotalConversations convStats) "Indexed conversations" <>
        refStat (cisTotalMentions convStats) "Conversation mentions" <>
        "</div>" <>
        "<p class='idx-breakdown'><strong>Conversations by tool:</strong> " <> sourceBreakdownHtml <> "</p>" <>
        "<form class='idx-form' method='post' action='/repo/indexing'>" <>
        "<input type='hidden' name='csrf' value='" <> escape csrfToken <> "'>" <>
        "<div class='idx-check-group'>" <>
        checkboxRow "global_enabled" "Enable local conversation indexing globally" (convEnabled convCfg) <>
        checkboxRow "repo_enabled" "Enable conversation indexing for this repository" repoConvEnabled <>
        "</div>" <>
        "<div class='idx-sources'><span class='idx-sources-label'>Sources:</span>" <>
        checkboxRow "src_antigravity" "Antigravity" (convAntigravity convCfg) <>
        checkboxRow "src_codex" "Codex" (convCodex convCfg) <>
        checkboxRow "src_claude" "Claude" (convClaude convCfg) <>
        checkboxRow "src_t3" "T3 Code" (convT3 convCfg) <>
        "</div>" <>
        "<div class='idx-actions'><button type='submit' class='btn-primary'>Save local settings</button></div>" <>
        "</form>" <>
        "<form class='idx-reindex-form' method='post' action='/repo/reindex'>" <>
        "<input type='hidden' name='csrf' value='" <> escape csrfToken <> "'>" <>
        "<button type='submit' class='btn-secondary'>Reindex repo files &amp; conversations now</button>" <>
        "</form></section>"
      memberRow member =
        "<tr><td data-label='Fingerprint'><code>" <> escape (trustMemberFingerprint member) <>
        "</code></td><td data-label='Role'><span class='status " <>
        (if trustMemberRole member == RoleAdmin then "status-in-progress" else "status-backlog") <> "'>" <>
        (if trustMemberRole member == RoleAdmin then "Admin" else "Member") <>
        "</span></td><td data-label='Ed25519 key'><code>" <>
        escape (Text.take 24 (trustMemberPublicKey member)) <> "…</code></td></tr>"
      configRow ConfigEntry {..} =
        let effJson = Text.decodeUtf8 (LBS.toStrict (encode configEntryValue))
            defJson = Text.decodeUtf8 (LBS.toStrict (encode configEntryDefault))
        in "<tr" <> (if configEntryOverridden then " class='config-overridden'" else "") <>
           "><td data-label='Key'><code>" <> escape (configKeyText configEntryKey) <>
           "</code></td><td data-label='Effective'><code>" <> escape effJson <>
           "</code></td><td data-label='Default'>" <>
           (if configEntryOverridden then "<code>" <> escape defJson <> "</code>"
             else "<span class='muted-cell'>(same)</span>") <>
           "</td><td data-label='Source'>" <>
           (if configEntryOverridden then "<span class='status status-blocked'>Overridden</span>"
             else "<span class='status status-backlog'>Default</span>") <> "</td></tr>"
      content =
        "<div class='workspace-heading'><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>Repository &amp; trust</h1></div>" <>
        "<section class='detail-section repo-overview'><h2>Trust &amp; protocol</h2><dl class='kv-grid'>" <>
        kv "Repository ID" ("<span class='id-with-copy'><code>" <> escape (trustStateRepository state) <> "</code>" <>
          copyButton (trustStateRepository state) "Copy repository ID" <> "</span>") <>
        kv "Checkout path" ("<span class='id-with-copy'><code>" <> escape (Text.pack (repositoryRoot repo)) <> "</code>" <>
          copyButton (Text.pack (repositoryRoot repo)) "Copy checkout path" <> "</span>") <>
        kv "Visibility" (escape visibilityText) <>
        kv "Trust epoch" (tshow (trustStateEpoch state)) <>
        kv "Roles enforced" (if trustStateRolesEnabled state then "Yes" else "No") <>
        kv "Protocol" ("Gen " <> tshow (protocolGeneration proto) <> " (min reader " <>
          tshow (protocolMinimumReader proto) <> ", min writer " <> tshow (protocolMinimumWriter proto) <> ")") <>
        "</dl></section>" <>
        indexingSection <>
        "<section class='detail-section'><h2>Git ref inventory</h2><div class='health-summary ref-inventory'>" <>
        refStat (countPrefix "refs/gremlin/events/") "Replica event logs" <>
        refStat (countPrefix "refs/gremlin/trust/") "Trust refs" <>
        refStat (countPrefix "refs/gremlin/leases/") "Lease refs" <>
        refStat (countPrefix "refs/gremlin/secrets/") "Encrypted secrets" <>
        refStat (countPrefix "refs/gremlin/snapshots/") "Snapshots" <>
        "</div></section>" <>
        "<section class='detail-section'><h2>Trusted identities<b>" <> tshow (length members) <>
        "</b></h2><div class='table-scroll'><table class='data-table responsive-table'><thead><tr><th>Fingerprint</th><th>Role</th><th>Ed25519 public key</th></tr></thead><tbody>" <>
        foldMap memberRow members <> "</tbody></table></div></section>" <>
        "<section class='detail-section'><h2>Repository configuration<b>" <> tshow (length configEntries) <>
        "</b></h2><div class='table-scroll'><table class='data-table responsive-table'><thead><tr><th>Key</th><th>Effective</th><th>Default</th><th>Source</th></tr></thead><tbody>" <>
        foldMap configRow configEntries <> "</tbody></table></div></section>"
  pure (html status200 (page revision repositoryId "Repository & trust" repos repo workspace NavRepo content))
 where
  roleSort RoleAdmin = 0 :: Int
  roleSort RoleMember = 1
  kv label val = "<div><dt>" <> label <> "</dt><dd>" <> val <> "</dd></div>"
  refStat count label =
    "<div class='health-metric'><strong>" <> tshow count <> "</strong><span>" <> label <> "</span></div>"

-- Render inline `code` spans inside system diagnostic copy.
renderDiagnosticText :: Text -> Text
renderDiagnosticText = go
 where
  go input
    | Text.null input = ""
    | otherwise = case Text.breakOn "`" input of
        (before, rest)
          | Text.null rest -> escape before
          | otherwise -> case Text.breakOn "`" (Text.drop 1 rest) of
              (code, after)
                | Text.null after -> escape before <> "`" <> escape code
                | otherwise -> escape before <> "<code>" <> escape code <> "</code>" <> go (Text.drop 1 after)

renderDiagnosticTextWith :: Workspace -> Text -> Text
renderDiagnosticTextWith workspace =
  LazyText.toStrict . Builder.toLazyText . go
 where
  resolve = workspaceMarkdownLink workspace Nothing
  go input
    | Text.null input = mempty
    | otherwise = case Text.breakOn "`" input of
        (before, rest)
          | Text.null rest -> renderPlainWithAutolinks resolve before
          | otherwise -> case Text.breakOn "`" (Text.drop 1 rest) of
              (code, after)
                | Text.null after -> renderPlainWithAutolinks resolve before <> textBuilder "`" <> renderPlainWithAutolinks resolve code
                | otherwise -> renderPlainWithAutolinks resolve before <> renderCodeSpan resolve code <> go (Text.drop 1 after)

whyPanel :: Workspace -> WhyReport -> Text
whyPanel workspace WhyReport {..}
  | whyReady =
      "<section class='why-panel why-ready' data-live-key='why-panel'>" <>
      "<span class='why-icon' aria-hidden='true'>✓</span><div><strong>Ready to work</strong>" <>
      "<span>All prerequisites are satisfied.</span></div></section>"
  | otherwise =
      "<section class='why-panel why-blocked' data-live-key='why-panel'>" <>
      "<header><h2>Why isn’t this ready?</h2></header>" <>
      (if null whyReasons then "" else
        "<ul class='why-reasons'>" <> foldMap (\r -> "<li>" <> renderWhyReason r <> "</li>") whyReasons <> "</ul>") <>
      (if null whyUnsatisfiedDeps then "" else
        "<div class='why-deps'><h3>Unsatisfied prerequisites <b>" <> tshow (length whyUnsatisfiedDeps) <> "</b></h3><ul>" <>
        foldMap depItem whyUnsatisfiedDeps <> "</ul></div>") <>
      (if null whySelfFindings then "" else
        "<div class='why-findings'><h3>Health findings</h3><ul>" <>
        foldMap (\f -> "<li><code>" <> escape (findingCode f) <> "</code> " <> renderDiagnosticTextWith workspace (findingMessage f) <> "</li>") whySelfFindings <>
        "</ul></div>") <>
      "</section>"
 where
  renderWhyReason = \case
    WhyRemoved -> "Issue has been removed."
    WhyArchived st -> "Issue is archived (status: <code>" <> escape st <> "</code>)."
    WhyWaitingOnUser st tag ->
      "Status is <code>" <> escape st <> "</code> (waiting on user via <code>" <> escape tag <> "</code> tag)."
    WhyStatusNotReady st ->
      "Status is <code>" <> escape st <> "</code> (must be <code>ready</code>)."
    WhyClaimed agent expiresAt ->
      "Claimed by <code>" <> escape agent <> "</code> until " <>
      "<time datetime='" <> escape (formatUtc "%Y-%m-%dT%H:%M:%SZ" expiresAt) <> "'>" <>
      escape (formatUtc timestampFormat expiresAt) <> "</time>."
    WhyUnsatisfiedDep dep ->
      renderDiagnosticTextWith workspace (renderWhyReasonText (WhyUnsatisfiedDep dep))
  depItem WhyDependency {..} =
    let titleText = fromMaybe (Map.findWithDefault (Text.take 8 whyDepId) whyDepId (workspaceIssueTitles workspace)) whyDepTitle
        statusHtml = maybe "" statusBadge whyDepStatus
        claimHtml = maybe "" (\l -> " <span class='card-chip chip-claim'><span class='claim-dot'></span>" <> escape (liveLeaseAgentId l) <> "</span>") whyDepClaim
        waitingNote = if null whyDepWaitingOnUser then "" else " <span class='card-chip chip-warn'>Waiting on user</span>"
    in "<li><a href='/issue/" <> escape whyDepId <> "'>" <> statusHtml <> "<span>" <> escape titleText <>
       "</span></a>" <> claimHtml <> waitingNote <> "</li>"

editableTagRow :: Text -> Bool -> [Text] -> [Text] -> Text
editableTagRow csrf archived allTags tags =
  "<div class='tag-row record-tags'>" <>
  foldMap renderTag tags <>
  (if archived then "" else
    "<details class='tag-add-disclosure' data-live-key='tag-add-disclosure'><summary>+ Tag</summary>" <>
    "<form method='post' class='inline-tag-add' data-live-key='tag-add-form'>" <>
    hiddenField "csrf" csrf <> hiddenField "action" "tag_add" <>
    "<label class='visually-hidden' for='inline-tag-input'>Add tag</label>" <>
    "<input id='inline-tag-input' type='text' name='tags' list='repo-tags-list' placeholder='tag1, tag2' autocomplete='off' size='12'>" <>
    "<button type='submit' aria-label='Add tag'>Add</button></form></details>" <>
    tagDatalist allTags) <>
  "</div>"
 where
  renderTag tag
    | archived = tagPill tag
    | otherwise =
        "<span class='tag-pill-group'>" <> tagPill tag <>
        "<form method='post' class='tag-remove-form'>" <> hiddenField "csrf" csrf <>
        hiddenField "action" "tag_remove" <> hiddenField "tag" tag <>
        "<button type='submit' class='tag-remove-btn' title='Remove tag " <> escape tag <>
        "' aria-label='Remove tag " <> escape tag <> "'>×</button></form></span>"

triageSection :: Text -> Text -> Text -> Text -> Bool -> Bool -> Int -> Maybe FormFailure -> Text
triageSection csrf title body status archived claimed failingAnchors failure
  | archived =
      "<section class='detail-section triage-section' id='triage' data-live-key='triage-section'><h2>Triage</h2>" <>
      maybe "" failureNotice (mfilter ((== "unarchive") . failureAction) failure) <>
      "<div class='triage-bar'><form method='post'>" <> hiddenField "csrf" csrf <>
      hiddenField "action" "unarchive" <>
      "<button type='submit' class='btn-secondary'>Unarchive issue</button></form></div></section>"
  | otherwise =
      "<section class='detail-section triage-section' id='triage' data-live-key='triage-section'><h2>Triage</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["status", "resolve", "reopen", "archive", "tag_add", "tag_remove"]) failure) <>
      "<div class='triage-bar'>" <>
      foldMap statusBtn transitions <>
      (if terminal
        then "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "reopen" <>
             "<button type='submit' class='btn-secondary'>Reopen (Ready)</button></form>" <>
             (if claimed then "<span class='triage-note'>Release active claim before archiving.</span>"
               else "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "archive" <>
                    "<button type='submit' class='btn-secondary'>Archive</button></form>")
        else if failingAnchors == 0
          then "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "resolve" <>
               "<button type='submit' class='btn-resolve'>✓ Resolve (Done)</button></form>"
          else "<details class='force-resolve-disclosure'" <>
               (if failedAction == Just "resolve" then " open" else "") <>
               "><summary class='btn-resolve-warn'>Resolve (" <> tshow failingAnchors <> " anchor still present)…</summary>" <>
               "<form method='post' class='force-resolve-form'>" <> hiddenField "csrf" csrf <>
               hiddenField "action" "resolve" <> hiddenField "force" "1" <>
               "<label for='force-resolve-reason'>Reason for resolving while source anchor snippets still exist</label>" <>
               "<input id='force-resolve-reason' type='text' name='reason' required placeholder='Explain why this is complete…'>" <>
               "<button type='submit' class='btn-resolve'>Force resolve (Done)</button></form></details>") <>
      "</div>" <>
      "<details class='edit-disclosure' data-live-key='edit-disclosure'" <>
      (if failedAction == Just "edit" then " open" else "") <> "><summary>Edit title &amp; description…</summary>" <>
      maybe "" failureNotice (mfilter ((== "edit") . failureAction) failure) <>
      "<form method='post' class='edit-issue-form' data-live-key='edit-issue-form'>" <>
      hiddenField "csrf" csrf <> hiddenField "action" "edit" <>
      "<label for='edit-title'>Title</label>" <>
      "<input id='edit-title' type='text' name='title' required maxlength='300' value='" <>
      escape (fromMaybe title (mfilter ((== "edit") . failureAction) failure >>= failureTitle)) <> "'>" <>
      "<label for='edit-body'>Description (Markdown)</label>" <>
      "<textarea id='edit-body' name='body' maxlength='65536'>\n" <>
      escape (maybe body failureBody (mfilter ((== "edit") . failureAction) failure)) <> "</textarea>" <>
      "<button type='submit' class='btn-primary'>Save changes</button></form></details></section>"
 where
  terminal = status `elem` ["done", "cancelled"]
  failedAction = failureAction <$> failure
  transitions = case status of
    "backlog" -> [("ready", "Move to Ready"), ("blocked", "Mark Blocked")]
    "ready" -> [("backlog", "Move to Backlog"), ("blocked", "Mark Blocked")]
    "in_progress" -> [("ready", "Move to Ready"), ("blocked", "Mark Blocked")]
    "blocked" -> [("ready", "Mark Ready"), ("backlog", "Move to Backlog")]
    _ -> []
  statusBtn (nextSt, label) =
    "<form method='post'>" <> hiddenField "csrf" csrf <> hiddenField "action" "status" <>
    hiddenField "status" nextSt <> "<button type='submit' class='btn-secondary'>" <> label <> "</button></form>"

anchorStatusList :: [(Text, Text, Text, AnchorCheckResult)] -> Text
anchorStatusList rows = "<div class='anchor-list'>" <> foldMap anchor rows <> "</div>"
 where
  anchor (path, snippet, predicate, checkRes) =
    let pill = if predicate == "absent"
          then case checkRes of
            AnchorSatisfied -> "<span class='anchor-state anchor-ok'>✓ Absent (satisfied)</span>"
            AnchorStillPresent -> "<span class='anchor-state anchor-fail'>● Still present</span>"
            AnchorInvalid err -> "<span class='anchor-state anchor-fail'>⚠ Invalid: " <> escape err <> "</span>"
          else "<span>must be " <> escape predicate <> "</span>"
    in "<article><header><code>" <> escape path <> "</code>" <> pill <> "</header><pre>" <>
       escape snippet <> "</pre></article>"

documentToc :: [(Int, Text, Text)] -> Text
documentToc headings
  | length headings < 3 = ""
  | otherwise =
      "<details class='doc-toc' data-live-key='doc-toc'><summary>Contents <b>" <>
      tshow (length headings) <> "</b></summary><nav aria-label='Table of contents'><ul>" <>
      foldMap item headings <> "</ul></nav></details>"
 where
  item (lvl, heading, ident) =
    "<li class='toc-l" <> tshow (min 4 lvl) <> "'><a href='#" <> escape ident <> "'>" <>
    renderDiagnosticText heading <> "</a></li>"

documentPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
documentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId identifier = do
  revision <- pageRevision revisionRef (Just repositoryId)
  maybeDoc <- loadWebDocById database identifier
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let docTexts = maybe [] (pure . wdContent) maybeDoc
  workspace <- withResolvedCommits repo workspace0 docTexts
  (backlinks, fileMentions, convMentions) <- case maybeDoc of
    Just WebDocRecord {..} ->
      (,,) <$> findBacklinks database "doc" wdId (Just wdPath)
           <*> queryFileMentions repo "doc" wdId
           <*> queryConversationMentions Nothing repositoryId "doc" wdId
    Nothing -> pure ([], [], [])
  unlinkedMentions <- case maybeDoc of
    Just WebDocRecord {..} ->
      let displayTitle = if Text.null wdTitle then lastPathPart wdPath else wdTitle
          linkedIds = Set.fromList
            [ case b of IssueBacklink iid _ _ _ _ _ _ -> iid; DocBacklink did _ _ _ _ _ -> did | b <- backlinks ]
      in queryUnlinkedMentions database repositoryId ("doc", wdId, displayTitle, Just wdPath, wdPath) linkedIds
    Nothing -> pure []
  let reviewsEnabled = configReviewsEnabled (workspaceConfig workspace)
  marginReviews <- case maybeDoc of
    Just WebDocRecord {..} | reviewsEnabled ->
      loadMarginReviewsJson database ReviewTargetDoc wdId
    _ -> pure []
  let render status title = html status . page revision repositoryId title repos repo workspace NavDocuments
  pure $ case maybeDoc of
    Just WebDocRecord {wdId = docId, wdPath = path, wdTitle = title, wdContent = content, wdUpdatedAt = updated, wdRevision = docRevision} ->
      let displayTitle = if Text.null title then lastPathPart path else title
          cleanedContent = stripDuplicateLeadingHeading displayTitle content
          tocHtml = documentToc (extractMarkdownHeadings 1 cleanedContent)
          repoQuery = "?repo=" <> urlComponent repositoryId
          docLocalGraph = localGraphJson repositoryId ("doc", docId, displayTitle)
            (backlinkGraphEdges backlinks fileMentions <> bodyOutboundGraphEdges workspace content)
          docEditorCfg = object
            [ "kind" .= ("doc" :: Text)
            , "repoId" .= repositoryId
            , "key" .= ("doc:" <> docId)
            , "content" .= content
            , "title" .= displayTitle
            , "baseRevision" .= docRevision
            , "csrf" .= csrfToken
            , "readUrl" .= ("/api/doc/" <> docId <> repoQuery)
            , "saveUrl" .= ("/api/doc/" <> docId <> repoQuery)
            , "historyUrl" .= ("/api/doc/" <> docId <> "/history" <> repoQuery)
            , "createIssueUrl" .= ("/api/issues" <> repoQuery)
            , "searchUrl" .= ("/api/search" <> repoQuery)
            , "assetBaseUrl" .= ("/api/file/asset" <> repoQuery)
            , "sourceLabel" .= path
            , "editable" .= True
            , "placeholder" .= ("Write Markdown, math ($E=mc^2$), or tables…" :: Text)
            , "refs" .= editorRefsJson repositoryId workspace
            , "localGraph" .= docLocalGraph
            , "unlinkedMentions" .= unlinkedMentions
            , "linkUnlinkedUrl" .= ("/api/unlinked/link" <> repoQuery)
            , "reviewsEnabled" .= reviewsEnabled
            , "reviews" .= marginReviews
            , "reviewsUrl" .= ("/api/reviews" <> repoQuery)
            , "reviewTargetKind" .= ("doc" :: Text)
            , "reviewTargetId" .= docId
            ]
      in render status200 displayTitle $
          "<div class='doc-layout'><div class='doc-main'>" <>
          breadcrumb "/docs" "Documents" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>Project memory</p><h1>" <>
          escape displayTitle <> "</h1></div><p class='record-meta'><span class='id-with-copy'><code>" <> escape path <>
          "</code>" <> copyButton path "Copy document path" <> "</span><span>Updated " <>
          timeElement displayTimestamp updated <> "</span></p></header>" <>
          tocHtml <>
          "<div class='paper ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-doc-" <>
          escape docId <> "'>" <> editorBootstrapScript docEditorCfg <>
          "<article class='markdown' data-gremlin-ssr='true'>" <>
          renderWorkspaceMarkdownAt 1 workspace (Just path) cleanedContent <>
          "</article></div>" <>
          backlinksSection "doc" docId backlinks fileMentions convMentions <>
          "</div><aside class='outline-rail' data-gremlin-outline='true' aria-label='On this page' hidden></aside></div>"
    _ -> render status404 "Document not found" $
      breadcrumb "/docs" "Documents" <>
      emptyState False "Document not found" "It may have been removed or moved to another path."

repositoryDocumentPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO Response
repositoryDocumentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId requestedPath requestedRef requestedWorktree = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let renderWith ws status title = html status . page revision repositoryId title repos repo ws NavDocuments
      missing status heading message = renderWith workspace0 status heading $
        breadcrumb "/docs" "Documents" <> emptyState False heading message
      renderMarkdownDoc writable eyebrow path bannerHtml content = do
        workspace <- withResolvedCommits repo workspace0 [content]
        let displayTitle = lastPathPart path
            cleanedContent = stripDuplicateLeadingHeading displayTitle content
            tocHtml = documentToc (extractMarkdownHeadings 1 cleanedContent)
            ssrBody = renderWorkspaceMarkdownAt 1 workspace (Just path) cleanedContent
        paperHtml <- if writable
          then do
            digest <- encodeBase64Url <$> sha256 (Text.encodeUtf8 content)
            unlinkedMentions <- queryUnlinkedMentions database repositoryId
              ("file", path, displayTitle, Just path, path) Set.empty
            let reviewsEnabled = configReviewsEnabled (workspaceConfig workspace)
            marginReviews <- if reviewsEnabled
              then loadMarginReviewsJson database ReviewTargetFile path
              else pure []
            let repoQuery = urlComponent repositoryId
                fileLocalGraph = localGraphJson repositoryId ("file", path, displayTitle)
                  (bodyOutboundGraphEdges workspace content)
                fileEditorCfg = object
                  [ "kind" .= ("file" :: Text)
                  , "repoId" .= repositoryId
                  , "key" .= ("file:" <> path)
                  , "filePath" .= path
                  , "docPath" .= path
                  , "content" .= content
                  , "title" .= displayTitle
                  , "baseSha256" .= digest
                  , "csrf" .= csrfToken
                  , "readUrl" .= ("/api/file?path=" <> urlComponent path <> "&repo=" <> repoQuery)
                  , "saveUrl" .= ("/api/file?repo=" <> repoQuery)
                  , "historyUrl" .= ("/api/file/history?path=" <> urlComponent path <> "&repo=" <> repoQuery)
                  , "fileRevisionUrl" .= ("/api/file/revision?path=" <> urlComponent path <> "&repo=" <> repoQuery)
                  , "uploadImageUrl" .= ("/api/file/upload-image?repo=" <> repoQuery)
                  , "createIssueUrl" .= ("/api/issues?repo=" <> repoQuery)
                  , "searchUrl" .= ("/api/search?repo=" <> repoQuery)
                  , "assetBaseUrl" .= ("/api/file/asset?repo=" <> repoQuery)
                  , "sourceLabel" .= path
                  , "editable" .= True
                  , "placeholder" .= ("Edit repository Markdown, math, or tables…" :: Text)
                  , "refs" .= editorRefsJson repositoryId workspace
                  , "localGraph" .= fileLocalGraph
                  , "unlinkedMentions" .= unlinkedMentions
                  , "linkUnlinkedUrl" .= ("/api/unlinked/link?repo=" <> repoQuery)
                  , "reviewsEnabled" .= reviewsEnabled
                  , "reviews" .= marginReviews
                  , "reviewsUrl" .= ("/api/reviews?repo=" <> repoQuery)
                  , "reviewTargetKind" .= ("file" :: Text)
                  , "reviewTargetId" .= path
                  ]
            pure $ "<div class='paper ged-host' data-gremlin-editor='true' data-live-key='gremlin-editor-file-" <>
              escape path <> "'>" <> editorBootstrapScript fileEditorCfg <>
              "<article class='markdown' data-gremlin-ssr='true'>" <> ssrBody <> "</article></div>"
          else pure ("<article class='markdown paper'>" <> ssrBody <> "</article>")
        pure $ renderWith workspace status200 displayTitle $
          "<div class='doc-layout'><div class='doc-main'>" <>
          breadcrumb "/docs" "Documents" <>
          "<header class='record-header'><div class='record-title'><p class='eyebrow'>" <> escape eyebrow <> "</p><h1>" <>
          escape displayTitle <> "</h1></div><p class='record-meta'><span class='id-with-copy'><code>" <> escape path <>
          "</code>" <> copyButton path "Copy file path" <> "</span></p></header>" <>
          bannerHtml <> tocHtml <> paperHtml <>
          "</div><aside class='outline-rail' data-gremlin-outline='true' aria-label='On this page' hidden></aside></div>"
      normalizedRequest = requestedPath >>= normalizePortablePath
  case normalizedRequest of
    Nothing -> pure (missing status404 "File not found"
      "No valid repository Markdown path was requested.")
    Just path | not (isRepoMarkdownPath path) -> pure (missing status404 "File not found"
      "Only Markdown files inside the repository can be shown.")
    Just path -> case (mfilter (not . Text.null) (Text.strip <$> requestedRef), mfilter (not . Text.null) (Text.strip <$> requestedWorktree)) of
      -- Explicit ?ref=<branch-or-commit>
      (Just refParam, _) -> do
        resolvedRef <- validateGitFileRef repo refParam
        case resolvedRef of
          Nothing -> pure (missing status404 "Revision not found"
            ("No local branch or source commit matching <code>" <> escape refParam <> "</code> was found."))
          Just ResolvedGitFileRef {..} -> do
            result <- readGitMarkdownBlob repo rgfSpec path
            case result of
              Right content -> do
                let inCheckout = path `elem` workspaceRepositoryMarkdown workspace0
                    checkoutLink = if inCheckout
                      then " · <a href='/file?path=" <> escape (urlComponent path) <> "'>View current checkout</a>"
                      else ""
                    commitLink = "<a class='commit-ref-link' href='/commit/" <> escape rgfSha <> "'><code>" <> escape (Text.take 8 rgfSha) <> "</code></a>"
                    refLabel = case rgfKind of
                      GitRefLocalBranch branch -> "local branch <code>" <> escape branch <> "</code>"
                      GitRefCommit -> "commit"
                    banner = fileNotice "info"
                      ("Viewing <code>" <> escape path <> "</code> from " <> refLabel <> " (" <> commitLink <> ")" <> checkoutLink <> ".")
                renderMarkdownDoc False "Repository file (Git revision)" path banner content
              Left msg -> pure (missing status404 "File not found at revision" (escape msg))

      -- Explicit ?worktree=<key> (opt-in only, strictly matched against git worktree list)
      (Nothing, Just wtParam) -> do
        worktrees <- listLinkedWorktrees repo
        case find ((== wtParam) . worktreeKey) worktrees of
          Nothing -> pure (missing status404 "Worktree not found"
            ("No active sibling worktree matching <code>" <> escape wtParam <> "</code> was found."))
          Just wt -> do
            result <- readRepositoryMarkdownInRoot (worktreeRoot wt) path
            case result of
              Right content -> do
                let branchNote = maybe "detached HEAD" (\b -> "branch <code>" <> escape b <> "</code>") (worktreeBranch wt)
                    banner = fileNotice "warn"
                      ("Uncommitted working copy from sibling worktree <code>" <> escape (worktreeLabel wt) <>
                       "</code> (" <> branchNote <> ") — not in the current checkout.")
                renderMarkdownDoc False "Sibling worktree file" path banner content
              Left msg -> pure (missing status404 "File not found in worktree" (escape msg))

      -- Default lookup: fast path -> gitignored local file -> branches / history / worktrees / filename matches
      (Nothing, Nothing)
        | path `elem` workspaceRepositoryMarkdown workspace0 -> do
            result <- readRepositoryMarkdown repo path
            case result of
              Right content -> renderMarkdownDoc True "Repository file" path "" content
              Left message -> pure (missing status422 "File cannot be shown" (escape message))
        | otherwise -> do
            localIgnored <- safeRepositoryMarkdownPath repo path
            if localIgnored
              then do
                result <- readRepositoryMarkdown repo path
                case result of
                  Right content ->
                    let banner = fileNotice "info"
                          "Gitignored local file — present in this checkout, excluded from <code>/docs</code> by <code>.gitignore</code>."
                    in renderMarkdownDoc True "Local file (gitignored)" path banner content
                  Left message -> pure (missing status422 "File cannot be shown" (escape message))
              else do
                branchMatches <- findPathInLocalBranches repo path
                historyMatch <- findPathInGitHistory repo path
                worktrees <- listLinkedWorktrees repo
                matchingWorktrees <- filterM (\wt -> safeRepositoryMarkdownPathInRoot (worktreeRoot wt) path) worktrees
                let exactDoc = Map.lookup ("gremlin:/" <> path) (workspaceDocPaths workspace0)
                    targetBase = Text.toCaseFold (lastPathPart path)
                    sameNameDocs =
                      [ (wdsId, wdsPath, if Text.null wdsTitle then lastPathPart wdsPath else wdsTitle)
                      | WebDocSummary {..} <- workspaceDocuments workspace0
                      , Text.toCaseFold (lastPathPart wdsPath) == targetBase
                      , wdsPath /= ("gremlin:/" <> path)
                      ]
                    sameNameRepo =
                      [ repoPath
                      | repoPath <- workspaceRepositoryMarkdown workspace0
                      , Text.toCaseFold (lastPathPart repoPath) == targetBase
                      , repoPath /= path
                      ]
                    extraLinksHtml branchesToShow =
                      let branchLinks = if null branchesToShow then "" else
                            " · Also on: " <> Text.intercalate ", "
                              [ "<a href='/file?path=" <> escape (urlComponent path) <> "&amp;ref=" <> escape (urlComponent b) <>
                                "'><code>" <> escape b <> "</code></a>"
                              | (b, _) <- take 5 branchesToShow
                              ]
                          wtLinks = if null matchingWorktrees then "" else
                            " · Sibling worktree: " <> Text.intercalate ", "
                              [ "<a href='/file?path=" <> escape (urlComponent path) <> "&amp;worktree=" <> escape (urlComponent (worktreeKey wt)) <>
                                "'><code>" <> escape (worktreeLabel wt) <> "</code></a>"
                              | wt <- take 5 matchingWorktrees
                              ]
                      in branchLinks <> wtLinks
                -- Priority 1: committed on another local branch (deterministic, immutable)
                case branchMatches of
                  (firstBranch, firstSha) : otherBranches -> do
                    blobRes <- readGitMarkdownBlob repo ("refs/heads/" <> firstBranch) path
                    case blobRes of
                      Right content ->
                        let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape firstSha <> "'><code>" <> escape (Text.take 8 firstSha) <> "</code></a>"
                            banner = fileNotice "info"
                              ("Not in current checkout — showing committed copy from local branch <code>" <> escape firstBranch <>
                               "</code> (" <> commitLink <> ")" <> extraLinksHtml otherBranches <> ".")
                        in renderMarkdownDoc False "Repository file (other branch)" path banner content
                      Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc [] historyMatch matchingWorktrees sameNameDocs sameNameRepo
                  -- Priority 2: renamed or deleted in current branch's Git history
                  [] -> case historyMatch of
                    Just (HistoryRenamed sha date subject newPath) -> do
                      newExists <- safeRepositoryMarkdownPath repo newPath
                      if newExists
                        then do
                          res <- readRepositoryMarkdown repo newPath
                          case res of
                            Right content ->
                              let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape sha <> "' title='" <> escape subject <> "'><code>" <> escape (Text.take 8 sha) <> "</code></a>"
                                  banner = fileNotice "info"
                                    ("Moved from <code>" <> escape path <> "</code> to <a href='/file?path=" <> escape (urlComponent newPath) <>
                                     "'><code>" <> escape newPath <> "</code></a> in commit " <> commitLink <> " (" <> timeElement displayTimestamp date <> ")" <>
                                     extraLinksHtml [] <> ".")
                              in renderMarkdownDoc False "Repository file (moved)" newPath banner content
                            Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                        else renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Just (HistoryDeleted deleteSha parentSha date subject) -> do
                      blobRes <- readGitMarkdownBlob repo parentSha path
                      case blobRes of
                        Right content ->
                          let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape deleteSha <> "' title='" <> escape subject <> "'><code>" <> escape (Text.take 8 deleteSha) <> "</code></a>"
                              banner = fileNotice "warn"
                                ("Deleted in commit " <> commitLink <> " (" <> timeElement displayTimestamp date <> ") — showing last revision before deletion" <>
                                 extraLinksHtml [] <> ".")
                          in renderMarkdownDoc False "Repository file (deleted)" path banner content
                        Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Just (HistoryRevision sha date subject) -> do
                      blobRes <- readGitMarkdownBlob repo sha path
                      case blobRes of
                        Right content ->
                          let commitLink = "<a class='commit-ref-link' href='/commit/" <> escape sha <> "' title='" <> escape subject <> "'><code>" <> escape (Text.take 8 sha) <> "</code></a>"
                              banner = fileNotice "warn"
                                ("Not in working tree — showing last committed revision from " <> commitLink <>
                                 " (" <> timeElement displayTimestamp date <> ")" <> extraLinksHtml [] <> ".")
                          in renderMarkdownDoc False "Repository file (Git history)" path banner content
                        Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Nothing ->
                      renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
 where
  fileNotice kind bodyHtml =
    "<aside class='file-notice file-notice-" <> kind <> "' role='note'>" <> bodyHtml <> "</aside>"
  renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo = do
    let sections = concat
          [ case exactDoc of
              Just (docId, docTitle) ->
                [ "<section class='file-fallback-card'><h2>Found in Gremlin project memory</h2><ul class='file-fallback-list'><li>" <>
                  "<a href='/doc/" <> escape (urlComponent docId) <> "'><strong>" <> escape docTitle <>
                  "</strong> <code>gremlin:/" <> escape path <> "</code></a></li></ul></section>"
                ]
              Nothing -> []
          , if null matchingWorktrees then [] else
              [ "<section class='file-fallback-card'><h2>Found in sibling worktree" <>
                (if length matchingWorktrees == 1 then "" else "s") <>
                "</h2><p class='section-note'>These are uncommitted or branch-local copies in other Git worktrees of this repository. Open explicitly to inspect.</p>" <>
                "<ul class='file-fallback-list'>" <>
                foldMap (\wt ->
                  let branchLabel = maybe "detached HEAD" (\b -> "branch " <> b) (worktreeBranch wt)
                  in "<li><a href='/file?path=" <> escape (urlComponent path) <> "&amp;worktree=" <> escape (urlComponent (worktreeKey wt)) <>
                     "'><strong>" <> escape (worktreeLabel wt) <> "</strong> <code>" <> escape branchLabel <> "</code></a></li>")
                  matchingWorktrees <>
                "</ul></section>"
              ]
          , if null branchMatches then [] else
              [ "<section class='file-fallback-card'><h2>Found on other local branches</h2><ul class='file-fallback-list'>" <>
                foldMap (\(b, sha) ->
                  "<li><a href='/file?path=" <> escape (urlComponent path) <> "&amp;ref=" <> escape (urlComponent b) <>
                  "'><strong>" <> escape b <> "</strong> <code>" <> escape (Text.take 8 sha) <> "</code></a></li>")
                  (take 10 branchMatches) <>
                "</ul></section>"
              ]
          , case historyMatch of
              Just (HistoryRenamed sha _ _ newPath) ->
                [ "<section class='file-fallback-card'><h2>Moved in Git history</h2><ul class='file-fallback-list'><li>" <>
                  "<a href='/file?path=" <> escape (urlComponent newPath) <> "'><code>" <> escape newPath <>
                  "</code></a> (renamed in <a href='/commit/" <> escape sha <> "'><code>" <> escape (Text.take 8 sha) <> "</code></a>)</li></ul></section>"
                ]
              _ -> []
          , if null sameNameRepo && null sameNameDocs then [] else
              [ "<section class='file-fallback-card'><h2>Files with the same name</h2><ul class='file-fallback-list'>" <>
                foldMap (\p -> "<li><a href='/file?path=" <> escape (urlComponent p) <> "'><code>" <> escape p <> "</code></a></li>") (take 10 sameNameRepo) <>
                foldMap (\(did, dp, dt) -> "<li><a href='/doc/" <> escape (urlComponent did) <> "'><strong>" <> escape dt <>
                  "</strong> <code>" <> escape dp <> "</code></a></li>") (take 10 sameNameDocs) <>
                "</ul></section>"
              ]
          ]
    pure $ if null sections
      then renderWith workspace0 status404 "File not found" $
        breadcrumb "/docs" "Documents" <>
        emptyState False "File not found"
          ("<code>" <> escape path <> "</code> was not found in this checkout (tracked or gitignored), sibling worktrees, local branches, Git history, or project memory.")
      else renderWith workspace0 status200 (lastPathPart path <> " (not in checkout)") $
        breadcrumb "/docs" "Documents" <>
        "<header class='record-header'><div class='record-title'><p class='eyebrow'>Not in current checkout</p><h1>" <>
        escape (lastPathPart path) <> "</h1></div><p class='record-meta'><code>" <> escape path <> "</code></p></header>" <>
        mconcat sections

commitPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
commitPage repos repo database leases refs markdown revisionRef repositoryId rawSha = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let sha = Text.toLower (Text.strip rawSha)
      validSha = Text.length sha >= 7 && Text.length sha <= 40 && Text.all isHexDigit sha
      renderWith ws status title = html status . page revision repositoryId title repos repo ws NavRecord
      notFound = renderWith workspace0 status404 "Commit not found" $
        breadcrumb "/" "Open work" <>
        emptyState False "Commit not found"
          ("No source commit matching <code>" <> escape rawSha <> "</code> exists in this repository.")
  if not validSha
    then pure notFound
    else do
      typeResult <- tryGitOrIO (Text.strip <$> gitText repo ["cat-file", "-t", Text.unpack sha])
      case typeResult of
        Right "commit" -> do
          metaResult <- tryGitOrIO $ gitText repo
            ["show", "-s", "--format=%H%n%P%n%an%n%ae%n%aI%n%s%n%b", Text.unpack sha]
          case metaResult of
            Right metaText -> case Text.lines metaText of
              (fullSha : parentLine : authorName : authorEmail : authorDate : subject : bodyLines)
                | not (isInternalEventCommit authorEmail subject) -> do
                    let bodyText = Text.strip (Text.unlines bodyLines)
                        parents = filter (not . Text.null) (Text.words parentLine)
                    workspace <- withResolvedCommits repo workspace0 [bodyText]
                    commitBacklinks <- findBacklinks database "commit" fullSha Nothing
                    commitFileMentions <- queryFileMentions repo "commit" fullSha
                    commitConvMentions <- queryConversationMentions Nothing repositoryId "commit" fullSha
                    statResult <- tryGitOrIO $ gitText repo
                      ["show", "--stat", "--format=", Text.unpack fullSha]
                    patchResult <- tryGitOrIO $ gitText repo
                      ["show", "--format=", "--patch", Text.unpack fullSha]
                    remoteUrl <- tryGitOrIO (Text.strip <$> gitText repo ["remote", "get-url", "origin"])
                    let statText = either (const "") Text.stripEnd statResult
                        rawPatch = either (const "") id patchResult
                        maxPatchChars = 256 * 1024
                        (patchText, truncated) =
                          if Text.length rawPatch > maxPatchChars
                            then (Text.take maxPatchChars rawPatch, True)
                            else (rawPatch, False)
                        forgeLink = case remoteUrl of
                          Right url -> case forgeCommitUrl url fullSha of
                            Just (forgeName, commitUrl) ->
                              "<a class='btn-secondary' href='" <> escape commitUrl <>
                              "' target='_blank' rel='noreferrer'>Open on " <> escape forgeName <> " ↗</a>"
                            Nothing -> ""
                          Left _ -> ""
                        parentHtml = if null parents then "" else
                          "<span>Parents " <> Text.intercalate " "
                            [ "<a class='commit-ref-link' href='/commit/" <> escape p <>
                              "' title='Parent commit " <> escape p <> "'><code>" <> escape (Text.take 10 p) <> "</code></a>"
                            | p <- parents
                            ] <> "</span>"
                        bodyHtml = if Text.null bodyText then "" else
                          "<article class='markdown paper'>" <>
                          renderWorkspaceMarkdownAt 2 workspace Nothing bodyText <> "</article>"
                        statHtml = if Text.null statText then "" else
                          detailSection "Changed files"
                            ("<pre class='commit-stat'><code>" <> escape statText <> "</code></pre>")
                        diffHtml = if Text.null (Text.strip patchText) then "" else
                          detailSection "Diff"
                            ("<pre class='commit-diff'><code>" <> renderDiffHtml patchText <> "</code></pre>" <>
                             (if truncated
                                then "<p class='muted-cell'>Diff truncated at 256 KB. Run <code>git show " <>
                                     escape (Text.take 12 fullSha) <> "</code> locally for the complete patch.</p>"
                                else ""))
                    pure $ renderWith workspace status200 (Text.take 10 fullSha <> " · " <> subject) $
                      breadcrumb "/" "Open work" <>
                      "<header class='record-header'><div class='record-title'><p class='eyebrow'>Git commit</p><h1>" <>
                      escape subject <> "</h1></div><div class='record-status'>" <> forgeLink <> "</div>" <>
                      "<p class='record-meta'><span class='id-with-copy'><code>" <> escape fullSha <> "</code>" <>
                      copyButton fullSha "Copy full commit SHA" <> "</span><span>Author " <>
                      escape authorName <> "</span><span>" <> escape authorDate <> "</span>" <>
                      parentHtml <> "</p></header>" <>
                      bodyHtml <> backlinksSection "commit" fullSha commitBacklinks commitFileMentions commitConvMentions <> statHtml <> diffHtml
              _ -> pure notFound
            Left _ -> pure notFound
        _ -> pure notFound

forgeCommitUrl :: Text -> Text -> Maybe (Text, Text)
forgeCommitUrl remoteUrl fullSha =
  let cleaned = fromMaybe remoteUrl (Text.stripSuffix ".git" (Text.strip remoteUrl))
  in parseHost "GitHub" "github.com" cleaned <|> parseHost "GitLab" "gitlab.com" cleaned
 where
  parseHost label host url
    | Just rest <- Text.stripPrefix ("https://" <> host <> "/") url = Just (label, buildUrl host rest)
    | Just rest <- Text.stripPrefix ("http://" <> host <> "/") url = Just (label, buildUrl host rest)
    | Just rest <- Text.stripPrefix ("git@" <> host <> ":") url = Just (label, buildUrl host rest)
    | Just rest <- Text.stripPrefix ("ssh://git@" <> host <> "/") url = Just (label, buildUrl host rest)
    | otherwise = Nothing
  buildUrl host repoPath = "https://" <> host <> "/" <> repoPath <>
    (if host == "gitlab.com" then "/-/commit/" else "/commit/") <> fullSha

renderDiffHtml :: Text -> Text
renderDiffHtml = Text.intercalate "\n" . map styleLine . Text.lines
 where
  styleLine line
    | "+++" `Text.isPrefixOf` line || "---" `Text.isPrefixOf` line || "diff --git " `Text.isPrefixOf` line =
        "<span class='diff-meta'>" <> escape line <> "</span>"
    | "@@" `Text.isPrefixOf` line =
        "<span class='diff-hunk'>" <> escape line <> "</span>"
    | "+" `Text.isPrefixOf` line =
        "<span class='diff-add'>" <> escape line <> "</span>"
    | "-" `Text.isPrefixOf` line =
        "<span class='diff-del'>" <> escape line <> "</span>"
    | otherwise = escape line

documentsPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
documentsPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  let needle = filterQuery (requestFilters request)
      matches doc = case needle of
        Nothing -> True
        Just value ->
          Text.toLower value `Text.isInfixOf` Text.toLower (wdsPath doc <> " " <> wdsTitle doc)
      memory = filter matches (workspaceDocuments workspace)
      files = filter matches (repositoryMarkdownRows (workspaceRepositoryMarkdown workspace))
      total = length memory + length files
      section heading note rows route =
        let expandDefault = isJust needle || length rows <= 40
            controls = if length rows <= 1 then "" else
              "<div class='tree-controls'><button type='button' class='tree-toggle-btn' data-tree-action='expand'>Expand all</button>" <>
              "<button type='button' class='tree-toggle-btn' data-tree-action='collapse'>Collapse all</button></div>"
        in "<section class='document-section'><div class='section-heading-row'><div class='section-heading'><h2>" <> heading <>
           "</h2><span>" <> tshow (length rows) <> "</span></div>" <> controls <> "</div><p class='section-note'>" <> note <>
           "</p>" <> documentTree expandDefault route rows <> "</section>"
      title = "Documents" <> maybe "" (\value -> " matching “" <> value <> "”") needle
      content =
        "<div class='workspace-heading workspace-heading-row'><div><p class='eyebrow'>" <> escape (repositoryName repo) <>
        "</p><h1>" <> escape title <> "</h1></div><a class='btn-primary new-doc-btn' href='/docs/new'>+ New doc</a></div>" <>
        listFilter repositoryId "/docs" [] needle "Filter by title or path" <>
        (case needle of
          Nothing -> ""
          Just _ -> "<p class='result-summary'>" <> tshow total <>
            (if total == 1 then " matching document" else " matching documents") <>
            " · <a href='/docs'>Clear filter</a></p>") <>
        (if isJust needle && total == 0
          then emptyState False "No matching documents" "Try part of a title or path. <a href='/docs'>Clear filter</a>"
          else section "Project memory" "Markdown documents stored in Gremlin." memory "/doc/" <>
            section "Repository Markdown" "Tracked and unignored Markdown files in this checkout."
              files "/file?path=")
  pure (html status200 (page revision repositoryId title repos repo workspace NavDocuments content))

notFoundPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
notFoundPage repos repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace database leases refs markdown noFilters
  pure $ html status404 $ page revision repositoryId "Page not found" repos repo workspace NavRecord $
    breadcrumb "/" "Open work" <> emptyState False "Page not found" "This address is not part of the Gremlin workspace."

data Workspace = Workspace
  { workspaceDocuments :: ![WebDocSummary]
  , workspaceRepositoryMarkdown :: ![Text]
  , workspaceTagCounts :: ![(Text, Int)]
  , workspaceClaims :: ![LiveLease]
  , workspaceIssueTitles :: !(Map.Map Text Text)
  , workspaceRefPrefixes :: !(Map.Map Text RefTarget)
  , workspaceDocPaths :: !(Map.Map Text (Text, Text))
  , workspaceLocalMarkdown :: !(Set.Set Text)
  , workspaceCommits :: !(Map.Map Text CommitSummary)
  , workspaceAllTags :: ![Text]
  , workspaceFilters :: !IssueFilters
  , workspaceOpenIssues :: !Int
  , workspaceTotalIssues :: !Int
  , workspaceArchivedIssues :: !Int
  , workspaceBacklogIssues :: !Int
  , workspaceConfig :: !RepoConfig
  , workspaceHealthGraph :: !HealthGraph
  , workspaceHealthReport :: !HealthReport
  , workspaceUnblocks :: !(Map.Map Text Int)
  , workspaceBlockerCounts :: !(Map.Map Text Int)
  , workspaceCommentCounts :: !(Map.Map Text Int)
  }

-- Navigation counts honor the dashboard's filters so they match its listing.
loadWorkspace :: Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IssueFilters -> IO Workspace
loadWorkspace database leases refs repositoryMarkdown filters = do
  WebWorkspaceBase {..} <- loadWebWorkspaceBase database
  cfg <- loadRepoConfig database
  let totalLeaseRefs = length (filter (("refs/gremlin/leases/" `Text.isPrefixOf`) . fst) refs)
  graph <- loadHealthGraphWithLeases database leases totalLeaseRefs
  let report = analyzeHealth cfg graph
      unblocks = computeUnblocksCounts graph
      isDoneDep targetId = case Map.lookup targetId (healthGraphIssues graph) of
        Just target -> not (healthIssueRemoved target) && healthIssueStatus target == "done"
        Nothing -> False
      blockerCounts = Map.fromList
        [ (iid, count)
        | (iid, issue) <- Map.toList (healthGraphIssues graph)
        , not (healthIssueRemoved issue)
        , healthIssueStatus issue `notElem` ["done", "cancelled"]
        , let count = length (filter (not . isDoneDep) (healthIssueDependsOn issue))
        , count > 0
        ]
      issueTitles = Map.fromList wwbActiveIssues
      issueBuckets =
        [ (Text.toLower (Text.take 8 identifier), [IssueRef identifier title])
        | (identifier, title) <- wwbActiveIssues, Text.length identifier >= 8
        ]
      docBuckets =
        [ (Text.toLower (Text.take 8 wdsId), [DocRef wdsId displayTitle wdsPath])
        | WebDocSummary {..} <- wwbDocuments
        , Text.length wdsId >= 8
        , let displayTitle = if Text.null wdsTitle then lastPathPart wdsPath else wdsTitle
        ]
      prefixBuckets = Map.fromListWith (<>) (issueBuckets <> docBuckets)
      refPrefixes = Map.mapMaybe (\case [single] -> Just single; _ -> Nothing) prefixBuckets
      docPaths = Map.fromList
        [ (wdsPath, (wdsId, if Text.null wdsTitle then lastPathPart wdsPath else wdsTitle))
        | WebDocSummary {..} <- wwbDocuments
        ]
      claims = filter ((`Map.member` issueTitles) . liveLeaseIssue) leases
      claimedSet = Set.fromList (map liveLeaseIssue claims)
      matchesQuick iid = case filterQuick filters of
        Just "claimed" -> Set.member iid claimedSet
        Just "unclaimed" -> not (Set.member iid claimedSet)
        Just "blocking" -> Map.findWithDefault 0 iid unblocks > 0
        _ -> True
      queryFilter = toWebIssueFilter filters
  (openCount, totalCount, archivedCount, backlogCount) <- case parseQueryTagExpression (filterQuery filters) of
    Just (Left _) -> pure (0, 0, 0, 0)
    Just (Right expr) -> do
      let matchingIssues =
            [ issue
            | issue <- Map.elems (healthGraphIssues graph)
            , not (healthIssueRemoved issue)
            , maybe True (`Set.member` healthIssueTags issue) (filterTag filters)
            , matchesTagExpression (healthIssueTags issue) expr
            , matchesQuick (healthIssueId issue)
            ]
          openC = length [() | i <- matchingIssues, not (healthIssueArchived i), healthIssueStatus i `notElem` ["done", "cancelled"]]
          totalC = length [() | i <- matchingIssues, not (healthIssueArchived i)]
          archC = length [() | i <- matchingIssues, healthIssueArchived i]
          backC = length [() | i <- matchingIssues, not (healthIssueArchived i), healthIssueStatus i == "backlog"]
      pure (openC, totalC, archC, backC)
    Nothing -> case filterQuick filters of
      Just _ -> do
        rows <- loadWebIssueStatusFlags database queryFilter
        let matched = [(st, arch) | (iid, st, arch) <- rows, matchesQuick iid]
            openC = length [() | (st, arch) <- matched, not arch, st `notElem` ["done", "cancelled"]]
            totalC = length [() | (_, arch) <- matched, not arch]
            archC = length [() | (_, arch) <- matched, arch]
            backC = length [() | (st, arch) <- matched, not arch, st == "backlog"]
        pure (openC, totalC, archC, backC)
      Nothing -> do
        WebIssueCountSummary {..} <- loadWebIssueCounts database queryFilter
        pure (wcsOpen, wcsTotal, wcsArchived, wcsBacklog)
  pure Workspace
    { workspaceDocuments = wwbDocuments
    , workspaceRepositoryMarkdown = repositoryMarkdown
    , workspaceTagCounts = wwbTagCounts
    , workspaceClaims = claims
    , workspaceIssueTitles = issueTitles
    , workspaceRefPrefixes = refPrefixes
    , workspaceDocPaths = docPaths
    , workspaceLocalMarkdown = Set.empty
    , workspaceCommits = Map.empty
    , workspaceAllTags = wwbAllTags
    , workspaceFilters = filters
    , workspaceOpenIssues = openCount
    , workspaceTotalIssues = totalCount
    , workspaceArchivedIssues = archivedCount
    , workspaceBacklogIssues = backlogCount
    , workspaceConfig = cfg
    , workspaceHealthGraph = graph
    , workspaceHealthReport = report
    , workspaceUnblocks = unblocks
    , workspaceBlockerCounts = blockerCounts
    , workspaceCommentCounts = wwbCommentCounts
    }


backlinksSection :: Text -> Text -> [BacklinkItem] -> [FileMention] -> [ConversationMention] -> Text
backlinksSection _ _ [] [] [] = ""
backlinksSection targetType targetId items fileMentions convMentions =
  let total = length items + length fileMentions + length convMentions
      renderCapped groupKey renderFn xs =
        let (shown, rest) = splitAt 3 xs
            restHtml = if null rest then "" else
              "<details class='backlink-more' data-live-key='backlinks-more-" <> groupKey <> "'>" <>
              "<summary><span class='more-closed'>Show " <> tshow (length rest) <> " more…</span>" <>
              "<span class='more-open'>Show fewer</span></summary>" <>
              "<ul class='backlink-list'>" <> foldMap renderFn rest <> "</ul></details>"
        in "<ul class='backlink-list'>" <> foldMap renderFn shown <> "</ul>" <> restHtml
      renderGroup groupKey heading renderFn xs = if null xs then "" else
        "<details class='backlink-group' open data-live-key='backlinks-group-" <> groupKey <> "'>" <>
        "<summary class='backlink-subhead'><span class='backlink-chevron' aria-hidden='true'></span>" <>
        heading <> " <b>" <> tshow (length xs) <> "</b></summary>" <>
        renderCapped groupKey renderFn xs <> "</details>"
      gremlinList = renderGroup "gremlin" "Issues &amp; documents" renderBacklink items
      fileList = renderGroup "files" "Repository files" renderFileMention fileMentions
      convList = renderGroup "convs" "Agent conversations" renderConvMention convMentions
  in "<section class='detail-section backlinks-section' id='backlinks' data-live-key='backlinks-section'>" <>
     "<h2>Mentioned in <b>" <> tshow total <> "</b></h2>" <>
     gremlinList <> fileList <> convList <> "</section>"
 where
  renderBacklink (IssueBacklink blIssueId blIssueTitle blIssueStatus blIssueArchived blOrigin blSnippet blUpdatedAt) =
    let href = issueBacklinkHref blIssueId blOrigin
        archBadge = if blIssueArchived then "<span class='status status-archived'>Archived</span>" else ""
        whereTxt = issueBacklinkWherePhrase blOrigin
    in "<li class='backlink-item'><div class='backlink-top'><a class='backlink-link' href='" <> escape href <> "'>" <>
       statusBadge blIssueStatus <> archBadge <> "<strong>" <> escape blIssueTitle <> "</strong></a>" <>
       "<span class='backlink-meta'><code>" <> escape (Text.take 8 blIssueId) <> "</code> · " <>
       escape whereTxt <> " · " <> timeElement displayDate blUpdatedAt <> "</span></div>" <>
       (if Text.null blSnippet then "" else "<p class='backlink-snippet'>" <> escape blSnippet <> "</p>") <> "</li>"
  renderBacklink (DocBacklink blDocId blDocPath blDocTitle blWhere blSnippet blUpdatedAt) =
    "<li class='backlink-item'><div class='backlink-top'><a class='backlink-link' href='/doc/" <>
    escape (urlComponent blDocId) <> "'><span class='status status-backlog'>Doc</span><strong>" <>
    escape blDocTitle <> "</strong></a><span class='backlink-meta'><code>" <> escape blDocPath <>
    "</code> · " <> escape blWhere <> " · " <> timeElement displayDate blUpdatedAt <> "</span></div>" <>
    (if Text.null blSnippet then "" else "<p class='backlink-snippet'>" <> escape blSnippet <> "</p>") <> "</li>"
  renderFileMention FileMention {..} =
    let locText = fileMentionPath <> ":" <> tshow fileMentionLineNo
        cntMeta = if fileMentionCount > 1 then " · " <> tshow fileMentionCount <> " mentions" else ""
        headHtml = if isRepoMarkdownPath fileMentionPath
          then "<a class='backlink-link' href='/file?path=" <> escape (urlComponent fileMentionPath) <>
               "'><span class='status status-ready'>Doc</span><strong>" <> escape fileMentionPath <> "</strong></a>"
          else let badgeText = if fileMentionTier == TierProse then "Text" else "Code"
               in "<span class='backlink-file-label'><span class='status status-backlog'>" <> badgeText <>
                  "</span><code>" <> escape locText <> "</code>" <>
                  copyButton locText "Copy file path and line" <> "</span>"
        metaHtml = "<span class='backlink-meta'>line " <> tshow fileMentionLineNo <> cntMeta <> "</span>"
    in "<li class='backlink-item'><div class='backlink-top'>" <> headHtml <> metaHtml <> "</div>" <>
       (if Text.null fileMentionSnippet then "" else "<p class='backlink-snippet'><code>" <> escape fileMentionSnippet <> "</code></p>") <> "</li>"
  renderConvMention ConversationMention {..} =
    let srcLabel = conversationSourceLabel cmSource
        srcCls = "conv-badge conv-src-" <> cmSource
        runBadge = if cmStatus == "running" then "<span class='card-chip chip-claim'><span class='claim-dot'></span>Running</span>" else ""
        pinBadge = if cmPinned then "<span class='status status-impact'>Pinned</span>" else ""
        archBadge = if cmArchived then "<span class='status status-archived'>Archived</span>" else ""
        branchHtml = maybe "" (\b -> "<code>" <> escape b <> "</code>") cmGitBranch
        cntHtml = if cmMentionCount > 1 then " · " <> tshow cmMentionCount <> " mentions" else ""
        datesTip = Text.intercalate " · " $
          [ "Created " <> displayTimestamp t | Just t <- [cmCreatedAt] ] <>
          [ "Last messaged " <> displayTimestamp t | Just t <- [cmLastMessagedAt] ] <>
          [ "Last opened " <> displayTimestamp t | Just t <- [cmLastOpenedAt] ]
        dateHtml = case cmLastMessagedAt `orElse` cmCreatedAt of
          Just t -> "<span title='" <> escape datesTip <> "'>" <> timeElement displayDate t <> "</span>"
          Nothing -> ""
        targetQuery = "target_type=" <> urlComponent targetType <> "&target_id=" <> urlComponent targetId
        convHref cid extra = "/conversation/" <> urlComponent cmSource <> "/" <> urlComponent cid <>
          "?" <> targetQuery <> extra <> "#match"
        rootMentions = cmMatchConvId == cmConvId
        -- When only a subagent mentioned the target, show the path from the parent to that subagent.
        -- The parent link opens where it launched the branch; the subagent link opens the mention.
        titleHtml
          | rootMentions =
              "<a class='backlink-link' href='" <> escape (convHref cmConvId "") <> "'><strong>" <> escape cmTitle <> "</strong></a>"
          | otherwise =
              "<a class='backlink-link backlink-parent' href='" <>
              escape (convHref cmConvId ("&launched=" <> urlComponent cmMatchConvId)) <>
              "' title='Open where this conversation launched the subagent'>" <> escape cmTitle <> "</a>" <>
              "<span class='backlink-path-sep' aria-hidden='true'>›</span>" <>
              "<a class='backlink-link' href='" <> escape (convHref cmMatchConvId "") <>
              "' title='Subagent'><span class='conv-subagent-tag'>Subagent</span><strong>" <>
              escape cmMatchTitle <> "</strong></a>"
        otherSubagents = filter ((/= cmMatchConvId) . clConvId) cmSubagents
        subagentsHtml = if null otherSubagents then "" else
          let n = length otherSubagents
              label = "Also mentioned by " <> tshow n <> (if rootMentions then "" else " other") <>
                (if n == 1 then " subagent" else " subagents")
          in "<details class='backlink-subagents' data-live-key='backlink-subagents-" <> escape cmSource <> "-" <>
             escape cmConvId <> "'><summary>" <> label <> "</summary><ul>" <>
             foldMap (\ConversationLink {..} ->
               "<li><a href='" <> escape (convHref clConvId "") <> "'>" <> escape clTitle <> "</a>" <>
               maybe "" (\t -> " <span class='backlink-meta'>" <> timeElement displayDate t <> "</span>") clLastMessagedAt <>
               "</li>") otherSubagents <>
             "</ul></details>"
        openAppBtn = foldMap (\(lbl, deepUrl) ->
          "<a class='open-app-btn' href='" <> escape deepUrl <> "' title='Open in " <> escape lbl <> "'>Open in " <>
          escape lbl <> " ↗</a>") cmAppLinks
        resumeHtml = maybe "" (\cmd ->
          copyButton cmd ("Copy resume command: " <> cmd)) cmResumeCommand
        itemCls = "backlink-item" <> if cmArchived then " backlink-archived" else ""
        metaParts = filter (not . Text.null) [branchHtml, dateHtml]
        metaLine = Text.intercalate " · " metaParts <> cntHtml
    in "<li class='" <> itemCls <> "'><div class='backlink-top'><span class='backlink-conv-title'>" <>
       "<span class='" <> escape srcCls <> "'>" <> escape srcLabel <> "</span>" <>
       runBadge <> pinBadge <> archBadge <> titleHtml <> openAppBtn <>
       resumeHtml <> "</span><span class='backlink-meta'>" <> metaLine <> "</span></div>" <>
       (if Text.null cmSnippet then "" else "<p class='backlink-snippet'>" <> escape cmSnippet <> "</p>") <>
       subagentsHtml <> "</li>"

conversationSourceLabel :: Text -> Text
conversationSourceLabel "codex" = "Codex"
conversationSourceLabel "claude" = "Claude"
conversationSourceLabel "antigravity" = "Antigravity"
conversationSourceLabel "t3" = "T3 Code"
conversationSourceLabel other = other

conversationPage
  :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text]
  -> IORef Revisions -> Text -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Bool -> IO Response
conversationPage repos repo database leases refs markdown revisionRef repositoryId rawRoute maybeTType maybeTId maybeLaunched showAll = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace database leases refs markdown noFilters
  let renderWith ws status title = html status . page revision repositoryId title repos repo ws NavRecord
      (srcPart, restPart) = Text.breakOn "/" rawRoute
      convIdPart = Text.drop 1 restPart
      maybeTarget = case (maybeTType, maybeTId) of
        (Just tt, Just tid) | not (Text.null tt) && not (Text.null tid) -> Just (tt, tid)
        _ -> Nothing
      backBreadcrumb = case maybeTarget of
        Just ("issue", iid) -> breadcrumb ("/issue/" <> urlComponent iid) ("Issue " <> Text.take 8 iid)
        Just ("doc", did) -> breadcrumb ("/doc/" <> urlComponent did) ("Document " <> Text.take 8 did)
        Just ("commit", sha) -> breadcrumb ("/commit/" <> urlComponent sha) ("Commit " <> Text.take 10 sha)
        _ -> breadcrumb "/" "Open work"
  if Text.null srcPart || Text.null convIdPart
    then pure $ renderWith workspace0 status404 "Conversation not found" $
      backBreadcrumb <> emptyState False "Conversation not found" "No valid conversation route was requested."
    else do
      detailRes <- loadConversationDetailFocused Nothing repositoryId srcPart convIdPart maybeTarget
        (mfilter (not . Text.null) maybeLaunched) showAll
      case detailRes of
        Left err -> pure $ renderWith workspace0 status404 "Conversation not found" $
          backBreadcrumb <> emptyState False "Conversation not found" (escape err)
        Right ConversationDetail {..} -> do
          let totalTurns = length cdTurns
              matchedSet = Set.fromList cdMatchedTurnIndices
              -- Window around the matching turn(s) when not showing all.
              (hiddenBefore, visibleTurns, hiddenAfter) =
                if showAll || null cdMatchedTurnIndices || (totalTurns <= 3 && not cdWindowClippedBefore && not cdWindowClippedAfter)
                  then (0, cdTurns, 0)
                  else
                    let firstHit = minimum cdMatchedTurnIndices
                        lastHit = maximum cdMatchedTurnIndices
                        -- Show the matched turn(s); if multiple scattered hits, show the first hit cleanly unless ?all=1.
                        focusEnd = if lastHit - firstHit <= 2 then lastHit else firstHit
                        beforeCount = length [t | t <- cdTurns, ctIndex t < firstHit]
                        shown = [t | t <- cdTurns, ctIndex t >= firstHit && ctIndex t <= focusEnd]
                        afterCount = length [t | t <- cdTurns, ctIndex t > focusEnd]
                    in (beforeCount, shown, afterCount)
              turnTexts = concat
                [ maybe [] pure (ctUserPrompt t) <> maybe [] pure (ctAssistantAnswer t)
                | t <- visibleTurns
                ]
          workspace <- withResolvedCommits repo workspace0 turnTexts
          let srcLabel = conversationSourceLabel cdSource
              srcCls = "conv-badge conv-src-" <> cdSource
              targetParams = case maybeTarget of
                Just (tt, tid) -> ["target_type=" <> urlComponent tt, "target_id=" <> urlComponent tid]
                Nothing -> []
              conversationHref cid params = "/conversation/" <> urlComponent cdSource <> "/" <> urlComponent cid <>
                (if null params then "" else "?" <> Text.intercalate "&" params)
              launchHref cid child = conversationHref cid (targetParams <> ["launched=" <> urlComponent child]) <> "#match"
              childHref cid = conversationHref cid targetParams <> (if isJust maybeTarget then "#match" else "")
              baseHref = conversationHref cdConvId
                (targetParams <> maybe [] (\c -> ["launched=" <> urlComponent c]) cdLaunchFocus)
              allHref = baseHref <> (if "?" `Text.isInfixOf` baseHref then "&all=1" else "?all=1") <> "#match"
              focusHref = baseHref
              childTitles = Map.fromList [(clConvId c, clTitle c) | c <- cdChildren]
              -- Each ancestor links to the turn where it launched the next conversation on the path.
              lineageHtml = if null cdLineage then "" else
                let nextHops = [(clConvId c, clTitle c) | c <- drop 1 cdLineage] <> [(cdConvId, cdTitle)]
                in "<nav class='conv-lineage' aria-label='Subagent lineage'><span class='conv-lineage-label'>Launched from</span>" <>
                   foldMap (\(ConversationLink {..}, (nextId, nextTitle)) ->
                     "<a href='" <> escape (launchHref clConvId nextId) <> "' title='Open the turn that launched " <>
                     escape nextTitle <> "'>" <> escape clTitle <>
                     "</a><span class='conv-lineage-sep' aria-hidden='true'>›</span>") (zip cdLineage nextHops) <>
                   "<span class='conv-lineage-current' aria-current='page'>" <> escape cdTitle <> "</span></nav>"
              childrenHtml = if null cdChildren then "" else
                let n = length cdChildren
                    openAttr = if n <= 5 then " open" else ""
                in "<details class='conv-children' data-live-key='conv-children'" <> openAttr <> "><summary>" <>
                   (if n == 1 then "1 subagent" else tshow n <> " subagents") <> " launched here</summary><ul>" <>
                   foldMap (\ConversationLink {..} ->
                     "<li><a class='conv-child-link' href='" <> escape (childHref clConvId) <> "'>" <> escape clTitle <> "</a>" <>
                     (if clStatus == "running" then "<span class='card-chip chip-claim'><span class='claim-dot'></span>Running</span>" else "") <>
                     maybe "" (\t -> "<span class='conv-child-meta'>" <> timeElement displayDate t <> "</span>") clLastMessagedAt <>
                     "<a class='conv-launch-link' href='" <> escape (launchHref cdConvId clConvId) <> "'>Launch point</a></li>") cdChildren <>
                   "</ul></details>"
              launchedHtml cids = foldMap (\cid ->
                "<div class='conv-launched'><span>Launched subagent</span><a href='" <> escape (childHref cid) <> "'>" <>
                escape (Map.findWithDefault cid cid childTitles) <> " →</a></div>") cids
              matchPill = if isJust cdLaunchFocus then "Launch point" else "Mention match"
              openBtn = case cdAppLinks of
                [] -> ""
                ((lbl, u) : rest) ->
                  "<a class='btn-primary' href='" <> escape u <> "'>Open in " <> escape lbl <> " ↗</a>" <>
                  foldMap (\(rLbl, rUrl) ->
                    "<a class='btn-secondary' href='" <> escape rUrl <> "'>Open in " <> escape rLbl <> " ↗</a>") rest
              resumeBtn = case cdResumeCommand of
                Just cmd -> "<button type='button' class='btn-secondary copy-btn conv-copy-btn' data-copy='" <>
                  escape cmd <> "' title='Copy CLI resume command'>Copy: <code>" <> escape cmd <> "</code></button>"
                Nothing -> ""
              statusBadges =
                (if cdStatus == "running" then "<span class='card-chip chip-claim'><span class='claim-dot'></span>Running</span>" else "") <>
                (if cdPinned then "<span class='status status-impact'>Pinned</span>" else "") <>
                (if cdArchived then "<span class='status status-archived'>Archived</span>" else "")
              metaItems = filter (not . Text.null)
                [ "<span class='id-with-copy'><code>" <> escape cdConvId <> "</code>" <> copyButton cdConvId "Copy conversation ID" <> "</span>"
                , maybe "" (\b -> "<span>Branch <code>" <> escape b <> "</code></span>") cdGitBranch
                , maybe "" (\m -> "<span>Model <code>" <> escape m <> "</code></span>") cdModel
                , maybe "" (\t -> "<span>Created " <> timeElement displayTimestamp t <> "</span>") cdCreatedAt
                , maybe "" (\t -> "<span>Last messaged " <> timeElement displayTimestamp t <> "</span>") cdLastMessagedAt
                , maybe "" (\t -> "<span>Last opened " <> timeElement displayTimestamp t <> "</span>") cdLastOpenedAt
                , "<span>" <> tshow totalTurns <> (if totalTurns == 1 then " turn" else " turns") <> "</span>"
                ]
              ellipsisBar clipped count dirLabel =
                if not clipped && count <= 0 then ""
                else
                  let labelTxt = if clipped
                        then (if dirLabel == "earlier" then "Earlier turns" else "Later turns")
                        else tshow count <> " " <> dirLabel <> " " <> (if count == 1 then "turn" else "turns")
                  in "<a class='conv-ellipsis' href='" <> escape allHref <> "'><span>…</span><strong>" <>
                     labelTxt <> "</strong><small>Show full conversation</small></a>"
              focusBar = if showAll && not (null cdMatchedTurnIndices) && totalTurns > 3
                then "<div class='conv-view-bar'><span>Showing all " <> tshow totalTurns <>
                     " turns</span><a class='btn-secondary' href='" <> escape focusHref <> "'>Focus matching turn</a></div>"
                else ""
              renderTurn ConversationTurn {..} =
                let isMatch = Set.member ctIndex matchedSet
                    turnIdAttr = if isMatch && Just ctIndex == listToMaybe cdMatchedTurnIndices then " id='match'" else ""
                    turnCls = "conv-turn" <> if isMatch then " conv-turn-match" else ""
                    userHtml = case ctUserPrompt of
                      Nothing -> ""
                      Just uTxt ->
                        let (msgCls, speakerLabel, metaChip) = case ctTriggerKind of
                              "task-notification" ->
                                ( "conv-msg conv-msg-notify"
                                , "Task notification"
                                , maybe "" (\m -> "<span class='conv-notify-meta'>" <> escape m <> "</span>") ctTriggerMeta
                                )
                              "command" ->
                                ( "conv-msg conv-msg-notify"
                                , "Command"
                                , ""
                                )
                              _ ->
                                ( "conv-msg conv-msg-user"
                                , "User"
                                , ""
                                )
                        in "<div class='" <> msgCls <> "'><header><strong>" <> speakerLabel <> "</strong>" <>
                           metaChip <>
                           maybe "" (timeElement displayTimestamp) ctUserAt <>
                           "</header><div class='markdown'>" <>
                           renderWorkspaceMarkdownAt 3 workspace Nothing uTxt <> "</div></div>"
                    traceCountParts =
                      [ tshow (length ctThoughts) <> (if length ctThoughts == 1 then " thought" else " thoughts") | not (null ctThoughts) ] <>
                      [ tshow (length ctToolCalls) <> (if length ctToolCalls == 1 then " tool call" else " tool calls") | not (null ctToolCalls) ]
                    traceHtml = if null ctThoughts && null ctToolCalls then "" else
                      "<details class='conv-trace'><summary>" <> Text.intercalate " · " traceCountParts <> "</summary>" <>
                      "<div class='conv-trace-body'>" <>
                      foldMap (\th -> "<div class='conv-thought'><span class='conv-trace-label'>Thought</span><pre>" <>
                        escape th <> "</pre></div>") ctThoughts <>
                      foldMap (\(nm, body) -> "<div class='conv-tool'><span class='conv-trace-label'>" <> escape nm <>
                        "</span><pre>" <> escape body <> "</pre></div>") ctToolCalls <>
                      "</div></details>"
                    ansHtml = case ctAssistantAnswer of
                      Nothing -> ""
                      Just aTxt ->
                        "<div class='conv-msg conv-msg-assistant'><header><strong>" <> escape srcLabel <> "</strong>" <>
                        maybe "" (timeElement displayTimestamp) ctAssistantAt <>
                        "</header><div class='markdown'>" <>
                        renderWorkspaceMarkdownAt 3 workspace Nothing aTxt <> "</div></div>"
                in "<section class='" <> turnCls <> "'" <> turnIdAttr <> ">" <>
                   "<div class='conv-turn-label'>Turn " <> tshow ctIndex <>
                   (if isMatch then " · <span class='conv-match-pill'>" <> matchPill <> "</span>" else "") <>
                   "</div>" <> userHtml <> traceHtml <> launchedHtml ctLaunched <> ansHtml <> "</section>"
              turnsHtml = if null visibleTurns
                then emptyState False "No readable turns found" "The local transcript may have been removed or contains only tool telemetry."
                else focusBar <> ellipsisBar cdWindowClippedBefore hiddenBefore "earlier" <>
                     foldMap renderTurn visibleTurns <>
                     ellipsisBar cdWindowClippedAfter hiddenAfter "later"
          pure $ renderWith workspace status200 cdTitle $
            backBreadcrumb <> lineageHtml <>
            "<header class='record-header'><div class='record-title'><p class='eyebrow'><span class='" <>
            escape srcCls <> "'>" <> escape srcLabel <> "</span> " <>
            (if cdIsSubagent then "Subagent" else "Conversation") <> "</p><h1>" <>
            escape cdTitle <> "</h1></div><div class='record-status'>" <> statusBadges <> openBtn <> "</div>" <>
            "<p class='record-meta'>" <> mconcat metaItems <> "</p>" <>
            (if Text.null resumeBtn then "" else "<div class='conv-actions'>" <> resumeBtn <> "</div>") <>
            "</header>" <> childrenHtml <>
            "<div class='conv-thread'>" <> turnsHtml <> "</div>"


page :: Text -> Text -> Text -> [WatchedRepoView] -> Repository -> Workspace -> NavLocation -> Text -> Text
page revision repositoryId title repos repo workspace location content =
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>" <>
  escape title <> " · Gremlin</title><link rel='icon' href='/assets/gremlin-icon.png?v=2'>" <>
  "<script src='/theme.js'></script><link rel='stylesheet' href='/assets/editor.css'><style>" <> styles <>
  "</style><script src='/live.js' data-revision='" <> escape revision <>
  "' data-repository='" <> escape repositoryId <>
  "' defer></script><script src='/assets/editor.js' defer></script></head><body><a class='skip-link' href='#main'>Skip to workspace</a>" <>
  -- The narrow-screen navigation drawer works without JavaScript via the checkbox,
  -- while live.js wires the accessible button in topbar.
  "<input type='checkbox' id='nav-toggle' class='nav-toggle' aria-hidden='true' tabindex='-1'>" <>
  topbar repos repo <> "<div class='app-layout'>" <>
  sidebar workspace location <> "<main id='main' class='workspace'>" <> content <>
  "</main></div>" <> keyboardHelpDialog <> commandPaletteDialog <>
  "<div class='hover-preview' id='hover-preview' role='tooltip' hidden></div></body></html>"

commandPaletteDialog :: Text
commandPaletteDialog =
  "<div class='cmd-palette' id='cmd-palette' role='dialog' aria-modal='true' aria-label='Quick jump' hidden>" <>
  "<div class='cmd-palette-card'>" <>
  "<div class='cmd-palette-input-row'>" <>
  "<span class='cmd-palette-icon' aria-hidden='true'>⌕</span>" <>
  "<input id='cmd-palette-input' type='search' autocomplete='off' spellcheck='false' placeholder='Jump to issue, doc, file, tag, or commit…' aria-label='Quick jump search'>" <>
  "<kbd>Esc</kbd></div>" <>
  "<ul class='cmd-palette-results' id='cmd-palette-results' role='listbox'></ul>" <>
  "<footer class='cmd-palette-foot'><span><kbd>↑</kbd><kbd>↓</kbd> navigate</span><span><kbd>Enter</kbd> open</span><span><kbd>⌘</kbd><kbd>Enter</kbd> new tab</span></footer>" <>
  "</div></div>"

keyboardHelpDialog :: Text
keyboardHelpDialog =
  "<div class='kbd-modal' id='kbd-modal' role='dialog' aria-modal='true' aria-labelledby='kbd-modal-title' hidden>" <>
  "<div class='kbd-modal-card'><header><h2 id='kbd-modal-title'>Keyboard shortcuts</h2>" <>
  "<button type='button' class='kbd-close' aria-label='Close keyboard shortcuts'>×</button></header>" <>
  "<dl class='kbd-list'>" <>
  "<div><dt><kbd>⌘P</kbd></dt><dd>Quick jump to any issue, doc, file, tag, or commit</dd></div>" <>
  "<div><dt><kbd>⌘K</kbd></dt><dd>Command &amp; shortcuts palette</dd></div>" <>
  "<div><dt><kbd>/</kbd></dt><dd>Focus filter input</dd></div>" <>
  "<div><dt><kbd>j</kbd> / <kbd>k</kbd></dt><dd>Move selection down / up in issue list</dd></div>" <>
  "<div><dt><kbd>Enter</kbd></dt><dd>Open selected issue</dd></div>" <>
  "<div><dt><kbd>n</kbd></dt><dd>Create a new issue</dd></div>" <>
  "<div><dt><kbd>c</kbd></dt><dd>Focus comment box on an issue</dd></div>" <>
  "<div><dt><kbd>⌘S</kbd></dt><dd>Save current Markdown document or issue draft</dd></div>" <>
  "<div><dt><kbd>⌘E</kbd></dt><dd>Toggle Live Preview / Raw Source editor mode</dd></div>" <>
  "<div><dt><kbd>?</kbd></dt><dd>Toggle this help dialog</dd></div>" <>
  "<div><dt><kbd>Esc</kbd></dt><dd>Close dialogs, menus, or blur search</dd></div>" <>
  "</dl></div></div>"

topbar :: [WatchedRepoView] -> Repository -> Text
topbar repos repo =
  "<header class='topbar'><a class='brand' href='/' aria-label='Gremlin home'><span class='brand-mark'>" <>
  "<img src='/assets/gremlin-icon.png?v=2' alt=''></span>" <>
  "<span><strong>Gremlin</strong><small>" <> escape (repositoryName repo) <> "</small></span></a>" <>
  repositorySwitcher repos repo <>
  "<div class='topbar-actions'><button type='button' class='nav-toggle-btn' aria-controls='sidebar' aria-expanded='false'>" <>
  "<span aria-hidden='true'>☰</span>Menu</button>" <>
  "<button class='cmd-palette-btn' type='button' aria-label='Quick jump (Cmd+P)' title='Quick jump (⌘P) · Commands (⌘K)'><span>Jump…</span><kbd>⌘P</kbd></button>" <>
  "<button class='kbd-help-btn' type='button' aria-label='Keyboard shortcuts' title='Keyboard shortcuts (? / ⌘K)'>?</button>" <>
  "<button class='theme-toggle' type='button' aria-label='Use dark theme' title='Use dark theme'>☾</button>" <>
  "<p class='live-indicator' aria-label='Local live view'><span></span><span class='live-label'>Local live view</span></p></div></header>"

repositorySwitcher :: [WatchedRepoView] -> Repository -> Text
repositorySwitcher repos current =
  "<details class='repo-switcher'><summary><span>Repository</span><strong>" <>
  escape (repositoryName current) <> "</strong><small>" <> escape (Text.pack (repositoryRoot current)) <>
  "</small></summary><nav aria-label='Watched repositories'>" <> foldMap repositoryLink repos <> "</nav></details>"
 where
  repositoryLink watched =
    let watchedRepoValue = watchedViewRepository watched
        selected = repositoryRoot watchedRepoValue == repositoryRoot current
    in "<a" <> (if selected then " aria-current='page'" else "") <>
      " href='/select?repo=" <> urlComponent (watchedViewId watched) <> "'><strong>" <>
      escape (repositoryName watchedRepoValue) <> "</strong><small>" <>
      escape (Text.pack (repositoryRoot watchedRepoValue)) <> "</small></a>"


sidebar :: Workspace -> NavLocation -> Text
sidebar workspace location =
  "<aside class='sidebar' id='sidebar' aria-label='Repository navigation'>" <>
  "<nav class='primary-nav' aria-label='Views'>" <>
  navLink (NavIssues OpenIssues) (issuesHref OpenIssues filters) "Open work" (tshow (workspaceOpenIssues workspace)) "" <>
  navLink NavDecisions "/decisions" "Decisions" (tshow decisionCount) (if decisionCount > 0 then " nav-badge-warn" else "") <>
  navLink (NavIssues (StateIssues "backlog" False)) (issuesHref (StateIssues "backlog" False) filters) "Backlog" (tshow (workspaceBacklogIssues workspace)) "" <>
  navLink (NavIssues CurrentIssues) (issuesHref CurrentIssues filters) "All issues" (tshow (workspaceTotalIssues workspace)) "" <>
  navLink (NavIssues ArchivedIssues) (issuesHref ArchivedIssues filters) "Archived" (tshow (workspaceArchivedIssues workspace)) "" <>
  navLink NavHealth "/health" "Health" healthBadgeText healthBadgeClass <>
  navLink NavDocuments "/docs" "Documents"
    (tshow (length (workspaceDocuments workspace) + length (workspaceRepositoryMarkdown workspace))) "" <>
  navLink NavRepo "/repo" "Repo & trust" "" "" <> "</nav>" <>
  "<section class='side-section claims'><div class='side-heading'><h2>Active claims</h2><span>" <>
  tshow (length (workspaceClaims workspace)) <> "</span></div>" <> compactClaims workspace <> "</section>" <>
  "<section class='side-section'><div class='side-heading'><h2>Open work by tag</h2>" <>
  maybe "" (const ("<a href='" <> escape (issuesHref OpenIssues filters {filterTag = Nothing}) <>
    "'>clear</a>")) (filterTag filters) <> "</div>" <>
  tagCloud OpenIssues filters (workspaceTagCounts workspace) <> "</section></aside>"
 where
  filters = workspaceFilters workspace
  summary = reportSummary (workspaceHealthReport workspace)
  decisionCount = summaryDecisionsWaitingOnUser summary
  healthIssuesCount = summaryErrors summary + summaryWarnings summary
  healthBadgeText = if healthIssuesCount == 0 then "✓" else tshow healthIssuesCount
  healthBadgeClass
    | summaryErrors summary > 0 = " nav-badge-error"
    | summaryWarnings summary > 0 = " nav-badge-warn"
    | otherwise = " nav-badge-ok"
  navLink target href label badgeText badgeClass =
    "<a class='nav-link' href='" <> escape href <> "'" <>
    (if location == target then " aria-current='page'" else "") <> "><span>" <> label <>
    "</span>" <> (if Text.null badgeText then "" else "<b class='" <> Text.strip badgeClass <> "'>" <> badgeText <> "</b>") <> "</a>"

issueGroups :: Workspace -> Bool -> Map.Map Text [Text] -> [WebIssueRow] -> Text
issueGroups workspace showHeading byIssue rows =
  foldMap issueGroup (groupBy (\left right -> wiStatus left == wiStatus right) rows)
 where
  issueGroup [] = ""
  issueGroup members@(first : _) =
    let status = wiStatus first
        headingHtml = if showHeading
          then "<h2><i class='status-dot status-" <> statusClass status <> "'></i>" <>
               escape (statusLabel status) <> "<b>" <> tshow (length members) <> "</b></h2>"
          else ""
    in "<section class='status-group' id='status-" <> statusClass status <> "' data-live-key='group:" <>
       statusClass status <> "'>" <> headingHtml <> "<div class='issue-list'>" <>
       foldMap (issueCard workspace byIssue) members <> "</div></section>"

issueFlatList :: Workspace -> Map.Map Text [Text] -> [WebIssueRow] -> Text
issueFlatList workspace byIssue rows =
  "<section class='status-group' id='status-impact' data-live-key='group:impact'><div class='issue-list'>" <>
  foldMap (issueCard workspace byIssue) rows <> "</div></section>"

issueCard :: Workspace -> Map.Map Text [Text] -> WebIssueRow -> Text
issueCard workspace byIssue WebIssueRow {wiId = identifier, wiTitle = title, wiBody = body, wiStatus = status, wiUpdatedAt = updated} =
  let sortedTags = sort (Map.findWithDefault [] identifier byIssue)
      allLeases = workspaceClaims workspace
      issueLeases = filter ((== identifier) . liveLeaseIssue) allLeases
      claimChips = foldMap (\lease ->
        let state = claimState allLeases lease
            contested = state /= ClaimActive
            cls = if contested then "card-chip chip-contested" else "card-chip chip-claim"
        in "<span class='" <> cls <> "'><span class='claim-dot'></span>" <> escape (liveLeaseAgentId lease) <>
           (if contested then " · " <> escape (claimStateText state) else "") <> "</span>") issueLeases
      unclaimedInProgressChip = if status == "in_progress" && null issueLeases
        then "<span class='card-chip chip-warn' title='In progress without an active agent claim'>Unclaimed</span>"
        else ""
      blockerCount = Map.findWithDefault 0 identifier (workspaceBlockerCounts workspace)
      blockerChip = if blockerCount > 0 && status `notElem` ["done", "cancelled"]
        then "<span class='card-chip chip-blocked'>Blocked by " <> tshow blockerCount <> "</span>"
        else ""
      unblocksCount = Map.findWithDefault 0 identifier (workspaceUnblocks workspace)
      impactChip = if unblocksCount > 0
        then "<span class='card-chip chip-impact' title='Unblocks " <> tshow unblocksCount <>
             " downstream issue(s) including transitive dependents'>Unblocks " <> tshow unblocksCount <> "</span>"
        else ""
      commentCount = Map.findWithDefault 0 identifier (workspaceCommentCounts workspace)
      commentChip = if commentCount > 0
        then "<span class='card-chip chip-comments'>" <> tshow commentCount <>
             (if commentCount == 1 then " comment" else " comments") <> "</span>"
        else ""
      signals = claimChips <> unclaimedInProgressChip <> blockerChip <> impactChip <> commentChip
      tagHtml = foldMap tagPill sortedTags
      footerHtml = if Text.null signals && Text.null tagHtml then "" else
        "<div class='tag-row'>" <> signals <> tagHtml <> "</div>"
  in "<article class='issue-card' data-live-key='issue:" <> escape identifier <> "'>" <>
     "<div class='issue-card-top'><div class='issue-card-top-left'>" <> statusBadge status <>
     "<span class='id-with-copy'><code>" <> escape (Text.take 8 identifier) <> "</code>" <>
     copyButton identifier "Copy issue ID" <> "</span></div>" <>
     timeElement displayDate updated <> "</div>" <>
     "<h3><a href='/issue/" <> escape identifier <> "'>" <> escape title <> "</a></h3>" <>
     "<p>" <> escape (summarize (markdownPlainText body)) <> "</p>" <> footerHtml <> "</article>"


tagCloud :: IssueView -> IssueFilters -> [(Text, Int)] -> Text
tagCloud _ _ [] = "<p class='empty compact'>No tags on open work.</p>"
tagCloud issueView filters rows =
  "<div class='tag-cloud'>" <> foldMap tag leading <> "</div>" <>
  (if null rest then "" else
    "<details class='more-tags' data-live-key='more-tags'" <> (if selectedInRest then " open" else "") <>
    "><summary>More tags <b>" <> tshow (length rest) <> "</b></summary><div class='tag-cloud'>" <>
    foldMap tag rest <> "</div></details>")
 where
  (leading, rest) = splitAt 12 rows
  selected = filterTag filters
  selectedInRest = any (\(name, _) -> selected == Just name) rest
  tag (name, count) =
    let active = selected == Just name
        target = filters {filterTag = if active then Nothing else Just name}
    in "<a class='tag-filter" <> (if active then " selected" else "") <> "'" <>
       (if active then " aria-current='true'" else "") <> " href='" <> escape (issuesHref issueView target) <>
       "'><span>" <> escape name <> "</span><b>" <> tshow count <> "</b></a>"

tagPill :: Text -> Text
tagPill tag = "<a class='tag-pill' href='/?tag=" <> urlComponent tag <> "'>" <> escape tag <> "</a>"

compactClaims :: Workspace -> Text
compactClaims workspace = case workspaceClaims workspace of
  [] -> "<p class='empty compact'>Nothing claimed right now.</p>"
  leases -> "<ul class='claim-list'>" <> foldMap (claim leases) leases <> "</ul>"
 where
  claim leases lease =
    let issue = liveLeaseIssue lease
    in "<li><span class='claim-dot'></span><a href='/issue/" <> escape issue <> "'><strong>" <>
       escape (Map.findWithDefault (Text.take 8 issue) issue (workspaceIssueTitles workspace)) <>
       "</strong><small>" <> escape (liveLeaseAgentId lease) <> " · until " <>
       escape (formatUtc "%H:%M UTC" (liveLeaseExpiresAt lease)) <> claimStateLabel leases lease <>
       "</small></a></li>"

claimSummary :: Text -> Text -> [LiveLease] -> Maybe FormFailure -> Text
claimSummary _ _ [] _ = ""
claimSummary csrf localFingerprint claims failure =
  "<ul class='record-claims'>" <> foldMap claim claims <> "</ul>" <>
  maybe "" failureNotice (mfilter ((== "release_claim") . failureAction) failure)
 where
  claim lease =
    let agent = liveLeaseAgentId lease
        control = if liveLeaseFingerprint lease == localFingerprint
          then "<details class='claim-release-disclosure' data-live-key='release-claim:" <> escape agent <>
               "'><summary>Release…</summary><div class='claim-release-panel'>" <>
               "<span>Drops this lease without stopping the agent.</span>" <>
               "<form method='post' class='claim-release-form'>" <>
               hiddenField "csrf" csrf <> hiddenField "action" "release_claim" <>
               hiddenField "agent_id" agent <>
               "<button type='submit' class='claim-release-btn'>Force release</button></form></div></details>"
          else "<span class='claim-other-owner' title='Signed by another trusted identity key'>(other identity)</span>"
    in "<li><span class='claim-dot'></span><span>Claimed by <strong>" <> escape agent <>
       "</strong> until " <> escape (formatUtc timestampFormat (liveLeaseExpiresAt lease)) <>
       claimStateLabel claims lease <> "</span>" <> control <> "</li>"

renderRepositoryState :: Maybe Text -> Maybe Text -> Maybe Bool -> Text
renderRepositoryState branch commit dirty
  | null parts = ""
  | otherwise = "<span>Source " <> Text.intercalate " · " parts <> "</span>"
 where
  parts =
    maybe [] (\value -> ["branch " <> escape value]) branch <>
    maybe [] (\value -> ["commit <a class='commit-ref-link' href='/commit/" <> escape value <> "' title='Inspect commit " <> escape value <> "'><code>" <> escape (Text.take 12 value) <> "</code></a>"]) commit <>
    (case dirty of
      Just False -> ["clean worktree"]
      Just True -> ["work in progress present"]
      Nothing -> [])

-- Comments come first; rejection is a deliberate, collapsed secondary action.
issueActions :: Text -> Text -> Text -> Text -> Bool -> Maybe FormFailure -> Text
issueActions csrf commentAction rejectAction status archived failure
  | archived = "<section class='issue-actions' id='respond' data-live-key='issue-actions'><h2>Archived issue</h2>" <>
      "<p>Unarchive this issue above before adding responses.</p>" <>
      maybe "" unsentResponse (mfilter (\f -> failureAction f `elem` ["comment", "answer", "reject"]) failure) <> "</section>"
  | otherwise =
      "<section class='issue-actions' id='respond' data-live-key='issue-actions'><h2>" <>
      (if isBlocked then "Respond &amp; unblock" else "Respond") <> "</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["comment", "answer"]) failure) <>
      "<form method='post' data-live-key='comment-form'>" <> hiddenField "csrf" csrf <>
      hiddenField "action_id" (actionId commentAction) <> hiddenField "action" "comment" <>
      "<label for='comment-body'>" <> (if isBlocked then "Record your decision or comment" else "Add a comment") <> "</label>" <>
      "<textarea id='comment-body' name='body' required maxlength='65536' placeholder='" <>
      (if isBlocked then "Write your decision or guidance so blocked agents can proceed…" else "Add context, a decision, or feedback…") <> "'>" <>
      draftComment <> "</textarea>" <>
      (if isBlocked
        then "<label class='answer-toggle'><input type='checkbox' name='mark_ready' value='1' checked> Also mark issue <strong>Ready</strong> when posting</label>"
        else "") <>
      "<button type='submit'>" <> (if isBlocked then "Submit response" else "Add comment") <> "</button></form>" <>
      (if terminal then maybe "" unsentResponse (mfilter ((== "reject") . failureAction) failure) else
        "<details class='reject-disclosure' data-live-key='reject-disclosure'" <>
        (if failedAction == Just "reject" then " open" else "") <> "><summary>Reject this issue…</summary>" <>
        maybe "" failureNotice (mfilter ((== "reject") . failureAction) failure) <>
        "<form method='post' class='reject-form' data-live-key='reject-form'>" <> hiddenField "csrf" csrf <>
        hiddenField "action_id" (actionIdFor "reject" rejectAction) <> hiddenField "action" "reject" <>
        "<label for='reject-body'>Why should this issue not be pursued?</label>" <>
        "<textarea id='reject-body' name='body' required maxlength='65536' placeholder='Rejecting records this explanation and cancels the issue.'>" <>
        draft "reject" <> "</textarea><button type='submit'>Reject issue</button></form></details>") <>
      "</section>"
 where
  terminal = status `elem` ["done", "cancelled"]
  isBlocked = status == "blocked"
  failedAction = failureAction <$> failure
  actionId fresh = case failure of
    Just FormFailure {..} | failureAction `elem` ["comment", "answer"] && validActionId failureActionId -> failureActionId
    _ -> fresh
  actionIdFor action fresh = case failure of
    Just FormFailure {..} | failureAction == action && validActionId failureActionId -> failureActionId
    _ -> fresh
  draftComment = case failure of
    Just FormFailure {..} | failureAction `elem` ["comment", "answer"] -> "\n" <> escape failureBody
    _ -> ""
  draft action = case failure of
    Just FormFailure {..} | failureAction == action -> "\n" <> escape failureBody
    _ -> ""

failureNotice :: FormFailure -> Text
failureNotice failure = "<p class='form-error' role='alert'>" <> escape (failureMessage failure) <> "</p>"

-- When the matching form is no longer offered, keep the text copyable.
unsentResponse :: FormFailure -> Text
unsentResponse failure = failureNotice failure <>
  (if Text.null (failureBody failure) then "" else
    "<label class='unsent-label' for='unsent-response'>Your unsent text</label>" <>
    "<textarea id='unsent-response' class='unsent-response' readonly>\n" <> escape (failureBody failure) <>
    "</textarea>")


detailSection :: Text -> Text -> Text
detailSection title content = "<section class='detail-section'><h2>" <> escape title <> "</h2>" <> content <> "</section>"

claimStateLabel :: [LiveLease] -> LiveLease -> Text
claimStateLabel leases lease = case claimState leases lease of
  ClaimActive -> ""
  state -> " · " <> escape (claimStateText state)

commentSection :: Workspace -> [WebIssueComment] -> Text
commentSection workspace rows =
  "<section class='detail-section comments' id='comments' data-live-key='comments'><h2>Comments" <>
  (if null rows then "" else "<b>" <> tshow (length rows) <> "</b>") <> "</h2>" <>
  commentList workspace rows <> "</section>"

commentList :: Workspace -> [WebIssueComment] -> Text
commentList _ [] = "<p class='empty'>No comments yet.</p>"
commentList workspace rows = "<div class='comment-list'>" <> foldMap comment rows <> "</div>"
 where
  comment WebIssueComment {..} =
    "<article class='comment' data-live-key='comment:" <> escape wicId <> "'><header><strong>" <>
    escape (displayActor wicActor wicAgentId) <> "</strong>" <> timeElement displayTimestamp wicCreatedAt <>
    "</header><div class='markdown'>" <> renderWorkspaceMarkdownAt 2 workspace Nothing wicBody <> "</div></article>"
  displayActor actor agentId
    | actor == "user" = "User"
    | Just agent <- agentId = agent
    | otherwise = Text.take 18 actor <> "…"

-- Relations read from this issue's point of view, with the other issue's
-- title and status instead of a bare identifier, plus add/remove link controls.
relationSection :: Text -> Bool -> [WebIssueRelation] -> [WebIssueRelation] -> Maybe FormFailure -> Text
relationSection csrf archived outgoing incoming failure
  | null entries && archived = ""
  | otherwise = "<section class='detail-section relations' id='relations' data-live-key='relations'><h2>Relations" <>
      (if null entries then "" else "<b>" <> tshow (length entries) <> "</b>") <> "</h2>" <>
      maybe "" failureNotice (mfilter (\f -> failureAction f `elem` ["link_add", "link_remove"]) failure) <>
      (if null entries then "<p class='empty compact'>No linked issues yet.</p>"
        else "<dl class='relation-groups'>" <>
          foldMap relationGroup (groupBy (\(left, _, _, _, _) (right, _, _, _, _) -> fst left == fst right) entries) <>
          "</dl>") <>
      (if archived then "" else
        "<details class='link-disclosure' data-live-key='link-disclosure'" <>
        (if (failureAction <$> failure) == Just "link_add" then " open" else "") <>
        "><summary>+ Link issue…</summary>" <>
        "<form method='post' class='link-add-form' data-live-key='link-add-form'>" <>
        hiddenField "csrf" csrf <> hiddenField "action" "link_add" <>
        "<select name='kind' aria-label='Relation kind'>" <>
        "<option value='depends-on'>Blocked by (depends on)</option>" <>
        "<option value='blocks'>Blocks</option>" <>
        "<option value='related-to'>Related to</option>" <>
        "<option value='duplicate-of'>Duplicate of</option>" <>
        "<option value='references'>References</option></select>" <>
        "<input type='text' name='target' required placeholder='Target issue ID or 8-char prefix…' autocomplete='off'>" <>
        "<button type='submit' class='btn-secondary'>Add link</button></form></details>") <>
      "</section>"
 where
  entries = sortOn (\((rank, _), _, _, _, (_, title, status)) -> (rank, statusRank status, title))
    ([entry True row | row <- outgoing] <> [entry False row | row <- incoming])
  entry outgoingDirection WebIssueRelation {..} =
    (relationLabel outgoingDirection wirRelKind, outgoingDirection, wirRelKind, wirOtherId, (wirOtherId, wirOtherTitle, wirOtherStatus))
  relationGroup [] = ""
  relationGroup members@(((_, label), _, _, _, _) : _) =
    "<div><dt>" <> escape label <> "<b>" <> tshow (length members) <> "</b></dt><dd><ul>" <>
    foldMap relation members <> "</ul></dd></div>"
  relation (_, outgoingDirection, rawKind, _, (other, title, status)) =
    "<li class='relation-row'><a href='/issue/" <> escape other <> "'>" <>
    (if Text.null status then "" else statusBadge status) <>
    "<span>" <> escape (if Text.null title then "Unknown issue" else title) <> "</span><code>" <>
    escape (Text.take 8 other) <> "</code></a>" <>
    (if archived then "" else
      "<form method='post' class='relation-remove-form'>" <> hiddenField "csrf" csrf <>
      hiddenField "action" "link_remove" <> hiddenField "kind" rawKind <>
      hiddenField "target" other <> hiddenField "direction" (if outgoingDirection then "out" else "in") <>
      "<button type='submit' class='relation-remove-btn' title='Remove link' aria-label='Remove link to " <>
      escape (Text.take 8 other) <> "'>×</button></form>") <> "</li>"

relationLabel :: Bool -> Text -> (Int, Text)
relationLabel outgoingDirection kind = case (kind, outgoingDirection) of
  ("depends-on", True) -> (0, "Blocked by")
  ("blocks", False) -> (0, "Blocked by")
  ("depends-on", False) -> (1, "Blocks")
  ("blocks", True) -> (1, "Blocks")
  ("duplicate-of", True) -> (2, "Duplicate of")
  ("duplicate-of", False) -> (3, "Duplicated by")
  ("related-to", _) -> (4, "Related")
  ("references", True) -> (5, "References")
  ("references", False) -> (6, "Referenced by")
  (_, True) -> (7, kind)
  (_, False) -> (8, kind <> " (incoming)")

breadcrumb :: Text -> Text -> Text
breadcrumb href label = "<nav class='breadcrumb'><a href='" <> href <> "'>← " <> escape label <> "</a></nav>"

-- The message is trusted markup assembled by the caller from escaped parts.
emptyState :: Bool -> Text -> Text -> Text
emptyState celebrate heading message = "<section class='empty-state'>" <>
  (if celebrate then "<span aria-hidden='true'>✓</span>" else "") <>
  "<h2>" <> escape heading <> "</h2><p>" <> message <> "</p></section>"

statusBadge :: Text -> Text
statusBadge status = "<span class='status status-" <> statusClass status <> "'>" <>
  escape (statusLabel status) <> "</span>"


data DocumentLeaf = DocumentLeaf !Text !Text
data DocumentTree = DocumentTree !(Maybe DocumentLeaf) !(Map.Map Text DocumentTree)

repositoryMarkdownRows :: [Text] -> [WebDocSummary]
repositoryMarkdownRows = map $ \path ->
  WebDocSummary path path (Text.pack (takeFileName (Text.unpack path)))

documentTree :: Bool -> Text -> [WebDocSummary] -> Text
documentTree _ _ [] = "<p class='empty compact'>No documents yet.</p>"
documentTree expandDefault route rows = "<nav class='document-tree' aria-label='Document tree'>" <>
  renderTree expandDefault route (foldl insertRow emptyTree rows) <> "</nav>"
 where
  emptyTree = DocumentTree Nothing Map.empty
  insertRow tree WebDocSummary {..} =
    insertDocument (pathParts wdsPath) (DocumentLeaf wdsId wdsTitle) tree

insertDocument :: [Text] -> DocumentLeaf -> DocumentTree -> DocumentTree
insertDocument [] leaf (DocumentTree _ children) = DocumentTree (Just leaf) children
insertDocument (part : rest) leaf (DocumentTree current children) =
  let child = Map.findWithDefault (DocumentTree Nothing Map.empty) part children
  in DocumentTree current (Map.insert part (insertDocument rest leaf child) children)

treeDocCount :: DocumentTree -> Int
treeDocCount (DocumentTree leaf children) =
  (if isJust leaf then 1 else 0) + sum (map treeDocCount (Map.elems children))

renderTree :: Bool -> Text -> DocumentTree -> Text
renderTree expandDefault route = renderAt ""
 where
  renderAt prefix (DocumentTree _ children) =
    "<ul>" <> foldMap (uncurry (renderNode prefix)) (Map.toAscList children) <> "</ul>"
  renderNode prefix name node@(DocumentTree leaf nested)
    | Map.null nested = "<li class='file'>" <> maybe (escape name) (leafLink name) leaf <> "</li>"
    | otherwise = "<li class='folder' data-live-key='folder:" <> escape (route <> prefix <> name) <> "'><details" <>
        (if expandDefault then " open" else "") <> "><summary><span>" <> escape name <> "</span> <b>" <>
        tshow (treeDocCount node) <> "</b></summary>" <>
        maybe "" (\value -> "<div class='folder-index'>" <> leafLink name value <> "</div>") leaf <>
        renderAt (prefix <> name <> "/") (DocumentTree Nothing nested) <> "</details></li>"
  leafLink name (DocumentLeaf identifier title) = "<a href='" <> route <> urlComponent identifier <> "'>" <>
    (if Text.null title || title == name then "<span>" <> escape name <> "</span>"
      else "<span>" <> escape title <> "</span><code>" <> escape name <> "</code>") <> "</a>"


renderWorkspaceMarkdownAt :: Int -> Workspace -> Maybe Text -> Text -> Text
renderWorkspaceMarkdownAt headingOffset workspace basePath =
  renderMarkdownWithOffset headingOffset (workspaceMarkdownLink workspace basePath)

workspaceMarkdownLink :: Workspace -> Maybe Text -> MarkdownLinkResolver
workspaceMarkdownLink workspace basePath = MarkdownLinkResolver
  { mdLink = resolve
  , mdMissingFileLink = resolveMissing
  , mdImageSrc = resolveImage
  , mdRefPrefixes = workspaceRefPrefixes workspace
  , mdDocPaths = workspaceDocPaths workspace
  , mdRepoMarkdown = allRepoMarkdown
  , mdCommits = workspaceCommits workspace
  , mdAutolinks = True
  }
 where
  resolveImage target =
    let (rawPath, _) = splitLinkFragment target
    in if Text.null rawPath || isExternalLink rawPath || "gremlin:/" `Text.isPrefixOf` rawPath
         then Nothing
         else case resolveMarkdownPath basePath rawPath of
           Just resolved | validRepositoryImagePath resolved ->
             Just ("/api/file/asset?path=" <> urlComponent resolved)
           _ -> Nothing
  allRepoMarkdown = Set.union (Set.fromList (workspaceRepositoryMarkdown workspace))
    (workspaceLocalMarkdown workspace)
  documents = [(wdsId, wdsPath) | WebDocSummary {..} <- workspaceDocuments workspace]
  resolve target =
    let (rawPath, fragment) = splitLinkFragment target
        directDocument = listToMaybe [identifier | (identifier, path) <- documents,
          rawPath == identifier || rawPath == path]
        hashTarget =
          let candidate = fromMaybe rawPath (Text.stripPrefix "gremlin:" rawPath)
          in if Text.all isLowerHexChar candidate && not (Text.null candidate)
               then case lookupRefTarget (workspaceRefPrefixes workspace) candidate of
                 Just (IssueRef fullId _) -> Just ("/issue/" <> urlComponent fullId)
                 Just (DocRef fullId _ _) -> Just ("/doc/" <> urlComponent fullId)
                 Nothing -> case Map.lookup candidate (workspaceCommits workspace) of
                   Just CommitSummary {..} -> Just ("/commit/" <> urlComponent commitFullSha)
                   Nothing -> Nothing
               else Nothing
        resolvedPath = resolveMarkdownPath basePath rawPath
        resolvedDocument = resolvedPath >>= \path ->
          listToMaybe [identifier | (identifier, documentPath) <- documents, path == documentPath]
        gremlinDocFallback =
          if "gremlin:/" `Text.isPrefixOf` rawPath then Nothing
          else resolvedPath >>= \path ->
            fst <$> Map.lookup ("gremlin:/" <> path) (workspaceDocPaths workspace)
        repositoryPath = resolvedPath >>= \path ->
          if Set.member path allRepoMarkdown then Just path else Nothing
        suffix = fragmentHref fragment
    in if Text.null rawPath && not (Text.null fragment) then Just suffix
       else case directDocument `orElse` resolvedDocument `orElse` gremlinDocFallback of
        Just identifier -> Just ("/doc/" <> urlComponent identifier <> suffix)
        Nothing -> case hashTarget of
          Just route -> Just (route <> suffix)
          Nothing -> case repositoryPath of
            Just path -> Just ("/file?path=" <> urlComponent path <> suffix)
            Nothing -> Nothing
  resolveMissing target =
    let (rawPath, fragment) = splitLinkFragment target
        suffix = fragmentHref fragment
    in if Text.null rawPath || "gremlin:/" `Text.isPrefixOf` rawPath || isJust (resolve target)
         then Nothing
         else case resolveMarkdownPath basePath rawPath of
           Just path | isRepoMarkdownPath path ->
             Just ("/file?path=" <> urlComponent path <> suffix, path)
           _ -> Nothing

withResolvedCommits :: Repository -> Workspace -> [Text] -> IO Workspace
withResolvedCommits repo workspace texts = do
  let hexCandidates = take 200 $ nub $
        [ tok
        | text <- texts
        , tok <- extractHexCandidates text
        , isNothing (lookupRefTarget (workspaceRefPrefixes workspace) tok)
        ]
      knownRepoMd = Set.fromList (workspaceRepositoryMarkdown workspace)
      mdCandidates = take 100 $ nub $
        [ path
        | text <- texts
        , path <- extractMarkdownCandidates text
        , not (Set.member path knownRepoMd)
        ]
  commits <- resolveCommitSummaries repo hexCandidates
  localMd <- filterM (safeRepositoryMarkdownPath repo) mdCandidates
  pure workspace
    { workspaceCommits = commits
    , workspaceLocalMarkdown = Set.fromList localMd
    }


styles :: Text
styles = Text.decodeUtf8 appStylesheet

