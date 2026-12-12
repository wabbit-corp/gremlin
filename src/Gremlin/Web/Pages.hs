module Gremlin.Web.Pages
  ( IssueView (..)
  , IssueSortMode (..)
  , IssueFilters (..)
  , NavPillar (..)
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
  , secretsPage
  , commitsPage
  , conversationsPage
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
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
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
  , ConversationListFilter (..)
  , ConversationMention (..)
  , ConversationSummary (..)
  , ConversationTurn (..)
  , conversationConfigPath
  , emptyConversationIndexStats
  , isRepoConversationsEnabled
  , loadConversationConfig
  , loadConversationDetailAndStatsWithConfig
  , loadConversationStats
  , loadConversationStatsWithConfig
  , loadRepoConversationsPageWithConfig
  , loadTopLevelConversationCountWithConfig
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
  , WebSecretSummary (..)
  , WebWorkspaceBase (..)
  , loadWebAllIssueTags
  , loadWebDecisionIssueBodies
  , loadWebDocById
  , loadWebFilteredIssues
  , loadWebFilteredStatusCounts
  , loadWebIssueBundle
  , loadWebIssueCounts
  , loadWebIssueStatusFlags
  , loadWebMentionedCommitShas
  , loadWebSecrets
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
import Gremlin.Web.Html
  ( Html
  , action_
  , aria_
  , attr
  , boolAttr
  , class_
  , data_
  , doctype
  , el
  , for_
  , href_
  , id_
  , intercalateHtml
  , maybeHtml
  , method_
  , name_
  , placeholder_
  , rawHtml
  , rel_
  , renderHtml
  , role_
  , src_
  , target_
  , text
  , title_
  , ttext
  , type_
  , value_
  , voidEl
  , whenAttr
  , whenHtml
  )
import Gremlin.Web.Markdown
  ( CommitSummary (..)
  , MarkdownLinkResolver (..)
  , RefTarget (..)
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
  , renderMarkdownHtmlWithOffset
  , renderPlainWithAutolinks
  , resolveCommitSummaries
  , resolveMarkdownPath
  , splitLinkFragment
  , stripDuplicateLeadingHeading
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

data NavPillar
  = PillarIssues
  | PillarDocuments
  | PillarSecrets
  | PillarCommits
  | PillarConversations
  | PillarSettings
  deriving stock (Eq, Show)

data NavLocation
  = NavIssues !IssueView
  | NavIssueDetail !Text
  | NavNewIssue
  | NavDecisions
  | NavHealth
  | NavDocuments !(Maybe Text)
  | NavDocDetail !Text
  | NavFileDetail !Text
  | NavNewDoc
  | NavSecrets ![WebSecretSummary]
  | NavCommits !(Maybe Text) !Bool ![(Text, Text)]
  | NavCommitDetail !Text ![(Text, Text)]
  | NavConversations !(Maybe Text) !(Maybe Text) !ConversationIndexStats
  | NavConversationDetail !Text !ConversationIndexStats
  | NavSettings !Text !Int !Int
  | NavRecord
  deriving stock (Eq)

navPillar :: NavLocation -> NavPillar
navPillar = \case
  NavIssues _ -> PillarIssues
  NavIssueDetail _ -> PillarIssues
  NavNewIssue -> PillarIssues
  NavDecisions -> PillarIssues
  NavHealth -> PillarIssues
  NavDocuments _ -> PillarDocuments
  NavDocDetail _ -> PillarDocuments
  NavFileDetail _ -> PillarDocuments
  NavNewDoc -> PillarDocuments
  NavSecrets _ -> PillarSecrets
  NavCommits _ _ _ -> PillarCommits
  NavCommitDetail _ _ -> PillarCommits
  NavConversations _ _ _ -> PillarConversations
  NavConversationDetail _ _ -> PillarConversations
  NavSettings _ _ _ -> PillarSettings
  NavRecord -> PillarIssues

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

editorBootstrapScript :: Value -> Html
editorBootstrapScript cfg =
  el "script" [type_ "application/json", class_ "editor-bootstrap"] (rawHtml (safeJsonForScriptTag cfg))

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
  pure $ html status200 $
    doctype <>
    el "html" [attr "lang" "en"]
      ( el "head" []
          ( voidEl "meta" [attr "charset" "utf-8"] <>
            voidEl "meta" [name_ "viewport", attr "content" "width=device-width,initial-scale=1"] <>
            el "title" [] (text "Gremlin") <>
            el "script" [src_ "/theme.js"] mempty <>
            el "style" [] (rawHtml styles) <>
            el "script" [src_ "/live.js", data_ "revision" revision, data_ "repository" "", boolAttr "defer" True] mempty
          ) <>
        el "body" []
          ( el "main" [class_ "empty-daemon"]
              ( voidEl "img" [src_ "/assets/gremlin-icon.png", attr "alt" ""] <>
                (if null repos
                  then el "h1" [] (text "No repositories watched") <>
                       el "p" [] (text "Run " <> el "code" [] (text "gremlin serve") <> text " in a repository to add it.")
                  else el "h1" [] (text "Repository no longer watched") <>
                       el "p" [] (text "Choose another repository:") <>
                       el "nav" [] (foldMap (\watched ->
                         el "p" [] $
                           el "a" [href_ ("/select?repo=" <> urlComponent (watchedViewId watched))]
                             (text (Text.pack (repositoryRoot (watchedViewRepository watched))))) repos)) <>
                el "p" [] (text "The daemon will stop after 15 minutes without an attached browser.")
              )
          )
      )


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
  workspace <- loadWorkspace repo repositoryId database leases refs markdown filters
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
        el "div" [class_ "workspace-heading workspace-heading-row"]
          ( el "div" []
              ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
                el "h1" [] (text title)
              ) <>
            el "a" [class_ "btn-primary new-issue-btn", href_ "/new"] (text "+ New issue")
          ) <>
        el "div" [class_ "filter-toolbar"]
          ( listFilter repositoryId "/" hidden (filterQuery filters) "Filter by text, ID, tag, or tags:(a AND b)" <>
            sortToggle issueView filters
          ) <>
        quickFilterBar issueView filters <>
        maybeHtml filterNotice (\err ->
          el "p" [class_ "form-error filter-error", role_ "alert"] (text ("Invalid tag expression: " <> err))) <>
        resultSummary issueView filters finalTotal (length issues) finalPage <>
        (case issueView of
          StateIssues _ _ -> mempty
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

quickFilterBar :: IssueView -> IssueFilters -> Html
quickFilterBar view filters =
  el "div" [class_ "quick-filters", aria_ "label" "Quick filters"] $
    chip "claimed" "Claimed" <> chip "unclaimed" "Unclaimed" <> chip "blocking" "Blocking others"
 where
  chip key label =
    let active = filterQuick filters == Just key
        href = issuesHref view (filters {filterQuick = if active then Nothing else Just key})
    in el "a"
         ( [class_ ("quick-chip" <> if active then " selected" else "")] <>
           whenAttr active (aria_ "current" "true") <>
           [href_ href]
         )
         (text label)

parseQueryTagExpression :: Maybe Text -> Maybe (Either Text TagExpression)
parseQueryTagExpression Nothing = Nothing
parseQueryTagExpression (Just raw) =
  let stripped = Text.strip raw
  in if "tags:" `Text.isPrefixOf` Text.toLower stripped
       then Just (either (Left . renderTagParseError) Right (parseTagExpression (Text.strip (Text.drop 5 stripped))))
       else Nothing

sortToggle :: IssueView -> IssueFilters -> Html
sortToggle view filters =
  el "nav" [class_ "sort-toggle", aria_ "label" "Sort issues"] $
    sortLink SortByUpdated "Updated" <> sortLink SortByImpact "Impact"
 where
  sortLink mode label =
    let active = filterSort filters == mode
        href = issuesHref view (filters {filterSort = mode})
    in el "a" ([href_ href] <> whenAttr active (aria_ "current" "true")) (text label)

issueLimit :: Int
issueLimit = 300

workflowStates :: [Text]
workflowStates = ["backlog", "ready", "in_progress", "blocked", "done", "cancelled"]

readPositivePage :: Text -> Maybe Int
readPositivePage value = case reads (Text.unpack value) of
  [(number, "")] | number > (0 :: Integer) && number <= 1000000000 -> Just (fromInteger number)
  _ -> Nothing

issuePagination :: IssueView -> IssueFilters -> Int -> Int -> Html
issuePagination view filters total current
  | total <= issueLimit = mempty
  | otherwise =
      el "nav" [class_ "pagination result-summary", aria_ "label" "Issue pages"] $
        whenHtml (current > 1) (link (current - 1) "← Previous") <>
        text " " <> el "span" [] (text ("Page " <> tshow current <> " of " <> tshow pages)) <> text " " <>
        whenHtml (current < pages) (link (current + 1) "Next →")
 where
  pages = (total + issueLimit - 1) `div` issueLimit
  base = issuesHref view filters
  link number label =
    el "a" [href_ (base <> (if "?" `Text.isInfixOf` base then "&" else "?") <> "page=" <> tshow number)] (text label)

topPaginationInline :: IssueView -> IssueFilters -> Int -> Int -> Html
topPaginationInline view filters total current
  | total <= issueLimit = mempty
  | otherwise =
      text " " <>
      el "span" [class_ "top-pagination"]
        ( (if current > 1 then link (current - 1) "← Prev" else el "span" [class_ "page-disabled"] (text "← Prev")) <>
          text " " <> el "span" [] (text (tshow current <> "/" <> tshow pages)) <> text " " <>
          (if current < pages then link (current + 1) "Next →" else el "span" [class_ "page-disabled"] (text "Next →"))
        )
 where
  pages = (total + issueLimit - 1) `div` issueLimit
  base = issuesHref view filters
  link number label =
    el "a" [href_ (base <> (if "?" `Text.isInfixOf` base then "&" else "?") <> "page=" <> tshow number)] (text label)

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
listFilter :: Text -> Text -> [(Text, Text)] -> Maybe Text -> Text -> Html
listFilter repositoryId action hidden current label =
  el "form" [class_ "list-filter", role_ "search", method_ "get", action_ action] $
    foldMap (uncurry hiddenField) (("repo", repositoryId) : hidden) <>
    el "label" [class_ "visually-hidden", for_ "list-filter-q"] (text label) <>
    voidEl "input"
      [ id_ "list-filter-q"
      , type_ "search"
      , name_ "q"
      , value_ (fromMaybe "" current)
      , placeholder_ (label <> "…")
      , attr "autocomplete" "off"
      , attr "spellcheck" "false"
      ] <>
    el "button" [type_ "submit"] (text "Filter")

hiddenField :: Text -> Text -> Html
hiddenField name value = voidEl "input" [type_ "hidden", name_ name, value_ value]

resultSummary :: IssueView -> IssueFilters -> Int -> Int -> Int -> Html
resultSummary issueView filters total shown pageNumber
  | not (filtered filters) && shown >= total = mempty
  | otherwise =
      el "div" [class_ "result-summary-row"]
        ( el "p" [class_ "result-summary"]
            ( text count <>
              whenHtml (filtered filters)
                (text " · " <> el "a" [href_ (issuesHref issueView noFilters)] (text "Clear filters"))
            ) <>
          topPaginationInline issueView filters total pageNumber
        )
 where
  count
    | shown < total = "Showing " <> tshow ((pageNumber - 1) * issueLimit + 1) <> "–" <>
        tshow ((pageNumber - 1) * issueLimit + shown) <> " of " <> tshow total <> " issues"
    | total == 1 = "1 matching issue"
    | otherwise = tshow total <> " matching issues"

statusSummary :: IssueView -> IssueFilters -> [(Text, Int)] -> Html
statusSummary view filters counts
  | null present = mempty
  | otherwise = el "nav" [class_ "status-summary", aria_ "label" "Issues by status"] (foldMap item present)
 where
  present = sortOn (statusRank . fst) (filter ((> 0) . snd) counts)
  archived = case view of ArchivedIssues -> True; StateIssues _ value -> value; _ -> False
  item (status, count) =
    el "a" [href_ (issuesHref (StateIssues status archived) filters)] $
      el "strong" [] (ttext count) <>
      el "span" [] (el "i" [class_ ("status-dot status-" <> statusClass status)] mempty <> text (statusLabel status))

issueEmptyState :: IssueView -> IssueFilters -> Html
issueEmptyState issueView filters
  | filtered filters = emptyState False "No matching issues"
      ( text ("Nothing in " <> Text.toLower (viewName issueView) <> " matches these filters. ") <>
        el "a" [href_ (issuesHref issueView noFilters)] (text "Clear filters")
      )
  | otherwise = case issueView of
      OpenIssues -> emptyState True "Clear for now" (text "No open work.")
      CurrentIssues -> emptyState False "No issues yet"
        (text "Create one with " <> el "code" [] (text "gremlin issue add") <> text ".")
      ArchivedIssues -> emptyState False "Nothing archived"
        (text "Issues archived with " <> el "code" [] (text "gremlin issue archive") <> text " appear here.")
      StateIssues state _ -> emptyState False ("No " <> Text.toLower (statusLabel state) <> " issues")
        (text "Choose Open work or All issues to see other states.")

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
  workspace0 <- loadWorkspace repo repositoryId database leases refs markdown noFilters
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
      render status title = html status . page revision repositoryId title repos repo workspace (NavIssueDetail identifier)
  pure $ case wibDetail <$> maybeBundle of
    Just (WebIssueRemoved WebIssueRemovedRecord {..}) ->
        render pageStatus "Removed issue" $
          breadcrumb "/" "Open work" <>
          el "header" [class_ "record-header"]
            ( el "div" [class_ "record-title"]
                ( el "p" [class_ "eyebrow"] (text "Issue tombstone") <>
                  el "h1" [] (text "Removed issue")
                ) <>
              el "div" [class_ "record-status"]
                (el "span" [class_ "status status-cancelled"] (text "Removed")) <>
              el "p" [class_ "record-meta"]
                ( el "code" [] (text wirId) <>
                  el "span" []
                    ( text "Removed " <> timeElement displayTimestamp wirRemovedAt <>
                      text (" by " <> wirActor) <>
                      maybeHtml wirAgentId (\value -> text (" (" <> value <> ")"))
                    )
                )
            ) <>
          el "article" [class_ "markdown paper"] (el "p" [] (text wirReason)) <>
          maybeHtml formFailure unsentResponse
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
              then mempty
              else maybeHtml (explainWhy (workspaceConfig workspace) (workspaceHealthGraph workspace) issueId) (whyPanel workspace)
            waitingBadge = whenHtml (status == "ready" && blockerCount > 0 && not archived) $
              el "span"
                [ class_ "status status-waiting"
                , title_ ("Status is ready, but " <> tshow blockerCount <> " prerequisite(s) are not done yet")
                ]
                (text ("Waiting on " <> tshow blockerCount))
            unblocksCount = Map.findWithDefault 0 issueId (workspaceUnblocks workspace)
            unblocksBadge = whenHtml (unblocksCount > 0) $
              el "span"
                [ class_ "status status-impact"
                , title_ ("Unblocks " <> tshow unblocksCount <> " downstream issue(s) including transitive dependents")
                ]
                (text ("Unblocks " <> tshow unblocksCount))
            showJumpBar = length comments >= 3 || Text.length body > 1500
            jumpBar = whenHtml showJumpBar $
              el "nav" [class_ "jump-bar", aria_ "label" "Issue sections"]
                ( el "a" [href_ "#triage"] (text "Triage") <>
                  whenHtml (not (null outgoing && null incoming))
                    (el "a" [href_ "#relations"] (text ("Relations (" <> tshow (length outgoing + length incoming) <> ")"))) <>
                  whenHtml (totalBacklinks > 0)
                    (el "a" [href_ "#backlinks"] (text ("Mentioned in (" <> tshow totalBacklinks <> ")"))) <>
                  el "a" [href_ "#comments"] (text ("Comments (" <> tshow (length comments) <> ")")) <>
                  whenHtml (not archived) (el "a" [href_ "#respond"] (text "Respond"))
                )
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
              then el "article" [class_ "markdown paper"] (renderWorkspaceMarkdownAt 1 workspace Nothing body)
              else el "div" [class_ "paper ged-host", data_ "gremlin-editor" "true", data_ "live-key" ("gremlin-editor-issue-" <> issueId)]
                     ( editorBootstrapScript issueEditorCfg <>
                       el "article" [class_ "markdown", data_ "gremlin-ssr" "true"]
                         (renderWorkspaceMarkdownAt 1 workspace Nothing body)
                     )
        in render pageStatus title $
          el "div" [class_ "doc-layout"]
            ( el "div" [class_ "doc-main"]
                ( breadcrumb "/" "Open work" <>
                  el "header" [class_ "record-header"]
                    ( el "div" [class_ "record-title"]
                        ( el "p" [class_ "eyebrow"] (text "Issue") <>
                          el "h1" [] (text title)
                        ) <>
                      el "div" [class_ "record-status"]
                        ( statusBadge status <> waitingBadge <> unblocksBadge <>
                          whenHtml archived (el "span" [class_ "status status-archived"] (text "Archived"))
                        ) <>
                      editableTagRow csrfToken archived (workspaceAllTags workspace) tags <>
                      el "p" [class_ "record-meta"]
                        ( el "span" [class_ "id-with-copy"]
                            (el "code" [] (text issueId) <> copyButton issueId "Copy full issue ID") <>
                          el "span" [] (text "Created " <> timeElement displayTimestamp created) <>
                          el "span" [] (text "Updated " <> timeElement displayTimestamp updated) <>
                          renderRepositoryState branch commit dirty
                        ) <>
                      claimSummary csrfToken localFingerprint claims formFailure <>
                      jumpBar
                    ) <>
                  whyHtml <>
                  bodyPaper <>
                  triageSection csrfToken title body status archived (not (null claims)) failingAnchorCount formFailure <>
                  relationSection csrfToken archived outgoing incoming formFailure <>
                  backlinksSectionHtml "issue" issueId backlinks fileMentions convMentions <>
                  whenHtml (not (null anchors)) (detailSection "Source anchors" (anchorStatusList anchorStatuses)) <>
                  commentSection workspace comments <>
                  issueActions csrfToken commentAction rejectAction status archived formFailure
                ) <>
              el "aside" [class_ "outline-rail", data_ "gremlin-outline" "true", aria_ "label" "On this page", boolAttr "hidden" True] mempty
            )
    _ -> render status404 "Issue not found" $
      breadcrumb "/" "Open work" <>
      emptyState False "Issue not found"
        (text "No issue with ID " <> el "code" [] (text identifier) <> text " exists in this repository.") <>
      maybeHtml formFailure unsentResponse

copyButton :: Text -> Text -> Html
copyButton value label =
  el "button" [type_ "button", class_ "copy-btn", data_ "copy" value, title_ label, aria_ "label" label] (text "⧉")

tagDatalist :: [Text] -> Html
tagDatalist tags =
  el "datalist" [id_ "repo-tags-list"] $
    foldMap (\t -> el "option" [value_ t] mempty) tags

newIssuePage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Maybe (Status, FormFailure) -> IO Response
newIssuePage repos csrfToken repo database leases refs markdown revisionRef repositoryId failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  let pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialTitle = fromMaybe "" (formFailure >>= failureTitle)
      initialBody = maybe "" failureBody formFailure
      initialStatus = fromMaybe "ready" (formFailure >>= failureStatus)
      initialTags = fromMaybe "" (formFailure >>= failureTags)
      initialDependsOn = fromMaybe "" (formFailure >>= failureDependsOn)
      statusOption value label =
        el "option" [value_ value, boolAttr "selected" (initialStatus == value)] (text label)
      content =
        breadcrumb "/" "Open work" <>
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text "New issue")
          ) <>
        el "section" [class_ "paper create-issue-panel"]
          ( maybeHtml formFailure failureNotice <>
            el "form" [method_ "post", action_ "/issues", class_ "create-issue-form", data_ "live-key" "create-issue-form"]
              ( hiddenField "csrf" csrfToken <>
                el "div" [class_ "form-field"]
                  ( el "label" [for_ "new-issue-title"] (text "Title") <>
                    voidEl "input"
                      [ id_ "new-issue-title"
                      , type_ "text"
                      , name_ "title"
                      , boolAttr "required" True
                      , attr "maxlength" "300"
                      , value_ initialTitle
                      , placeholder_ "Short, specific summary of the issue or decision…"
                      ]
                  ) <>
                el "div" [class_ "form-row"]
                  ( el "div" [class_ "form-field"]
                      ( el "label" [for_ "new-issue-status"] (text "Initial status") <>
                        el "select" [id_ "new-issue-status", name_ "status"]
                          ( statusOption "ready" "Ready" <> statusOption "backlog" "Backlog" <>
                            statusOption "blocked" "Blocked" <> statusOption "in_progress" "In progress"
                          )
                      ) <>
                    el "div" [class_ "form-field"]
                      ( el "label" [for_ "new-issue-tags"] (text "Tags") <>
                        voidEl "input"
                          [ id_ "new-issue-tags"
                          , type_ "text"
                          , name_ "tags"
                          , attr "list" "repo-tags-list"
                          , value_ initialTags
                          , placeholder_ "e.g. bug, ui, decision"
                          ]
                      ) <>
                    el "div" [class_ "form-field"]
                      ( el "label" [for_ "new-issue-dep"] (text "Depends on (optional)") <>
                        voidEl "input"
                          [ id_ "new-issue-dep"
                          , type_ "text"
                          , name_ "depends_on"
                          , value_ initialDependsOn
                          , placeholder_ "Issue ID or 8-char prefix…"
                          ]
                      )
                  ) <>
                tagDatalist (workspaceAllTags workspace) <>
                el "div" [class_ "form-field"]
                  ( el "label" [for_ "new-issue-body"] (text "Description (Markdown)") <>
                    el "div" [class_ "ged-host", data_ "gremlin-editor" "true", data_ "live-key" "gremlin-editor-new-issue"]
                      ( editorBootstrapScript (object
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
                        el "textarea"
                          [ id_ "new-issue-body"
                          , name_ "body"
                          , attr "maxlength" "65536"
                          , placeholder_ "Context, acceptance criteria, or links to files…"
                          ]
                          (text ("\n" <> initialBody))
                      )
                  ) <>
                el "div" [class_ "form-actions"]
                  ( el "button" [type_ "submit", class_ "btn-primary"] (text "Create issue") <>
                    el "a" [class_ "btn-secondary", href_ "/"] (text "Cancel")
                  )
              )
          )
  pure (html pageStatus (page revision repositoryId "New issue" repos repo workspace NavNewIssue content))

newDocumentPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions ->
  Text -> Maybe (Status, DocFormFailure) -> IO Response
newDocumentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  let pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialPath = maybe "" docFailurePath formFailure
      initialTitle = maybe "" docFailureTitle formFailure
      initialTags = maybe "" docFailureTags formFailure
      initialContent = maybe "" docFailureContent formFailure
      errBanner = maybeHtml formFailure (\f -> el "p" [class_ "form-error", role_ "alert"] (text (docFailureMessage f)))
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
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text "New document")
          ) <>
        el "section" [class_ "paper create-issue-panel"]
          ( errBanner <>
            el "form" [method_ "post", action_ "/docs", class_ "create-issue-form", data_ "live-key" "create-doc-form"]
              ( hiddenField "csrf" csrfToken <>
                el "div" [class_ "form-field"]
                  ( el "label" [for_ "new-doc-path"] (text "Virtual path") <>
                    voidEl "input"
                      [ id_ "new-doc-path"
                      , type_ "text"
                      , name_ "path"
                      , boolAttr "required" True
                      , attr "maxlength" "300"
                      , value_ initialPath
                      , placeholder_ "gremlin:/notes/architecture.md"
                      ]
                  ) <>
                el "div" [class_ "form-row"]
                  ( el "div" [class_ "form-field"]
                      ( el "label" [for_ "new-doc-title"] (text "Title (optional)") <>
                        voidEl "input"
                          [ id_ "new-doc-title"
                          , type_ "text"
                          , name_ "title"
                          , attr "maxlength" "300"
                          , value_ initialTitle
                          , placeholder_ "Defaults to filename"
                          ]
                      ) <>
                    el "div" [class_ "form-field"]
                      ( el "label" [for_ "new-doc-tags"] (text "Tags (optional)") <>
                        voidEl "input"
                          [ id_ "new-doc-tags"
                          , type_ "text"
                          , name_ "tags"
                          , attr "list" "repo-tags-list"
                          , value_ initialTags
                          , placeholder_ "e.g. design, architecture"
                          ]
                      )
                  ) <>
                tagDatalist (workspaceAllTags workspace) <>
                el "div" [class_ "form-field"]
                  ( el "label" [for_ "new-doc-content"] (text "Content (Markdown)") <>
                    el "div" [class_ "ged-host", data_ "gremlin-editor" "true", data_ "live-key" "gremlin-editor-new-doc"]
                      ( editorBootstrapScript docEditorCfg <>
                        el "textarea"
                          [ id_ "new-doc-content"
                          , name_ "content"
                          , placeholder_ "Write project memory Markdown…"
                          ]
                          (text ("\n" <> initialContent))
                      )
                  ) <>
                el "div" [class_ "form-actions"]
                  ( el "button" [type_ "submit", class_ "btn-primary"] (text "Create document") <>
                    el "a" [class_ "btn-secondary", href_ "/docs"] (text "Cancel")
                  )
              )
          )
  pure (html pageStatus (page revision repositoryId "New document" repos repo workspace NavNewDoc content))

decisionsPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
decisionsPage repos csrfToken repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace repo repositoryId database leases refs markdown noFilters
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
  let summaryLine = whenHtml (not (null waiting)) $
        el "p" [class_ "result-summary"] $
          text (tshow (length waiting) <>
            (if length waiting == 1 then " decision" else " decisions") <>
            " waiting on your input · blocking " <> tshow totalBlocked <>
            (if totalBlocked == 1 then " downstream task" else " downstream tasks"))
      content =
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text "Decisions waiting on you")
          ) <>
        summaryLine <>
        (if null waiting
          then emptyState True "No pending decisions"
            (text "No agents or tasks are currently blocked on a human decision.")
          else el "div" [class_ "decision-list"] (mconcat cards))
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
          in el "li" [] $
               el "a" [href_ ("/issue/" <> wid)] $
                 statusBadge wStatus <> el "span" [] (text wTitle) <> el "code" [] (text (Text.take 8 wid))) waitingIssues
    pure $
      el "article" [class_ "decision-card", data_ "live-key" ("decision:" <> waitingDecisionId)]
        ( el "header" [class_ "decision-top"]
            ( el "div" [class_ "decision-badges"]
                ( statusBadge st <>
                  el "span" [class_ "status status-impact", title_ ("Unblocks " <> tshow unblocks <> " downstream issue(s)")]
                    (text ("Unblocks " <> tshow unblocks)) <>
                  el "span" [class_ "id-with-copy"]
                    (el "code" [] (text (Text.take 8 waitingDecisionId)) <> copyButton waitingDecisionId "Copy issue ID")
                ) <>
              whenHtml (not (Text.null upd)) (timeElement displayDate upd)
            ) <>
          el "h2" [class_ "decision-title"]
            (el "a" [href_ ("/issue/" <> waitingDecisionId)] (text waitingDecisionTitle)) <>
          whenHtml (not (Text.null excerpt)) (el "p" [class_ "decision-excerpt"] (text excerpt)) <>
          el "details" [class_ "decision-expand", data_ "live-key" ("decision-expand:" <> waitingDecisionId), boolAttr "open" autoExpand]
            ( el "summary" []
                ( text ("Details & answer" <>
                    if null waitingIssues then "" else " · " <> tshow (length waitingIssues) <>
                      (if length waitingIssues == 1 then " waiting task" else " waiting tasks"))
                ) <>
              whenHtml (not (Text.null (Text.strip body)))
                (el "div" [class_ "decision-body markdown"] (renderWorkspaceMarkdownAt 2 workspace Nothing body)) <>
              whenHtml (not (null waitingIssues))
                ( el "div" [class_ "decision-waiting"]
                    ( el "h3" [] (text "Waiting on this decision " <> el "b" [] (ttext (length waitingIssues))) <>
                      el "ul" [] waitingLinks
                    )
                ) <>
              el "form" [method_ "post", action_ ("/issue/" <> waitingDecisionId), class_ "decision-answer-form", data_ "live-key" ("decision-form:" <> waitingDecisionId)]
                ( hiddenField "csrf" csrf <> hiddenField "action_id" actionId <>
                  hiddenField "action" "answer" <> hiddenField "return_to" "/decisions" <>
                  el "label" [for_ ("answer-" <> waitingDecisionId)] (text "Record your decision & mark ready") <>
                  el "textarea"
                    [ id_ ("answer-" <> waitingDecisionId)
                    , name_ "body"
                    , boolAttr "required" True
                    , attr "maxlength" "65536"
                    , placeholder_ "Write your decision so blocked agents can proceed…"
                    ]
                    mempty <>
                  el "div" [class_ "form-actions"]
                    ( el "button" [type_ "submit", class_ "btn-primary"] (text "Answer & mark ready") <>
                      el "a" [class_ "btn-secondary", href_ ("/issue/" <> waitingDecisionId)] (text "Open full issue")
                    )
                )
            )
        )

healthPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
healthPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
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
      codeFilterBar = whenHtml (length codeCounts > 1) $
        el "nav" [class_ "rule-filter-bar", aria_ "label" "Filter findings by rule"] $
          el "a" [class_ ("quick-chip" <> if isNothing activeCode then " selected" else ""), href_ "/health"]
            (text "All " <> el "b" [] (ttext (length allFindings))) <>
          foldMap (\(c, n) ->
            let sel = activeCode == Just c
                href = if sel then "/health" else "/health?code=" <> urlComponent c
            in el "a"
                 ( [class_ ("quick-chip" <> if sel then " selected" else "")] <>
                   whenAttr sel (aria_ "current" "true") <>
                   [href_ href]
                 )
                 (el "code" [] (text c) <> text " " <> el "b" [] (ttext n))) codeCounts
      content =
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text "Dependency health")
          ) <>
        el "div" [class_ "health-summary"]
          ( metricCard (if summaryErrors summary > 0 then "metric-error" else "") (tshow (summaryErrors summary)) "Errors" <>
            metricCard (if summaryWarnings summary > 0 then "metric-warn" else "") (tshow (summaryWarnings summary)) "Warnings" <>
            metricLinkCard "/decisions" (if summaryDecisionsWaitingOnUser summary > 0 then "metric-warn" else "")
              (tshow (summaryDecisionsWaitingOnUser summary)) ("Decisions waiting (" <> tshow (summaryIssuesWaitingOnUser summary) <> " tasks)") <>
            metricCard "" (tshow (healthGraphActiveLeases graph)) ("Active claims (" <> tshow (healthGraphTotalLeaseRefs graph) <> " refs)")
          ) <>
        codeFilterBar <>
        (if null findings
          then if isJust activeCode
            then emptyState False "No findings for this rule"
              (text "Select " <> el "a" [href_ "/health"] (text "All findings") <> text " to view other checks.")
            else emptyState True "Dependency graph is healthy"
              (text "No cycles, deadlocks, orphaned claims, or invalid dependency links detected.")
          else el "section" [class_ "finding-list", aria_ "label" "Health findings"]
            (foldMap (renderFinding workspace) findings))
  pure (html status200 (page revision repositoryId "Dependency health" repos repo workspace NavHealth content))
 where
  severityRank SeverityError = 0 :: Int
  severityRank SeverityWarning = 1
  metricCard cls val label =
    el "div" [class_ ("health-metric " <> cls)] (el "strong" [] (text val) <> el "span" [] (text label))
  metricLinkCard href cls val label =
    el "a" [class_ ("health-metric " <> cls), href_ href] (el "strong" [] (text val) <> el "span" [] (text label))
  renderFinding workspace finding@HealthFinding {..} =
    let sevCls = case findingSeverity of
          SeverityError -> "sev-error"
          SeverityWarning -> "sev-warn"
        rootLink = case Map.lookup findingRoot (workspaceIssueTitles workspace) of
          Just t ->
            el "div" [class_ "finding-root-row"]
              ( el "a" [class_ "finding-root", href_ ("/issue/" <> findingRoot)] (el "strong" [] (text t)) <>
                el "span" [class_ "id-with-copy"]
                  (el "code" [] (text (Text.take 8 findingRoot)) <> copyButton findingRoot "Copy issue ID")
              )
          Nothing -> case findingRootTitle of
            Just t ->
              el "div" [class_ "finding-root-row"]
                ( el "span" [class_ "finding-root"] (el "strong" [] (text t)) <>
                  el "code" [] (text (Text.take 8 findingRoot))
                )
            Nothing ->
              el "div" [class_ "finding-root-row"] (el "code" [] (text findingRoot))
        otherWaiting = filter (/= findingRoot) findingWaiting
        waitingHtml = whenHtml (not (null otherWaiting)) $
          el "div" [class_ "finding-waiting"]
            ( el "span" [] (text "Affected tasks:") <> text " " <>
              intercalateHtml (text " · ")
                (map (\wid ->
                  el "a" [href_ ("/issue/" <> wid)]
                    (text (Map.findWithDefault (Text.take 8 wid) wid (workspaceIssueTitles workspace)))) otherWaiting)
            )
        hintHtml = maybeHtml findingHint (\h ->
          el "p" [class_ "finding-hint"] (el "strong" [] (text "Hint:") <> text " " <> renderDiagnosticTextWith workspace h))
    in el "article" [class_ ("finding-card " <> sevCls)]
         ( el "header" []
             ( el "span" [class_ ("sev-badge " <> sevCls)] (text (severityText findingSeverity)) <>
               el "code" [class_ "finding-code"] (text (findingCode finding))
             ) <>
           rootLink <>
           el "p" [class_ "finding-message"] (renderDiagnosticTextWith workspace findingMessage) <>
           waitingHtml <>
           hintHtml
         )

repoPage :: [WatchedRepoView] -> Text -> Repository -> TrustContext -> [(Text, Text)] -> Database -> [LiveLease] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> IO Response
repoPage repos csrfToken repo context refs database leases markdown revisionRef repositoryId maybeNotice = do
  revision <- pageRevision revisionRef (Just repositoryId)
  convCfg <- loadConversationConfig
  cfgPath <- conversationConfigPath
  convStats <- loadConversationStats Nothing repositoryId
  workspace <- loadWorkspaceWithConvCount (isRepoConversationsEnabled convCfg repositoryId, cisTotalConversations convStats)
    repo database leases refs markdown noFilters
  configEntries <- loadConfigEntries database
  (fileScanCount, fileMentionCount) <- loadFileIndexStats repo
  let state = trustContextState context
      proto = trustStateProtocol state
      members = sortOn (\m -> (roleSort (trustMemberRole m), trustMemberFingerprint m))
        (Map.elems (trustStateMembers state))
      visibilityText = case trustStateVisibility state of
        Private -> "Private (encrypted)"
        Public -> "Public"
      countPrefix prefix = length (filter ((prefix `Text.isPrefixOf`) . fst) refs)
      repoConvEnabled = repositoryId `notElem` convDisabledRepos convCfg
      noticeHtml = case maybeNotice of
        Just "saved" ->
          el "p" [class_ "notice-banner"]
            (text "Saved local indexing settings to " <> el "code" [] (text (Text.pack cfgPath)) <> text ".")
        Just "reindexing" ->
          el "p" [class_ "notice-banner"]
            (text "Reindexing started.")
        _ -> mempty
      sourceBreakdownHtml = if null (cisBySource convStats)
        then el "span" [class_ "muted-cell"] (text "None indexed yet")
        else intercalateHtml (text " · ")
          [ el "span" [class_ ("conv-badge conv-src-" <> src)] (text (conversationSourceLabel src)) <>
            text (" " <> tshow cnt)
          | (src, cnt) <- cisBySource convStats
          ]
      checkboxRow name label checked =
        el "label" [class_ "idx-check"]
          ( voidEl "input" [type_ "checkbox", name_ name, value_ "1", boolAttr "checked" checked] <>
            el "span" [] (text label)
          )
      indexingSection =
        el "section" [class_ "detail-section", id_ "indexing"]
          ( el "h2" [] (text "Local search & conversation indexing") <>
            noticeHtml <>
            el "p" [class_ "section-note"]
              (text "Stored locally in " <> el "code" [] (text (Text.pack cfgPath)) <> text ".") <>
            el "div" [class_ "health-summary ref-inventory"]
              ( refStat fileScanCount "Indexed repo files" <>
                refStat fileMentionCount "Repo file mentions" <>
                refStat (cisTotalConversations convStats) "Indexed conversations" <>
                refStat (cisTotalMentions convStats) "Conversation mentions"
              ) <>
            el "p" [class_ "idx-breakdown"]
              (el "strong" [] (text "Conversations by tool:") <> text " " <> sourceBreakdownHtml) <>
            el "form" [class_ "idx-form", method_ "post", action_ "/repo/indexing"]
              ( hiddenField "csrf" csrfToken <>
                el "div" [class_ "idx-check-group"]
                  ( checkboxRow "global_enabled" "Enable local conversation indexing globally" (convEnabled convCfg) <>
                    checkboxRow "repo_enabled" "Enable conversation indexing for this repository" repoConvEnabled
                  ) <>
                el "div" [class_ "idx-sources"]
                  ( el "span" [class_ "idx-sources-label"] (text "Sources:") <>
                    checkboxRow "src_antigravity" "Antigravity" (convAntigravity convCfg) <>
                    checkboxRow "src_codex" "Codex" (convCodex convCfg) <>
                    checkboxRow "src_claude" "Claude" (convClaude convCfg) <>
                    checkboxRow "src_t3" "T3 Code" (convT3 convCfg)
                  ) <>
                el "div" [class_ "idx-actions-row"]
                  ( el "button" [type_ "submit", class_ "btn-primary"] (text "Save local settings") <>
                    el "button" [type_ "submit", attr "form" "idx-reindex-form", class_ "btn-secondary"] (text "Reindex now")
                  )
              ) <>
            el "form" [id_ "idx-reindex-form", class_ "idx-reindex-form", method_ "post", action_ "/repo/reindex"]
              (hiddenField "csrf" csrfToken)
          )
      memberRow member =
        el "tr" []
          ( el "td" [data_ "label" "Fingerprint"] (el "code" [] (text (trustMemberFingerprint member))) <>
            el "td" [data_ "label" "Role"]
              ( el "span" [class_ ("status " <> if trustMemberRole member == RoleAdmin then "status-in-progress" else "status-backlog")]
                  (text (if trustMemberRole member == RoleAdmin then "Admin" else "Member"))
              ) <>
            el "td" [data_ "label" "Ed25519 key"]
              (el "code" [] (text (Text.take 24 (trustMemberPublicKey member) <> "…")))
          )
      configRow ConfigEntry {..} =
        let effJson = Text.decodeUtf8 (LBS.toStrict (encode configEntryValue))
            defJson = Text.decodeUtf8 (LBS.toStrict (encode configEntryDefault))
        in el "tr" (whenAttr configEntryOverridden (class_ "config-overridden"))
             ( el "td" [data_ "label" "Key"] (el "code" [] (text (configKeyText configEntryKey))) <>
               el "td" [data_ "label" "Effective"] (el "code" [] (text effJson)) <>
               el "td" [data_ "label" "Default"]
                 (if configEntryOverridden
                   then el "code" [] (text defJson)
                   else el "span" [class_ "muted-cell"] (text "—")) <>
               el "td" [data_ "label" "Source"]
                 (if configEntryOverridden
                   then el "span" [class_ "status status-blocked"] (text "Overridden")
                   else el "span" [class_ "muted-cell"] (text "Default"))
             )
      visShort = case trustStateVisibility state of
        Private -> "Private"
        Public -> "Public"
      content =
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text "Settings & trust")
          ) <>
        el "section" [class_ "detail-section repo-overview", id_ "trust"]
          ( el "h2" [] (text "Trust & protocol") <>
            el "dl" [class_ "kv-grid"]
              ( kv "Repository ID"
                  (el "span" [class_ "id-with-copy"]
                    (el "code" [] (text (trustStateRepository state)) <> copyButton (trustStateRepository state) "Copy repository ID")) <>
                kv "Checkout path"
                  (el "span" [class_ "id-with-copy"]
                    (el "code" [] (text (Text.pack (repositoryRoot repo))) <> copyButton (Text.pack (repositoryRoot repo)) "Copy checkout path")) <>
                kv "Visibility" (text visibilityText) <>
                kv "Trust epoch" (ttext (trustStateEpoch state)) <>
                kv "Roles enforced" (text (if trustStateRolesEnabled state then "Yes" else "No")) <>
                kv "Protocol" (text ("Gen " <> tshow (protocolGeneration proto) <> " (min reader " <>
                  tshow (protocolMinimumReader proto) <> ", min writer " <> tshow (protocolMinimumWriter proto) <> ")"))
              )
          ) <>
        indexingSection <>
        el "section" [class_ "detail-section", id_ "refs"]
          ( el "h2" [] (text "Git ref inventory") <>
            el "div" [class_ "health-summary ref-inventory"]
              ( refStat (countPrefix "refs/gremlin/events/") "Replica event logs" <>
                refStat (countPrefix "refs/gremlin/trust/") "Trust refs" <>
                refStat (countPrefix "refs/gremlin/leases/") "Lease refs" <>
                refStat (workspaceSecretCount workspace) "Encrypted secrets" <>
                refStat (countPrefix "refs/gremlin/snapshots/") "Snapshots"
              )
          ) <>
        el "section" [class_ "detail-section", id_ "identities"]
          ( el "h2" [] (text "Trusted identities" <> el "b" [] (ttext (length members))) <>
            el "div" [class_ "table-scroll"]
              ( el "table" [class_ "data-table responsive-table"]
                  ( el "thead" [] (el "tr" [] (el "th" [] (text "Fingerprint") <> el "th" [] (text "Role") <> el "th" [] (text "Ed25519 public key"))) <>
                    el "tbody" [] (foldMap memberRow members)
                  )
              )
          ) <>
        el "section" [class_ "detail-section", id_ "config"]
          ( el "h2" [] (text "Repository configuration" <> el "b" [] (ttext (length configEntries))) <>
            el "div" [class_ "table-scroll"]
              ( el "table" [class_ "data-table responsive-table"]
                  ( el "thead" [] (el "tr" [] (el "th" [] (text "Key") <> el "th" [] (text "Effective") <> el "th" [] (text "Default") <> el "th" [] (text "Source"))) <>
                    el "tbody" [] (foldMap configRow configEntries)
                  )
              )
          )
  pure (html status200 (page revision repositoryId "Settings & trust" repos repo workspace (NavSettings visShort (trustStateEpoch state) (length members)) content))
 where
  roleSort RoleAdmin = 0 :: Int
  roleSort RoleMember = 1
  kv label val = el "div" [] (el "dt" [] (text label) <> el "dd" [] val)
  refStat count label =
    el "div" [class_ "health-metric"] (el "strong" [] (ttext count) <> el "span" [] (text label))

secretsPage
  :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease]
  -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> Maybe Text
  -> Maybe (Status, SecretFormFailure) -> IO Response
secretsPage repos csrfToken repo database leases refs markdown revisionRef repositoryId request maybeNotice failure = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  allSecrets <- loadWebSecrets database
  let needle = mfilter (not . Text.null) (Text.strip <$> queryText "q" request)
      matches WebSecretSummary {..} = case needle of
        Nothing -> True
        Just val ->
          Text.toLower val `Text.isInfixOf` Text.toLower (wssName <> " " <> wssDescription)
      secrets = filter matches allSecrets
      pageStatus = maybe status200 fst failure
      formFailure = snd <$> failure
      initialName = maybe "" secretFailureName formFailure
      initialDesc = maybe "" secretFailureDescription formFailure
      noticeHtml = case maybeNotice of
        Just "saved" -> el "p" [class_ "notice-banner"] (text "Secret saved.")
        Just "removed" -> el "p" [class_ "notice-banner"] (text "Secret removed.")
        _ -> mempty
      errBanner = maybeHtml formFailure (\f ->
        el "p" [class_ "form-error", role_ "alert"] (text (secretFailureMessage f)))
      renderSecret WebSecretSummary {..} =
        el "article"
          [ class_ "secret-card"
          , id_ ("secret-" <> urlComponent wssName)
          , data_ "live-key" ("secret:" <> wssName)
          ]
          ( el "div" [class_ "secret-card-top"]
              ( el "div" [class_ "secret-card-id"]
                  ( el "code" [class_ "secret-name"] (text wssName) <>
                    el "span" [class_ "status status-backlog", title_ "Encryption key epoch"] (text ("Epoch " <> tshow wssEpoch))
                  ) <>
                el "div" [class_ "secret-card-actions"]
                  ( el "button"
                      [ type_ "button"
                      , class_ "btn-secondary secret-reveal-btn"
                      , data_ "secret-name" wssName
                      , data_ "csrf" csrfToken
                      ]
                      (text "Reveal") <>
                    el "button"
                      [ type_ "button"
                      , class_ "btn-secondary secret-copy-btn"
                      , data_ "secret-name" wssName
                      , data_ "csrf" csrfToken
                      ]
                      (text "Copy") <>
                    el "details" [class_ "secret-remove-disclosure", data_ "live-key" ("secret-rm:" <> wssName)]
                      ( el "summary" [class_ "secret-remove-trigger"] (text "Remove…") <>
                        el "form" [method_ "post", action_ "/secrets/remove", class_ "secret-remove-form"]
                          ( hiddenField "csrf" csrfToken <>
                            hiddenField "name" wssName <>
                            el "button" [type_ "submit", class_ "claim-release-btn"] (text "Confirm remove")
                          )
                      )
                  )
              ) <>
            whenHtml (not (Text.null wssDescription))
              (el "p" [class_ "secret-desc"] (text wssDescription)) <>
            el "div"
              [ class_ "secret-reveal-slot"
              , data_ "live-key" ("secret-slot:" <> wssName)
              , boolAttr "hidden" True
              ]
              mempty
          )
      content =
        el "div" [class_ "secret-page-wrap"] $
          el "div" [class_ "workspace-heading workspace-heading-row"]
            ( el "div" []
                ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
                  el "h1" [] (text "Secrets")
                ) <>
              whenHtml (not (null allSecrets))
                (el "a" [class_ "btn-primary", href_ "#add-secret"] (text "+ Add secret"))
            ) <>
          noticeHtml <>
          errBanner <>
          whenHtml (not (null allSecrets))
            (listFilter repositoryId "/secrets" [] needle "Filter secrets by name or description") <>
          (if null secrets
            then if isJust needle
              then emptyState False "No matching secrets"
                (text "No secret matches that filter. " <> el "a" [href_ "/secrets"] (text "Clear filter"))
              else emptyState False "No secrets yet"
                (text "Add one below or with " <> el "code" [] (text "gremlin secret set NAME") <> text ".")
            else el "div" [class_ "secret-list"] (foldMap renderSecret secrets)) <>
          el "section" [class_ "paper create-issue-panel secret-form-panel", id_ "add-secret"]
          ( el "h2" [] (text "Add or update secret") <>
            el "form" [method_ "post", action_ "/secrets", class_ "create-issue-form", data_ "live-key" "secret-set-form"]
              ( hiddenField "csrf" csrfToken <>
                el "div" [class_ "form-row"]
                  ( el "div" [class_ "form-field"]
                      ( el "label" [for_ "secret-name-input"] (text "Name") <>
                        voidEl "input"
                          [ id_ "secret-name-input"
                          , type_ "text"
                          , name_ "name"
                          , boolAttr "required" True
                          , attr "maxlength" "160"
                          , attr "autocomplete" "off"
                          , attr "spellcheck" "false"
                          , value_ initialName
                          , placeholder_ "e.g. OPENAI_API_KEY"
                          ]
                      ) <>
                    el "div" [class_ "form-field"]
                      ( el "label" [for_ "secret-desc-input"] (text "Description (optional)") <>
                        voidEl "input"
                          [ id_ "secret-desc-input"
                          , type_ "text"
                          , name_ "description"
                          , attr "maxlength" "500"
                          , value_ initialDesc
                          , placeholder_ "What this credential is used for"
                          ]
                      )
                  ) <>
                el "div" [class_ "form-field"]
                  ( el "label" [for_ "secret-value-input"] (text "Secret value") <>
                    el "textarea"
                      [ id_ "secret-value-input"
                      , name_ "value"
                      , boolAttr "required" True
                      , attr "rows" "3"
                      , attr "autocomplete" "off"
                      , attr "spellcheck" "false"
                      , placeholder_ "Secret value…"
                      ]
                      mempty
                  ) <>
                el "div" [class_ "form-actions"]
                  (el "button" [type_ "submit", class_ "btn-primary"] (text "Save secret"))
              )
          )
  pure (html pageStatus (page revision repositoryId "Secrets" repos repo workspace (NavSecrets allSecrets) content))

commitsPage
  :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text]
  -> IORef Revisions -> Text -> Request -> IO Response
commitsPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  branches <- listLocalBranches repo
  mentionedShas <- loadWebMentionedCommitShas database
  let rawBranch = mfilter (not . Text.null) (Text.strip <$> queryText "branch" request)
      validBranch = rawBranch >>= \b -> if isJust (lookup b branches) then Just b else Nothing
      mentionedOnly = queryText "mentioned" request == Just "1"
      needle = mfilter (not . Text.null) (Text.strip <$> queryText "q" request)
      requestedPage = fromMaybe 1 (queryText "page" request >>= readPositivePage)
      pageSize = 50 :: Int
  allCommits <- listRepoCommits repo validBranch 250
  let isMentioned sha =
        let lowerSha = Text.toLower sha
        in Set.member lowerSha mentionedShas || any (`Text.isPrefixOf` lowerSha) (Set.toList mentionedShas)
      matchesCommit GitCommitListItem {..} =
        (not mentionedOnly || isMentioned gciFullSha) &&
        case needle of
          Nothing -> True
          Just q ->
            let lq = Text.toLower q
            in lq `Text.isInfixOf` Text.toLower (gciFullSha <> " " <> gciSubject <> " " <> gciAuthor)
      filteredCommits = filter matchesCommit allCommits
      total = length filteredCommits
      pages = max 1 ((total + pageSize - 1) `div` pageSize)
      curPage = min requestedPage pages
      shown = take pageSize (drop ((curPage - 1) * pageSize) filteredCommits)
      commitHref :: Maybe Text -> Bool -> Maybe Text -> Int -> Text
      commitHref b m q p = "/commits" <> queryHref
        ([("branch", br) | Just br <- [b]] <>
         [("mentioned", "1") | m] <>
         [("q", qv) | Just qv <- [q]] <>
         [("page", tshow p) | p > 1])
      hiddenFields =
        [("branch", br) | Just br <- [validBranch]] <>
        [("mentioned", "1") | mentionedOnly]
      headingText = case validBranch of
        Just br -> "Commits on " <> br
        Nothing -> "Commits"
      renderCommit GitCommitListItem {..} =
        let mentioned = isMentioned gciFullSha
        in el "article" [class_ "commit-row", data_ "live-key" ("commit:" <> gciFullSha)]
             ( el "div" [class_ "commit-row-main"]
                 ( el "span" [class_ "id-with-copy commit-sha-wrap"]
                     ( el "a" [class_ "commit-ref-link", href_ ("/commit/" <> gciFullSha)]
                         (el "code" [] (text (Text.take 8 gciFullSha))) <>
                       copyButton gciFullSha "Copy full commit SHA"
                     ) <>
                   el "a" [class_ "commit-subject", href_ ("/commit/" <> gciFullSha)] (text gciSubject) <>
                   whenHtml mentioned (el "span" [class_ "card-chip chip-impact"] (text "Mentioned"))
                 ) <>
               el "div" [class_ "commit-row-meta"]
                 ( el "span" [] (text gciAuthor) <>
                   text " · " <>
                   timeElement displayDate gciDate
                 )
             )
      paginationHtml = whenHtml (total > pageSize) $
        el "nav" [class_ "pagination result-summary", aria_ "label" "Commit pages"] $
          whenHtml (curPage > 1) (el "a" [href_ (commitHref validBranch mentionedOnly needle (curPage - 1))] (text "← Previous")) <>
          text " " <> el "span" [] (text ("Page " <> tshow curPage <> " of " <> tshow pages)) <> text " " <>
          whenHtml (curPage < pages) (el "a" [href_ (commitHref validBranch mentionedOnly needle (curPage + 1))] (text "Next →"))
      content =
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text headingText)
          ) <>
        el "div" [class_ "filter-toolbar"]
          ( listFilter repositoryId "/commits" hiddenFields needle "Filter commits by message, author, or SHA" ) <>
        el "div" [class_ "quick-filters", aria_ "label" "Commit filters"]
          ( el "a"
              ([class_ ("quick-chip" <> if not mentionedOnly then " selected" else "")] <>
               whenAttr (not mentionedOnly) (aria_ "current" "true") <>
               [href_ (commitHref validBranch False needle 1)])
              (text "All commits") <>
            el "a"
              ([class_ ("quick-chip" <> if mentionedOnly then " selected" else "")] <>
               whenAttr mentionedOnly (aria_ "current" "true") <>
               [href_ (commitHref validBranch True needle 1)])
              (text "Mentioned in Gremlin") <>
            maybeHtml validBranch (\br ->
              el "a" [class_ "quick-chip selected", href_ (commitHref Nothing mentionedOnly needle 1), title_ "Clear branch filter"]
                (text ("Branch: " <> br <> " ×")))
          ) <>
        whenHtml (isJust needle || mentionedOnly || isJust validBranch)
          ( el "p" [class_ "result-summary"]
              ( text (tshow total <> if total == 1 then " commit" else " commits") <>
                text " · " <> el "a" [href_ "/commits"] (text "Clear filters")
              )
          ) <>
        (if null shown
          then if isJust needle || mentionedOnly
            then emptyState False "No matching commits"
              (text "Try clearing filters to view recent source commits. " <> el "a" [href_ "/commits"] (text "Reset"))
            else emptyState False "No commits yet"
              (text "Commits in this repository will appear here.")
          else el "div" [class_ "commit-list"] (foldMap renderCommit shown)) <>
        paginationHtml
  pure (html status200 (page revision repositoryId headingText repos repo workspace (NavCommits validBranch mentionedOnly branches) content))

conversationsPage
  :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text]
  -> IORef Revisions -> Text -> Request -> IO Response
conversationsPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  convCfg <- loadConversationConfig
  let convsEnabled = isRepoConversationsEnabled convCfg repositoryId
      activeSource = mfilter (not . Text.null) (Text.strip <$> queryText "source" request)
      activeFilter = mfilter (`elem` ["running", "pinned", "mentioned"]) (Text.strip <$> queryText "filter" request)
      needle = mfilter (not . Text.null) (Text.strip <$> queryText "q" request)
      listFlt = ConversationListFilter activeSource activeFilter needle
  (convStats, shown) <- if convsEnabled
    then loadRepoConversationsPageWithConfig convCfg Nothing repositoryId listFlt
    else pure (emptyConversationIndexStats, [])
  workspace <- loadWorkspaceWithConvCount (convsEnabled, cisTotalConversations convStats)
    repo database leases refs markdown noFilters
  let convListHref src flt q = "/conversations" <> queryHref
        ([("source", s) | Just s <- [src]] <>
         [("filter", f) | Just f <- [flt]] <>
         [("q", qv) | Just qv <- [q]])
      hiddenFields =
        [("source", s) | Just s <- [activeSource]] <>
        [("filter", f) | Just f <- [activeFilter]]
      renderConv ConversationSummary {..} =
        let srcLabel = conversationSourceLabel csSource
            srcCls = "conv-badge conv-src-" <> csSource
            href = "/conversation/" <> urlComponent csSource <> "/" <> urlComponent csConvId
            itemCls = "conv-card" <> if csArchived then " backlink-archived" else ""
            metaParts = catMaybes
              [ fmap (\b -> el "code" [] (text b)) csGitBranch
              , fmap (\m -> el "code" [] (text m)) csModel
              , if csMentionCount > 0
                  then Just (el "span" [class_ "card-chip chip-impact"] (text (tshow csMentionCount <> if csMentionCount == 1 then " mention" else " mentions")))
                  else Nothing
              , if csSubagentCount > 0
                  then Just (el "span" [class_ "card-chip chip-comments"] (text (tshow csSubagentCount <> if csSubagentCount == 1 then " subagent" else " subagents")))
                  else Nothing
              , fmap (timeElement displayDate) (csLastMessagedAt `orElse` csCreatedAt)
              ]
        in el "article" [class_ itemCls, data_ "live-key" ("conv:" <> csSource <> ":" <> csConvId)]
             ( el "div" [class_ "conv-card-top"]
                 ( el "div" [class_ "conv-card-title-row"]
                     ( el "span" [class_ srcCls] (text srcLabel) <>
                       whenHtml (csStatus == "running")
                         (el "span" [class_ "card-chip chip-claim"] (el "span" [class_ "claim-dot"] mempty <> text "Running")) <>
                       whenHtml csPinned (el "span" [class_ "status status-impact"] (text "Pinned")) <>
                       whenHtml csArchived (el "span" [class_ "status status-archived"] (text "Archived")) <>
                       el "a" [class_ "conv-card-link", href_ href] (el "strong" [] (text csTitle))
                     ) <>
                   el "div" [class_ "conv-card-actions"]
                     ( foldMap (\(lbl, deepUrl) ->
                         el "a" [class_ "open-app-btn", href_ deepUrl, title_ ("Open in " <> lbl)]
                           (text ("Open in " <> lbl <> " ↗"))) csAppLinks <>
                       maybeHtml csResumeCommand (\cmd -> copyButton cmd ("Copy resume command: " <> cmd))
                     )
                 ) <>
               whenHtml (not (null metaParts))
                 (el "div" [class_ "conv-card-meta"] (intercalateHtml (text " · ") metaParts))
             )
      filterChip key label =
        let active = activeFilter == Just key
            href = convListHref activeSource (if active then Nothing else Just key) needle
        in el "a" ([class_ ("quick-chip" <> if active then " selected" else "")] <> whenAttr active (aria_ "current" "true") <> [href_ href])
             (text label)
      content =
        el "div" [class_ "workspace-heading"]
          ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
            el "h1" [] (text "Agent conversations")
          ) <>
        if not (workspaceConversationsEnabled workspace)
          then emptyState False "Conversation indexing is disabled"
            ( text "Enable local conversation indexing for this repository in " <>
              el "a" [href_ "/repo#indexing"] (text "Settings → Local indexing") <>
              text " to browse Antigravity, Codex, Claude, and T3 Code transcripts here."
            )
          else
            listFilter repositoryId "/conversations" hiddenFields needle "Filter conversations by title, branch, model, or ID" <>
            el "div" [class_ "quick-filters", aria_ "label" "Conversation filters"]
              ( filterChip "running" "Running" <>
                filterChip "pinned" "Pinned" <>
                filterChip "mentioned" "With mentions" <>
                maybeHtml activeSource (\s ->
                  el "a" [class_ "quick-chip selected", href_ (convListHref Nothing activeFilter needle), title_ "Clear tool filter"]
                    (text (conversationSourceLabel s <> " ×")))
              ) <>
            whenHtml (isJust needle || isJust activeSource || isJust activeFilter)
              ( el "p" [class_ "result-summary"]
                  ( text (tshow (length shown) <> if length shown == 1 then " matching conversation" else " matching conversations") <>
                    text " · " <> el "a" [href_ "/conversations"] (text "Clear filters")
                  )
              ) <>
            (if null shown
              then if isJust needle || isJust activeSource || isJust activeFilter
                then emptyState False "No matching conversations"
                  (text "Try clearing your filters. " <> el "a" [href_ "/conversations"] (text "Clear filters"))
                else emptyState False "No indexed conversations yet"
                  ( text "Configure or refresh indexing in " <>
                    el "a" [href_ "/repo#indexing"] (text "Settings → Local indexing") <> text "."
                  )
              else el "div" [class_ "conv-list"] (foldMap renderConv shown))
  pure (html status200 (page revision repositoryId "Agent conversations" repos repo workspace (NavConversations activeSource activeFilter convStats) content))

-- Render inline `code` spans inside system diagnostic copy.
renderDiagnosticText :: Text -> Html
renderDiagnosticText = go
 where
  go input
    | Text.null input = mempty
    | otherwise = case Text.breakOn "`" input of
        (before, rest)
          | Text.null rest -> text before
          | otherwise -> case Text.breakOn "`" (Text.drop 1 rest) of
              (code, after)
                | Text.null after -> text before <> text "`" <> text code
                | otherwise -> text before <> el "code" [] (text code) <> go (Text.drop 1 after)

renderDiagnosticTextWith :: Workspace -> Text -> Html
renderDiagnosticTextWith workspace = go
 where
  resolve = workspaceMarkdownLink workspace Nothing
  go input
    | Text.null input = mempty
    | otherwise = case Text.breakOn "`" input of
        (before, rest)
          | Text.null rest -> renderPlainWithAutolinks resolve before
          | otherwise -> case Text.breakOn "`" (Text.drop 1 rest) of
              (code, after)
                | Text.null after -> renderPlainWithAutolinks resolve before <> text "`" <> renderPlainWithAutolinks resolve code
                | otherwise -> renderPlainWithAutolinks resolve before <> renderCodeSpan resolve code <> go (Text.drop 1 after)

whyPanel :: Workspace -> WhyReport -> Html
whyPanel workspace WhyReport {..}
  | whyReady =
      el "section" [class_ "why-panel why-ready", data_ "live-key" "why-panel"]
        ( el "span" [class_ "why-icon", aria_ "hidden" "true"] (text "✓") <>
          el "div" [] (el "strong" [] (text "Ready to work") <> el "span" [] (text "All prerequisites are satisfied."))
        )
  | otherwise =
      el "section" [class_ "why-panel why-blocked", data_ "live-key" "why-panel"]
        ( el "header" [] (el "h2" [] (text "Why isn’t this ready?")) <>
          whenHtml (not (null whyReasons))
            (el "ul" [class_ "why-reasons"] (foldMap (el "li" [] . renderWhyReason) whyReasons)) <>
          whenHtml (not (null whyUnsatisfiedDeps))
            ( el "div" [class_ "why-deps"]
                ( el "h3" [] (text "Unsatisfied prerequisites " <> el "b" [] (ttext (length whyUnsatisfiedDeps))) <>
                  el "ul" [] (foldMap depItem whyUnsatisfiedDeps)
                )
            ) <>
          whenHtml (not (null whySelfFindings))
            ( el "div" [class_ "why-findings"]
                ( el "h3" [] (text "Health findings") <>
                  el "ul" [] (foldMap (\f -> el "li" [] (el "code" [] (text (findingCode f)) <> text " " <> renderDiagnosticTextWith workspace (findingMessage f))) whySelfFindings)
                )
            )
        )
 where
  renderWhyReason = \case
    WhyRemoved -> text "Issue has been removed."
    WhyArchived st -> text "Issue is archived (status: " <> el "code" [] (text st) <> text ")."
    WhyWaitingOnUser st tag ->
      text "Status is " <> el "code" [] (text st) <> text " (waiting on user via " <> el "code" [] (text tag) <> text " tag)."
    WhyStatusNotReady st ->
      text "Status is " <> el "code" [] (text st) <> text " (must be " <> el "code" [] (text "ready") <> text ")."
    WhyClaimed agent expiresAt ->
      text "Claimed by " <> el "code" [] (text agent) <> text " until " <>
      el "time" [attr "datetime" (formatUtc "%Y-%m-%dT%H:%M:%SZ" expiresAt)]
        (text (formatUtc timestampFormat expiresAt)) <> text "."
    WhyUnsatisfiedDep dep ->
      renderDiagnosticTextWith workspace (renderWhyReasonText (WhyUnsatisfiedDep dep))
  depItem WhyDependency {..} =
    let titleText = fromMaybe (Map.findWithDefault (Text.take 8 whyDepId) whyDepId (workspaceIssueTitles workspace)) whyDepTitle
        statusHtml = maybeHtml whyDepStatus statusBadge
        claimHtml = maybeHtml whyDepClaim (\l ->
          text " " <> el "span" [class_ "card-chip chip-claim"]
            (el "span" [class_ "claim-dot"] mempty <> text (liveLeaseAgentId l)))
        waitingNote = whenHtml (not (null whyDepWaitingOnUser))
          (text " " <> el "span" [class_ "card-chip chip-warn"] (text "Waiting on user"))
    in el "li" [] $
         el "a" [href_ ("/issue/" <> whyDepId)] (statusHtml <> el "span" [] (text titleText)) <>
         claimHtml <> waitingNote

editableTagRow :: Text -> Bool -> [Text] -> [Text] -> Html
editableTagRow csrf archived allTags tags =
  el "div" [class_ "tag-row record-tags"]
    ( foldMap renderTag tags <>
      whenHtml (not archived)
        ( el "details" [class_ "tag-add-disclosure", data_ "live-key" "tag-add-disclosure"]
            ( el "summary" [] (text "+ Tag") <>
              el "form" [method_ "post", class_ "inline-tag-add", data_ "live-key" "tag-add-form"]
                ( hiddenField "csrf" csrf <> hiddenField "action" "tag_add" <>
                  el "label" [class_ "visually-hidden", for_ "inline-tag-input"] (text "Add tag") <>
                  voidEl "input"
                    [ id_ "inline-tag-input"
                    , type_ "text"
                    , name_ "tags"
                    , attr "list" "repo-tags-list"
                    , placeholder_ "tag1, tag2"
                    , attr "autocomplete" "off"
                    , attr "size" "12"
                    ] <>
                  el "button" [type_ "submit", aria_ "label" "Add tag"] (text "Add")
                )
            ) <>
          tagDatalist allTags
        )
    )
 where
  renderTag tag
    | archived = tagPill tag
    | otherwise =
        el "span" [class_ "tag-pill-group"]
          ( tagPill tag <>
            el "form" [method_ "post", class_ "tag-remove-form"]
              ( hiddenField "csrf" csrf <> hiddenField "action" "tag_remove" <> hiddenField "tag" tag <>
                el "button"
                  [ type_ "submit"
                  , class_ "tag-remove-btn"
                  , title_ ("Remove tag " <> tag)
                  , aria_ "label" ("Remove tag " <> tag)
                  ]
                  (text "×")
              )
          )

triageSection :: Text -> Text -> Text -> Text -> Bool -> Bool -> Int -> Maybe FormFailure -> Html
triageSection csrf title body status archived claimed failingAnchors failure
  | archived =
      el "section" [class_ "detail-section triage-section", id_ "triage", data_ "live-key" "triage-section"]
        ( el "h2" [] (text "Triage") <>
          maybeHtml (mfilter ((== "unarchive") . failureAction) failure) failureNotice <>
          el "div" [class_ "triage-bar"]
            ( el "form" [method_ "post"]
                ( hiddenField "csrf" csrf <> hiddenField "action" "unarchive" <>
                  el "button" [type_ "submit", class_ "btn-secondary"] (text "Unarchive issue")
                )
            )
        )
  | otherwise =
      el "section" [class_ "detail-section triage-section", id_ "triage", data_ "live-key" "triage-section"]
        ( el "h2" [] (text "Triage") <>
          maybeHtml (mfilter (\f -> failureAction f `elem` ["status", "resolve", "reopen", "archive", "tag_add", "tag_remove"]) failure) failureNotice <>
          el "div" [class_ "triage-bar"]
            ( foldMap statusBtn transitions <>
              (if terminal
                then el "form" [method_ "post"]
                       ( hiddenField "csrf" csrf <> hiddenField "action" "reopen" <>
                         el "button" [type_ "submit", class_ "btn-secondary"] (text "Reopen (Ready)")
                       ) <>
                     (if claimed
                       then el "span" [class_ "triage-note"] (text "Release active claim before archiving.")
                       else el "form" [method_ "post"]
                              ( hiddenField "csrf" csrf <> hiddenField "action" "archive" <>
                                el "button" [type_ "submit", class_ "btn-secondary"] (text "Archive")
                              ))
                else if failingAnchors == 0
                  then el "form" [method_ "post"]
                         ( hiddenField "csrf" csrf <> hiddenField "action" "resolve" <>
                           el "button" [type_ "submit", class_ "btn-resolve"] (text "✓ Resolve (Done)")
                         )
                  else el "details" [class_ "force-resolve-disclosure", boolAttr "open" (failedAction == Just "resolve")]
                         ( el "summary" [class_ "btn-resolve-warn"] (text ("Resolve (" <> tshow failingAnchors <> " anchor still present)…")) <>
                           el "form" [method_ "post", class_ "force-resolve-form"]
                             ( hiddenField "csrf" csrf <> hiddenField "action" "resolve" <> hiddenField "force" "1" <>
                               el "label" [for_ "force-resolve-reason"] (text "Reason for resolving while source anchor snippets still exist") <>
                               voidEl "input"
                                 [ id_ "force-resolve-reason"
                                 , type_ "text"
                                 , name_ "reason"
                                 , boolAttr "required" True
                                 , placeholder_ "Explain why this is complete…"
                                 ] <>
                               el "button" [type_ "submit", class_ "btn-resolve"] (text "Force resolve (Done)")
                             )
                         ))
            ) <>
          el "details" [class_ "edit-disclosure", data_ "live-key" "edit-disclosure", boolAttr "open" (failedAction == Just "edit")]
            ( el "summary" [] (text "Edit title & description…") <>
              maybeHtml (mfilter ((== "edit") . failureAction) failure) failureNotice <>
              el "form" [method_ "post", class_ "edit-issue-form", data_ "live-key" "edit-issue-form"]
                ( hiddenField "csrf" csrf <> hiddenField "action" "edit" <>
                  el "label" [for_ "edit-title"] (text "Title") <>
                  voidEl "input"
                    [ id_ "edit-title"
                    , type_ "text"
                    , name_ "title"
                    , boolAttr "required" True
                    , attr "maxlength" "300"
                    , value_ (fromMaybe title (mfilter ((== "edit") . failureAction) failure >>= failureTitle))
                    ] <>
                  el "label" [for_ "edit-body"] (text "Description (Markdown)") <>
                  el "textarea" [id_ "edit-body", name_ "body", attr "maxlength" "65536"]
                    (text ("\n" <> maybe body failureBody (mfilter ((== "edit") . failureAction) failure))) <>
                  el "button" [type_ "submit", class_ "btn-primary"] (text "Save changes")
                )
            )
        )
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
    el "form" [method_ "post"]
      ( hiddenField "csrf" csrf <> hiddenField "action" "status" <> hiddenField "status" nextSt <>
        el "button" [type_ "submit", class_ "btn-secondary"] (text label)
      )

anchorStatusList :: [(Text, Text, Text, AnchorCheckResult)] -> Html
anchorStatusList rows = el "div" [class_ "anchor-list"] (foldMap anchor rows)
 where
  anchor (path, snippet, predicate, checkRes) =
    let pill = if predicate == "absent"
          then case checkRes of
            AnchorSatisfied -> el "span" [class_ "anchor-state anchor-ok"] (text "✓ Absent (satisfied)")
            AnchorStillPresent -> el "span" [class_ "anchor-state anchor-fail"] (text "● Still present")
            AnchorInvalid err -> el "span" [class_ "anchor-state anchor-fail"] (text ("⚠ Invalid: " <> err))
          else el "span" [] (text ("must be " <> predicate))
    in el "article" []
         ( el "header" [] (el "code" [] (text path) <> pill) <>
           el "pre" [] (text snippet)
         )

documentToc :: [(Int, Text, Text)] -> Html
documentToc headings
  | length headings < 3 = mempty
  | otherwise =
      el "details" [class_ "doc-toc", data_ "live-key" "doc-toc"]
        ( el "summary" [] (text "Contents " <> el "b" [] (ttext (length headings))) <>
          el "nav" [aria_ "label" "Table of contents"]
            (el "ul" [] (foldMap item headings))
        )
 where
  item (lvl, heading, ident) =
    el "li" [class_ ("toc-l" <> tshow (min 4 lvl))]
      (el "a" [href_ ("#" <> ident)] (renderDiagnosticText heading))

documentPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
documentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId identifier = do
  revision <- pageRevision revisionRef (Just repositoryId)
  maybeDoc <- loadWebDocById database identifier
  workspace0 <- loadWorkspace repo repositoryId database leases refs markdown noFilters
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
  let render status title = html status . page revision repositoryId title repos repo workspace (NavDocDetail identifier)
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
          el "div" [class_ "doc-layout"]
            ( el "div" [class_ "doc-main"]
                ( breadcrumb "/docs" "Documents" <>
                  el "header" [class_ "record-header"]
                    ( el "div" [class_ "record-title"]
                        ( el "p" [class_ "eyebrow"] (text "Project memory") <>
                          el "h1" [] (text displayTitle)
                        ) <>
                      el "p" [class_ "record-meta"]
                        ( el "span" [class_ "id-with-copy"]
                            (el "code" [] (text path) <> copyButton path "Copy document path") <>
                          el "span" [] (text "Updated " <> timeElement displayTimestamp updated)
                        )
                    ) <>
                  tocHtml <>
                  el "div" [class_ "paper ged-host", data_ "gremlin-editor" "true", data_ "live-key" ("gremlin-editor-doc-" <> docId)]
                    ( editorBootstrapScript docEditorCfg <>
                      el "article" [class_ "markdown", data_ "gremlin-ssr" "true"]
                        (renderWorkspaceMarkdownAt 1 workspace (Just path) cleanedContent)
                    ) <>
                  backlinksSectionHtml "doc" docId backlinks fileMentions convMentions
                ) <>
              el "aside" [class_ "outline-rail", data_ "gremlin-outline" "true", aria_ "label" "On this page", boolAttr "hidden" True] mempty
            )
    _ -> render status404 "Document not found" $
      breadcrumb "/docs" "Documents" <>
      emptyState False "Document not found" (text "It may have been removed or moved to another path.")

repositoryDocumentPage :: [WatchedRepoView] -> Text -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO Response
repositoryDocumentPage repos csrfToken repo database leases refs markdown revisionRef repositoryId requestedPath requestedRef requestedWorktree = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  let normalizedRequest = requestedPath >>= normalizePortablePath
      navLoc = maybe (NavDocuments Nothing) NavFileDetail normalizedRequest
      renderWith ws status title = html status . page revision repositoryId title repos repo ws navLoc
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
            pure $
              el "div" [class_ "paper ged-host", data_ "gremlin-editor" "true", data_ "live-key" ("gremlin-editor-file-" <> path)]
                ( editorBootstrapScript fileEditorCfg <>
                  el "article" [class_ "markdown", data_ "gremlin-ssr" "true"] ssrBody
                )
          else pure (el "article" [class_ "markdown paper"] ssrBody)
        pure $ renderWith workspace status200 displayTitle $
          el "div" [class_ "doc-layout"]
            ( el "div" [class_ "doc-main"]
                ( breadcrumb "/docs" "Documents" <>
                  el "header" [class_ "record-header"]
                    ( el "div" [class_ "record-title"]
                        ( el "p" [class_ "eyebrow"] (text eyebrow) <>
                          el "h1" [] (text displayTitle)
                        ) <>
                      el "p" [class_ "record-meta"]
                        ( el "span" [class_ "id-with-copy"]
                            (el "code" [] (text path) <> copyButton path "Copy file path")
                        )
                    ) <>
                  bannerHtml <> tocHtml <> paperHtml
                ) <>
              el "aside" [class_ "outline-rail", data_ "gremlin-outline" "true", aria_ "label" "On this page", boolAttr "hidden" True] mempty
            )
  case normalizedRequest of
    Nothing -> pure (missing status404 "File not found"
      (text "No valid repository Markdown path was requested."))
    Just path | not (isRepoMarkdownPath path) -> pure (missing status404 "File not found"
      (text "Only Markdown files inside the repository can be shown."))
    Just path -> case (mfilter (not . Text.null) (Text.strip <$> requestedRef), mfilter (not . Text.null) (Text.strip <$> requestedWorktree)) of
      -- Explicit ?ref=<branch-or-commit>
      (Just refParam, _) -> do
        resolvedRef <- validateGitFileRef repo refParam
        case resolvedRef of
          Nothing -> pure (missing status404 "Revision not found"
            (text "No local branch or source commit matching " <> el "code" [] (text refParam) <> text " was found."))
          Just ResolvedGitFileRef {..} -> do
            result <- readGitMarkdownBlob repo rgfSpec path
            case result of
              Right content -> do
                let inCheckout = path `elem` workspaceRepositoryMarkdown workspace0
                    checkoutLink = whenHtml inCheckout $
                      text " · " <> el "a" [href_ ("/file?path=" <> urlComponent path)] (text "View current checkout")
                    commitLink = el "a" [class_ "commit-ref-link", href_ ("/commit/" <> rgfSha)]
                      (el "code" [] (text (Text.take 8 rgfSha)))
                    refLabel = case rgfKind of
                      GitRefLocalBranch branch -> text "local branch " <> el "code" [] (text branch)
                      GitRefCommit -> text "commit"
                    banner = fileNotice "info"
                      ( text "Viewing " <> el "code" [] (text path) <> text " from " <> refLabel <>
                        text " (" <> commitLink <> text ")" <> checkoutLink <> text "."
                      )
                renderMarkdownDoc False "Repository file (Git revision)" path banner content
              Left msg -> pure (missing status404 "File not found at revision" (text msg))

      -- Explicit ?worktree=<key> (opt-in only, strictly matched against git worktree list)
      (Nothing, Just wtParam) -> do
        worktrees <- listLinkedWorktrees repo
        case find ((== wtParam) . worktreeKey) worktrees of
          Nothing -> pure (missing status404 "Worktree not found"
            (text "No active sibling worktree matching " <> el "code" [] (text wtParam) <> text " was found."))
          Just wt -> do
            result <- readRepositoryMarkdownInRoot (worktreeRoot wt) path
            case result of
              Right content -> do
                let branchNote = maybe (text "detached HEAD") (\b -> text "branch " <> el "code" [] (text b)) (worktreeBranch wt)
                    banner = fileNotice "warn"
                      ( text "Uncommitted working copy from sibling worktree " <> el "code" [] (text (worktreeLabel wt)) <>
                        text " (" <> branchNote <> text ") — not in the current checkout."
                      )
                renderMarkdownDoc False "Sibling worktree file" path banner content
              Left msg -> pure (missing status404 "File not found in worktree" (text msg))

      -- Default lookup: fast path -> gitignored local file -> branches / history / worktrees / filename matches
      (Nothing, Nothing)
        | path `elem` workspaceRepositoryMarkdown workspace0 -> do
            result <- readRepositoryMarkdown repo path
            case result of
              Right content -> renderMarkdownDoc True "Repository file" path mempty content
              Left message -> pure (missing status422 "File cannot be shown" (text message))
        | otherwise -> do
            localIgnored <- safeRepositoryMarkdownPath repo path
            if localIgnored
              then do
                result <- readRepositoryMarkdown repo path
                case result of
                  Right content ->
                    let banner = fileNotice "info" $
                          text "Ignored by " <> el "code" [] (text ".gitignore") <> text "."
                    in renderMarkdownDoc True "Local file (gitignored)" path banner content
                  Left message -> pure (missing status422 "File cannot be shown" (text message))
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
                      let branchLinks = whenHtml (not (null branchesToShow)) $
                            text " · Also on: " <> intercalateHtml (text ", ")
                              [ el "a" [href_ ("/file?path=" <> urlComponent path <> "&ref=" <> urlComponent b)]
                                  (el "code" [] (text b))
                              | (b, _) <- take 5 branchesToShow
                              ]
                          wtLinks = whenHtml (not (null matchingWorktrees)) $
                            text " · Sibling worktree: " <> intercalateHtml (text ", ")
                              [ el "a" [href_ ("/file?path=" <> urlComponent path <> "&worktree=" <> urlComponent (worktreeKey wt))]
                                  (el "code" [] (text (worktreeLabel wt)))
                              | wt <- take 5 matchingWorktrees
                              ]
                      in branchLinks <> wtLinks
                -- Priority 1: committed on another local branch (deterministic, immutable)
                case branchMatches of
                  (firstBranch, firstSha) : otherBranches -> do
                    blobRes <- readGitMarkdownBlob repo ("refs/heads/" <> firstBranch) path
                    case blobRes of
                      Right content ->
                        let commitLink = el "a" [class_ "commit-ref-link", href_ ("/commit/" <> firstSha)]
                              (el "code" [] (text (Text.take 8 firstSha)))
                            banner = fileNotice "info"
                              ( text "Not in current checkout — showing committed copy from local branch " <>
                                el "code" [] (text firstBranch) <> text " (" <> commitLink <> text ")" <>
                                extraLinksHtml otherBranches <> text "."
                              )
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
                              let commitLink = el "a" [class_ "commit-ref-link", href_ ("/commit/" <> sha), title_ subject]
                                    (el "code" [] (text (Text.take 8 sha)))
                                  banner = fileNotice "info"
                                    ( text "Moved from " <> el "code" [] (text path) <> text " to " <>
                                      el "a" [href_ ("/file?path=" <> urlComponent newPath)] (el "code" [] (text newPath)) <>
                                      text " in commit " <> commitLink <> text " (" <> timeElement displayTimestamp date <> text ")" <>
                                      extraLinksHtml [] <> text "."
                                    )
                              in renderMarkdownDoc False "Repository file (moved)" newPath banner content
                            Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                        else renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Just (HistoryDeleted deleteSha parentSha date subject) -> do
                      blobRes <- readGitMarkdownBlob repo parentSha path
                      case blobRes of
                        Right content ->
                          let commitLink = el "a" [class_ "commit-ref-link", href_ ("/commit/" <> deleteSha), title_ subject]
                                (el "code" [] (text (Text.take 8 deleteSha)))
                              banner = fileNotice "warn"
                                ( text "Deleted in commit " <> commitLink <> text " (" <> timeElement displayTimestamp date <>
                                  text ") — showing last revision before deletion" <> extraLinksHtml [] <> text "."
                                )
                          in renderMarkdownDoc False "Repository file (deleted)" path banner content
                        Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Just (HistoryRevision sha date subject) -> do
                      blobRes <- readGitMarkdownBlob repo sha path
                      case blobRes of
                        Right content ->
                          let commitLink = el "a" [class_ "commit-ref-link", href_ ("/commit/" <> sha), title_ subject]
                                (el "code" [] (text (Text.take 8 sha)))
                              banner = fileNotice "warn"
                                ( text "Not in working tree — showing last committed revision from " <> commitLink <>
                                  text " (" <> timeElement displayTimestamp date <> text ")" <> extraLinksHtml [] <> text "."
                                )
                          in renderMarkdownDoc False "Repository file (Git history)" path banner content
                        Left _ -> renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
                    Nothing ->
                      renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo
 where
  fileNotice kind bodyHtml =
    el "aside" [class_ ("file-notice file-notice-" <> kind), role_ "note"] bodyHtml
  renderFallbackSuggestions workspace0 renderWith path exactDoc branchMatches historyMatch matchingWorktrees sameNameDocs sameNameRepo = do
    let sections = concat
          [ case exactDoc of
              Just (docId, docTitle) ->
                [ el "section" [class_ "file-fallback-card"]
                    ( el "h2" [] (text "Found in Gremlin project memory") <>
                      el "ul" [class_ "file-fallback-list"]
                        ( el "li" [] $
                            el "a" [href_ ("/doc/" <> urlComponent docId)]
                              (el "strong" [] (text docTitle) <> text " " <> el "code" [] (text ("gremlin:/" <> path)))
                        )
                    )
                ]
              Nothing -> []
          , if null matchingWorktrees then [] else
              [ el "section" [class_ "file-fallback-card"]
                  ( el "h2" [] (text ("Found in sibling worktree" <> if length matchingWorktrees == 1 then "" else "s")) <>
                    el "ul" [class_ "file-fallback-list"]
                      ( foldMap (\wt ->
                          let branchLabel = maybe "detached HEAD" (\b -> "branch " <> b) (worktreeBranch wt)
                          in el "li" [] $
                               el "a" [href_ ("/file?path=" <> urlComponent path <> "&worktree=" <> urlComponent (worktreeKey wt))]
                                 (el "strong" [] (text (worktreeLabel wt)) <> text " " <> el "code" [] (text branchLabel)))
                          matchingWorktrees
                      )
                  )
              ]
          , if null branchMatches then [] else
              [ el "section" [class_ "file-fallback-card"]
                  ( el "h2" [] (text "Found on other local branches") <>
                    el "ul" [class_ "file-fallback-list"]
                      ( foldMap (\(b, sha) ->
                          el "li" [] $
                            el "a" [href_ ("/file?path=" <> urlComponent path <> "&ref=" <> urlComponent b)]
                              (el "strong" [] (text b) <> text " " <> el "code" [] (text (Text.take 8 sha))))
                          (take 10 branchMatches)
                      )
                  )
              ]
          , case historyMatch of
              Just (HistoryRenamed sha _ _ newPath) ->
                [ el "section" [class_ "file-fallback-card"]
                    ( el "h2" [] (text "Moved in Git history") <>
                      el "ul" [class_ "file-fallback-list"]
                        ( el "li" [] $
                            el "a" [href_ ("/file?path=" <> urlComponent newPath)] (el "code" [] (text newPath)) <>
                            text " (renamed in " <>
                            el "a" [href_ ("/commit/" <> sha)] (el "code" [] (text (Text.take 8 sha))) <>
                            text ")"
                        )
                    )
                ]
              _ -> []
          , if null sameNameRepo && null sameNameDocs then [] else
              [ el "section" [class_ "file-fallback-card"]
                  ( el "h2" [] (text "Files with the same name") <>
                    el "ul" [class_ "file-fallback-list"]
                      ( foldMap (\p -> el "li" [] (el "a" [href_ ("/file?path=" <> urlComponent p)] (el "code" [] (text p)))) (take 10 sameNameRepo) <>
                        foldMap (\(did, dp, dt) ->
                          el "li" [] $
                            el "a" [href_ ("/doc/" <> urlComponent did)]
                              (el "strong" [] (text dt) <> text " " <> el "code" [] (text dp))) (take 10 sameNameDocs)
                      )
                  )
              ]
          ]
    pure $ if null sections
      then renderWith workspace0 status404 "File not found" $
        breadcrumb "/docs" "Documents" <>
        emptyState False "File not found"
          ( el "code" [] (text path) <>
            text " was not found in this repository or project memory."
          )
      else renderWith workspace0 status200 (lastPathPart path <> " (not in checkout)") $
        breadcrumb "/docs" "Documents" <>
        el "header" [class_ "record-header"]
          ( el "div" [class_ "record-title"]
              ( el "p" [class_ "eyebrow"] (text "Not in current checkout") <>
                el "h1" [] (text (lastPathPart path))
              ) <>
            el "p" [class_ "record-meta"] (el "code" [] (text path))
          ) <>
        mconcat sections

commitPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Text -> IO Response
commitPage repos repo database leases refs markdown revisionRef repositoryId rawSha = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace0 <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  branches <- listLocalBranches repo
  let sha = Text.toLower (Text.strip rawSha)
      validSha = Text.length sha >= 7 && Text.length sha <= 40 && Text.all isHexDigit sha
      renderWith ws status title = html status . page revision repositoryId title repos repo ws (NavCommitDetail sha branches)
      notFound = renderWith workspace0 status404 "Commit not found" $
        breadcrumb "/commits" "Commits" <>
        emptyState False "Commit not found"
          (text "No source commit matching " <> el "code" [] (text rawSha) <> text " exists in this repository.")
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
                              el "a" [class_ "btn-secondary", href_ commitUrl, target_ "_blank", rel_ "noreferrer"]
                                (text ("Open on " <> forgeName <> " ↗"))
                            Nothing -> mempty
                          Left _ -> mempty
                        parentHtml = whenHtml (not (null parents)) $
                          el "span" []
                            ( text "Parents " <>
                              intercalateHtml (text " ")
                                [ el "a" [class_ "commit-ref-link", href_ ("/commit/" <> p), title_ ("Parent commit " <> p)]
                                    (el "code" [] (text (Text.take 10 p)))
                                | p <- parents
                                ]
                            )
                        bodyHtml = whenHtml (not (Text.null bodyText)) $
                          el "article" [class_ "markdown paper"]
                            (renderWorkspaceMarkdownAt 2 workspace Nothing bodyText)
                        statHtml = whenHtml (not (Text.null statText)) $
                          detailSection "Changed files"
                            (el "pre" [class_ "commit-stat"] (el "code" [] (text statText)))
                        diffHtml = whenHtml (not (Text.null (Text.strip patchText))) $
                          detailSection "Diff"
                            ( el "pre" [class_ "commit-diff"] (el "code" [] (renderDiffHtml patchText)) <>
                              whenHtml truncated
                                ( el "p" [class_ "muted-cell"]
                                    ( text "Diff truncated at 256 KB. Run " <>
                                      el "code" [] (text ("git show " <> Text.take 12 fullSha)) <>
                                      text " locally for the complete patch."
                                    )
                                )
                            )
                    pure $ renderWith workspace status200 (Text.take 10 fullSha <> " · " <> subject) $
                      breadcrumb "/commits" "Commits" <>
                      el "header" [class_ "record-header commit-header"]
                        ( el "div" [class_ "record-title"]
                            ( el "p" [class_ "eyebrow"] (text "Git commit") <>
                              el "h1" [] (text subject)
                            ) <>
                          el "div" [class_ "record-status"] forgeLink <>
                          el "p" [class_ "record-meta"]
                            ( el "span" [class_ "id-with-copy"]
                                (el "code" [] (text fullSha) <> copyButton fullSha "Copy full commit SHA") <>
                              el "span" [] (text authorName) <>
                              timeElement displayTimestamp authorDate <>
                              parentHtml
                            )
                        ) <>
                      bodyHtml <>
                      backlinksSectionHtml "commit" fullSha commitBacklinks commitFileMentions commitConvMentions <>
                      statHtml <> diffHtml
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

renderDiffHtml :: Text -> Html
renderDiffHtml = foldMap styleLine . Text.lines
 where
  styleLine line
    | "+++" `Text.isPrefixOf` line || "---" `Text.isPrefixOf` line || "diff --git " `Text.isPrefixOf` line =
        el "span" [class_ "diff-line diff-meta"] (text line)
    | "@@" `Text.isPrefixOf` line =
        el "span" [class_ "diff-line diff-hunk"] (text line)
    | "+" `Text.isPrefixOf` line =
        el "span" [class_ "diff-line diff-add"] (text line)
    | "-" `Text.isPrefixOf` line =
        el "span" [class_ "diff-line diff-del"] (text line)
    | otherwise =
        el "span" [class_ "diff-line diff-ctx"] (text (if Text.null line then " " else line))

documentsPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> Request -> IO Response
documentsPage repos repo database leases refs markdown revisionRef repositoryId request = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  let needle = filterQuery (requestFilters request)
      activeScope = mfilter (`elem` ["memory", "repo"]) (Text.strip <$> queryText "scope" request)
      matches doc = case needle of
        Nothing -> True
        Just value ->
          Text.toLower value `Text.isInfixOf` Text.toLower (wdsPath doc <> " " <> wdsTitle doc)
      memory = filter matches (workspaceDocuments workspace)
      files = filter matches (repositoryMarkdownRows (workspaceRepositoryMarkdown workspace))
      showMemory = activeScope /= Just "repo"
      showRepo = activeScope /= Just "memory"
      total = (if showMemory then length memory else 0) + (if showRepo then length files else 0)
      section heading note rows route =
        let expandDefault = isJust needle || length rows <= 40
            controls = whenHtml (length rows > 1) $
              el "div" [class_ "tree-controls"]
                ( el "button" [type_ "button", class_ "tree-toggle-btn", data_ "tree-action" "expand"] (text "Expand all") <>
                  el "button" [type_ "button", class_ "tree-toggle-btn", data_ "tree-action" "collapse"] (text "Collapse all")
                )
        in el "section" [class_ "document-section"]
             ( el "div" [class_ "section-heading-row"]
                 ( el "div" [class_ "section-heading"]
                     (el "h2" [] (text heading) <> el "span" [] (ttext (length rows))) <>
                   controls
                 ) <>
               el "p" [class_ "section-note"] (text note) <>
               documentTree expandDefault route rows
             )
      baseTitle = case activeScope of
        Just "memory" -> "Project memory"
        Just "repo" -> "Repository Markdown"
        _ -> "Documents"
      title = baseTitle <> maybe "" (\value -> " matching “" <> value <> "”") needle
      hiddenFields = [("scope", s) | Just s <- [activeScope]]
      clearHref = maybe "/docs" (\s -> "/docs?scope=" <> urlComponent s) activeScope
      content =
        el "div" [class_ "workspace-heading workspace-heading-row"]
          ( el "div" []
              ( el "p" [class_ "eyebrow"] (text (repositoryName repo)) <>
                el "h1" [] (text title)
              ) <>
            el "a" [class_ "btn-primary new-doc-btn", href_ "/docs/new"] (text "+ New doc")
          ) <>
        listFilter repositoryId "/docs" hiddenFields needle "Filter by title or path" <>
        maybeHtml needle (const $
          el "p" [class_ "result-summary"]
            ( text (tshow total <> if total == 1 then " matching document" else " matching documents") <>
              text " · " <> el "a" [href_ clearHref] (text "Clear filter")
            )) <>
        (if isJust needle && total == 0
          then emptyState False "No matching documents"
            (text "Try part of a title or path. " <> el "a" [href_ clearHref] (text "Clear filter"))
          else whenHtml showMemory (section "Project memory" "Markdown documents stored in Gremlin." memory "/doc/") <>
            whenHtml showRepo (section "Repository Markdown" "Tracked and unignored Markdown files in this checkout."
              files "/file?path="))
  pure (html status200 (page revision repositoryId title repos repo workspace (NavDocuments activeScope) content))

notFoundPage :: [WatchedRepoView] -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IORef Revisions -> Text -> IO Response
notFoundPage repos repo database leases refs markdown revisionRef repositoryId = do
  revision <- pageRevision revisionRef (Just repositoryId)
  workspace <- loadWorkspace repo repositoryId database leases refs markdown noFilters
  pure $ html status404 $ page revision repositoryId "Page not found" repos repo workspace NavRecord $
    breadcrumb "/" "Open work" <>
    emptyState False "Page not found" (text "This address is not part of the Gremlin workspace.")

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
  , workspaceSecretCount :: !Int
  , workspaceHasCommits :: !Bool
  , workspaceConversationsEnabled :: !Bool
  , workspaceConversationCount :: !Int
  , workspaceConfig :: !RepoConfig
  , workspaceHealthGraph :: !HealthGraph
  , workspaceHealthReport :: !HealthReport
  , workspaceUnblocks :: !(Map.Map Text Int)
  , workspaceBlockerCounts :: !(Map.Map Text Int)
  , workspaceCommentCounts :: !(Map.Map Text Int)
  }

-- Navigation counts honor the dashboard's filters so they match its listing.
loadWorkspace :: Repository -> Text -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IssueFilters -> IO Workspace
loadWorkspace repo repositoryId database leases refs repositoryMarkdown filters = do
  convCfg <- loadConversationConfig
  let convsEnabled = isRepoConversationsEnabled convCfg repositoryId
  convCount <- if convsEnabled
    then loadTopLevelConversationCountWithConfig convCfg Nothing repositoryId
    else pure 0
  loadWorkspaceWithConvCount (convsEnabled, convCount) repo database leases refs repositoryMarkdown filters

loadWorkspaceWithConvCount :: (Bool, Int) -> Repository -> Database -> [LiveLease] -> [(Text, Text)] -> [Text] -> IssueFilters -> IO Workspace
loadWorkspaceWithConvCount (convsEnabled, convCount) repo database leases refs repositoryMarkdown filters = do
  WebWorkspaceBase {..} <- loadWebWorkspaceBase database
  cfg <- loadRepoConfig database
  hasCommits <- repoHasCommits repo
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
    , workspaceSecretCount = wwbSecretCount
    , workspaceHasCommits = hasCommits
    , workspaceConversationsEnabled = convsEnabled
    , workspaceConversationCount = convCount
    , workspaceConfig = cfg
    , workspaceHealthGraph = graph
    , workspaceHealthReport = report
    , workspaceUnblocks = unblocks
    , workspaceBlockerCounts = blockerCounts
    , workspaceCommentCounts = wwbCommentCounts
    }


backlinksSection :: Text -> Text -> [BacklinkItem] -> [FileMention] -> [ConversationMention] -> Text
backlinksSection targetType targetId items fileMentions convMentions =
  renderHtml (backlinksSectionHtml targetType targetId items fileMentions convMentions)

backlinksSectionHtml :: Text -> Text -> [BacklinkItem] -> [FileMention] -> [ConversationMention] -> Html
backlinksSectionHtml _ _ [] [] [] = mempty
backlinksSectionHtml targetType targetId items fileMentions convMentions =
  let total = length items + length fileMentions + length convMentions
      renderCapped groupKey renderFn xs =
        let (shown, rest) = splitAt 3 xs
            restHtml = whenHtml (not (null rest)) $
              el "details" [class_ "backlink-more", data_ "live-key" ("backlinks-more-" <> groupKey)]
                ( el "summary" []
                    ( el "span" [class_ "more-closed"] (text ("Show " <> tshow (length rest) <> " more…")) <>
                      el "span" [class_ "more-open"] (text "Show fewer")
                    ) <>
                  el "ul" [class_ "backlink-list"] (foldMap renderFn rest)
                )
        in el "ul" [class_ "backlink-list"] (foldMap renderFn shown) <> restHtml
      renderGroup groupKey heading renderFn xs = whenHtml (not (null xs)) $
        el "details" [class_ "backlink-group", boolAttr "open" True, data_ "live-key" ("backlinks-group-" <> groupKey)]
          ( el "summary" [class_ "backlink-subhead"]
              ( el "span" [class_ "backlink-chevron", aria_ "hidden" "true"] mempty <>
                text (heading <> " ") <> el "b" [] (ttext (length xs))
              ) <>
            renderCapped groupKey renderFn xs
          )
      gremlinList = renderGroup "gremlin" "Issues & documents" renderBacklink items
      fileList = renderGroup "files" "Repository files" renderFileMention fileMentions
      convList = renderGroup "convs" "Agent conversations" renderConvMention convMentions
  in el "section" [class_ "detail-section backlinks-section", id_ "backlinks", data_ "live-key" "backlinks-section"]
       ( el "h2" [] (text "Mentioned in " <> el "b" [] (ttext total)) <>
         gremlinList <> fileList <> convList
       )
 where
  renderBacklink (IssueBacklink blIssueId blIssueTitle blIssueStatus blIssueArchived blOrigin blSnippet blUpdatedAt) =
    let href = issueBacklinkHref blIssueId blOrigin
        archBadge = whenHtml blIssueArchived (el "span" [class_ "status status-archived"] (text "Archived"))
        whereTxt = issueBacklinkWherePhrase blOrigin
    in el "li" [class_ "backlink-item"]
         ( el "div" [class_ "backlink-top"]
             ( el "a" [class_ "backlink-link", href_ href]
                 (statusBadge blIssueStatus <> archBadge <> el "strong" [] (text blIssueTitle)) <>
               el "span" [class_ "backlink-meta"]
                 ( el "code" [] (text (Text.take 8 blIssueId)) <>
                   text (" · " <> whereTxt <> " · ") <>
                   timeElement displayDate blUpdatedAt
                 )
             ) <>
           whenHtml (not (Text.null blSnippet)) (el "p" [class_ "backlink-snippet"] (text blSnippet))
         )
  renderBacklink (DocBacklink blDocId blDocPath blDocTitle blWhere blSnippet blUpdatedAt) =
    el "li" [class_ "backlink-item"]
      ( el "div" [class_ "backlink-top"]
          ( el "a" [class_ "backlink-link", href_ ("/doc/" <> urlComponent blDocId)]
              (el "span" [class_ "status status-backlog"] (text "Doc") <> el "strong" [] (text blDocTitle)) <>
            el "span" [class_ "backlink-meta"]
              ( el "code" [] (text blDocPath) <>
                text (" · " <> blWhere <> " · ") <>
                timeElement displayDate blUpdatedAt
              )
          ) <>
        whenHtml (not (Text.null blSnippet)) (el "p" [class_ "backlink-snippet"] (text blSnippet))
      )
  renderFileMention FileMention {..} =
    let locText = fileMentionPath <> ":" <> tshow fileMentionLineNo
        cntMeta = if fileMentionCount > 1 then " · " <> tshow fileMentionCount <> " mentions" else ""
        headHtml = if isRepoMarkdownPath fileMentionPath
          then el "a" [class_ "backlink-link", href_ ("/file?path=" <> urlComponent fileMentionPath)]
                 (el "span" [class_ "status status-ready"] (text "Doc") <> el "strong" [] (text fileMentionPath))
          else let badgeText = if fileMentionTier == TierProse then "Text" else "Code"
               in el "span" [class_ "backlink-file-label"]
                    ( el "span" [class_ "status status-backlog"] (text badgeText) <>
                      el "code" [] (text locText) <>
                      copyButton locText "Copy file path and line"
                    )
        metaHtml = el "span" [class_ "backlink-meta"] (text ("line " <> tshow fileMentionLineNo <> cntMeta))
    in el "li" [class_ "backlink-item"]
         ( el "div" [class_ "backlink-top"] (headHtml <> metaHtml) <>
           whenHtml (not (Text.null fileMentionSnippet))
             (el "p" [class_ "backlink-snippet"] (el "code" [] (text fileMentionSnippet)))
         )
  renderConvMention ConversationMention {..} =
    let srcLabel = conversationSourceLabel cmSource
        srcCls = "conv-badge conv-src-" <> cmSource
        runBadge = whenHtml (cmStatus == "running") $
          el "span" [class_ "card-chip chip-claim"] (el "span" [class_ "claim-dot"] mempty <> text "Running")
        pinBadge = whenHtml cmPinned (el "span" [class_ "status status-impact"] (text "Pinned"))
        archBadge = whenHtml cmArchived (el "span" [class_ "status status-archived"] (text "Archived"))
        branchHtml = fmap (\b -> el "code" [] (text b)) cmGitBranch
        cntHtml = whenHtml (cmMentionCount > 1) (text (" · " <> tshow cmMentionCount <> " mentions"))
        datesTip = Text.intercalate " · " $
          [ "Created " <> displayTimestamp t | Just t <- [cmCreatedAt] ] <>
          [ "Last messaged " <> displayTimestamp t | Just t <- [cmLastMessagedAt] ] <>
          [ "Last opened " <> displayTimestamp t | Just t <- [cmLastOpenedAt] ]
        dateHtml = fmap (\t -> el "span" [title_ datesTip] (timeElement displayDate t))
          (cmLastMessagedAt `orElse` cmCreatedAt)
        targetQuery = "target_type=" <> urlComponent targetType <> "&target_id=" <> urlComponent targetId
        convHref cid extra = "/conversation/" <> urlComponent cmSource <> "/" <> urlComponent cid <>
          "?" <> targetQuery <> extra <> "#match"
        rootMentions = cmMatchConvId == cmConvId
        -- When only a subagent mentioned the target, show the path from the parent to that subagent.
        -- The parent link opens where it launched the branch; the subagent link opens the mention.
        titleHtml
          | rootMentions =
              el "a" [class_ "backlink-link", href_ (convHref cmConvId "")] (el "strong" [] (text cmTitle))
          | otherwise =
              el "a"
                [ class_ "backlink-link backlink-parent"
                , href_ (convHref cmConvId ("&launched=" <> urlComponent cmMatchConvId))
                , title_ "Open where this conversation launched the subagent"
                ]
                (text cmTitle) <>
              el "span" [class_ "backlink-path-sep", aria_ "hidden" "true"] (text "›") <>
              el "a" [class_ "backlink-link", href_ (convHref cmMatchConvId ""), title_ "Subagent"]
                (el "span" [class_ "conv-subagent-tag"] (text "Subagent") <> el "strong" [] (text cmMatchTitle))
        otherSubagents = filter ((/= cmMatchConvId) . clConvId) cmSubagents
        subagentsHtml = whenHtml (not (null otherSubagents)) $
          let n = length otherSubagents
              label = "Also mentioned by " <> tshow n <> (if rootMentions then "" else " other") <>
                (if n == 1 then " subagent" else " subagents")
          in el "details" [class_ "backlink-subagents", data_ "live-key" ("backlink-subagents-" <> cmSource <> "-" <> cmConvId)]
               ( el "summary" [] (text label) <>
                 el "ul" []
                   ( foldMap (\ConversationLink {..} ->
                       el "li" []
                         ( el "a" [href_ (convHref clConvId "")] (text clTitle) <>
                           maybeHtml clLastMessagedAt (\t ->
                             text " " <> el "span" [class_ "backlink-meta"] (timeElement displayDate t))
                         )) otherSubagents
                   )
               )
        openAppBtn = foldMap (\(lbl, deepUrl) ->
          el "a" [class_ "open-app-btn", href_ deepUrl, title_ ("Open in " <> lbl)]
            (text ("Open in " <> lbl <> " ↗"))) cmAppLinks
        resumeHtml = maybeHtml cmResumeCommand (\cmd -> copyButton cmd ("Copy resume command: " <> cmd))
        itemCls = "backlink-item" <> if cmArchived then " backlink-archived" else ""
        metaLine = intercalateHtml (text " · ") (catMaybes [branchHtml, dateHtml]) <> cntHtml
    in el "li" [class_ itemCls]
         ( el "div" [class_ "backlink-top"]
             ( el "span" [class_ "backlink-conv-title"]
                 ( el "span" [class_ srcCls] (text srcLabel) <>
                   runBadge <> pinBadge <> archBadge <> titleHtml <> openAppBtn <> resumeHtml
                 ) <>
               el "span" [class_ "backlink-meta"] metaLine
             ) <>
           whenHtml (not (Text.null cmSnippet)) (el "p" [class_ "backlink-snippet"] (text cmSnippet)) <>
           subagentsHtml
         )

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
  convCfg <- loadConversationConfig
  let convsEnabled = isRepoConversationsEnabled convCfg repositoryId
      (srcPart, restPart) = Text.breakOn "/" rawRoute
      convIdPart = Text.drop 1 restPart
      maybeTarget = case (maybeTType, maybeTId) of
        (Just tt, Just tid) | not (Text.null tt) && not (Text.null tid) -> Just (tt, tid)
        _ -> Nothing
      backBreadcrumb = case maybeTarget of
        Just ("issue", iid) -> breadcrumb ("/issue/" <> urlComponent iid) ("Issue " <> Text.take 8 iid)
        Just ("doc", did) -> breadcrumb ("/doc/" <> urlComponent did) ("Document " <> Text.take 8 did)
        Just ("commit", sha) -> breadcrumb ("/commit/" <> urlComponent sha) ("Commit " <> Text.take 10 sha)
        _ -> breadcrumb "/conversations" "Agent conversations"
  if Text.null srcPart || Text.null convIdPart
    then do
      convStats <- if convsEnabled
        then loadConversationStatsWithConfig convCfg Nothing repositoryId
        else pure emptyConversationIndexStats
      workspace0 <- loadWorkspaceWithConvCount (convsEnabled, cisTotalConversations convStats)
        repo database leases refs markdown noFilters
      let renderWith ws status title = html status . page revision repositoryId title repos repo ws (NavConversationDetail convIdPart convStats)
      pure $ renderWith workspace0 status404 "Conversation not found" $
        backBreadcrumb <> emptyState False "Conversation not found" (text "No valid conversation route was requested.")
    else do
      (convStats, detailRes) <- loadConversationDetailAndStatsWithConfig convCfg Nothing repositoryId srcPart convIdPart maybeTarget
        (mfilter (not . Text.null) maybeLaunched) showAll
      workspace0 <- loadWorkspaceWithConvCount (convsEnabled, cisTotalConversations convStats)
        repo database leases refs markdown noFilters
      let renderWith ws status title = html status . page revision repositoryId title repos repo ws (NavConversationDetail convIdPart convStats)
      case detailRes of
        Left err -> pure $ renderWith workspace0 status404 "Conversation not found" $
          backBreadcrumb <> emptyState False "Conversation not found" (text err)
        Right ConversationDetail {..} -> do
          let totalTurns = length cdTurns
              matchedSet = Set.fromList cdMatchedTurnIndices
              maxDefaultTurns = 40
              -- Window around the matching turn(s) when focused, or show the latest turns for long transcripts unless ?all=1.
              (hiddenBefore, visibleTurns, hiddenAfter) =
                if showAll
                  then (0, cdTurns, 0)
                  else if null cdMatchedTurnIndices
                    then if totalTurns > maxDefaultTurns
                      then (totalTurns - maxDefaultTurns, drop (totalTurns - maxDefaultTurns) cdTurns, 0)
                      else (0, cdTurns, 0)
                    else if totalTurns <= 3 && not cdWindowClippedBefore && not cdWindowClippedAfter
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
              hasMatchAnchor = isJust maybeTarget || isJust cdLaunchFocus || not (null cdMatchedTurnIndices)
              allHref = baseHref <> (if "?" `Text.isInfixOf` baseHref then "&all=1" else "?all=1") <>
                if hasMatchAnchor then "#match" else ""
              focusHref = baseHref
              childTitles = Map.fromList [(clConvId c, clTitle c) | c <- cdChildren]
              -- Each ancestor links to the turn where it launched the next conversation on the path.
              lineageHtml = whenHtml (not (null cdLineage)) $
                let nextHops = [(clConvId c, clTitle c) | c <- drop 1 cdLineage] <> [(cdConvId, cdTitle)]
                in el "nav" [class_ "conv-lineage", aria_ "label" "Subagent lineage"]
                     ( el "span" [class_ "conv-lineage-label"] (text "Launched from") <>
                       foldMap (\(ConversationLink {..}, (nextId, nextTitle)) ->
                         el "a" [href_ (launchHref clConvId nextId), title_ ("Open the turn that launched " <> nextTitle)] (text clTitle) <>
                         el "span" [class_ "conv-lineage-sep", aria_ "hidden" "true"] (text "›")) (zip cdLineage nextHops) <>
                       el "span" [class_ "conv-lineage-current", aria_ "current" "page"] (text cdTitle)
                     )
              childrenHtml = whenHtml (not (null cdChildren)) $
                let n = length cdChildren
                in el "details" [class_ "conv-children", data_ "live-key" "conv-children", boolAttr "open" (n <= 5)]
                     ( el "summary" []
                         (text ((if n == 1 then "1 subagent" else tshow n <> " subagents") <> " launched here")) <>
                       el "ul" []
                         ( foldMap (\ConversationLink {..} ->
                             el "li" []
                               ( el "a" [class_ "conv-child-link", href_ (childHref clConvId)] (text clTitle) <>
                                 whenHtml (clStatus == "running")
                                   (el "span" [class_ "card-chip chip-claim"] (el "span" [class_ "claim-dot"] mempty <> text "Running")) <>
                                 maybeHtml clLastMessagedAt (\t -> el "span" [class_ "conv-child-meta"] (timeElement displayDate t)) <>
                                 el "a" [class_ "conv-launch-link", href_ (launchHref cdConvId clConvId)] (text "Launch point")
                               )) cdChildren
                         )
                     )
              launchedHtml cids = foldMap (\cid ->
                el "div" [class_ "conv-launched"]
                  ( el "span" [] (text "Launched subagent") <>
                    el "a" [href_ (childHref cid)] (text (Map.findWithDefault cid cid childTitles <> " →"))
                  )) cids
              matchPill = if isJust cdLaunchFocus then "Launch point" else "Mention match"
              openBtn = case cdAppLinks of
                [] -> mempty
                ((lbl, u) : rest) ->
                  el "a" [class_ "btn-primary", href_ u] (text ("Open in " <> lbl <> " ↗")) <>
                  foldMap (\(rLbl, rUrl) ->
                    el "a" [class_ "btn-secondary", href_ rUrl] (text ("Open in " <> rLbl <> " ↗"))) rest
              resumeBtn = maybeHtml cdResumeCommand $ \cmd ->
                el "div" [class_ "conv-actions"] $
                  el "button" [type_ "button", class_ "btn-secondary copy-btn conv-copy-btn", data_ "copy" cmd, title_ "Copy CLI resume command"]
                    (text "Copy: " <> el "code" [] (text cmd))
              statusBadges =
                whenHtml (cdStatus == "running")
                  (el "span" [class_ "card-chip chip-claim"] (el "span" [class_ "claim-dot"] mempty <> text "Running")) <>
                whenHtml cdPinned (el "span" [class_ "status status-impact"] (text "Pinned")) <>
                whenHtml cdArchived (el "span" [class_ "status status-archived"] (text "Archived"))
              metaItems =
                el "span" [class_ "id-with-copy"]
                  (el "code" [] (text cdConvId) <> copyButton cdConvId "Copy conversation ID") <>
                maybeHtml cdGitBranch (\b -> el "span" [] (text "Branch " <> el "code" [] (text b))) <>
                maybeHtml cdModel (\m -> el "span" [] (text "Model " <> el "code" [] (text m))) <>
                maybeHtml cdCreatedAt (\t -> el "span" [] (text "Created " <> timeElement displayTimestamp t)) <>
                maybeHtml cdLastMessagedAt (\t -> el "span" [] (text "Last messaged " <> timeElement displayTimestamp t)) <>
                maybeHtml cdLastOpenedAt (\t -> el "span" [] (text "Last opened " <> timeElement displayTimestamp t)) <>
                el "span" [] (text (if cdWindowClippedBefore || cdWindowClippedAfter
                  then "Showing " <> tshow (length visibleTurns) <> if length visibleTurns == 1 then " turn" else " turns"
                  else tshow totalTurns <> if totalTurns == 1 then " turn" else " turns"))
              ellipsisBar clipped count dirLabel =
                whenHtml (clipped || count > 0) $
                  let labelTxt = if clipped
                        then (if dirLabel == "earlier" then "Earlier turns" else "Later turns")
                        else tshow count <> " " <> dirLabel <> " " <> (if count == 1 then "turn" else "turns")
                  in el "a" [class_ "conv-ellipsis", href_ allHref]
                       ( el "span" [] (text "…") <>
                         el "strong" [] (text labelTxt) <>
                         el "small" [] (text "Show full conversation")
                       )
              focusBar =
                if showAll && not (null cdMatchedTurnIndices) && totalTurns > 3
                  then el "div" [class_ "conv-view-bar"]
                    ( el "span" [] (text ("Showing all " <> tshow totalTurns <> " turns")) <>
                      el "a" [class_ "btn-secondary", href_ focusHref] (text "Focus matching turn")
                    )
                  else if showAll && null cdMatchedTurnIndices && totalTurns > maxDefaultTurns
                    then el "div" [class_ "conv-view-bar"]
                      ( el "span" [] (text ("Showing all " <> tshow totalTurns <> " turns")) <>
                        el "a" [class_ "btn-secondary", href_ focusHref] (text "Show latest turns")
                      )
                    else mempty
              renderTurn ConversationTurn {..} =
                let isMatch = Set.member ctIndex matchedSet
                    isFirstMatch = isMatch && Just ctIndex == listToMaybe cdMatchedTurnIndices
                    turnCls = "conv-turn" <> if isMatch then " conv-turn-match" else ""
                    userHtml = maybeHtml ctUserPrompt $ \uTxt ->
                      let (msgCls, speakerLabel, metaChip) = case ctTriggerKind of
                            "task-notification" ->
                              ( "conv-msg conv-msg-notify"
                              , "Task notification"
                              , maybeHtml ctTriggerMeta (\m -> el "span" [class_ "conv-notify-meta"] (text m))
                              )
                            "command" ->
                              ("conv-msg conv-msg-notify", "Command", mempty)
                            _ ->
                              ("conv-msg conv-msg-user", "User", mempty)
                      in el "div" [class_ msgCls]
                           ( el "header" []
                               ( el "strong" [] (text speakerLabel) <>
                                 metaChip <>
                                 maybeHtml ctUserAt (timeElement displayTimestamp)
                               ) <>
                             el "div" [class_ "markdown"] (renderWorkspaceMarkdownAt 3 workspace Nothing uTxt)
                           )
                    traceCountParts =
                      [ tshow (length ctThoughts) <> (if length ctThoughts == 1 then " thought" else " thoughts") | not (null ctThoughts) ] <>
                      [ tshow (length ctToolCalls) <> (if length ctToolCalls == 1 then " tool call" else " tool calls") | not (null ctToolCalls) ]
                    traceHtml = whenHtml (not (null ctThoughts && null ctToolCalls)) $
                      el "details" [class_ "conv-trace"]
                        ( el "summary" [] (text (Text.intercalate " · " traceCountParts)) <>
                          el "div" [class_ "conv-trace-body"]
                            ( foldMap (\th ->
                                el "div" [class_ "conv-thought"]
                                  (el "span" [class_ "conv-trace-label"] (text "Thought") <> el "pre" [] (text th))) ctThoughts <>
                              foldMap (\(nm, body) ->
                                el "div" [class_ "conv-tool"]
                                  (el "span" [class_ "conv-trace-label"] (text nm) <> el "pre" [] (text body))) ctToolCalls
                            )
                        )
                    ansHtml = maybeHtml ctAssistantAnswer $ \aTxt ->
                      el "div" [class_ "conv-msg conv-msg-assistant"]
                        ( el "header" []
                            ( el "strong" [] (text srcLabel) <>
                              maybeHtml ctAssistantAt (timeElement displayTimestamp)
                            ) <>
                          el "div" [class_ "markdown"] (renderWorkspaceMarkdownAt 3 workspace Nothing aTxt)
                        )
                in el "section" ([class_ turnCls] <> whenAttr isFirstMatch (id_ "match"))
                     ( el "div" [class_ "conv-turn-label"]
                         ( text ("Turn " <> tshow ctIndex) <>
                           whenHtml isMatch (text " · " <> el "span" [class_ "conv-match-pill"] (text matchPill))
                         ) <>
                       userHtml <> traceHtml <> launchedHtml ctLaunched <> ansHtml
                     )
              turnsHtml = if null visibleTurns
                then emptyState False "No readable turns found" (text "No messages found in this transcript.")
                else focusBar <> ellipsisBar cdWindowClippedBefore hiddenBefore "earlier" <>
                     foldMap renderTurn visibleTurns <>
                     ellipsisBar cdWindowClippedAfter hiddenAfter "later"
          pure $ renderWith workspace status200 cdTitle $
            backBreadcrumb <> lineageHtml <>
            el "header" [class_ "record-header"]
              ( el "div" [class_ "record-title"]
                  ( el "p" [class_ "eyebrow"]
                      ( el "span" [class_ srcCls] (text srcLabel) <>
                        text (if cdIsSubagent then " Subagent" else " Conversation")
                      ) <>
                    el "h1" [] (text cdTitle)
                  ) <>
                el "div" [class_ "record-status"] (statusBadges <> openBtn) <>
                el "p" [class_ "record-meta"] metaItems <>
                resumeBtn
              ) <>
            childrenHtml <>
            el "div" [class_ "conv-thread"] turnsHtml


page :: Text -> Text -> Text -> [WatchedRepoView] -> Repository -> Workspace -> NavLocation -> Html -> Html
page revision repositoryId title repos repo workspace location content =
  doctype <>
  el "html" [attr "lang" "en"]
    ( el "head" []
        ( voidEl "meta" [attr "charset" "utf-8"] <>
          voidEl "meta" [name_ "viewport", attr "content" "width=device-width,initial-scale=1"] <>
          el "title" [] (text (title <> " · Gremlin")) <>
          voidEl "link" [rel_ "icon", href_ "/assets/gremlin-icon.png?v=2"] <>
          el "script" [src_ "/theme.js"] mempty <>
          voidEl "link" [rel_ "stylesheet", href_ "/assets/editor.css"] <>
          el "style" [] (rawHtml styles) <>
          el "script" [src_ "/live.js", data_ "revision" revision, data_ "repository" repositoryId, boolAttr "defer" True] mempty <>
          el "script" [src_ "/assets/editor.js", boolAttr "defer" True] mempty
        ) <>
      el "body" []
        ( el "a" [class_ "skip-link", href_ "#main"] (text "Skip to workspace") <>
          -- The narrow-screen navigation drawer works without JavaScript via the checkbox,
          -- while live.js wires the accessible button in topbar.
          voidEl "input" [type_ "checkbox", id_ "nav-toggle", class_ "nav-toggle", aria_ "hidden" "true", attr "tabindex" "-1"] <>
          topbar repos repo <>
          el "div" [class_ "app-layout"]
            ( navRail workspace location <>
              sidebar workspace location <>
              el "main" [id_ "main", class_ "workspace"] content
            ) <>
          keyboardHelpDialog <>
          commandPaletteDialog <>
          el "div" [class_ "hover-preview", id_ "hover-preview", role_ "tooltip", boolAttr "hidden" True] mempty
        )
    )

commandPaletteDialog :: Html
commandPaletteDialog =
  el "div" [class_ "cmd-palette", id_ "cmd-palette", role_ "dialog", aria_ "modal" "true", aria_ "label" "Quick jump", boolAttr "hidden" True] $
    el "div" [class_ "cmd-palette-card"]
      ( el "div" [class_ "cmd-palette-input-row"]
          ( el "span" [class_ "cmd-palette-icon", aria_ "hidden" "true"] (text "⌕") <>
            voidEl "input"
              [ id_ "cmd-palette-input"
              , type_ "search"
              , attr "autocomplete" "off"
              , attr "spellcheck" "false"
              , placeholder_ "Jump to issue, doc, file, tag, or commit…"
              , aria_ "label" "Quick jump search"
              ] <>
            el "kbd" [] (text "Esc")
          ) <>
        el "ul" [class_ "cmd-palette-results", id_ "cmd-palette-results", role_ "listbox"] mempty <>
        el "footer" [class_ "cmd-palette-foot"]
          ( el "span" [] (el "kbd" [] (text "↑") <> el "kbd" [] (text "↓") <> text " navigate") <>
            el "span" [] (el "kbd" [] (text "Enter") <> text " open") <>
            el "span" [] (el "kbd" [] (text "⌘") <> el "kbd" [] (text "Enter") <> text " new tab")
          )
      )

keyboardHelpDialog :: Html
keyboardHelpDialog =
  el "div" [class_ "kbd-modal", id_ "kbd-modal", role_ "dialog", aria_ "modal" "true", aria_ "labelledby" "kbd-modal-title", boolAttr "hidden" True] $
    el "div" [class_ "kbd-modal-card"]
      ( el "header" []
          ( el "h2" [id_ "kbd-modal-title"] (text "Keyboard shortcuts") <>
            el "button" [type_ "button", class_ "kbd-close", aria_ "label" "Close keyboard shortcuts"] (text "×")
          ) <>
        el "p" [class_ "kbd-group-label"] (text "Navigation") <>
        el "dl" [class_ "kbd-list"]
          ( kbdRow "Quick jump to issue, doc, file, or commit" (el "kbd" [] (text "⌘P")) <>
            kbdRow "Command & shortcuts palette" (el "kbd" [] (text "⌘K")) <>
            kbdRow "Focus filter input" (el "kbd" [] (text "/")) <>
            kbdRow "Toggle this dialog" (el "kbd" [] (text "?")) <>
            kbdRow "Close dialogs or blur input" (el "kbd" [] (text "Esc"))
          ) <>
        el "p" [class_ "kbd-group-label"] (text "Issues & lists") <>
        el "dl" [class_ "kbd-list"]
          ( kbdRow "Move selection down / up" (el "kbd" [] (text "j") <> text " / " <> el "kbd" [] (text "k")) <>
            kbdRow "Open selected issue" (el "kbd" [] (text "Enter")) <>
            kbdRow "Create a new issue" (el "kbd" [] (text "n")) <>
            kbdRow "Focus comment box" (el "kbd" [] (text "c"))
          ) <>
        el "p" [class_ "kbd-group-label"] (text "Markdown editor") <>
        el "dl" [class_ "kbd-list"]
          ( kbdRow "Save current document or draft" (el "kbd" [] (text "⌘S")) <>
            kbdRow "Toggle Live Preview / Source mode" (el "kbd" [] (text "⌘E"))
          )
      )
 where
  kbdRow desc keys = el "div" [] (el "dt" [] (text desc) <> el "dd" [] keys)

topbar :: [WatchedRepoView] -> Repository -> Html
topbar repos repo =
  el "header" [class_ "topbar"]
    ( el "a" [class_ "brand", href_ "/", aria_ "label" "Gremlin home"]
        ( el "span" [class_ "brand-mark"] (voidEl "img" [src_ "/assets/gremlin-icon.png?v=2", attr "alt" ""]) <>
          el "span" [] (el "strong" [] (text "Gremlin") <> el "small" [] (text (repositoryName repo)))
        ) <>
      repositorySwitcher repos repo <>
      el "div" [class_ "topbar-actions"]
        ( el "button" [type_ "button", class_ "nav-toggle-btn", aria_ "controls" "sidebar", aria_ "expanded" "false"]
            (el "span" [aria_ "hidden" "true"] (text "☰") <> text "Menu") <>
          el "button" [class_ "cmd-palette-btn", type_ "button", aria_ "label" "Quick jump (Cmd+P)", title_ "Quick jump (⌘P) · Commands (⌘K)"]
            (el "span" [] (text "Jump…") <> el "kbd" [] (text "⌘P")) <>
          el "button" [class_ "kbd-help-btn", type_ "button", aria_ "label" "Keyboard shortcuts", title_ "Keyboard shortcuts (? / ⌘K)"]
            (text "?") <>
          el "button" [class_ "theme-toggle", type_ "button", aria_ "label" "Use dark theme", title_ "Use dark theme"]
            (text "☾") <>
          el "p" [class_ "live-indicator", aria_ "label" "Local live view"]
            (el "span" [] mempty <> el "span" [class_ "live-label"] (text "Local live view"))
        )
    )

repositorySwitcher :: [WatchedRepoView] -> Repository -> Html
repositorySwitcher repos current =
  el "details" [class_ "repo-switcher"]
    ( el "summary" []
        ( el "span" [] (text "Repository") <>
          el "strong" [] (text (repositoryName current)) <>
          el "small" [] (text (Text.pack (repositoryRoot current)))
        ) <>
      el "nav" [aria_ "label" "Watched repositories"] (foldMap repositoryLink repos)
    )
 where
  repositoryLink watched =
    let watchedRepoValue = watchedViewRepository watched
        selected = repositoryRoot watchedRepoValue == repositoryRoot current
    in el "a" (whenAttr selected (aria_ "current" "page") <> [href_ ("/select?repo=" <> urlComponent (watchedViewId watched))])
         ( el "strong" [] (text (repositoryName watchedRepoValue)) <>
           el "small" [] (text (Text.pack (repositoryRoot watchedRepoValue)))
         )


railIcon :: Html -> Html
railIcon inner =
  el "svg"
    [ attr "viewBox" "0 0 20 20"
    , attr "width" "18"
    , attr "height" "18"
    , attr "fill" "none"
    , attr "stroke" "currentColor"
    , attr "stroke-width" "1.65"
    , attr "stroke-linecap" "round"
    , attr "stroke-linejoin" "round"
    , aria_ "hidden" "true"
    ]
    inner

iconIssues, iconDocuments, iconSecrets, iconCommits, iconConversations, iconSettings :: Html
iconIssues = railIcon $
  el "circle" [attr "cx" "10", attr "cy" "10", attr "r" "7.25"] mempty <>
  el "circle" [attr "cx" "10", attr "cy" "10", attr "r" "2.2", attr "fill" "currentColor", attr "stroke" "none"] mempty
iconDocuments = railIcon $
  el "path" [attr "d" "M5.5 2.75h6.5l3.5 3.5v11a1 1 0 0 1-1 1h-9a1 1 0 0 1-1-1v-13.5a1 1 0 0 1 1-1z"] mempty <>
  el "path" [attr "d" "M12 2.75v3.5h3.5"] mempty <>
  el "path" [attr "d" "M7.5 10h5"] mempty <>
  el "path" [attr "d" "M7.5 13h5"] mempty
iconSecrets = railIcon $
  el "rect" [attr "x" "4.25", attr "y" "9", attr "width" "11.5", attr "height" "8.25", attr "rx" "1.8"] mempty <>
  el "path" [attr "d" "M6.75 9V6.5a3.25 3.25 0 0 1 6.5 0V9"] mempty <>
  el "circle" [attr "cx" "10", attr "cy" "13.1", attr "r" "1.1", attr "fill" "currentColor", attr "stroke" "none"] mempty
iconCommits = railIcon $
  el "circle" [attr "cx" "10", attr "cy" "10", attr "r" "3.1"] mempty <>
  el "path" [attr "d" "M2.25 10h4.65"] mempty <>
  el "path" [attr "d" "M13.1 10h4.65"] mempty
iconConversations = railIcon $
  el "path" [attr "d" "M4.25 4.25h11.5a1.5 1.5 0 0 1 1.5 1.5v7a1.5 1.5 0 0 1-1.5 1.5H9l-3.75 3v-3H4.25a1.5 1.5 0 0 1-1.5-1.5v-7a1.5 1.5 0 0 1 1.5-1.5z"] mempty <>
  el "path" [attr "d" "M6.75 8h6.5"] mempty <>
  el "path" [attr "d" "M6.75 10.75h4"] mempty
iconSettings = railIcon $
  el "circle" [attr "cx" "10", attr "cy" "10", attr "r" "2.7"] mempty <>
  el "path" [attr "d" "M10 2.5v1.9M10 15.6v1.9M2.5 10h1.9M15.6 10h1.9M4.7 4.7l1.35 1.35M13.95 13.95l1.35 1.35M15.3 4.7l-1.35 1.35M6.05 13.95l-1.35 1.35"] mempty

navRail :: Workspace -> NavLocation -> Html
navRail workspace location =
  el "nav" [class_ "nav-rail", id_ "nav-rail", aria_ "label" "Workspace sections"]
    ( el "div" [class_ "rail-group"]
        ( railBtn PillarIssues "/" "Issues" issuesTooltip iconIssues issueAlertDot <>
          railBtn PillarDocuments "/docs" "Documents" docsTooltip iconDocuments mempty <>
          railBtn PillarSecrets "/secrets" "Secrets" secretsTooltip iconSecrets mempty
        ) <>
      whenHtml (showCommits || showConvs)
        ( el "div" [class_ "rail-divider", role_ "separator"] mempty <>
          el "div" [class_ "rail-group", aria_ "label" "Indexed context"]
            ( whenHtml showCommits (railBtn PillarCommits "/commits" "Commits" "Commits (Git history)" iconCommits mempty) <>
              whenHtml showConvs (railBtn PillarConversations "/conversations" "Conversations" convsTooltip iconConversations mempty)
            )
        ) <>
      el "div" [class_ "rail-group rail-bottom"]
        ( railBtn PillarSettings "/repo" "Settings" "Settings & trust" iconSettings mempty )
    )
 where
  activePillar = navPillar location
  summary = reportSummary (workspaceHealthReport workspace)
  decisionCount = summaryDecisionsWaitingOnUser summary
  totalDocs = length (workspaceDocuments workspace) + length (workspaceRepositoryMarkdown workspace)
  showCommits = workspaceHasCommits workspace || activePillar == PillarCommits
  showConvs = workspaceConversationsEnabled workspace || activePillar == PillarConversations
  issuesTooltip = "Issues (" <> tshow (workspaceOpenIssues workspace) <> " open" <>
    (if decisionCount > 0 then ", " <> tshow decisionCount <> " waiting" else "") <> ")"
  docsTooltip = "Documents (" <> tshow totalDocs <> ")"
  secretsTooltip = "Secrets (" <> tshow (workspaceSecretCount workspace) <> ")"
  convsTooltip = "Agent conversations (" <> tshow (workspaceConversationCount workspace) <> ")"
  issueAlertDot
    | summaryErrors summary > 0 = el "span" [class_ "rail-dot rail-dot-error", aria_ "hidden" "true"] mempty
    | decisionCount > 0 || summaryWarnings summary > 0 = el "span" [class_ "rail-dot rail-dot-warn", aria_ "hidden" "true"] mempty
    | otherwise = mempty
  railBtn pillar href label tip icon dot =
    let isActive = activePillar == pillar
    in el "a"
         ( [class_ "rail-btn", href_ href, title_ tip, aria_ "label" tip] <>
           whenAttr isActive (aria_ "current" "page")
         )
         ( icon <>
           dot <>
           el "span" [class_ "rail-label"] (text label)
         )

sidebar :: Workspace -> NavLocation -> Html
sidebar workspace location =
  el "aside" [class_ "sidebar", id_ "sidebar", aria_ "label" "Repository navigation"] $
    case navPillar location of
      PillarIssues -> issuesSidebar workspace location
      PillarDocuments -> documentsSidebar workspace location
      PillarSecrets -> secretsSidebar location
      PillarCommits -> commitsSidebar location
      PillarConversations -> conversationsSidebar workspace location
      PillarSettings -> settingsSidebar location

sidebarHeader :: Text -> Maybe (Text, Text) -> Html
sidebarHeader heading maybeAction =
  el "div" [class_ "sidebar-header"]
    ( el "span" [class_ "sidebar-pillar-title"] (text heading) <>
      maybeHtml maybeAction (\(href, tip) ->
        el "a" [class_ "sidebar-action-btn", href_ href, title_ tip, aria_ "label" tip] (text "+"))
    )

sidebarLink :: Bool -> Text -> Text -> Text -> Text -> Html
sidebarLink isCurrent href label badgeText badgeClass =
  el "a" ([class_ "nav-link", href_ href] <> whenAttr isCurrent (aria_ "current" "page"))
    ( el "span" [] (text label) <>
      whenHtml (not (Text.null badgeText))
        (el "b" (whenAttr (not (Text.null (Text.strip badgeClass))) (class_ (Text.strip badgeClass))) (text badgeText))
    )

issuesSidebar :: Workspace -> NavLocation -> Html
issuesSidebar workspace location =
  sidebarHeader "Issues" (Just ("/new", "New issue")) <>
  el "nav" [class_ "primary-nav", aria_ "label" "Views"]
    ( sidebarLink (location == NavIssues OpenIssues) (issuesHref OpenIssues filters) "Open work" (tshow (workspaceOpenIssues workspace)) "" <>
      sidebarLink (location == NavDecisions) "/decisions" "Decisions" (tshow decisionCount)
        (if decisionCount > 0 then "nav-badge-warn" else "nav-badge-zero") <>
      sidebarLink (location == NavIssues (StateIssues "backlog" False)) (issuesHref (StateIssues "backlog" False) filters) "Backlog" (tshow (workspaceBacklogIssues workspace))
        (if workspaceBacklogIssues workspace == 0 then "nav-badge-zero" else "") <>
      sidebarLink (location == NavIssues CurrentIssues) (issuesHref CurrentIssues filters) "All issues" (tshow (workspaceTotalIssues workspace)) "" <>
      sidebarLink (location == NavIssues ArchivedIssues) (issuesHref ArchivedIssues filters) "Archived" (tshow (workspaceArchivedIssues workspace))
        (if workspaceArchivedIssues workspace == 0 then "nav-badge-zero" else "") <>
      sidebarLink (location == NavHealth) "/health" "Health" healthBadgeText healthBadgeClass
    ) <>
  (if null (workspaceClaims workspace)
    then el "div" [class_ "side-section side-quiet-row"]
           (el "h2" [] (text "Active claims") <> el "span" [class_ "nav-badge-zero"] (text "0"))
    else el "section" [class_ "side-section claims"]
           ( el "div" [class_ "side-heading"]
               (el "h2" [] (text "Active claims") <> el "span" [] (ttext (length (workspaceClaims workspace)))) <>
             compactClaims workspace
           )) <>
  el "section" [class_ "side-section"]
    ( el "div" [class_ "side-heading"]
        ( el "h2" [] (text "Open work by tag") <>
          maybeHtml (filterTag filters) (const (el "a" [href_ (issuesHref OpenIssues filters {filterTag = Nothing})] (text "clear")))
        ) <>
      tagCloud OpenIssues filters (workspaceTagCounts workspace)
    )
 where
  filters = workspaceFilters workspace
  summary = reportSummary (workspaceHealthReport workspace)
  decisionCount = summaryDecisionsWaitingOnUser summary
  healthIssuesCount = summaryErrors summary + summaryWarnings summary
  healthBadgeText = if healthIssuesCount == 0 then "✓" else tshow healthIssuesCount
  healthBadgeClass
    | summaryErrors summary > 0 = "nav-badge-error"
    | summaryWarnings summary > 0 = "nav-badge-warn"
    | otherwise = "nav-badge-ok"

documentsSidebar :: Workspace -> NavLocation -> Html
documentsSidebar workspace location =
  let memDocs = workspaceDocuments workspace
      repoFiles = repositoryMarkdownRows (workspaceRepositoryMarkdown workspace)
      totalDocs = length memDocs + length repoFiles
      activeDocId = case location of
        NavDocDetail did -> Just did
        _ -> Nothing
      activeFilePath = case location of
        NavFileDetail fp -> Just fp
        _ -> Nothing
  in sidebarHeader "Documents" (Just ("/docs/new", "New document")) <>
     el "nav" [class_ "primary-nav", aria_ "label" "Document views"]
       ( sidebarLink (location == NavDocuments Nothing) "/docs" "All documents" (tshow totalDocs) "" <>
         sidebarLink (location == NavDocuments (Just "memory")) "/docs?scope=memory" "Project memory" (tshow (length memDocs))
           (if null memDocs then "nav-badge-zero" else "") <>
         sidebarLink (location == NavDocuments (Just "repo")) "/docs?scope=repo" "Repository .md" (tshow (length repoFiles))
           (if null repoFiles then "nav-badge-zero" else "")
       ) <>
     whenHtml (not (null memDocs))
       ( el "section" [class_ "side-section side-tree-section"]
           ( el "div" [class_ "side-heading"]
               (el "h2" [] (text "Project memory") <> el "span" [] (ttext (length memDocs))) <>
             sidebarDocTree "/doc/" activeDocId (length memDocs <= 20) memDocs
           )
       ) <>
     whenHtml (not (null repoFiles))
       ( el "section" [class_ "side-section side-tree-section"]
           ( el "div" [class_ "side-heading"]
               (el "h2" [] (text "Repository files") <> el "span" [] (ttext (length repoFiles))) <>
             sidebarDocTree "/file?path=" activeFilePath (length repoFiles <= 20) repoFiles
           )
       )

secretsSidebar :: NavLocation -> Html
secretsSidebar location =
  let secrets = case location of
        NavSecrets ss -> ss
        _ -> []
  in sidebarHeader "Secrets" (Just ("#add-secret", "Add secret")) <>
     if null secrets
       then el "p" [class_ "empty compact"] (text "No secrets yet.")
       else el "nav" [class_ "primary-nav side-secret-nav", aria_ "label" "Secret names"]
              (foldMap (\WebSecretSummary {..} ->
                el "a" [class_ "nav-link", href_ ("#secret-" <> urlComponent wssName)]
                  (el "code" [] (text wssName))) secrets)

commitsSidebar :: NavLocation -> Html
commitsSidebar location =
  let (activeBranch, _, branches) = case location of
        NavCommits br m bs -> (br, m, bs)
        NavCommitDetail _ bs -> (Nothing, False, bs)
        _ -> (Nothing, False, [])
      isAll = case location of
        NavCommits Nothing False _ -> True
        _ -> False
      isMentioned = case location of
        NavCommits _ True _ -> True
        _ -> False
  in sidebarHeader "Commits" Nothing <>
     el "nav" [class_ "primary-nav", aria_ "label" "Commit views"]
       ( sidebarLink isAll "/commits" "Recent commits" "" "" <>
         sidebarLink isMentioned "/commits?mentioned=1" "Mentioned in Gremlin" "" ""
       ) <>
     whenHtml (not (null branches))
       ( el "section" [class_ "side-section"]
           ( el "div" [class_ "side-heading"]
               (el "h2" [] (text "Local branches") <> el "span" [] (ttext (length branches))) <>
             el "nav" [class_ "primary-nav side-branch-nav", aria_ "label" "Local branches"]
               (foldMap (\(br, sha) ->
                 sidebarLink (activeBranch == Just br) ("/commits?branch=" <> urlComponent br) br (Text.take 7 sha) "side-sha-badge")
                 (take 15 branches))
           )
       )

conversationsSidebar :: Workspace -> NavLocation -> Html
conversationsSidebar workspace location =
  let (activeSource, activeFilter, stats) = case location of
        NavConversations src flt st -> (src, flt, st)
        NavConversationDetail _ st -> (Nothing, Nothing, st)
        _ -> (Nothing, Nothing, emptyConversationIndexStats)
      isAll = case location of
        NavConversations Nothing Nothing _ -> True
        _ -> False
      badgeCls n = if n == 0 then "nav-badge-zero" else ""
  in sidebarHeader "Conversations" Nothing <>
     el "nav" [class_ "primary-nav", aria_ "label" "Conversation views"]
       ( sidebarLink isAll "/conversations" "All conversations"
           (tshow (cisTotalConversations stats)) (badgeCls (cisTotalConversations stats)) <>
         sidebarLink (activeFilter == Just "running") "/conversations?filter=running" "Running"
           (tshow (cisRunningConversations stats)) (badgeCls (cisRunningConversations stats)) <>
         sidebarLink (activeFilter == Just "pinned") "/conversations?filter=pinned" "Pinned"
           (tshow (cisPinnedConversations stats)) (badgeCls (cisPinnedConversations stats)) <>
         sidebarLink (activeFilter == Just "mentioned") "/conversations?filter=mentioned" "With mentions"
           (tshow (cisMentionedConversations stats)) (badgeCls (cisMentionedConversations stats))
       ) <>
     whenHtml (not (null (cisBySource stats)))
       ( el "section" [class_ "side-section"]
           ( el "div" [class_ "side-heading"] (el "h2" [] (text "By tool")) <>
             el "nav" [class_ "primary-nav", aria_ "label" "Filter by tool"]
               (foldMap (\(src, cnt) ->
                 sidebarLink (activeSource == Just src) ("/conversations?source=" <> urlComponent src)
                   (conversationSourceLabel src) (tshow cnt) "")
                 (cisBySource stats))
           )
       ) <>
     el "div" [class_ "side-section"]
       ( el "a" [class_ "side-subtle-link", href_ "/repo#indexing"]
           (text (if workspaceConversationsEnabled workspace then "Indexing settings →" else "Enable indexing →"))
       )

settingsSidebar :: NavLocation -> Html
settingsSidebar location =
  let (visLabel, epoch, memberCount) = case location of
        NavSettings v e m -> (v, e, m)
        _ -> ("Private", 0, 0)
  in sidebarHeader "Settings" Nothing <>
     el "div" [class_ "side-meta-card"]
       ( el "span" [] (text (visLabel <> " repository")) <>
         el "strong" [] (text ("Epoch " <> tshow epoch <> " · " <> tshow memberCount <> if memberCount == 1 then " identity" else " identities"))
       ) <>
     el "nav" [class_ "primary-nav", aria_ "label" "Settings sections"]
       ( sidebarLink False "/repo#trust" "Trust & protocol" "" "" <>
         sidebarLink False "/repo#indexing" "Local indexing" "" "" <>
         sidebarLink False "/repo#refs" "Git ref inventory" "" "" <>
         sidebarLink False "/repo#identities" "Trusted identities" (tshow memberCount) "" <>
         sidebarLink False "/repo#config" "Repository config" "" ""
       )

issueGroups :: Workspace -> Bool -> Map.Map Text [Text] -> [WebIssueRow] -> Html
issueGroups workspace showHeading byIssue rows =
  foldMap issueGroup (groupBy (\left right -> wiStatus left == wiStatus right) rows)
 where
  issueGroup [] = mempty
  issueGroup members@(first : _) =
    let status = wiStatus first
        headingHtml = whenHtml showHeading $
          el "h2" []
            ( el "i" [class_ ("status-dot status-" <> statusClass status)] mempty <>
              text (statusLabel status) <>
              el "b" [] (ttext (length members))
            )
    in el "section" [class_ "status-group", id_ ("status-" <> statusClass status), data_ "live-key" ("group:" <> statusClass status)]
         ( headingHtml <>
           el "div" [class_ "issue-list"] (foldMap (issueCard workspace byIssue) members)
         )

issueFlatList :: Workspace -> Map.Map Text [Text] -> [WebIssueRow] -> Html
issueFlatList workspace byIssue rows =
  el "section" [class_ "status-group", id_ "status-impact", data_ "live-key" "group:impact"] $
    el "div" [class_ "issue-list"] (foldMap (issueCard workspace byIssue) rows)

issueCard :: Workspace -> Map.Map Text [Text] -> WebIssueRow -> Html
issueCard workspace byIssue WebIssueRow {wiId = identifier, wiTitle = title, wiBody = body, wiStatus = status, wiUpdatedAt = updated} =
  let sortedTags = sort (Map.findWithDefault [] identifier byIssue)
      allLeases = workspaceClaims workspace
      issueLeases = filter ((== identifier) . liveLeaseIssue) allLeases
      claimChips =
        [ let state = claimState allLeases lease
              contested = state /= ClaimActive
              cls = if contested then "card-chip chip-contested" else "card-chip chip-claim"
          in el "span" [class_ cls]
               ( el "span" [class_ "claim-dot"] mempty <>
                 text (liveLeaseAgentId lease <> if contested then " · " <> claimStateText state else "")
               )
        | lease <- issueLeases
        ]
      blockerCount = Map.findWithDefault 0 identifier (workspaceBlockerCounts workspace)
      unblocksCount = Map.findWithDefault 0 identifier (workspaceUnblocks workspace)
      commentCount = Map.findWithDefault 0 identifier (workspaceCommentCounts workspace)
      signalItems =
        claimChips <>
        [ el "span" [class_ "card-chip chip-warn", title_ "In progress without an active agent claim"] (text "Unclaimed")
        | status == "in_progress" && null issueLeases
        ] <>
        [ el "span" [class_ "card-chip chip-blocked"] (text ("Blocked by " <> tshow blockerCount))
        | blockerCount > 0 && status `notElem` ["done", "cancelled"]
        ] <>
        [ el "span" [class_ "card-chip chip-impact", title_ ("Unblocks " <> tshow unblocksCount <> " downstream issue(s) including transitive dependents")]
            (text ("Unblocks " <> tshow unblocksCount))
        | unblocksCount > 0
        ] <>
        [ el "span" [class_ "card-chip chip-comments"]
            (text (tshow commentCount <> if commentCount == 1 then " comment" else " comments"))
        | commentCount > 0
        ]
      footerItems = signalItems <> map tagPill sortedTags
      footerHtml = whenHtml (not (null footerItems)) (el "div" [class_ "tag-row"] (mconcat footerItems))
  in el "article" [class_ "issue-card", data_ "live-key" ("issue:" <> identifier)]
       ( el "div" [class_ "issue-card-top"]
           ( el "div" [class_ "issue-card-top-left"]
               ( statusBadge status <>
                 el "span" [class_ "id-with-copy"]
                   (el "code" [] (text (Text.take 8 identifier)) <> copyButton identifier "Copy issue ID")
               ) <>
             timeElement displayDate updated
           ) <>
         el "h3" [] (el "a" [href_ ("/issue/" <> identifier)] (text title)) <>
         el "p" [] (text (summarize (markdownPlainText body))) <>
         footerHtml
       )


tagCloud :: IssueView -> IssueFilters -> [(Text, Int)] -> Html
tagCloud _ _ [] = el "p" [class_ "empty compact"] (text "No tags on open work.")
tagCloud issueView filters rows =
  el "div" [class_ "tag-cloud"] (foldMap tag leading) <>
  whenHtml (not (null rest))
    ( el "details" [class_ "more-tags", data_ "live-key" "more-tags", boolAttr "open" selectedInRest]
        ( el "summary" [] (text "More tags " <> el "b" [] (ttext (length rest))) <>
          el "div" [class_ "tag-cloud"] (foldMap tag rest)
        )
    )
 where
  (leading, rest) = splitAt 12 rows
  selected = filterTag filters
  selectedInRest = any (\(name, _) -> selected == Just name) rest
  tag (name, count) =
    let active = selected == Just name
        target = filters {filterTag = if active then Nothing else Just name}
    in el "a"
         ( [class_ ("tag-filter" <> if active then " selected" else "")] <>
           whenAttr active (aria_ "current" "true") <>
           [href_ (issuesHref issueView target)]
         )
         (el "span" [] (text name) <> el "b" [] (ttext count))

tagPill :: Text -> Html
tagPill tag = el "a" [class_ "tag-pill", href_ ("/?tag=" <> urlComponent tag)] (text tag)

compactClaims :: Workspace -> Html
compactClaims workspace = case workspaceClaims workspace of
  [] -> el "p" [class_ "empty compact"] (text "Nothing claimed right now.")
  leases -> el "ul" [class_ "claim-list"] (foldMap (claim leases) leases)
 where
  claim leases lease =
    let issue = liveLeaseIssue lease
    in el "li" []
         ( el "span" [class_ "claim-dot"] mempty <>
           el "a" [href_ ("/issue/" <> issue)]
             ( el "strong" [] (text (Map.findWithDefault (Text.take 8 issue) issue (workspaceIssueTitles workspace))) <>
               el "small" []
                 ( text (liveLeaseAgentId lease <> " · until " <> formatUtc "%H:%M UTC" (liveLeaseExpiresAt lease)) <>
                   claimStateLabel leases lease
                 )
             )
         )

claimSummary :: Text -> Text -> [LiveLease] -> Maybe FormFailure -> Html
claimSummary _ _ [] _ = mempty
claimSummary csrf localFingerprint claims failure =
  el "ul" [class_ "record-claims"] (foldMap claim claims) <>
  maybeHtml (mfilter ((== "release_claim") . failureAction) failure) failureNotice
 where
  claim lease =
    let agent = liveLeaseAgentId lease
        control = if liveLeaseFingerprint lease == localFingerprint
          then el "details" [class_ "claim-release-disclosure", data_ "live-key" ("release-claim:" <> agent)]
                 ( el "summary" [] (text "Release…") <>
                   el "div" [class_ "claim-release-panel"]
                     ( el "span" [] (text "Drops this lease without stopping the agent.") <>
                       el "form" [method_ "post", class_ "claim-release-form"]
                         ( hiddenField "csrf" csrf <> hiddenField "action" "release_claim" <>
                           hiddenField "agent_id" agent <>
                           el "button" [type_ "submit", class_ "claim-release-btn"] (text "Force release")
                         )
                     )
                 )
          else el "span" [class_ "claim-other-owner", title_ "Signed by another trusted identity key"] (text "(other identity)")
    in el "li" []
         ( el "span" [class_ "claim-dot"] mempty <>
           el "span" []
             ( text "Claimed by " <> el "strong" [] (text agent) <>
               text (" until " <> formatUtc timestampFormat (liveLeaseExpiresAt lease)) <>
               claimStateLabel claims lease
             ) <>
           control
         )

renderRepositoryState :: Maybe Text -> Maybe Text -> Maybe Bool -> Html
renderRepositoryState branch commit dirty
  | null parts = mempty
  | otherwise = el "span" [] (text "Source " <> intercalateHtml (text " · ") parts)
 where
  parts =
    maybe [] (\value -> [text ("branch " <> value)]) branch <>
    maybe [] (\value ->
      [ text "commit " <>
        el "a" [class_ "commit-ref-link", href_ ("/commit/" <> value), title_ ("Inspect commit " <> value)]
          (el "code" [] (text (Text.take 12 value)))
      ]) commit <>
    (case dirty of
      Just False -> [text "clean worktree"]
      Just True -> [text "work in progress present"]
      Nothing -> [])

-- Comments come first; rejection is a deliberate, collapsed secondary action.
issueActions :: Text -> Text -> Text -> Text -> Bool -> Maybe FormFailure -> Html
issueActions csrf commentAction rejectAction status archived failure
  | archived =
      el "section" [class_ "issue-actions", id_ "respond", data_ "live-key" "issue-actions"]
        ( el "h2" [] (text "Archived issue") <>
          el "p" [] (text "Unarchive this issue above before adding responses.") <>
          maybeHtml (mfilter (\f -> failureAction f `elem` ["comment", "answer", "reject"]) failure) unsentResponse
        )
  | otherwise =
      el "section" [class_ "issue-actions", id_ "respond", data_ "live-key" "issue-actions"]
        ( el "h2" [] (text (if isBlocked then "Respond & unblock" else "Respond")) <>
          maybeHtml (mfilter (\f -> failureAction f `elem` ["comment", "answer"]) failure) failureNotice <>
          el "form" [method_ "post", data_ "live-key" "comment-form"]
            ( hiddenField "csrf" csrf <>
              hiddenField "action_id" (actionId commentAction) <> hiddenField "action" "comment" <>
              el "label" [for_ "comment-body"] (text (if isBlocked then "Record your decision or comment" else "Add a comment")) <>
              el "textarea"
                [ id_ "comment-body"
                , name_ "body"
                , boolAttr "required" True
                , attr "maxlength" "65536"
                , placeholder_ (if isBlocked then "Write your decision or guidance so blocked agents can proceed…" else "Add context, a decision, or feedback…")
                ]
                draftComment <>
              whenHtml isBlocked
                ( el "label" [class_ "answer-toggle"]
                    ( voidEl "input" [type_ "checkbox", name_ "mark_ready", value_ "1", boolAttr "checked" True] <>
                      text " Also mark issue " <> el "strong" [] (text "Ready") <> text " when posting"
                    )
                ) <>
              el "button" [type_ "submit"] (text (if isBlocked then "Submit response" else "Add comment"))
            ) <>
          (if terminal
            then maybeHtml (mfilter ((== "reject") . failureAction) failure) unsentResponse
            else el "details" [class_ "reject-disclosure", data_ "live-key" "reject-disclosure", boolAttr "open" (failedAction == Just "reject")]
                   ( el "summary" [] (text "Reject this issue…") <>
                     maybeHtml (mfilter ((== "reject") . failureAction) failure) failureNotice <>
                     el "form" [method_ "post", class_ "reject-form", data_ "live-key" "reject-form"]
                       ( hiddenField "csrf" csrf <>
                         hiddenField "action_id" (actionIdFor "reject" rejectAction) <> hiddenField "action" "reject" <>
                         el "label" [for_ "reject-body"] (text "Why should this issue not be pursued?") <>
                         el "textarea"
                           [ id_ "reject-body"
                           , name_ "body"
                           , boolAttr "required" True
                           , attr "maxlength" "65536"
                           , placeholder_ "Rejecting records this explanation and cancels the issue."
                           ]
                           (draft "reject") <>
                         el "button" [type_ "submit"] (text "Reject issue")
                       )
                   ))
        )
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
    Just FormFailure {..} | failureAction `elem` ["comment", "answer"] -> text ("\n" <> failureBody)
    _ -> mempty
  draft action = case failure of
    Just FormFailure {..} | failureAction == action -> text ("\n" <> failureBody)
    _ -> mempty

failureNotice :: FormFailure -> Html
failureNotice failure = el "p" [class_ "form-error", role_ "alert"] (text (failureMessage failure))

-- When the matching form is no longer offered, keep the text copyable.
unsentResponse :: FormFailure -> Html
unsentResponse failure =
  failureNotice failure <>
  whenHtml (not (Text.null (failureBody failure)))
    ( el "label" [class_ "unsent-label", for_ "unsent-response"] (text "Your unsent text") <>
      el "textarea" [id_ "unsent-response", class_ "unsent-response", boolAttr "readonly" True]
        (text ("\n" <> failureBody failure))
    )


detailSection :: Text -> Html -> Html
detailSection title content = el "section" [class_ "detail-section"] (el "h2" [] (text title) <> content)

claimStateLabel :: [LiveLease] -> LiveLease -> Html
claimStateLabel leases lease = case claimState leases lease of
  ClaimActive -> mempty
  state -> text (" · " <> claimStateText state)

commentSection :: Workspace -> [WebIssueComment] -> Html
commentSection workspace rows =
  el "section" [class_ "detail-section comments", id_ "comments", data_ "live-key" "comments"]
    ( el "h2" [] (text "Comments" <> whenHtml (not (null rows)) (el "b" [] (ttext (length rows)))) <>
      commentList workspace rows
    )

commentList :: Workspace -> [WebIssueComment] -> Html
commentList _ [] = el "p" [class_ "empty"] (text "No comments yet.")
commentList workspace rows = el "div" [class_ "comment-list"] (foldMap comment rows)
 where
  comment WebIssueComment {..} =
    el "article" [class_ "comment", data_ "live-key" ("comment:" <> wicId)]
      ( el "header" []
          ( el "strong" [] (text (displayActor wicActor wicAgentId)) <>
            timeElement displayTimestamp wicCreatedAt
          ) <>
        el "div" [class_ "markdown"] (renderWorkspaceMarkdownAt 2 workspace Nothing wicBody)
      )
  displayActor actor agentId
    | actor == "user" = "User"
    | Just agent <- agentId = agent
    | otherwise = Text.take 18 actor <> "…"

-- Relations read from this issue's point of view, with the other issue's
-- title and status instead of a bare identifier, plus add/remove link controls.
relationSection :: Text -> Bool -> [WebIssueRelation] -> [WebIssueRelation] -> Maybe FormFailure -> Html
relationSection csrf archived outgoing incoming failure
  | null entries && archived = mempty
  | otherwise =
      el "section" [class_ "detail-section relations", id_ "relations", data_ "live-key" "relations"]
        ( el "h2" [] (text "Relations" <> whenHtml (not (null entries)) (el "b" [] (ttext (length entries)))) <>
          maybeHtml (mfilter (\f -> failureAction f `elem` ["link_add", "link_remove"]) failure) failureNotice <>
          (if null entries
            then el "p" [class_ "empty compact"] (text "No linked issues yet.")
            else el "dl" [class_ "relation-groups"]
              (foldMap relationGroup (groupBy (\(left, _, _, _, _) (right, _, _, _, _) -> fst left == fst right) entries))) <>
          whenHtml (not archived)
            ( el "details" [class_ "link-disclosure", data_ "live-key" "link-disclosure", boolAttr "open" ((failureAction <$> failure) == Just "link_add")]
                ( el "summary" [] (text "+ Link issue…") <>
                  el "form" [method_ "post", class_ "link-add-form", data_ "live-key" "link-add-form"]
                    ( hiddenField "csrf" csrf <> hiddenField "action" "link_add" <>
                      el "select" [name_ "kind", aria_ "label" "Relation kind"]
                        ( el "option" [value_ "depends-on"] (text "Blocked by (depends on)") <>
                          el "option" [value_ "blocks"] (text "Blocks") <>
                          el "option" [value_ "related-to"] (text "Related to") <>
                          el "option" [value_ "duplicate-of"] (text "Duplicate of") <>
                          el "option" [value_ "references"] (text "References")
                        ) <>
                      voidEl "input"
                        [ type_ "text"
                        , name_ "target"
                        , boolAttr "required" True
                        , placeholder_ "Target issue ID or 8-char prefix…"
                        , attr "autocomplete" "off"
                        ] <>
                      el "button" [type_ "submit", class_ "btn-secondary"] (text "Add link")
                    )
                )
            )
        )
 where
  entries = sortOn (\((rank, _), _, _, _, (_, title, status)) -> (rank, statusRank status, title))
    ([entry True row | row <- outgoing] <> [entry False row | row <- incoming])
  entry outgoingDirection WebIssueRelation {..} =
    (relationLabel outgoingDirection wirRelKind, outgoingDirection, wirRelKind, wirOtherId, (wirOtherId, wirOtherTitle, wirOtherStatus))
  relationGroup [] = mempty
  relationGroup members@(((_, label), _, _, _, _) : _) =
    el "div" []
      ( el "dt" [] (text label <> el "b" [] (ttext (length members))) <>
        el "dd" [] (el "ul" [] (foldMap relation members))
      )
  relation (_, outgoingDirection, rawKind, _, (other, title, status)) =
    el "li" [class_ "relation-row"]
      ( el "a" [href_ ("/issue/" <> other)]
          ( whenHtml (not (Text.null status)) (statusBadge status) <>
            el "span" [] (text (if Text.null title then "Unknown issue" else title)) <>
            el "code" [] (text (Text.take 8 other))
          ) <>
        whenHtml (not archived)
          ( el "form" [method_ "post", class_ "relation-remove-form"]
              ( hiddenField "csrf" csrf <> hiddenField "action" "link_remove" <>
                hiddenField "kind" rawKind <> hiddenField "target" other <>
                hiddenField "direction" (if outgoingDirection then "out" else "in") <>
                el "button"
                  [ type_ "submit"
                  , class_ "relation-remove-btn"
                  , title_ "Remove link"
                  , aria_ "label" ("Remove link to " <> Text.take 8 other)
                  ]
                  (text "×")
              )
          )
      )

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

breadcrumb :: Text -> Text -> Html
breadcrumb href label =
  el "nav" [class_ "breadcrumb"] (el "a" [href_ href] (text ("← " <> label)))

emptyState :: Bool -> Text -> Html -> Html
emptyState celebrate heading message =
  el "section" [class_ "empty-state"]
    ( whenHtml celebrate (el "span" [aria_ "hidden" "true"] (text "✓")) <>
      el "h2" [] (text heading) <>
      el "p" [] message
    )

statusBadge :: Text -> Html
statusBadge status =
  el "span" [class_ ("status status-" <> statusClass status)] (text (statusLabel status))


data DocumentLeaf = DocumentLeaf !Text !Text
data DocumentTree = DocumentTree !(Maybe DocumentLeaf) !(Map.Map Text DocumentTree)

repositoryMarkdownRows :: [Text] -> [WebDocSummary]
repositoryMarkdownRows = map $ \path ->
  WebDocSummary path path (Text.pack (takeFileName (Text.unpack path)))

documentTree :: Bool -> Text -> [WebDocSummary] -> Html
documentTree _ _ [] = el "p" [class_ "empty compact"] (text "No documents yet.")
documentTree expandDefault route rows =
  el "nav" [class_ "document-tree", aria_ "label" "Document tree"] $
    renderTree expandDefault route (foldl insertRow emptyTree rows)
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

renderTree :: Bool -> Text -> DocumentTree -> Html
renderTree expandDefault route = renderAt ""
 where
  renderAt prefix (DocumentTree _ children) =
    el "ul" [] (foldMap (uncurry (renderNode prefix)) (Map.toAscList children))
  renderNode prefix name node@(DocumentTree leaf nested)
    | Map.null nested = el "li" [class_ "file"] (maybe (text name) (leafLink name) leaf)
    | otherwise =
        el "li" [class_ "folder", data_ "live-key" ("folder:" <> route <> prefix <> name)] $
          el "details" [boolAttr "open" expandDefault]
            ( el "summary" [] (el "span" [] (text name) <> text " " <> el "b" [] (ttext (treeDocCount node))) <>
              maybeHtml leaf (\value -> el "div" [class_ "folder-index"] (leafLink name value)) <>
              renderAt (prefix <> name <> "/") (DocumentTree Nothing nested)
            )
  leafLink name (DocumentLeaf identifier title) =
    el "a" [href_ (route <> urlComponent identifier)] $
      if Text.null title || title == name
        then el "span" [] (text name)
        else el "span" [] (text title) <> el "code" [] (text name)

treeContainsId :: Maybe Text -> DocumentTree -> Bool
treeContainsId Nothing _ = False
treeContainsId (Just target) (DocumentTree leaf children) =
  maybe False (\(DocumentLeaf ident _) -> ident == target) leaf ||
  any (treeContainsId (Just target)) (Map.elems children)

sidebarDocTree :: Text -> Maybe Text -> Bool -> [WebDocSummary] -> Html
sidebarDocTree _ _ _ [] = mempty
sidebarDocTree route activeId expandDefault rows =
  el "nav" [class_ "sidebar-doc-tree", aria_ "label" "Document explorer"] $
    renderAt "" (foldl insertRow (DocumentTree Nothing Map.empty) rows)
 where
  insertRow tree WebDocSummary {..} =
    insertDocument (pathParts wdsPath) (DocumentLeaf wdsId wdsTitle) tree
  renderAt prefix (DocumentTree _ children) =
    el "ul" [] (foldMap (uncurry (renderNode prefix)) (Map.toAscList children))
  renderNode prefix name node@(DocumentTree leaf nested)
    | Map.null nested =
        el "li" [class_ "side-file"] (maybe (text name) (leafLink name) leaf)
    | otherwise =
        let shouldOpen = expandDefault || treeContainsId activeId node
        in el "li" [class_ "side-folder", data_ "live-key" ("side-folder:" <> route <> prefix <> name)] $
             el "details" [boolAttr "open" shouldOpen]
               ( el "summary" [] (el "span" [] (text name) <> el "b" [] (ttext (treeDocCount node))) <>
                 maybeHtml leaf (\value -> el "div" [class_ "side-folder-index"] (leafLink name value)) <>
                 renderAt (prefix <> name <> "/") (DocumentTree Nothing nested)
               )
  leafLink name (DocumentLeaf identifier title) =
    let isActive = activeId == Just identifier
        displayName = if Text.null title || title == name then name else title
    in el "a" ([href_ (route <> urlComponent identifier), title_ name] <> whenAttr isActive (aria_ "current" "page"))
         (text displayName)


renderWorkspaceMarkdownAt :: Int -> Workspace -> Maybe Text -> Text -> Html
renderWorkspaceMarkdownAt headingOffset workspace basePath =
  renderMarkdownHtmlWithOffset headingOffset (workspaceMarkdownLink workspace basePath)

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
        | bodyText <- texts
        , tok <- extractHexCandidates bodyText
        , isNothing (lookupRefTarget (workspaceRefPrefixes workspace) tok)
        ]
      knownRepoMd = Set.fromList (workspaceRepositoryMarkdown workspace)
      mdCandidates = take 100 $ nub $
        [ path
        | bodyText <- texts
        , path <- extractMarkdownCandidates bodyText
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

