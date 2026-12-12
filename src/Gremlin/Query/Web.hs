module Gremlin.Query.Web
  ( -- * Document read models
    WebDocRecord (..)
  , WebDocSummary (..)
  , loadWebDocById
  , loadWebDocByPath
  , loadWebRecentDocs
  , loadWebDocsForUnlinked
    -- * Issue read models & dashboard queries
  , WebIssueRow (..)
  , WebIssueActiveRecord (..)
  , WebIssueRemovedRecord (..)
  , WebIssueDetail (..)
  , WebIssueComment (..)
  , WebIssueRelation (..)
  , WebIssueAnchor (..)
  , WebIssueBundle (..)
  , WebIssueApiRecord (..)
  , WebIssuePreviewActive (..)
  , WebIssuePreview (..)
  , WebIssueScope (..)
  , WebIssueFilterParams (..)
  , WebIssueCountSummary (..)
  , loadWebIssueApiRecord
  , loadWebIssueBundle
  , loadWebIssuePreview
  , loadWebAllIssueTags
  , loadWebFilteredIssues
  , loadWebFilteredStatusCounts
  , loadWebDecisionIssueBodies
  , loadWebIssuesForUnlinked
    -- * Workspace summary & tag preview queries
  , WebWorkspaceBase (..)
  , loadWebWorkspaceBase
  , loadWebIssueStatusFlags
  , loadWebIssueCounts
  , WebTagPreview (..)
  , loadWebTagPreview
    -- * Secrets & commit mention queries
  , WebSecretSummary (..)
  , WebSecretCipher (..)
  , loadWebSecrets
  , loadWebSecretCipher
  , loadWebMentionedCommitShas
    -- * Backlink & workspace search candidate queries
  , WebBacklinkIssueRow (..)
  , WebBacklinkCreationRow (..)
  , WebBacklinkCommentRow (..)
  , WebBacklinkDocRow (..)
  , WebBacklinkRefDocRow (..)
  , WebBacklinkCandidates (..)
  , loadWebBacklinkCandidates
  , WebSearchIssueRow (..)
  , WebSearchTagHit (..)
  , loadWebRecentIssues
  , loadWebSearchIssueCandidates
  , loadWebIssueTagsLimited
  , loadWebSearchDocCandidates
  , loadWebSearchTags
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Gremlin.Database (Database, SqlValue (..), query, tryDatabaseOrIO)

-- ---------------------------------------------------------------------------
-- Document read models
-- ---------------------------------------------------------------------------

data WebDocRecord = WebDocRecord
  { wdId :: !Text
  , wdPath :: !Text
  , wdTitle :: !Text
  , wdContent :: !Text
  , wdRevision :: !Text
  , wdUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebDocSummary = WebDocSummary
  { wdsId :: !Text
  , wdsPath :: !Text
  , wdsTitle :: !Text
  }
  deriving stock (Eq, Show)

loadWebDocById :: Database -> Text -> IO (Maybe WebDocRecord)
loadWebDocById database identifier = do
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,revision,updated_at FROM documents WHERE id=? LIMIT 1"
    [SqlText identifier]
  pure $ case rows of
    [[SqlText docId, SqlText path, SqlText title, SqlText content, SqlText rev, SqlText updated]] ->
      Just (WebDocRecord docId path title content rev updated)
    _ -> Nothing

loadWebDocByPath :: Database -> Text -> IO (Maybe WebDocRecord)
loadWebDocByPath database path = do
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,revision,updated_at FROM documents WHERE path=? LIMIT 1"
    [SqlText path]
  pure $ case rows of
    [[SqlText docId, SqlText docPath, SqlText title, SqlText content, SqlText rev, SqlText updated]] ->
      Just (WebDocRecord docId docPath title content rev updated)
    _ -> Nothing

loadWebRecentDocs :: Database -> Int -> IO [WebDocSummary]
loadWebRecentDocs database limit = do
  rows <- query database
    "SELECT id,path,COALESCE(title,'') FROM documents ORDER BY updated_at DESC LIMIT ?"
    [SqlInteger (fromIntegral limit)]
  pure [WebDocSummary did path title | [SqlText did, SqlText path, SqlText title] <- rows]

loadWebDocsForUnlinked :: Database -> Int -> IO [WebDocRecord]
loadWebDocsForUnlinked database limit = do
  rows <- query database
    "SELECT id,path,COALESCE(title,''),content,revision,updated_at FROM documents ORDER BY updated_at DESC LIMIT ?"
    [SqlInteger (fromIntegral limit)]
  pure
    [ WebDocRecord did path title content rev upd
    | [SqlText did, SqlText path, SqlText title, SqlText content, SqlText rev, SqlText upd] <- rows
    ]

-- ---------------------------------------------------------------------------
-- Issue read models & dashboard queries
-- ---------------------------------------------------------------------------

data WebIssueRow = WebIssueRow
  { wiId :: !Text
  , wiTitle :: !Text
  , wiBody :: !Text
  , wiStatus :: !Text
  , wiUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebIssueActiveRecord = WebIssueActiveRecord
  { wiaId :: !Text
  , wiaTitle :: !Text
  , wiaBody :: !Text
  , wiaStatus :: !Text
  , wiaCreatedAt :: !Text
  , wiaUpdatedAt :: !Text
  , wiaBranch :: !(Maybe Text)
  , wiaCommit :: !(Maybe Text)
  , wiaDirty :: !(Maybe Bool)
  , wiaArchived :: !Bool
  , wiaRevision :: !Text
  }
  deriving stock (Eq, Show)

data WebIssueRemovedRecord = WebIssueRemovedRecord
  { wirId :: !Text
  , wirRemovedAt :: !Text
  , wirReason :: !Text
  , wirActor :: !Text
  , wirAgentId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data WebIssueDetail
  = WebIssueActive !WebIssueActiveRecord
  | WebIssueRemoved !WebIssueRemovedRecord
  deriving stock (Eq, Show)

data WebIssueComment = WebIssueComment
  { wicId :: !Text
  , wicBody :: !Text
  , wicActor :: !Text
  , wicAgentId :: !(Maybe Text)
  , wicCreatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebIssueRelation = WebIssueRelation
  { wirRelKind :: !Text
  , wirOtherId :: !Text
  , wirOtherTitle :: !Text
  , wirOtherStatus :: !Text
  }
  deriving stock (Eq, Show)

data WebIssueAnchor = WebIssueAnchor
  { wiaAnchorPath :: !Text
  , wiaAnchorSnippet :: !Text
  , wiaAnchorPredicate :: !Text
  }
  deriving stock (Eq, Show)

data WebIssueBundle = WebIssueBundle
  { wibDetail :: !WebIssueDetail
  , wibTags :: ![Text]
  , wibComments :: ![WebIssueComment]
  , wibOutgoing :: ![WebIssueRelation]
  , wibIncoming :: ![WebIssueRelation]
  , wibAnchors :: ![WebIssueAnchor]
  }
  deriving stock (Eq, Show)

data WebIssueApiRecord = WebIssueApiRecord
  { wiapId :: !Text
  , wiapTitle :: !Text
  , wiapBody :: !Text
  , wiapRevision :: !Text
  , wiapStatus :: !Text
  , wiapArchived :: !Bool
  , wiapRemoved :: !Bool
  , wiapUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebIssuePreviewActive = WebIssuePreviewActive
  { wipaId :: !Text
  , wipaTitle :: !Text
  , wipaBody :: !Text
  , wipaStatus :: !Text
  , wipaUpdatedAt :: !Text
  , wipaArchived :: !Bool
  , wipaTags :: ![Text]
  }
  deriving stock (Eq, Show)

data WebIssuePreview
  = WebIssuePreviewLive !WebIssuePreviewActive
  | WebIssuePreviewGone !Text !Text
  deriving stock (Eq, Show)

data WebIssueScope
  = WebScopeOpen
  | WebScopeCurrent
  | WebScopeArchived
  | WebScopeState !Text !Bool
  deriving stock (Eq, Show)

data WebIssueFilterParams = WebIssueFilterParams
  { wifTag :: !(Maybe Text)
  , wifNeedle :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data WebIssueCountSummary = WebIssueCountSummary
  { wcsOpen :: !Int
  , wcsTotal :: !Int
  , wcsArchived :: !Int
  , wcsBacklog :: !Int
  }
  deriving stock (Eq, Show)

loadWebIssueApiRecord :: Database -> Text -> IO (Maybe WebIssueApiRecord)
loadWebIssueApiRecord database identifier = do
  rows <- query database
    "SELECT id,title,body,revision,status,archived_at,removed_at,updated_at FROM issues WHERE id=?"
    [SqlText identifier]
  pure $ case rows of
    [[SqlText issueId, SqlText title, SqlText body, SqlText rev, SqlText status, archivedAt, removedAt, SqlText updated]] ->
      Just (WebIssueApiRecord issueId title body rev status (archivedAt /= SqlNull) (removedAt /= SqlNull) updated)
    _ -> Nothing

loadWebIssueBundle :: Database -> Text -> IO (Maybe WebIssueBundle)
loadWebIssueBundle database identifier = do
  rows <- query database
    "SELECT id,title,body,status,created_at,updated_at,creation_branch,creation_commit,creation_dirty,archived_at,removed_at,removal_reason,removal_actor,removal_agent_id,revision FROM issues WHERE id=?"
    [SqlText identifier]
  case rows of
    [row] -> case parseDetail row of
      Nothing -> pure Nothing
      Just detail -> do
        tagRows <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag"
          [SqlText identifier]
        commentRows <- query database
          "SELECT id,body,actor,agent_id,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id"
          [SqlText identifier]
        outgoingRows <- query database
          ("SELECT r.kind,r.target_id,COALESCE(i.title,''),COALESCE(i.status,'') FROM issue_relations r " <>
           "LEFT JOIN issues i ON i.id=r.target_id WHERE r.source_id=? ORDER BY r.kind,r.target_id")
          [SqlText identifier]
        incomingRows <- query database
          ("SELECT r.kind,r.source_id,COALESCE(i.title,''),COALESCE(i.status,'') FROM issue_relations r " <>
           "LEFT JOIN issues i ON i.id=r.source_id WHERE r.target_id=? ORDER BY r.kind,r.source_id")
          [SqlText identifier]
        anchorRows <- query database
          "SELECT path,snippet,predicate FROM issue_anchors WHERE issue_id=? ORDER BY path,snippet"
          [SqlText identifier]
        pure $ Just WebIssueBundle
          { wibDetail = detail
          , wibTags = [t | [SqlText t] <- tagRows]
          , wibComments =
              [ WebIssueComment cid body actor (sqlMaybeText agentId) created
              | [SqlText cid, SqlText body, SqlText actor, agentId, SqlText created] <- commentRows
              ]
          , wibOutgoing =
              [ WebIssueRelation kind other title st
              | [SqlText kind, SqlText other, SqlText title, SqlText st] <- outgoingRows
              ]
          , wibIncoming =
              [ WebIssueRelation kind other title st
              | [SqlText kind, SqlText other, SqlText title, SqlText st] <- incomingRows
              ]
          , wibAnchors =
              [ WebIssueAnchor p s pr
              | [SqlText p, SqlText s, SqlText pr] <- anchorRows
              ]
          }
    _ -> pure Nothing
 where
  parseDetail = \case
    [SqlText issueId, _, _, _, _, _, _, _, _, _, SqlText removedAt,
     SqlText reason, SqlText actor, agentId, _] ->
      Just (WebIssueRemoved (WebIssueRemovedRecord issueId removedAt reason actor (sqlMaybeText agentId)))
    [SqlText issueId, SqlText title, SqlText body, SqlText status,
     SqlText created, SqlText updated, branch, commit, dirty, archivedAt,
     SqlNull, _, _, _, SqlText issueRevision] ->
      Just (WebIssueActive WebIssueActiveRecord
        { wiaId = issueId
        , wiaTitle = title
        , wiaBody = body
        , wiaStatus = status
        , wiaCreatedAt = created
        , wiaUpdatedAt = updated
        , wiaBranch = sqlMaybeText branch
        , wiaCommit = sqlMaybeText commit
        , wiaDirty = case dirty of
            SqlInteger 0 -> Just False
            SqlInteger _ -> Just True
            _ -> Nothing
        , wiaArchived = archivedAt /= SqlNull
        , wiaRevision = issueRevision
        })
    _ -> Nothing

loadWebIssuePreview :: Database -> Text -> IO (Maybe WebIssuePreview)
loadWebIssuePreview database ident = do
  rows <- query database
    "SELECT id,title,body,status,updated_at,archived_at,removed_at FROM issues WHERE id=? LIMIT 1"
    [SqlText ident]
  case rows of
    [[SqlText iid, SqlText title, SqlText body, SqlText st, SqlText updated, archivedAt, SqlNull]] -> do
      tagRows <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag" [SqlText iid]
      let tags = [t | [SqlText t] <- tagRows]
      pure (Just (WebIssuePreviewLive (WebIssuePreviewActive iid title body st updated (archivedAt /= SqlNull) tags)))
    [[SqlText iid, _, _, _, _, _, SqlText removedAt]] ->
      pure (Just (WebIssuePreviewGone iid removedAt))
    _ -> pure Nothing

loadWebAllIssueTags :: Database -> IO (Map Text [Text])
loadWebAllIssueTags database = do
  rows <- query database "SELECT issue_id,tag FROM issue_tags ORDER BY tag" []
  pure (Map.fromListWith (<>) [(iid, [tag]) | [SqlText iid, SqlText tag] <- rows])

loadWebFilteredIssues
  :: Database -> WebIssueScope -> WebIssueFilterParams -> Maybe (Int, Int) -> IO [WebIssueRow]
loadWebFilteredIssues database scope filters maybePage = do
  let (filterSql, filterParams) = webIssueFilterSql filters
      scopeSql = "FROM issues WHERE removed_at IS NULL AND " <> webIssueScopeSql scope <> " AND " <> filterSql
      (pageSql, pageParams) = case maybePage of
        Nothing -> ("", [])
        Just (lim, off) -> (" LIMIT ? OFFSET ?", [SqlInteger (fromIntegral lim), SqlInteger (fromIntegral off)])
  rows <- query database
    ("SELECT id,title,body,status,updated_at " <> scopeSql <>
     " ORDER BY " <> statusOrderSql <> ",updated_at DESC,id" <> pageSql)
    (filterParams <> pageParams)
  pure
    [ WebIssueRow iid title body st upd
    | [SqlText iid, SqlText title, SqlText body, SqlText st, SqlText upd] <- rows
    ]

loadWebFilteredStatusCounts :: Database -> WebIssueScope -> WebIssueFilterParams -> IO [(Text, Int)]
loadWebFilteredStatusCounts database scope filters = do
  let (filterSql, filterParams) = webIssueFilterSql filters
      scopeSql = "FROM issues WHERE removed_at IS NULL AND " <> webIssueScopeSql scope <> " AND " <> filterSql
  rows <- query database ("SELECT status,COUNT(*) " <> scopeSql <> " GROUP BY status") filterParams
  pure [(st, fromIntegral cnt) | [SqlText st, SqlInteger cnt] <- rows]

loadWebDecisionIssueBodies :: Database -> IO (Map Text (Text, Text, Text))
loadWebDecisionIssueBodies database = do
  rows <- query database "SELECT id,body,status,updated_at FROM issues WHERE removed_at IS NULL" []
  pure (Map.fromList [(iid, (body, st, upd)) | [SqlText iid, SqlText body, SqlText st, SqlText upd] <- rows])

loadWebIssuesForUnlinked :: Database -> Int -> IO [(Text, Text, Text)]
loadWebIssuesForUnlinked database limit = do
  rows <- query database
    "SELECT id,title,body FROM issues WHERE removed_at IS NULL AND archived_at IS NULL ORDER BY updated_at DESC LIMIT ?"
    [SqlInteger (fromIntegral limit)]
  pure [(iid, title, body) | [SqlText iid, SqlText title, SqlText body] <- rows]

-- ---------------------------------------------------------------------------
-- Workspace summary & tag preview queries
-- ---------------------------------------------------------------------------

data WebWorkspaceBase = WebWorkspaceBase
  { wwbDocuments :: ![WebDocSummary]
  , wwbTagCounts :: ![(Text, Int)]
  , wwbAllTags :: ![Text]
  , wwbActiveIssues :: ![(Text, Text)]
  , wwbCommentCounts :: !(Map Text Int)
  , wwbSecretCount :: !Int
  }
  deriving stock (Eq, Show)

loadWebWorkspaceBase :: Database -> IO WebWorkspaceBase
loadWebWorkspaceBase database = do
  docRows <- query database
    "SELECT id,path,COALESCE(title,'') FROM documents ORDER BY path" []
  tagCountRows <- query database
    "SELECT t.tag,COUNT(*) FROM issue_tags t JOIN issues i ON i.id=t.issue_id WHERE i.removed_at IS NULL AND i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') GROUP BY t.tag ORDER BY COUNT(*) DESC,t.tag" []
  allTagRows <- query database "SELECT DISTINCT tag FROM issue_tags ORDER BY tag" []
  activeIssueRows <- query database "SELECT id,title FROM issues WHERE removed_at IS NULL" []
  commentCountRows <- query database "SELECT issue_id,COUNT(*) FROM issue_comments GROUP BY issue_id" []
  secretCountRows <- query database "SELECT COUNT(*) FROM secrets" []
  let secretCount = case secretCountRows of
        [[cnt]] -> sqlInt cnt
        _ -> 0
  pure WebWorkspaceBase
    { wwbDocuments = [WebDocSummary did path title | [SqlText did, SqlText path, SqlText title] <- docRows]
    , wwbTagCounts = [(tag, fromIntegral cnt) | [SqlText tag, SqlInteger cnt] <- tagCountRows]
    , wwbAllTags = [tag | [SqlText tag] <- allTagRows]
    , wwbActiveIssues = [(iid, title) | [SqlText iid, SqlText title] <- activeIssueRows]
    , wwbCommentCounts = Map.fromList [(iid, fromIntegral cnt) | [SqlText iid, SqlInteger cnt] <- commentCountRows]
    , wwbSecretCount = secretCount
    }

loadWebIssueStatusFlags :: Database -> WebIssueFilterParams -> IO [(Text, Text, Bool)]
loadWebIssueStatusFlags database filters = do
  let (filterSql, filterParams) = webIssueFilterSql filters
  rows <- query database
    ("SELECT id,status,archived_at FROM issues WHERE removed_at IS NULL AND " <> filterSql)
    filterParams
  pure [(iid, st, arch /= SqlNull) | [SqlText iid, SqlText st, arch] <- rows]

loadWebIssueCounts :: Database -> WebIssueFilterParams -> IO WebIssueCountSummary
loadWebIssueCounts database filters = do
  let (filterSql, filterParams) = webIssueFilterSql filters
  rows <- query database
    ("SELECT SUM(CASE WHEN archived_at IS NULL AND status NOT IN ('done','cancelled') THEN 1 ELSE 0 END)," <>
     "SUM(CASE WHEN archived_at IS NULL THEN 1 ELSE 0 END)," <>
     "SUM(CASE WHEN archived_at IS NOT NULL THEN 1 ELSE 0 END)," <>
     "SUM(CASE WHEN archived_at IS NULL AND status='backlog' THEN 1 ELSE 0 END) FROM issues WHERE removed_at IS NULL AND " <>
     filterSql)
    filterParams
  pure $ case rows of
    [[openVal, totalVal, archVal, backVal]] ->
      WebIssueCountSummary (sqlInt openVal) (sqlInt totalVal) (sqlInt archVal) (sqlInt backVal)
    _ -> WebIssueCountSummary 0 0 0 0

data WebTagPreview = WebTagPreview
  { wtpOpenCount :: !Int
  , wtpTotalCount :: !Int
  , wtpSampleIssues :: ![(Text, Text, Text)]
  }
  deriving stock (Eq, Show)

loadWebTagPreview :: Database -> Text -> IO WebTagPreview
loadWebTagPreview database tagName = do
  countRows <- query database
    ("SELECT SUM(CASE WHEN i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') THEN 1 ELSE 0 END)," <>
     "COUNT(*) FROM issue_tags t JOIN issues i ON i.id=t.issue_id WHERE i.removed_at IS NULL AND t.tag=?")
    [SqlText tagName]
  sampleRows <- query database
    ("SELECT i.id,i.title,i.status FROM issue_tags t JOIN issues i ON i.id=t.issue_id " <>
     "WHERE i.removed_at IS NULL AND i.archived_at IS NULL AND t.tag=? " <>
     "ORDER BY CASE WHEN i.status IN ('done','cancelled') THEN 1 ELSE 0 END, " <> statusOrderSql <> ", i.updated_at DESC LIMIT 4")
    [SqlText tagName]
  let (openC, totalC) = case countRows of
        [[o, tot]] -> (sqlInt o, sqlInt tot)
        _ -> (0, 0)
      samples = [(iid, title, st) | [SqlText iid, SqlText title, SqlText st] <- sampleRows]
  pure (WebTagPreview openC totalC samples)

-- ---------------------------------------------------------------------------
-- Secrets & commit mention queries
-- ---------------------------------------------------------------------------

data WebSecretSummary = WebSecretSummary
  { wssName :: !Text
  , wssDescription :: !Text
  , wssEpoch :: !Int
  }
  deriving stock (Eq, Show)

data WebSecretCipher = WebSecretCipher
  { wscName :: !Text
  , wscEpoch :: !Int
  , wscNonce :: !Text
  , wscCiphertext :: !Text
  }
  deriving stock (Eq, Show)

loadWebSecrets :: Database -> IO [WebSecretSummary]
loadWebSecrets database = do
  rows <- query database
    "SELECT name,COALESCE(description,''),epoch FROM secrets ORDER BY name" []
  pure
    [ WebSecretSummary name desc (sqlInt epochVal)
    | [SqlText name, SqlText desc, epochVal] <- rows
    ]

loadWebSecretCipher :: Database -> Text -> IO (Maybe WebSecretCipher)
loadWebSecretCipher database secretName = do
  rows <- query database
    "SELECT name,epoch,nonce,ciphertext FROM secrets WHERE name=? LIMIT 1"
    [SqlText secretName]
  pure $ case rows of
    [[SqlText name, epochVal, SqlText nonce, SqlText cipher]] ->
      Just (WebSecretCipher name (sqlInt epochVal) nonce cipher)
    _ -> Nothing

loadWebMentionedCommitShas :: Database -> IO (Set Text)
loadWebMentionedCommitShas database = do
  creationRows <- query database
    "SELECT DISTINCT lower(creation_commit) FROM issues WHERE removed_at IS NULL AND creation_commit IS NOT NULL AND creation_commit <> ''" []
  refRows <- query database
    "SELECT DISTINCT lower(target) FROM references_index WHERE kind='commit'" []
  pure $ Set.fromList
    ([sha | [SqlText sha] <- creationRows] <> [sha | [SqlText sha] <- refRows])

-- ---------------------------------------------------------------------------
-- Backlink & workspace search candidate queries
-- ---------------------------------------------------------------------------

data WebBacklinkIssueRow = WebBacklinkIssueRow
  { wbiId :: !Text
  , wbiTitle :: !Text
  , wbiStatus :: !Text
  , wbiArchived :: !Bool
  , wbiBody :: !Text
  , wbiUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebBacklinkCreationRow = WebBacklinkCreationRow
  { wbcId :: !Text
  , wbcTitle :: !Text
  , wbcStatus :: !Text
  , wbcArchived :: !Bool
  , wbcUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebBacklinkCommentRow = WebBacklinkCommentRow
  { wbcmIssueId :: !Text
  , wbcmTitle :: !Text
  , wbcmStatus :: !Text
  , wbcmArchived :: !Bool
  , wbcmBody :: !Text
  , wbcmCreatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebBacklinkDocRow = WebBacklinkDocRow
  { wbdId :: !Text
  , wbdPath :: !Text
  , wbdTitle :: !Text
  , wbdContent :: !Text
  , wbdUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebBacklinkRefDocRow = WebBacklinkRefDocRow
  { wbrId :: !Text
  , wbrPath :: !Text
  , wbrTitle :: !Text
  , wbrUpdatedAt :: !Text
  , wbrKind :: !Text
  }
  deriving stock (Eq, Show)

data WebBacklinkCandidates = WebBacklinkCandidates
  { wbkIssues :: ![WebBacklinkIssueRow]
  , wbkCreation :: ![WebBacklinkCreationRow]
  , wbkComments :: ![WebBacklinkCommentRow]
  , wbkDocs :: ![WebBacklinkDocRow]
  , wbkRefDocs :: ![WebBacklinkRefDocRow]
  }
  deriving stock (Eq, Show)

loadWebBacklinkCandidates
  :: Database
  -> Text          -- ^ targetKind ("issue" | "doc" | "commit")
  -> Text          -- ^ targetId
  -> Maybe Text    -- ^ maybeDocPath (with gremlin:/ prefix if doc)
  -> Maybe Text    -- ^ bareDocPath
  -> Text          -- ^ shortId (lowercase prefix)
  -> Text          -- ^ ftsQuery
  -> IO WebBacklinkCandidates
loadWebBacklinkCandidates database targetKind targetId maybeDocPath bareDocPath shortId ftsQuery = do
  let lowerTarget = Text.toLower targetId
      excludeIssueId = if targetKind == "issue" then targetId else ""
      excludeDocId = if targetKind == "doc" then targetId else ""
      bareText = fromMaybe "" bareDocPath
      docPathText = fromMaybe "" maybeDocPath

  issueBodyRows <- do
    res <- tryDatabaseOrIO $ query database
      ("SELECT i.id,i.title,i.status,i.archived_at,i.body,i.updated_at " <>
       "FROM search_index s JOIN issues i ON i.id=s.entity_id " <>
       "WHERE s.entity_type='issue' AND search_index MATCH ? AND i.removed_at IS NULL AND i.id<>? LIMIT 80")
      [SqlText ftsQuery, SqlText excludeIssueId]
    case res of
      Right rs -> pure rs
      Left _ -> query database
        ("SELECT id,title,status,archived_at,body,updated_at FROM issues " <>
         "WHERE removed_at IS NULL AND id<>? AND (INSTR(lower(body),?)>0 OR (?<>'' AND INSTR(body,?)>0)) LIMIT 80")
        [SqlText excludeIssueId, SqlText shortId, SqlText bareText, SqlText bareText]

  creationRows <- if targetKind == "commit"
    then query database
      "SELECT id,title,status,archived_at,updated_at FROM issues WHERE removed_at IS NULL AND lower(creation_commit)=? LIMIT 40"
      [SqlText lowerTarget]
    else pure []

  commentRows <- query database
    ("SELECT c.issue_id,i.title,i.status,i.archived_at,c.body,c.created_at " <>
     "FROM issue_comments c JOIN issues i ON i.id=c.issue_id " <>
     "WHERE i.removed_at IS NULL AND c.issue_id<>? AND " <>
     "(INSTR(lower(c.body),?)>0 OR (?<>'' AND INSTR(c.body,?)>0)) " <>
     "ORDER BY c.created_at DESC LIMIT 120")
    [SqlText excludeIssueId, SqlText shortId, SqlText bareText, SqlText bareText]

  docBodyRows <- do
    res <- tryDatabaseOrIO $ query database
      ("SELECT d.id,d.path,COALESCE(d.title,''),d.content,d.updated_at " <>
       "FROM search_index s JOIN documents d ON d.id=s.entity_id " <>
       "WHERE s.entity_type='doc' AND search_index MATCH ? AND d.id<>? LIMIT 80")
      [SqlText ftsQuery, SqlText excludeDocId]
    case res of
      Right rs -> pure rs
      Left _ -> query database
        ("SELECT id,path,COALESCE(title,''),content,updated_at FROM documents " <>
         "WHERE id<>? AND (INSTR(lower(content),?)>0 OR (?<>'' AND INSTR(content,?)>0)) LIMIT 80")
        [SqlText excludeDocId, SqlText shortId, SqlText bareText, SqlText bareText]

  refDocRows <- query database
    ("SELECT d.id,d.path,COALESCE(d.title,''),d.updated_at,r.kind " <>
     "FROM references_index r JOIN documents d ON d.id=r.source_id " <>
     "WHERE r.source_type='doc' AND d.id<>? AND (r.target=? OR (?<>'' AND r.target=?)) LIMIT 40")
    [SqlText excludeDocId, SqlText targetId, SqlText docPathText, SqlText docPathText]

  pure WebBacklinkCandidates
    { wbkIssues =
        [ WebBacklinkIssueRow iid title st (arch /= SqlNull) body upd
        | [SqlText iid, SqlText title, SqlText st, arch, SqlText body, SqlText upd] <- issueBodyRows
        ]
    , wbkCreation =
        [ WebBacklinkCreationRow iid title st (arch /= SqlNull) upd
        | [SqlText iid, SqlText title, SqlText st, arch, SqlText upd] <- creationRows
        ]
    , wbkComments =
        [ WebBacklinkCommentRow iid title st (arch /= SqlNull) cBody created
        | [SqlText iid, SqlText title, SqlText st, arch, SqlText cBody, SqlText created] <- commentRows
        ]
    , wbkDocs =
        [ WebBacklinkDocRow did path title content upd
        | [SqlText did, SqlText path, SqlText title, SqlText content, SqlText upd] <- docBodyRows
        ]
    , wbkRefDocs =
        [ WebBacklinkRefDocRow did path title upd kind
        | [SqlText did, SqlText path, SqlText title, SqlText upd, SqlText kind] <- refDocRows
        ]
    }

data WebSearchIssueRow = WebSearchIssueRow
  { wsiId :: !Text
  , wsiTitle :: !Text
  , wsiStatus :: !Text
  , wsiArchived :: !Bool
  , wsiUpdatedAt :: !Text
  }
  deriving stock (Eq, Show)

data WebSearchTagHit = WebSearchTagHit
  { wstTag :: !Text
  , wstOpenCount :: !Int
  , wstTotalCount :: !Int
  }
  deriving stock (Eq, Show)

loadWebRecentIssues :: Database -> Int -> IO [(Text, Text, Text)]
loadWebRecentIssues database limit = do
  rows <- query database
    ("SELECT id,title,status FROM issues WHERE removed_at IS NULL AND archived_at IS NULL " <>
     "AND status NOT IN ('done','cancelled') ORDER BY updated_at DESC LIMIT ?")
    [SqlInteger (fromIntegral limit)]
  pure [(iid, title, st) | [SqlText iid, SqlText title, SqlText st] <- rows]

loadWebSearchIssueCandidates
  :: Database -> Text -> Text -> Text
  -> IO ([WebSearchIssueRow], [WebSearchIssueRow], [WebSearchIssueRow])
loadWebSearchIssueCandidates database prefixPat likePat ftsQuery = do
  idRows <- query database
    ("SELECT id,title,status,archived_at,updated_at FROM issues " <>
     "WHERE removed_at IS NULL AND lower(id) LIKE ? ESCAPE '\\' LIMIT 6")
    [SqlText prefixPat]
  ftsRows <- do
    res <- tryDatabaseOrIO $ query database
      ("SELECT i.id,i.title,i.status,i.archived_at,i.updated_at " <>
       "FROM search_index s JOIN issues i ON i.id=s.entity_id " <>
       "WHERE s.entity_type='issue' AND search_index MATCH ? AND i.removed_at IS NULL " <>
       "ORDER BY rank LIMIT 12")
      [SqlText ftsQuery]
    pure (either (const []) id res)
  likeRows <- query database
    ("SELECT id,title,status,archived_at,updated_at FROM issues " <>
     "WHERE removed_at IS NULL AND lower(title) LIKE ? ESCAPE '\\' " <>
     "ORDER BY updated_at DESC LIMIT 10")
    [SqlText likePat]
  pure (parseRows idRows, parseRows likeRows, parseRows ftsRows)
 where
  parseRows rows =
    [ WebSearchIssueRow iid title st (arch /= SqlNull) upd
    | [SqlText iid, SqlText title, SqlText st, arch, SqlText upd] <- rows
    ]

loadWebIssueTagsLimited :: Database -> Text -> Int -> IO [Text]
loadWebIssueTagsLimited database iid limit = do
  rows <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag LIMIT ?"
    [SqlText iid, SqlInteger (fromIntegral limit)]
  pure [t | [SqlText t] <- rows]

loadWebSearchDocCandidates :: Database -> Text -> Text -> Text -> IO ([WebDocSummary], [WebDocSummary])
loadWebSearchDocCandidates database prefixPat likePat ftsQuery = do
  likeRows <- query database
    ("SELECT id,path,COALESCE(title,''),updated_at FROM documents " <>
     "WHERE lower(id) LIKE ? ESCAPE '\\' OR lower(path) LIKE ? ESCAPE '\\' OR lower(COALESCE(title,'')) LIKE ? ESCAPE '\\' " <>
     "ORDER BY updated_at DESC LIMIT 8")
    [SqlText prefixPat, SqlText likePat, SqlText likePat]
  ftsRows <- do
    res <- tryDatabaseOrIO $ query database
      ("SELECT d.id,d.path,COALESCE(d.title,''),d.updated_at " <>
       "FROM search_index s JOIN documents d ON d.id=s.entity_id " <>
       "WHERE s.entity_type='doc' AND search_index MATCH ? ORDER BY rank LIMIT 8")
      [SqlText ftsQuery]
    pure (either (const []) id res)
  let parseDocs rows = [WebDocSummary did path title | [SqlText did, SqlText path, SqlText title, _] <- rows]
  pure (parseDocs likeRows, parseDocs ftsRows)

loadWebSearchTags :: Database -> Text -> Text -> IO [WebSearchTagHit]
loadWebSearchTags database tagLike tagQuery = do
  rows <- query database
    ("SELECT t.tag, SUM(CASE WHEN i.archived_at IS NULL AND i.status NOT IN ('done','cancelled') THEN 1 ELSE 0 END), COUNT(*) " <>
     "FROM issue_tags t JOIN issues i ON i.id=t.issue_id " <>
     "WHERE i.removed_at IS NULL AND lower(t.tag) LIKE ? ESCAPE '\\' " <>
     "GROUP BY t.tag ORDER BY CASE WHEN lower(t.tag)=? THEN 0 ELSE 1 END, 2 DESC, t.tag LIMIT 4")
    [SqlText tagLike, SqlText tagQuery]
  pure
    [ WebSearchTagHit tagName (sqlInt openVal) (sqlInt totVal)
    | [SqlText tagName, openVal, totVal] <- rows
    ]

-- ---------------------------------------------------------------------------
-- Shared SQL clauses & decoders
-- ---------------------------------------------------------------------------

statusOrderSql :: Text
statusOrderSql = "CASE status WHEN 'in_progress' THEN 0 WHEN 'blocked' THEN 1 WHEN 'ready' THEN 2 " <>
  "WHEN 'backlog' THEN 3 WHEN 'done' THEN 4 WHEN 'cancelled' THEN 5 ELSE 6 END"

webIssueScopeSql :: WebIssueScope -> Text
webIssueScopeSql = \case
  WebScopeOpen -> "archived_at IS NULL AND status NOT IN ('done','cancelled')"
  WebScopeCurrent -> "archived_at IS NULL"
  WebScopeArchived -> "archived_at IS NOT NULL"
  WebScopeState state archived ->
    "archived_at IS " <> (if archived then "NOT " else "") <>
    "NULL AND status='" <> Text.replace "'" "''" state <> "'"

webIssueFilterSql :: WebIssueFilterParams -> (Text, [SqlValue])
webIssueFilterSql WebIssueFilterParams {..} =
  ( "(? IS NULL OR EXISTS (SELECT 1 FROM issue_tags t WHERE t.issue_id=issues.id AND t.tag=?)) AND " <>
    "(? IS NULL OR instr(lower(issues.id || ' ' || issues.title || ' ' || issues.body), ?) > 0 OR " <>
    "EXISTS (SELECT 1 FROM issue_tags s WHERE s.issue_id=issues.id AND instr(lower(s.tag), ?) > 0))"
  , [tag, tag, needle, needle, needle] )
 where
  tag = maybe SqlNull SqlText wifTag
  needle = maybe SqlNull (SqlText . Text.toLower) wifNeedle

sqlInt :: SqlValue -> Int
sqlInt (SqlInteger n) = fromIntegral n
sqlInt _ = 0

sqlMaybeText :: SqlValue -> Maybe Text
sqlMaybeText (SqlText t) = Just t
sqlMaybeText _ = Nothing
