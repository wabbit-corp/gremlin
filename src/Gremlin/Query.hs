module Gremlin.Query
  ( -- * Entity & target reference resolution
    escapeSqlLike
  , entityRevision
  , validateDependencyAddition
  , resolveIssueRef
  , resolveAnyIssueRef
  , resolveDocRef
  , resolveReviewRef
  , resolveReviewTarget
  , resolveTypedReviewTarget
  , repositoryGitState
  , requireReviewsEnabled
    -- * Margin reviews read model
  , MarginReviewReply (..)
  , MarginReviewRecord (..)
  , loadMarginReviews
  , loadMarginReviewById
  , marginReviewToJson
    -- * TUI read model & queries
  , TuiQuery (..)
  , TuiIssue (..)
  , TuiResult (..)
  , TuiDetail (..)
  , initialTuiQuery
  , setTuiTags
  , readTuiIssues
  , readTuiDetail
  , module Gremlin.Query.Web
  ) where

import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.=))
import Data.Bifunctor (first)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Gremlin.Config (configReviewsEnabled, loadRepoConfig)
import Gremlin.Database (Database, SqlValue (..), query)
import Gremlin.PathSafety (normalizePortableRelPath, safeRepoFile)
import Gremlin.Query.Web
import Gremlin.Repository (Repository, gitText)
import Gremlin.TagExpression
  ( TagExpression (..)
  , TagFilter
  , combinedTagExpression
  , parseTagExpression
  , renderTagParseError
  )
import Gremlin.TUI.Markdown (Block, parseMarkdown)
import Gremlin.Types
  ( ArchiveSelection (..)
  , ErrorCode (..)
  , GremlinError
  , ReviewTargetKind (..)
  , reviewTargetKindText
  , throwGremlinError
  )

-- | Escape @\\@, @%@, and @_@ for use in @SQL LIKE ? ESCAPE '\\'@ predicates.
escapeSqlLike :: Text -> Text
escapeSqlLike =
  Text.replace "_" "\\_"
    . Text.replace "%" "\\%"
    . Text.replace "\\" "\\\\"

entityRevision :: Database -> Text -> Text -> IO Text
entityRevision database table identifier = do
  rows <- query database ("SELECT revision FROM " <> table <> " WHERE id=?") [SqlText identifier]
  case rows of
    [[SqlText revision]] -> pure revision
    _ -> throwGremlinError ErrValidation ("unknown " <> table <> " entity: " <> identifier)

validateDependencyAddition :: Database -> Text -> Text -> IO ()
validateDependencyAddition database source target = do
  when (source == target) (throwGremlinError ErrValidation "an issue cannot depend on itself")
  cycleRows <- query database
    "WITH RECURSIVE reachable(id) AS (SELECT target_id FROM issue_relations WHERE source_id=? AND kind='depends-on' UNION SELECT r.target_id FROM issue_relations r JOIN reachable p ON r.source_id=p.id WHERE r.kind='depends-on') SELECT 1 FROM reachable WHERE id=? LIMIT 1"
    [SqlText target, SqlText source]
  unless (null cycleRows) (throwGremlinError ErrConflict "dependency relation would create a cycle")

resolveIssueRef :: Database -> Text -> IO Text
resolveIssueRef = resolveIssueReference False

resolveAnyIssueRef :: Database -> Text -> IO Text
resolveAnyIssueRef = resolveIssueReference True

resolveIssueReference :: Bool -> Database -> Text -> IO Text
resolveIssueReference includeRemoved database reference = do
  let visibility = if includeRemoved then "" else " AND removed_at IS NULL"
  exact <- query database ("SELECT id FROM issues WHERE id=?" <> visibility)
    [SqlText reference]
  case exact of
    [[SqlText identifier]] -> pure identifier
    [] -> do
      rows <- query database
        ("SELECT id FROM issues WHERE id LIKE ? ESCAPE '\\'" <> visibility <> " ORDER BY id")
        [SqlText (escapeSqlLike reference <> "%")]
      case rows of
        [[SqlText identifier]] -> pure identifier
        [] -> throwGremlinError ErrValidation ("unknown reference: " <> reference)
        _ -> throwGremlinError ErrValidation ("ambiguous reference: " <> reference)
    _ -> throwGremlinError ErrValidation ("ambiguous reference: " <> reference)

resolveDocRef :: Database -> Text -> IO Text
resolveDocRef database reference = do
  exact <- query database "SELECT id FROM documents WHERE id=? OR path=?" [SqlText reference, SqlText reference]
  case exact of
    [[SqlText identifier]] -> pure identifier
    [] | "/" `Text.isPrefixOf` reference -> do
      virtual <- query database "SELECT id FROM documents WHERE path=?" [SqlText ("gremlin:" <> reference)]
      case virtual of
        [[SqlText identifier]] -> pure identifier
        [] -> resolveByPrefix database "documents" "id" reference
        _ -> throwGremlinError ErrValidation "ambiguous document reference"
    [] -> resolveByPrefix database "documents" "id" reference
    _ -> throwGremlinError ErrValidation "ambiguous document reference"

resolveReviewRef :: Database -> Text -> IO Text
resolveReviewRef database reference = do
  exact <- query database "SELECT id FROM margin_reviews WHERE id=?" [SqlText reference]
  case exact of
    [[SqlText rid]] -> pure rid
    _ -> do
      rows <- query database
        "SELECT id FROM margin_reviews WHERE id LIKE ? ESCAPE '\\' ORDER BY id"
        [SqlText (escapeSqlLike reference <> "%")]
      case rows of
        [[SqlText rid]] -> pure rid
        [] -> throwGremlinError ErrNotFound ("unknown margin review: " <> reference)
        _ -> throwGremlinError ErrValidation ("ambiguous margin review prefix: " <> reference)

resolveByPrefix :: Database -> Text -> Text -> Text -> IO Text
resolveByPrefix database table column reference = do
  rows <- query database
    ("SELECT " <> column <> " FROM " <> table <> " WHERE " <> column <> " LIKE ? ESCAPE '\\' ORDER BY " <> column)
    [SqlText (escapeSqlLike reference <> "%")]
  case rows of
    [[SqlText identifier]] -> pure identifier
    [] -> throwGremlinError ErrValidation ("unknown reference: " <> reference)
    _ -> throwGremlinError ErrValidation ("ambiguous reference: " <> reference)

-- | Resolve a review target reference to @(ReviewTargetKind, canonicalId)@
-- across tracked Gremlin documents, active issues, and safe repository files.
resolveReviewTarget :: Repository -> Database -> Text -> IO (ReviewTargetKind, Text)
resolveReviewTarget repo database rawRef = do
  let ref = Text.strip rawRef
      likePattern = escapeSqlLike ref <> "%"
  docExact <- query database "SELECT id FROM documents WHERE id=? OR path=? OR path=?"
    [SqlText ref, SqlText ref, SqlText ("gremlin:" <> ref)]
  case docExact of
    [[SqlText did]] -> pure (ReviewTargetDoc, did)
    _ -> do
      docPrefix <- query database
        "SELECT id FROM documents WHERE id LIKE ? ESCAPE '\\'" [SqlText likePattern]
      case docPrefix of
        [[SqlText did]] -> pure (ReviewTargetDoc, did)
        _ -> do
          issueExact <- query database
            "SELECT id FROM issues WHERE removed_at IS NULL AND (id=? OR id LIKE ? ESCAPE '\\')"
            [SqlText ref, SqlText likePattern]
          case issueExact of
            [[SqlText iid]] -> pure (ReviewTargetIssue, iid)
            _ -> case normalizePortableRelPath ref of
              Just normPath -> do
                safe <- safeRepoFile repo normPath
                if safe
                  then pure (ReviewTargetFile, normPath)
                  else throwGremlinError ErrValidation
                    ("unknown review target (expected doc ID/path, issue ID, or repository file path): " <> ref)
              Nothing -> throwGremlinError ErrValidation
                ("unknown review target (expected doc ID/path, issue ID, or repository file path): " <> ref)

-- | Resolve a review target when the caller explicitly specifies the target kind.
resolveTypedReviewTarget :: Repository -> Database -> ReviewTargetKind -> Text -> IO (ReviewTargetKind, Text)
resolveTypedReviewTarget repo database kind rawRef = do
  let ref = Text.strip rawRef
  when (Text.null ref) $
    throwGremlinError ErrValidation "review target must not be empty"
  case kind of
    ReviewTargetDoc -> do
      did <- resolveDocRef database ref
      pure (ReviewTargetDoc, did)
    ReviewTargetIssue -> do
      iid <- resolveIssueRef database ref
      pure (ReviewTargetIssue, iid)
    ReviewTargetFile -> case normalizePortableRelPath ref of
      Just normPath -> do
        safe <- safeRepoFile repo normPath
        if safe
          then pure (ReviewTargetFile, normPath)
          else throwGremlinError ErrNotFound ("repository file not found or unsafe: " <> ref)
      Nothing -> throwGremlinError ErrValidation ("invalid repository file path: " <> ref)

requireReviewsEnabled :: Database -> IO ()
requireReviewsEnabled database = do
  cfg <- loadRepoConfig database
  unless (configReviewsEnabled cfg) $
    throwGremlinError ErrFeatureDisabled
      "margin reviews are disabled for this repository; enable with `gremlin config set reviews.enabled true`"

repositoryGitState :: Repository -> IO Value
repositoryGitState repo = do
  branch <- optionalGit ["symbolic-ref", "--short", "-q", "HEAD"]
  commit <- optionalGit ["rev-parse", "--verify", "HEAD"]
  dirty <- not . Text.null . Text.strip <$>
    gitText repo ["status", "--porcelain=v1", "--untracked-files=normal"]
  pure (object
    [ "format" .= (1 :: Int)
    , "branch" .= branch
    , "commit" .= commit
    , "worktree_dirty" .= dirty
    ])
 where
  optionalGit arguments = do
    result <- (Right . Text.strip <$> gitText repo arguments) `catches`
      [ Handler (\(_ :: GremlinError) -> pure (Left ()))
      , Handler (\(_ :: IOException) -> pure (Left ()))
      ]
    pure $ case result of
      Right value | not (Text.null value) -> Just value
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Margin reviews read model
-- ---------------------------------------------------------------------------

data MarginReviewReply = MarginReviewReply
  { replyId :: !Text
  , replyBody :: !Text
  , replyActor :: !Text
  , replyAgentId :: !(Maybe Text)
  , replyCreatedAt :: !Text
  }
  deriving stock (Eq, Show)

data MarginReviewRecord = MarginReviewRecord
  { reviewId :: !Text
  , reviewTargetKind :: !Text
  , reviewTargetId :: !Text
  , reviewQuote :: !Text
  , reviewPrefix :: !Text
  , reviewSuffix :: !Text
  , reviewBody :: !Text
  , reviewActor :: !Text
  , reviewAgentId :: !(Maybe Text)
  , reviewStatus :: !Text
  , reviewResolutionNote :: !(Maybe Text)
  , reviewCreatedAt :: !Text
  , reviewUpdatedAt :: !Text
  , reviewResolvedAt :: !(Maybe Text)
  , reviewResolvedBy :: !(Maybe Text)
  , reviewReplies :: ![MarginReviewReply]
  }
  deriving stock (Eq, Show)

loadMarginReviews
  :: Database
  -> Maybe (ReviewTargetKind, Text)
  -> Maybe Text
  -> Bool
  -> IO [MarginReviewRecord]
loadMarginReviews database maybeTarget maybeStatus includeAll = do
  let (targetSql, targetParams) = case maybeTarget of
        Nothing -> ("", [])
        Just (tkind, tid) ->
          (" AND target_kind=? AND target_id=?", [SqlText (reviewTargetKindText tkind), SqlText tid])
      (statusSql, statusParams) = case (includeAll, maybeStatus) of
        (True, _) -> ("", [])
        (False, Just st) -> (" AND status=?", [SqlText st])
        (False, Nothing) -> (" AND status='open'", [])
  rows <- query database
    ("SELECT id,target_kind,target_id,quote,prefix,suffix,body,actor,agent_id,status,resolution_note,created_at,updated_at,resolved_at,resolved_by " <>
     "FROM margin_reviews WHERE 1=1" <> targetSql <> statusSql <> " ORDER BY created_at ASC, id ASC")
    (targetParams <> statusParams)
  traverse (hydrateReviewRow database) rows

loadMarginReviewById :: Database -> Text -> IO (Maybe MarginReviewRecord)
loadMarginReviewById database rid = do
  rows <- query database
    "SELECT id,target_kind,target_id,quote,prefix,suffix,body,actor,agent_id,status,resolution_note,created_at,updated_at,resolved_at,resolved_by FROM margin_reviews WHERE id=?"
    [SqlText rid]
  case rows of
    [row] -> Just <$> hydrateReviewRow database row
    _ -> pure Nothing

hydrateReviewRow :: Database -> [SqlValue] -> IO MarginReviewRecord
hydrateReviewRow database = \case
  [SqlText rid, SqlText tkind, SqlText tid, SqlText quote, SqlText prefix, SqlText suffix,
   SqlText body, SqlText actor, agentId, SqlText status, resNote, SqlText createdAt,
   SqlText updatedAt, resolvedAt, resolvedBy] -> do
    replyRows <- query database
      "SELECT id,body,actor,agent_id,created_at FROM margin_review_replies WHERE review_id=? ORDER BY created_at,id"
      [SqlText rid]
    let replies =
          [ MarginReviewReply rplId rplBody rplActor (sqlMaybeText rplAgent) rplCreated
          | [SqlText rplId, SqlText rplBody, SqlText rplActor, rplAgent, SqlText rplCreated] <- replyRows
          ]
    pure MarginReviewRecord
      { reviewId = rid
      , reviewTargetKind = tkind
      , reviewTargetId = tid
      , reviewQuote = quote
      , reviewPrefix = prefix
      , reviewSuffix = suffix
      , reviewBody = body
      , reviewActor = actor
      , reviewAgentId = sqlMaybeText agentId
      , reviewStatus = status
      , reviewResolutionNote = sqlMaybeText resNote
      , reviewCreatedAt = createdAt
      , reviewUpdatedAt = updatedAt
      , reviewResolvedAt = sqlMaybeText resolvedAt
      , reviewResolvedBy = sqlMaybeText resolvedBy
      , reviewReplies = replies
      }
  _ -> throwGremlinError ErrInternal "invalid margin_reviews row"
 where
  sqlMaybeText (SqlText t) = Just t
  sqlMaybeText _ = Nothing

marginReviewToJson :: MarginReviewRecord -> Value
marginReviewToJson MarginReviewRecord {..} = object
  [ "id" .= reviewId
  , "short_id" .= Text.take 8 reviewId
  , "target_kind" .= reviewTargetKind
  , "target_id" .= reviewTargetId
  , "status" .= reviewStatus
  , "quote" .= reviewQuote
  , "prefix" .= reviewPrefix
  , "suffix" .= reviewSuffix
  , "body" .= reviewBody
  , "actor" .= reviewActor
  , "agent_id" .= reviewAgentId
  , "resolution_note" .= reviewResolutionNote
  , "created_at" .= reviewCreatedAt
  , "updated_at" .= reviewUpdatedAt
  , "resolved_at" .= reviewResolvedAt
  , "resolved_by" .= reviewResolvedBy
  , "replies" .= map replyToJson reviewReplies
  ]
 where
  replyToJson MarginReviewReply {..} = object
    [ "id" .= replyId
    , "body" .= replyBody
    , "actor" .= replyActor
    , "agent_id" .= replyAgentId
    , "created_at" .= replyCreatedAt
    ]

-- ---------------------------------------------------------------------------
-- TUI read model & queries (compiled directly from parsed TagExpression)
-- ---------------------------------------------------------------------------

data TuiQuery = TuiQuery
  { tuiSearch :: !Text
  , tuiTags :: !Text
  , tuiTagExpr :: !(Maybe TagExpression)
  , tuiStatus :: !(Maybe Text)
  , tuiArchives :: !ArchiveSelection
  }
  deriving stock (Eq, Show)

data TuiIssue = TuiIssue
  { tuiId :: !Text
  , tuiTitle :: !Text
  , tuiIssueStatus :: !Text
  , tuiUpdated :: !Text
  , tuiIssueTags :: ![Text]
  }
  deriving stock (Eq, Show)

data TuiResult = TuiResult
  { tuiIssues :: ![TuiIssue]
  , tuiCount :: !Int
  }
  deriving stock (Eq, Show)

data TuiDetail = TuiDetail
  { detailIssue :: !TuiIssue
  , detailBlocks :: ![Block]
  }
  deriving stock (Eq, Show)

initialTuiQuery :: Text -> TagFilter -> Maybe Text -> ArchiveSelection -> TuiQuery
initialTuiQuery search tags status archives =
  let expr = combinedTagExpression tags
  in TuiQuery
      { tuiSearch = search
      , tuiTags = maybe "" expressionText expr
      , tuiTagExpr = expr
      , tuiStatus = case (status, archives) of
          (Nothing, ExcludeArchived) -> Just "open"
          _ -> status
      , tuiArchives = archives
      }
 where
  expressionText (TagName name) = "\"" <> Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" name) <> "\""
  expressionText (TagAnd left right) = "(" <> expressionText left <> " AND " <> expressionText right <> ")"
  expressionText (TagOr left right) = "(" <> expressionText left <> " OR " <> expressionText right <> ")"

setTuiTags :: Text -> TuiQuery -> Either Text TuiQuery
setTuiTags raw q
  | Text.null (Text.strip raw) = Right q {tuiTags = raw, tuiTagExpr = Nothing}
  | otherwise = do
      expr <- first renderTagParseError (parseTagExpression raw)
      Right q {tuiTags = raw, tuiTagExpr = Just expr}

readTuiIssues :: Database -> TuiQuery -> IO TuiResult
readTuiIssues database TuiQuery {..} = do
  let tagPredicate Nothing = ("1=1", [])
      tagPredicate (Just expression) = compile expression
      compile (TagName tag) =
        ("EXISTS (SELECT 1 FROM issue_tags t WHERE t.issue_id=i.id AND t.tag=?)", [SqlText tag])
      compile (TagAnd left right) = combine " AND " left right
      compile (TagOr left right) = combine " OR " left right
      combine operator left right =
        let (l, lp) = compile left; (r, rp) = compile right
        in ("(" <> l <> operator <> r <> ")", lp <> rp)
      (tagSql, tagParameters) = tagPredicate tuiTagExpr
      archiveSql = case tuiArchives of
        ExcludeArchived -> " AND i.archived_at IS NULL"
        IncludeArchived -> ""
        OnlyArchived -> " AND i.archived_at IS NOT NULL"
      (statusSql, statusParameters) = case tuiStatus of
        Nothing -> ("", [])
        Just "open" -> (" AND i.status IN ('backlog','ready','in_progress','blocked')", [])
        Just status -> (" AND i.status=?", [SqlText status])
      terms = Text.words (Text.toCaseFold (Text.strip tuiSearch))
      searchSql = Text.concat (map (const
        (" AND (instr(lower(i.id || ' ' || i.title || ' ' || i.body),?)>0 OR " <>
         "EXISTS (SELECT 1 FROM issue_tags s WHERE s.issue_id=i.id AND instr(lower(s.tag),?)>0))")) terms)
      scope = " FROM issues i WHERE i.removed_at IS NULL AND " <> tagSql <> archiveSql <> statusSql <> searchSql
      parameters = tagParameters <> statusParameters <> concatMap (\term -> [SqlText term, SqlText term]) terms
  counts <- query database ("SELECT COUNT(*)" <> scope) parameters
  rows <- query database
    ("SELECT i.id,i.title,i.status,i.updated_at" <> scope <>
     " ORDER BY CASE i.status WHEN 'in_progress' THEN 0 WHEN 'blocked' THEN 1 WHEN 'ready' THEN 2 WHEN 'backlog' THEN 3 ELSE 4 END,i.updated_at DESC,i.id LIMIT 500") parameters
  let ids = [identifier | [SqlText identifier, _, _, _] <- rows]
  tagRows <- if null ids then pure [] else query database
    ("SELECT issue_id,tag FROM issue_tags WHERE issue_id IN (" <> Text.intercalate "," (map (const "?") ids) <> ") ORDER BY tag") (map SqlText ids)
  let byIssue = Map.fromListWith (<>) [(identifier, [tag]) | [SqlText identifier, SqlText tag] <- tagRows]
      issues = [TuiIssue identifier title status updated (Map.findWithDefault [] identifier byIssue)
               | [SqlText identifier, SqlText title, SqlText status, SqlText updated] <- rows]
  pure (TuiResult issues (case counts of [[SqlInteger count]] -> fromIntegral count; _ -> 0))

readTuiDetail :: Database -> Text -> IO (Maybe TuiDetail)
readTuiDetail database identifier = do
  rows <- query database
    "SELECT title,body,status,updated_at,creation_branch,creation_commit,creation_dirty FROM issues WHERE id=? AND removed_at IS NULL"
    [SqlText identifier]
  tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag" [SqlText identifier]
  comments <- query database "SELECT body,actor,agent_id,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id" [SqlText identifier]
  relations <- query database "SELECT kind,target_id FROM issue_relations WHERE source_id=? ORDER BY kind,target_id" [SqlText identifier]
  pure $ case rows of
    [[SqlText title, SqlText body, SqlText status, SqlText updated, branch, commit, dirty]] ->
      let tagNames = [tag | [SqlText tag] <- tags]
          context = Text.intercalate " · " [value | SqlText value <- [branch, commit]] <>
            (if dirty == SqlInteger 1 then " · work in progress" else "")
          relationText = ["- " <> kind <> " → " <> target | [SqlText kind, SqlText target] <- relations]
          commentText [SqlText content, SqlText actor, agent, SqlText created] =
            ["", "### " <> (case agent of SqlText name -> name; _ -> actor) <> " · " <> created, "", content]
          commentText _ = []
          markdown = Text.intercalate "\n" $
            [body] <> (if Text.null context then [] else ["", "---", "## Source state", context]) <>
            (if null relations then [] else ["", "## Relations"] <> relationText) <>
            (if null comments then [] else ["", "---", "## Comments"] <> concatMap commentText comments)
      in Just (TuiDetail (TuiIssue identifier title status updated tagNames) (parseMarkdown markdown))
    _ -> Nothing
