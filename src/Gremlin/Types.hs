module Gremlin.Types
  ( MessageFormat (..)
  , OutputFormat (..)
  , RelationKind (..)
  , allRelationKinds
  , ConfigKey (..)
  , allConfigKeys
  , configKeyText
  , parseConfigKey
  , currentKeyVersion
  , IssueStatus (..)
  , allIssueStatuses
  , issueStatusText
  , parseIssueStatus
  , isEditableIssueStatus
  , isOpenIssueStatus
  , isUserWaitIssueStatus
  , ClaimState (..)
  , claimStateText
  , ReviewTargetKind (..)
  , reviewTargetKindText
  , parseReviewTargetKind
  , CommentOrigin (..)
  , commentOriginText
  , parseCommentOrigin
  , HealthOnMutation (..)
  , HealthSeverity (..)
  , IssueSort (..)
  , TagExpression (..)
  , TagFilter (..)
  , ArchiveSelection (..)
  , Role (..)
  , VisibilityMode (..)
  , ErrorCode (..)
  , errorCodeText
  , errorCodeExitCode
  , errorCodeHttpStatus
  , defaultErrorHint
  , GremlinError (..)
  , throwGremlinError
  , throwGremlinErrorWithHint
  , issueRefText
  ) where

import Control.Exception (Exception, throwIO)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Gremlin.TagExpression (TagExpression (..), TagFilter (..))

data MessageFormat = Human | Short | Json | JsonLines
  deriving stock (Eq, Generic)

instance Show MessageFormat where
  show Human = "human"
  show Short = "short"
  show Json = "json"
  show JsonLines = "json-lines"

data OutputFormat = OutputMarkdown | OutputJson
  deriving stock (Eq, Generic)

instance Show OutputFormat where
  show OutputMarkdown = "markdown"
  show OutputJson = "json"

data RelationKind = Blocks | DependsOn | DuplicateOf | RelatedTo | References
  deriving stock (Eq, Ord, Enum, Bounded, Generic)

allRelationKinds :: [RelationKind]
allRelationKinds = [minBound .. maxBound]

instance Show RelationKind where
  show Blocks = "blocks"
  show DependsOn = "depends-on"
  show DuplicateOf = "duplicate-of"
  show RelatedTo = "related-to"
  show References = "references"

data ConfigKey
  = CfgMessageFormat
  | CfgDecisionTag
  | CfgUserWaitStatus
  | CfgOnMutation
  | CfgLeaseRefWarningThreshold
  | CfgRelationAliases !RelationKind
  | CfgReviewsEnabled
  deriving stock (Eq, Ord, Show)

allConfigKeys :: [ConfigKey]
allConfigKeys =
  [ CfgMessageFormat
  , CfgDecisionTag
  , CfgUserWaitStatus
  , CfgOnMutation
  , CfgLeaseRefWarningThreshold
  , CfgRelationAliases DependsOn
  , CfgRelationAliases Blocks
  , CfgRelationAliases DuplicateOf
  , CfgRelationAliases RelatedTo
  , CfgRelationAliases References
  , CfgReviewsEnabled
  ]

configKeyText :: ConfigKey -> Text
configKeyText = \case
  CfgMessageFormat -> "output.message_format"
  CfgDecisionTag -> "health.decision_tag"
  CfgUserWaitStatus -> "health.user_wait_status"
  CfgOnMutation -> "health.on_mutation"
  CfgLeaseRefWarningThreshold -> "health.lease_ref_warning_threshold"
  CfgRelationAliases DependsOn -> "relations.depends_on_aliases"
  CfgRelationAliases Blocks -> "relations.blocks_aliases"
  CfgRelationAliases DuplicateOf -> "relations.duplicate_of_aliases"
  CfgRelationAliases RelatedTo -> "relations.related_to_aliases"
  CfgRelationAliases References -> "relations.references_aliases"
  CfgReviewsEnabled -> "reviews.enabled"

parseConfigKey :: Text -> Either Text ConfigKey
parseConfigKey raw = case raw of
  "output.message_format" -> Right CfgMessageFormat
  "health.decision_tag" -> Right CfgDecisionTag
  "health.user_wait_status" -> Right CfgUserWaitStatus
  "health.on_mutation" -> Right CfgOnMutation
  "health.lease_ref_warning_threshold" -> Right CfgLeaseRefWarningThreshold
  "relations.depends_on_aliases" -> Right (CfgRelationAliases DependsOn)
  "relations.blocks_aliases" -> Right (CfgRelationAliases Blocks)
  "relations.duplicate_of_aliases" -> Right (CfgRelationAliases DuplicateOf)
  "relations.related_to_aliases" -> Right (CfgRelationAliases RelatedTo)
  "relations.references_aliases" -> Right (CfgRelationAliases References)
  "reviews.enabled" -> Right CfgReviewsEnabled
  _ -> Left ("unknown config key: " <> raw)

currentKeyVersion :: ConfigKey -> Int
currentKeyVersion = \case
  CfgMessageFormat -> 1
  CfgDecisionTag -> 1
  CfgUserWaitStatus -> 1
  CfgOnMutation -> 1
  CfgLeaseRefWarningThreshold -> 1
  CfgRelationAliases _ -> 1
  CfgReviewsEnabled -> 1

data IssueStatus
  = StatusBacklog
  | StatusReady
  | StatusInProgress
  | StatusBlocked
  | StatusDone
  | StatusCancelled
  deriving stock (Eq, Ord, Enum, Bounded, Show, Generic)

allIssueStatuses :: [IssueStatus]
allIssueStatuses = [minBound .. maxBound]

issueStatusText :: IssueStatus -> Text
issueStatusText = \case
  StatusBacklog -> "backlog"
  StatusReady -> "ready"
  StatusInProgress -> "in_progress"
  StatusBlocked -> "blocked"
  StatusDone -> "done"
  StatusCancelled -> "cancelled"

parseIssueStatus :: Text -> Maybe IssueStatus
parseIssueStatus raw = case Text.toLower (Text.strip raw) of
  "backlog" -> Just StatusBacklog
  "ready" -> Just StatusReady
  "in_progress" -> Just StatusInProgress
  "blocked" -> Just StatusBlocked
  "done" -> Just StatusDone
  "cancelled" -> Just StatusCancelled
  _ -> Nothing

isEditableIssueStatus :: IssueStatus -> Bool
isEditableIssueStatus = \case
  StatusDone -> False
  _ -> True

isOpenIssueStatus :: IssueStatus -> Bool
isOpenIssueStatus = \case
  StatusDone -> False
  StatusCancelled -> False
  _ -> True

isUserWaitIssueStatus :: IssueStatus -> Bool
isUserWaitIssueStatus = \case
  StatusBlocked -> True
  StatusBacklog -> True
  StatusReady -> True
  StatusInProgress -> True
  StatusDone -> False
  StatusCancelled -> False

data ClaimState
  = ClaimActive
  | ClaimContestedWinner
  | ClaimContestedLoser
  deriving stock (Eq, Ord, Show, Generic)

claimStateText :: ClaimState -> Text
claimStateText = \case
  ClaimActive -> "active"
  ClaimContestedWinner -> "contested-winner"
  ClaimContestedLoser -> "contested-loser"

data ReviewTargetKind
  = ReviewTargetDoc
  | ReviewTargetIssue
  | ReviewTargetFile
  deriving stock (Eq, Ord, Show, Generic)

reviewTargetKindText :: ReviewTargetKind -> Text
reviewTargetKindText = \case
  ReviewTargetDoc -> "doc"
  ReviewTargetIssue -> "issue"
  ReviewTargetFile -> "file"

parseReviewTargetKind :: Text -> Maybe ReviewTargetKind
parseReviewTargetKind raw = case Text.toLower (Text.strip raw) of
  "doc" -> Just ReviewTargetDoc
  "issue" -> Just ReviewTargetIssue
  "file" -> Just ReviewTargetFile
  _ -> Nothing

data CommentOrigin = OriginAgent | OriginUser
  deriving stock (Eq, Ord, Show, Generic)

commentOriginText :: CommentOrigin -> Text
commentOriginText = \case
  OriginAgent -> "agent"
  OriginUser -> "user"

parseCommentOrigin :: Text -> Maybe CommentOrigin
parseCommentOrigin raw = case Text.toLower (Text.strip raw) of
  "agent" -> Just OriginAgent
  "user" -> Just OriginUser
  _ -> Nothing

data ArchiveSelection = ExcludeArchived | IncludeArchived | OnlyArchived
  deriving stock (Eq, Show, Generic)

data HealthOnMutation = HealthWarn | HealthOff | HealthRefuse
  deriving stock (Eq, Show, Generic)

data HealthSeverity = SeverityWarning | SeverityError
  deriving stock (Eq, Ord, Show, Generic)

data IssueSort = SortUpdated | SortImpact
  deriving stock (Eq, Show, Generic)

data Role = RoleMember | RoleAdmin
  deriving stock (Eq, Generic)

instance Show Role where
  show RoleMember = "member"
  show RoleAdmin = "admin"

data VisibilityMode = Private | Public
  deriving stock (Eq, Show, Generic)

data ErrorCode
  = ErrNotInitialized
  | ErrNotRepository
  | ErrTrust
  | ErrConflict
  | ErrClaimUnavailable
  | ErrClaimContested
  | ErrValidation
  | ErrNotFound
  | ErrFeatureDisabled
  | ErrBusy
  | ErrInternal
  deriving stock (Eq, Ord, Show, Generic)

errorCodeText :: ErrorCode -> Text
errorCodeText = \case
  ErrNotInitialized -> "not_initialized"
  ErrNotRepository -> "not_repository"
  ErrTrust -> "trust_error"
  ErrConflict -> "conflict"
  ErrClaimUnavailable -> "claim_unavailable"
  ErrClaimContested -> "claim_contested"
  ErrValidation -> "validation_error"
  ErrNotFound -> "not_found"
  ErrFeatureDisabled -> "feature_disabled"
  ErrBusy -> "busy"
  ErrInternal -> "internal_error"

errorCodeExitCode :: ErrorCode -> Int
errorCodeExitCode = \case
  ErrNotInitialized -> 3
  ErrNotRepository -> 3
  ErrTrust -> 4
  ErrConflict -> 5
  ErrClaimUnavailable -> 5
  ErrClaimContested -> 5
  ErrValidation -> 6
  ErrNotFound -> 6
  ErrFeatureDisabled -> 6
  ErrBusy -> 7
  ErrInternal -> 1

errorCodeHttpStatus :: ErrorCode -> Int
errorCodeHttpStatus = \case
  ErrNotInitialized -> 409
  ErrNotRepository -> 400
  ErrTrust -> 403
  ErrConflict -> 409
  ErrClaimUnavailable -> 409
  ErrClaimContested -> 409
  ErrValidation -> 422
  ErrNotFound -> 404
  ErrFeatureDisabled -> 403
  ErrBusy -> 503
  ErrInternal -> 500

defaultErrorHint :: ErrorCode -> Maybe Text
defaultErrorHint = \case
  ErrNotInitialized -> Just "Run `gremlin init` here, or pull an established Gremlin workspace."
  ErrNotRepository -> Just "Run Gremlin inside a Git repository, pass --repo PATH, or set GREMLIN_REPO."
  ErrBusy -> Just "Retry after the current local writer finishes, or increase --lock-timeout."
  ErrClaimUnavailable -> Just "Choose another result from `gremlin issue ready`, or omit ISSUE from `gremlin issue claim` to select available work atomically."
  ErrClaimContested -> Just "Inspect `gremlin status`; only the deterministic winning claimant should continue this issue."
  ErrTrust -> Just "Run `gremlin doctor` and inspect the trust or rollback state before changing it."
  ErrConflict -> Just "Inspect `gremlin doctor` and the affected records before reconciling concurrent work."
  ErrValidation -> Just "Correct the indicated input and retry; no canonical mutation was kept."
  ErrNotFound -> Just "Inspect `gremlin status` or `gremlin grep` to locate the target record."
  ErrFeatureDisabled -> Just "Inspect `gremlin config list` to enable the requested feature."
  ErrInternal -> Just "Run `gremlin doctor`; the canonical refs remain the source of truth."

data GremlinError = GremlinError
  { gremlinErrorCode :: !ErrorCode
  , gremlinErrorMessage :: !Text
  , gremlinErrorHint :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance Exception GremlinError

throwGremlinError :: ErrorCode -> Text -> IO a
throwGremlinError code message = throwIO (GremlinError code message (defaultErrorHint code))

throwGremlinErrorWithHint :: ErrorCode -> Text -> Maybe Text -> IO a
throwGremlinErrorWithHint code message hint =
  throwIO (GremlinError code message (maybe (defaultErrorHint code) Just hint))

issueRefText :: Text -> Text
issueRefText value = if value == "" then "<issue>" else value
