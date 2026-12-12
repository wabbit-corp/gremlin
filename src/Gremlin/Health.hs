module Gremlin.Health
  ( HealthIssue (..)
  , HealthGraph (..)
  , FindingKind (..)
  , findingKindCode
  , HealthFinding (..)
  , findingCode
  , WaitingOnUser (..)
  , HealthSummary (..)
  , HealthReport (..)
  , WhyDependency (..)
  , WhyReason (..)
  , renderWhyReasonText
  , WhyReport (..)
  , loadHealthGraph
  , loadHealthGraphWithLeases
  , analyzeHealth
  , analyzeHealthFiltered
  , filterReportBySeverity
  , diffHealthFindings
  , computeUnblocksCounts
  , explainWhy
  , leaseBloatFinding
  , virtAddIssue
  , virtSetStatus
  , virtLink
  , virtTag
  , virtRemove
  , virtReleaseClaim
  , virtTagRename
  , virtTagRemove
  , severityText
  , findingToJson
  , waitingOnUserToJson
  , healthReportToJson
  , whyReportToJson
  , renderHealthHuman
  , renderWhyHuman
  , renderMutationWarningHuman
  , isActiveStatus
  , isWaitingOnUser
  , winningClaim
  ) where

import Data.Aeson (Value, object, (.=))
import Data.Graph (SCC (..), stronglyConnComp)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (find, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Sequence as Seq
import Data.Sequence (Seq (..))
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Gremlin.Config
  ( RepoConfig
  , configDecisionTag
  , configLeaseRefWarningThreshold
  , configUserWaitStatus
  )
import Gremlin.Database (Database, SqlValue (..), query)
import Gremlin.Lease
  ( LiveLease
  , activeLeasesWithCount
  , claimState
  , liveLeaseAgentId
  , liveLeaseExpiresAt
  , liveLeaseFingerprint
  , liveLeaseId
  , liveLeaseIssue
  )
import Gremlin.Repository (Repository)
import Gremlin.TagExpression (matchesTagExpression)
import Gremlin.Trust (TrustVerificationView)
import Gremlin.Types
  ( ClaimState (..)
  , HealthSeverity (..)
  , TagExpression
  , claimStateText
  , issueStatusText
  )

data HealthIssue = HealthIssue
  { healthIssueId :: !Text
  , healthIssueTitle :: !Text
  , healthIssueStatus :: !Text
  , healthIssueArchived :: !Bool
  , healthIssueRemoved :: !Bool
  , healthIssueTags :: !(Set Text)
  , healthIssueDependsOn :: ![Text]
  , healthIssueActiveClaim :: !(Maybe LiveLease)
  , healthIssueAllClaims :: ![LiveLease]
  }
  deriving stock (Eq, Show)

data HealthGraph = HealthGraph
  { healthGraphIssues :: !(Map Text HealthIssue)
  , healthGraphTotalLeaseRefs :: !Int
  , healthGraphActiveLeases :: !Int
  }
  deriving stock (Eq, Show)

data FindingKind
  = FindingDeadEndMissing
  | FindingDeadEndCancelled
  | FindingDeadEndMisfiledQuestion
  | FindingDeadEndParked
  | FindingCycle
  | FindingBlockedSatisfied
  | FindingDoneWithOpenPrereq
  | FindingInProgressUnclaimed
  | FindingDecisionOutsideInbox
  | FindingLeaseRefBloat
  deriving stock (Eq, Ord, Show, Enum, Bounded)

findingKindCode :: FindingKind -> Text
findingKindCode = \case
  FindingDeadEndMissing -> "dead-end.missing"
  FindingDeadEndCancelled -> "dead-end.cancelled"
  FindingDeadEndMisfiledQuestion -> "dead-end.misfiled-question"
  FindingDeadEndParked -> "dead-end.parked"
  FindingCycle -> "cycle"
  FindingBlockedSatisfied -> "status.blocked-satisfied"
  FindingDoneWithOpenPrereq -> "status.done-with-open-prerequisite"
  FindingInProgressUnclaimed -> "status.in-progress-unclaimed"
  FindingDecisionOutsideInbox -> "decision.outside-inbox"
  FindingLeaseRefBloat -> "leases.ref-bloat"

data HealthFinding = HealthFinding
  { findingKind :: !FindingKind
  , findingSeverity :: !HealthSeverity
  , findingRoot :: !Text
  , findingRootTitle :: !(Maybe Text)
  , findingWaiting :: ![Text]
  , findingPath :: ![Text]
  , findingMessage :: !Text
  , findingHint :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

findingCode :: HealthFinding -> Text
findingCode = findingKindCode . findingKind

data WaitingOnUser = WaitingOnUser
  { waitingDecisionId :: !Text
  , waitingDecisionTitle :: !Text
  , waitingIssues :: ![Text]
  }
  deriving stock (Eq, Show)

data HealthSummary = HealthSummary
  { summaryErrors :: !Int
  , summaryWarnings :: !Int
  , summaryDecisionsWaitingOnUser :: !Int
  , summaryIssuesWaitingOnUser :: !Int
  }
  deriving stock (Eq, Show)

data HealthReport = HealthReport
  { reportFindings :: ![HealthFinding]
  , reportWaitingOnUser :: ![WaitingOnUser]
  , reportSummary :: !HealthSummary
  }
  deriving stock (Eq, Show)

data WhyDependency = WhyDependency
  { whyDepId :: !Text
  , whyDepTitle :: !(Maybe Text)
  , whyDepStatus :: !(Maybe Text)
  , whyDepRemoved :: !Bool
  , whyDepClaim :: !(Maybe LiveLease)
  , whyDepFindings :: ![HealthFinding]
  , whyDepWaitingOnUser :: ![WaitingOnUser]
  }
  deriving stock (Eq, Show)

data WhyReason
  = WhyRemoved
  | WhyArchived !Text
  | WhyWaitingOnUser !Text !Text
  | WhyStatusNotReady !Text
  | WhyClaimed !Text !UTCTime
  | WhyUnsatisfiedDep !WhyDependency
  deriving stock (Eq, Show)

renderWhyReasonText :: WhyReason -> Text
renderWhyReasonText = \case
  WhyRemoved -> "issue has been removed"
  WhyArchived st -> "issue is archived (status: " <> st <> ")"
  WhyWaitingOnUser st tag -> "status is `" <> st <> "` (waiting on user via `" <> tag <> "` tag)"
  WhyStatusNotReady st -> "status is `" <> st <> "` (must be `ready`)"
  WhyClaimed agent expiresAt -> "claimed by " <> agent <> " until " <> renderUtc expiresAt
  WhyUnsatisfiedDep dep -> summarizeDepReason dep

data WhyReport = WhyReport
  { whyIssueId :: !Text
  , whyIssueTitle :: !Text
  , whyIssueStatus :: !Text
  , whyIssueArchived :: !Bool
  , whyIssueRemoved :: !Bool
  , whyReady :: !Bool
  , whyReasons :: ![WhyReason]
  , whyClaims :: ![LiveLease]
  , whyUnsatisfiedDeps :: ![WhyDependency]
  , whySelfFindings :: ![HealthFinding]
  }
  deriving stock (Eq, Show)

loadHealthGraph :: Repository -> TrustVerificationView -> Database -> IO HealthGraph
loadHealthGraph repo view database = do
  (leases, totalRefs) <- activeLeasesWithCount repo view
  loadHealthGraphWithLeases database leases totalRefs

loadHealthGraphWithLeases :: Database -> [LiveLease] -> Int -> IO HealthGraph
loadHealthGraphWithLeases database leases totalRefs = do
  issueRows <- query database
    "SELECT id,title,status,archived_at,removed_at FROM issues" []
  relRows <- query database
    "SELECT source_id,target_id FROM issue_relations WHERE kind='depends-on' ORDER BY source_id,target_id" []
  tagRows <- query database
    "SELECT issue_id,tag FROM issue_tags" []
  let depsByIssue = Map.fromListWith (<>)
        [(src, [dst]) | [SqlText src, SqlText dst] <- relRows]
      tagsByIssue = Map.fromListWith Set.union
        [(iid, Set.singleton tag) | [SqlText iid, SqlText tag] <- tagRows]
      claimsByIssue = Map.fromListWith (<>)
        [(liveLeaseIssue l, [l]) | l <- leases]
      mkIssue [SqlText iid, SqlText title, SqlText status, archivedAt, removedAt] =
        let issueLeases = Map.findWithDefault [] iid claimsByIssue
            winner = winningClaim leases issueLeases
        in Just (iid, HealthIssue
          { healthIssueId = iid
          , healthIssueTitle = title
          , healthIssueStatus = status
          , healthIssueArchived = archivedAt /= SqlNull
          , healthIssueRemoved = removedAt /= SqlNull
          , healthIssueTags = Map.findWithDefault Set.empty iid tagsByIssue
          , healthIssueDependsOn = Map.findWithDefault [] iid depsByIssue
          , healthIssueActiveClaim = winner
          , healthIssueAllClaims = issueLeases
          })
      mkIssue _ = Nothing
      issues = Map.fromList (mapMaybe mkIssue issueRows)
  pure HealthGraph
    { healthGraphIssues = issues
    , healthGraphTotalLeaseRefs = totalRefs
    , healthGraphActiveLeases = length leases
    }

winningClaim :: [LiveLease] -> [LiveLease] -> Maybe LiveLease
winningClaim allLeases = find (\lease -> claimState allLeases lease /= ClaimContestedLoser)

isActiveStatus :: Text -> Bool
isActiveStatus status = status `elem` ["ready", "blocked", "in_progress"]

isActiveIssue :: HealthIssue -> Bool
isActiveIssue issue = not (healthIssueRemoved issue) && isActiveStatus (healthIssueStatus issue)

isParkedIssue :: HealthIssue -> Bool
isParkedIssue issue = not (healthIssueRemoved issue) && healthIssueStatus issue == "backlog"

isClaimed :: HealthIssue -> Bool
isClaimed = isJust . healthIssueActiveClaim

isSatisfiedIssue :: HealthIssue -> Bool
isSatisfiedIssue issue = not (healthIssueRemoved issue) && healthIssueStatus issue == "done"

isWaitingOnUser :: RepoConfig -> HealthIssue -> Bool
isWaitingOnUser cfg issue = case configDecisionTag cfg of
  Nothing -> False
  Just tag ->
    not (healthIssueRemoved issue)
      && tag `Set.member` healthIssueTags issue
      && healthIssueStatus issue == issueStatusText (configUserWaitStatus cfg)

analyzeHealth :: RepoConfig -> HealthGraph -> HealthReport
analyzeHealth cfg = analyzeHealthFiltered cfg Nothing False True

analyzeHealthFiltered
  :: RepoConfig
  -> Maybe TagExpression
  -> Bool -- include archived issues in per-issue checks
  -> Bool -- include lease-ref bloat check
  -> HealthGraph
  -> HealthReport
analyzeHealthFiltered cfg tagFilter includeArchived includeLeaseBloat graph =
  let issues = healthGraphIssues graph
      matchesFilter issue = case tagFilter of
        Nothing -> True
        Just expr -> matchesTagExpression (healthIssueTags issue) expr
      -- Dense integer indexing for all issues plus any missing target IDs
      allMissingTargets = Set.fromList
        [ dep
        | issue <- Map.elems issues
        , dep <- healthIssueDependsOn issue
        , Map.notMember dep issues
        ]
      allIds = Map.keys issues <> Set.toAscList allMissingTargets
      idToIdx = Map.fromList (zip allIds [0 :: Int ..])
      idxToId = IntMap.fromList (zip [0 :: Int ..] allIds)
      lookupIdx iid = fromMaybe (-1) (Map.lookup iid idToIdx)
      lookupId idx = fromMaybe "" (IntMap.lookup idx idxToId)

      -- Reverse adjacency: targetIdx -> [sourceIdx] (for non-removed issues)
      revDeps = IntMap.fromListWith (<>)
        [ (lookupIdx dep, [lookupIdx (healthIssueId issue)])
        | issue <- Map.elems issues
        , not (healthIssueRemoved issue)
        , dep <- healthIssueDependsOn issue
        ]

      startingActiveSet = IntSet.fromList
        [ lookupIdx (healthIssueId issue)
        | issue <- Map.elems issues
        , isActiveIssue issue
        , matchesFilter issue
        ]

      passThroughSet = IntSet.fromList
        [ lookupIdx (healthIssueId issue)
        | issue <- Map.elems issues
        , isPassThrough cfg graph issue
        ]

      -- Candidate dead-end roots (only those actually referenced by >=1 edge)
      deadEndRoots =
        [ (idx, iid, code, reason)
        | idx <- IntMap.keys revDeps
        , let iid = lookupId idx
        , Just (code, reason) <- [classifyDeadEnd cfg graph iid]
        ]

      deadEndFindings = mapMaybe (buildDeadEndFinding cfg graph idxToId revDeps startingActiveSet passThroughSet) deadEndRoots

      -- Candidate waiting-on-user decisions
      decisionNodes =
        [ (lookupIdx (healthIssueId issue), issue)
        | issue <- Map.elems issues
        , isWaitingOnUser cfg issue
        ]

      waitingOnUserList = sortOn (\w -> (Down (length (waitingIssues w)), waitingDecisionId w)) $
        mapMaybe (buildWaitingOnUser idxToId revDeps startingActiveSet passThroughSet) decisionNodes

      -- Defensive cycle detection across traversable nodes (including active starting nodes)
      cycleFindings = detectCycles graph idToIdx startingActiveSet passThroughSet

      -- Per-issue warnings
      perIssueFindings = concatMap (checkPerIssue cfg graph includeArchived)
        [issue | issue <- Map.elems issues, not (healthIssueRemoved issue), matchesFilter issue]

      leaseWarnings = if includeLeaseBloat then maybe [] pure (leaseBloatFinding cfg graph) else []

      sortedDeadEnds = sortOn (\f -> (Down (length (findingWaiting f)), findingCode f, findingRoot f))
        (deadEndFindings <> cycleFindings)
      sortedWarnings = sortOn (\f -> (findingCode f, findingRoot f))
        (perIssueFindings <> leaseWarnings)
      allFindings = sortedDeadEnds <> sortedWarnings
      errorCount = length (filter ((== SeverityError) . findingSeverity) allFindings)
      warningCount = length (filter ((== SeverityWarning) . findingSeverity) allFindings)
      distinctWaitingOnUser = Set.size (Set.fromList (concatMap waitingIssues waitingOnUserList))
  in HealthReport
      { reportFindings = allFindings
      , reportWaitingOnUser = waitingOnUserList
      , reportSummary = HealthSummary
          { summaryErrors = errorCount
          , summaryWarnings = warningCount
          , summaryDecisionsWaitingOnUser = length waitingOnUserList
          , summaryIssuesWaitingOnUser = distinctWaitingOnUser
          }
      }

filterReportBySeverity :: Maybe HealthSeverity -> HealthReport -> HealthReport
filterReportBySeverity Nothing report = report
filterReportBySeverity (Just minSev) report =
  let kept = filter ((>= minSev) . findingSeverity) (reportFindings report)
      errs = length (filter ((== SeverityError) . findingSeverity) kept)
      warns = length (filter ((== SeverityWarning) . findingSeverity) kept)
  in report
      { reportFindings = kept
      , reportSummary = (reportSummary report)
          { summaryErrors = errs
          , summaryWarnings = warns
          }
      }

isPassThrough :: RepoConfig -> HealthGraph -> HealthIssue -> Bool
isPassThrough cfg graph issue =
  (isActiveIssue issue || (isParkedIssue issue && isClaimed issue))
    && not (isWaitingOnUser cfg issue)
    && isNothing (classifyDeadEnd cfg graph (healthIssueId issue))

classifyDeadEnd :: RepoConfig -> HealthGraph -> Text -> Maybe (FindingKind, Text)
classifyDeadEnd cfg graph targetId = case Map.lookup targetId (healthGraphIssues graph) of
  Nothing -> Just (FindingDeadEndMissing, "does not exist")
  Just issue
    | healthIssueRemoved issue ->
        Just (FindingDeadEndMissing, "has been removed")
    | healthIssueStatus issue == "cancelled" ->
        Just (FindingDeadEndCancelled, "is cancelled")
    | Just decTag <- configDecisionTag cfg
    , decTag `Set.member` healthIssueTags issue
    , healthIssueStatus issue /= issueStatusText (configUserWaitStatus cfg)
    , healthIssueStatus issue /= "done" ->
        Just (FindingDeadEndMisfiledQuestion,
          "is tagged `" <> decTag <> "` in `" <> healthIssueStatus issue <>
          "` (neither in `" <> issueStatusText (configUserWaitStatus cfg) <> "` nor `done`)")
    | healthIssueStatus issue == "backlog" && not (isClaimed issue) ->
        Just (FindingDeadEndParked, "is in backlog with no claim")
    | otherwise -> Nothing

-- Reverse BFS from rootIdx through passThroughSet to find every node in
-- startingActiveSet that reaches rootIdx, plus one deterministic shortest path.
reverseReachActive
  :: IntMap.IntMap Text
  -> IntMap.IntMap [Int]
  -> IntSet.IntSet
  -> IntSet.IntSet
  -> Int
  -> ([Text], [Text]) -- (sorted waiting issue IDs, shortest path [start, ..., root])
reverseReachActive idxToId revDeps startingActiveSet passThroughSet rootIdx =
  let (recorded, nextHop, bestDist) = go (Seq.singleton rootIdx) (IntSet.singleton rootIdx)
        IntSet.empty IntMap.empty (IntMap.singleton rootIdx (0 :: Int))
      waitingIds = sort [fromMaybe "" (IntMap.lookup idx idxToId) | idx <- IntSet.toList recorded]
      bestStart = case IntSet.toList recorded of
        [] -> Nothing
        candidates -> Just $ minimumByKey
          (\idx -> (IntMap.findWithDefault maxBound idx bestDist, fromMaybe "" (IntMap.lookup idx idxToId)))
          candidates
      shortestPath = case bestStart of
        Nothing -> []
        Just startIdx -> reconstructPath startIdx
      reconstructPath cur
        | cur == rootIdx = [fromMaybe "" (IntMap.lookup cur idxToId)]
        | otherwise = fromMaybe "" (IntMap.lookup cur idxToId) :
            case IntMap.lookup cur nextHop of
              Just nxt -> reconstructPath nxt
              Nothing -> []
  in (waitingIds, shortestPath)
 where
  go Seq.Empty _ rec hop dist = (rec, hop, dist)
  go (cur :<| rest) queued rec hop dist =
    let curDist = IntMap.findWithDefault 0 cur dist
        preds = IntMap.findWithDefault [] cur revDeps
        step (q, qd, r, h, d) prev =
          let isStart = IntSet.member prev startingActiveSet && prev /= rootIdx
              canPass = IntSet.member prev passThroughSet && prev /= rootIdx
              alreadyQueued = IntSet.member prev qd
              alreadyRec = IntSet.member prev r
              newDist = curDist + 1
              (r', h', d') =
                if isStart && not alreadyRec
                  then (IntSet.insert prev r, IntMap.insertWith (\_ old -> old) prev cur h, IntMap.insertWith min prev newDist d)
                  else (r, h, d)
              (q', qd', h'', d'') =
                if canPass && not alreadyQueued
                  then (q :|> prev, IntSet.insert prev qd, IntMap.insertWith (\_ old -> old) prev cur h', IntMap.insertWith min prev newDist d')
                  else (q, qd, h', d')
          in (q', qd', r', h'', d'')
        (qNext, qdNext, recNext, hopNext, distNext) = foldl' step (rest, queued, rec, hop, dist) preds
    in go qNext qdNext recNext hopNext distNext

buildDeadEndFinding
  :: RepoConfig
  -> HealthGraph
  -> IntMap.IntMap Text
  -> IntMap.IntMap [Int]
  -> IntSet.IntSet
  -> IntSet.IntSet
  -> (Int, Text, FindingKind, Text)
  -> Maybe HealthFinding
buildDeadEndFinding cfg graph idxToId revDeps startingActiveSet passThroughSet (rootIdx, rootId, kind, reason) =
  case reverseReachActive idxToId revDeps startingActiveSet passThroughSet rootIdx of
    ([], _) -> Nothing
    (waitingIds, path) ->
      let mIssue = Map.lookup rootId (healthGraphIssues graph)
          title = healthIssueTitle <$> mIssue
          n = length waitingIds
          plural = if n == 1 then "active issue waits" else "active issues wait"
          message = shortId rootId <> " " <> reason <> "; " <> Text.pack (show n) <> " " <> plural <> " on it"
          hint = deadEndHint cfg kind rootId
      in Just HealthFinding
          { findingKind = kind
          , findingSeverity = SeverityError
          , findingRoot = rootId
          , findingRootTitle = title
          , findingWaiting = waitingIds
          , findingPath = path
          , findingMessage = message
          , findingHint = hint
          }

deadEndHint :: RepoConfig -> FindingKind -> Text -> Maybe Text
deadEndHint cfg kind rootId =
  let sid = shortId rootId
      waitStatus = issueStatusText (configUserWaitStatus cfg)
  in case kind of
      FindingDeadEndParked ->
        let decPart = case configDecisionTag cfg of
              Just tag -> ", or if it is a question for the user, tag it `" <> tag <>
                "` and set it `" <> waitStatus <> "`"
              Nothing -> ""
        in Just ("Schedule it (`gremlin issue edit " <> sid <> " --status ready`), claim it" <> decPart <> ".")
      FindingDeadEndCancelled ->
        Just ("Unlink the cancelled dependency (`gremlin issue unlink <dependent> depends-on " <> sid <> "`) or reopen " <> sid <> ".")
      FindingDeadEndMisfiledQuestion ->
        Just ("Move it to `" <> waitStatus <> "` (`gremlin issue edit " <> sid <>
          " --status " <> waitStatus <> "`) if waiting on the user, resolve it if answered, or untag `" <>
          fromMaybe "decision" (configDecisionTag cfg) <> "`.")
      FindingDeadEndMissing ->
        Just ("Unlink the missing or removed prerequisite (`gremlin issue unlink <dependent> depends-on " <> sid <> "`).")
      _ -> Nothing

buildWaitingOnUser
  :: IntMap.IntMap Text
  -> IntMap.IntMap [Int]
  -> IntSet.IntSet
  -> IntSet.IntSet
  -> (Int, HealthIssue)
  -> Maybe WaitingOnUser
buildWaitingOnUser idxToId revDeps startingActiveSet passThroughSet (decIdx, issue) =
  case reverseReachActive idxToId revDeps startingActiveSet passThroughSet decIdx of
    ([], _) -> Nothing
    (waitingIds, _) -> Just WaitingOnUser
      { waitingDecisionId = healthIssueId issue
      , waitingDecisionTitle = healthIssueTitle issue
      , waitingIssues = waitingIds
      }

detectCycles
  :: HealthGraph
  -> Map Text Int
  -> IntSet.IntSet
  -> IntSet.IntSet
  -> [HealthFinding]
detectCycles graph idToIdx startingActiveSet passThroughSet =
  let issues = healthGraphIssues graph
      nodes =
        [ (iid, idx,
            [ depIdx
            | dep <- healthIssueDependsOn issue
            , Just depIdx <- [Map.lookup dep idToIdx]
            , IntSet.member depIdx passThroughSet || IntSet.member depIdx startingActiveSet
            ])
        | issue <- Map.elems issues
        , let iid = healthIssueId issue
        , Just idx <- [Map.lookup iid idToIdx]
        , IntSet.member idx passThroughSet || IntSet.member idx startingActiveSet
        ]
      sccs = stronglyConnComp nodes
      cyclicGroups = [group | CyclicSCC group <- sccs]
      buildCycleFinding group =
        let sortedGroup = sort group
            activeInGroup = filter (\iid -> maybe False (`IntSet.member` startingActiveSet) (Map.lookup iid idToIdx)) sortedGroup
        in case (sortedGroup, activeInGroup) of
            (rootId : _, _ : _) ->
              let title = healthIssueTitle <$> Map.lookup rootId issues
                  cyclePath = findCyclePath graph (Set.fromList sortedGroup) rootId
                  n = length activeInGroup
                  plural = if n == 1 then "active issue is" else "active issues are"
              in Just HealthFinding
                  { findingKind = FindingCycle
                  , findingSeverity = SeverityError
                  , findingRoot = rootId
                  , findingRootTitle = title
                  , findingWaiting = activeInGroup
                  , findingPath = cyclePath
                  , findingMessage = shortId rootId <> " is in a dependency cycle; " <>
                      Text.pack (show n) <> " " <> plural <> " stuck"
                  , findingHint = Just "Break the dependency cycle with `gremlin issue unlink`."
                  }
            _ -> Nothing
  in mapMaybe buildCycleFinding cyclicGroups

findCyclePath :: HealthGraph -> Set Text -> Text -> [Text]
findCyclePath graph allowed start = go (Seq.singleton (start, [start])) Set.empty
 where
  issues = healthGraphIssues graph
  go Seq.Empty _ = [start, start]
  go ((cur, path) :<| rest) seen =
    let deps = [d | d <- maybe [] healthIssueDependsOn (Map.lookup cur issues), d `Set.member` allowed]
    in if start `elem` deps
         then path <> [start]
         else
           let nexts = [d | d <- deps, d `Set.notMember` seen]
               seen' = foldl' (flip Set.insert) seen nexts
               queue' = foldl' (\q d -> q :|> (d, path <> [d])) rest nexts
           in go queue' seen'

checkPerIssue :: RepoConfig -> HealthGraph -> Bool -> HealthIssue -> [HealthFinding]
checkPerIssue cfg graph includeArchived issue =
  blockedSatisfied <> doneWithOpenPrereq <> inProgressUnclaimed <> decisionOutsideInbox
 where
  iid = healthIssueId issue
  title = Just (healthIssueTitle issue)
  status = healthIssueStatus issue
  issues = healthGraphIssues graph
  deps = healthIssueDependsOn issue
  depIssues = map (`Map.lookup` issues) deps

  blockedSatisfied
    | status == "blocked"
    , not (isWaitingOnUser cfg issue)
    , not (null deps)
    , all (maybe False isSatisfiedIssue) depIssues =
        [ HealthFinding
            { findingKind = FindingBlockedSatisfied
            , findingSeverity = SeverityWarning
            , findingRoot = iid
            , findingRootTitle = title
            , findingWaiting = [iid]
            , findingPath = [iid]
            , findingMessage = shortId iid <> " is blocked, but all " <>
                Text.pack (show (length deps)) <> " prerequisite(s) are done"
            , findingHint = Just ("Move it to ready (`gremlin issue edit " <> shortId iid <> " --status ready`) if nothing else blocks it.")
            }
        ]
    | otherwise = []

  openOrParkedDeps =
    [ depId
    | depId <- deps
    , Just dep <- [Map.lookup depId issues]
    , isActiveIssue dep || isParkedIssue dep
    ]

  doneWithOpenPrereq
    | status == "done"
    , includeArchived || not (healthIssueArchived issue)
    , not (null openOrParkedDeps) =
        [ HealthFinding
            { findingKind = FindingDoneWithOpenPrereq
            , findingSeverity = SeverityWarning
            , findingRoot = iid
            , findingRootTitle = title
            , findingWaiting = [iid]
            , findingPath = [iid, headId openOrParkedDeps]
            , findingMessage = shortId iid <> " is done, but still depends on unfinished " <>
                Text.intercalate ", " (map shortId (take 5 openOrParkedDeps))
            , findingHint = Just ("Unlink stale prerequisites or reopen " <> shortId iid <> ".")
            }
        ]
    | otherwise = []

  inProgressUnclaimed
    | status == "in_progress"
    , not (isClaimed issue) =
        [ HealthFinding
            { findingKind = FindingInProgressUnclaimed
            , findingSeverity = SeverityWarning
            , findingRoot = iid
            , findingRootTitle = title
            , findingWaiting = [iid]
            , findingPath = [iid]
            , findingMessage = shortId iid <> " is in_progress with no active claim"
            , findingHint = Just ("Claim it (`gremlin --agent-id ID issue claim " <> shortId iid <> "`) or return it to ready.")
            }
        ]
    | otherwise = []

  decisionOutsideInbox = case configDecisionTag cfg of
    Just decTag
      | let waitStatus = issueStatusText (configUserWaitStatus cfg)
      , decTag `Set.member` healthIssueTags issue
      , status `notElem` [waitStatus, "done", "cancelled"] ->
          [ HealthFinding
              { findingKind = FindingDecisionOutsideInbox
              , findingSeverity = SeverityWarning
              , findingRoot = iid
              , findingRootTitle = title
              , findingWaiting = [iid]
              , findingPath = [iid]
              , findingMessage = shortId iid <> " carries `" <> decTag <> "` in status `" <> status <>
                  "` (expected `" <> waitStatus <> "` while waiting or `done` when answered)"
              , findingHint = Just ("Move to `" <> waitStatus <>
                  "` (`gremlin issue edit " <> shortId iid <> " --status " <> waitStatus <>
                  "`), resolve if answered, or untag `" <> decTag <> "`.")
              }
          ]
    _ -> []

  headId [] = iid
  headId (x : _) = x

leaseBloatFinding :: RepoConfig -> HealthGraph -> Maybe HealthFinding
leaseBloatFinding cfg graph
  | threshold > 0 && total >= threshold = Just HealthFinding
      { findingKind = FindingLeaseRefBloat
      , findingSeverity = SeverityWarning
      , findingRoot = "refs/gremlin/leases/"
      , findingRootTitle = Nothing
      , findingWaiting = []
      , findingPath = []
      , findingMessage = Text.pack (show total) <> " lease refs exist under refs/gremlin/leases/ (" <>
          Text.pack (show active) <> " active); accumulated historical lease refs slow down CLI reads"
      , findingHint = Just "Consider pruning old terminal/expired lease refs or raising health.lease_ref_warning_threshold."
      }
  | otherwise = Nothing
 where
  threshold = configLeaseRefWarningThreshold cfg
  total = healthGraphTotalLeaseRefs graph
  active = healthGraphActiveLeases graph

-- Compute the number of distinct active issues transitively depending on each
-- issue (excluding the issue itself). Uses IntSet bitmask propagation in
-- topological order for O(E * V/64) speed on DAGs, with BFS fallback for cycles.
computeUnblocksCounts :: HealthGraph -> Map Text Int
computeUnblocksCounts graph =
  let issues = healthGraphIssues graph
      allIds = Map.keys issues
      idToIdx = Map.fromList (zip allIds [0 :: Int ..])
      idxToId = IntMap.fromList (zip [0 :: Int ..] allIds)
      activeSet = IntSet.fromList
        [ idx
        | (iid, idx) <- Map.toList idToIdx
        , maybe False isActiveIssue (Map.lookup iid issues)
        ]
      -- Edge direction for propagation: dependent u -> prerequisite v
      -- Process u BEFORE v so u's active dependents propagate into v.
      depEdges idx = case IntMap.lookup idx idxToId >>= (`Map.lookup` issues) of
        Just issue | not (healthIssueRemoved issue) ->
          [v | dep <- healthIssueDependsOn issue, Just v <- [Map.lookup dep idToIdx]]
        _ -> []
      nodes = [(idx, idx, depEdges idx) | idx <- [0 .. length allIds - 1]]
      -- stronglyConnComp returns reverse topological order (sinks first),
      -- so reversing puts dependents BEFORE their prerequisites.
      sccs = reverse (stronglyConnComp nodes)
      propagate acc = \case
        AcyclicSCC u ->
          let upstream = IntMap.findWithDefault IntSet.empty u acc
              contrib = if IntSet.member u activeSet then IntSet.insert u upstream else upstream
          in if IntSet.null contrib
               then acc
               else foldl' (\m v -> IntMap.insertWith IntSet.union v contrib m) acc (depEdges u)
        CyclicSCC group ->
          let groupSet = IntSet.fromList group
              combined = foldl' (\s u ->
                let up = IntMap.findWithDefault IntSet.empty u acc
                    withSelf = if IntSet.member u activeSet then IntSet.insert u up else up
                in IntSet.union s withSelf) IntSet.empty group
              accSelf = foldl' (\m u -> IntMap.insert u (IntSet.delete u combined) m) acc group
              externalTargets = [v | u <- group, v <- depEdges u, not (IntSet.member v groupSet)]
          in foldl' (\m v -> IntMap.insertWith IntSet.union v combined m) accSelf externalTargets
      dependentsMap = foldl' propagate IntMap.empty sccs
  in Map.fromList
      [ (iid, IntSet.size (IntMap.findWithDefault IntSet.empty idx dependentsMap))
      | (iid, idx) <- Map.toList idToIdx
      ]

-- Diff post-mutation findings against pre-mutation findings, keeping only
-- newly introduced findings or dead ends whose waiting set grew.
diffHealthFindings :: HealthReport -> HealthReport -> [HealthFinding]
diffHealthFindings before after = mapMaybe diffOne (reportFindings after)
 where
  beforeByKey = Map.fromList
    [((findingKind f, findingRoot f), f) | f <- reportFindings before]
  diffOne f
    | findingKind f == FindingLeaseRefBloat = Nothing
    | otherwise = case Map.lookup (findingKind f, findingRoot f) beforeByKey of
        Nothing -> Just f
        Just prior ->
          let priorWaiting = Set.fromList (findingWaiting prior)
              newWaiting = filter (`Set.notMember` priorWaiting) (findingWaiting f)
          in if null newWaiting
               then Nothing
               else
                 let n = length newWaiting
                     plural = if n == 1 then "newly blocked active issue" else "newly blocked active issues"
                 in Just f
                     { findingWaiting = newWaiting
                     , findingMessage = findingMessage f <> " (+" <> Text.pack (show n) <> " " <> plural <> ")"
                     }

explainWhy :: RepoConfig -> HealthGraph -> Text -> Maybe WhyReport
explainWhy cfg graph issueId = do
  issue <- Map.lookup issueId (healthGraphIssues graph)
  let removed = healthIssueRemoved issue
      archived = healthIssueArchived issue
      status = healthIssueStatus issue
      claims = healthIssueAllClaims issue
      activeClaim = healthIssueActiveClaim issue
      waitingUser = isWaitingOnUser cfg issue
      -- Analyze single-issue scope to extract self warnings and reachable roots
      selfFindings = if removed then [] else checkPerIssue cfg graph True issue
      unsatisfiedDeps = if removed then [] else mapMaybe (inspectDirectDep cfg graph issueId) (healthIssueDependsOn issue)
      statusReasons
        | removed = [WhyRemoved]
        | archived = [WhyArchived status]
        | waitingUser = [WhyWaitingOnUser status (fromMaybe "decision" (configDecisionTag cfg))]
        | status /= "ready" = [WhyStatusNotReady status]
        | otherwise = []
      claimReasons = case activeClaim of
        Just lease -> [WhyClaimed (liveLeaseAgentId lease) (liveLeaseExpiresAt lease)]
        Nothing -> []
      depReasons = map WhyUnsatisfiedDep unsatisfiedDeps
      reasons = statusReasons <> claimReasons <> depReasons
  pure WhyReport
    { whyIssueId = issueId
    , whyIssueTitle = healthIssueTitle issue
    , whyIssueStatus = status
    , whyIssueArchived = archived
    , whyIssueRemoved = removed
    , whyReady = null reasons
    , whyReasons = reasons
    , whyClaims = claims
    , whyUnsatisfiedDeps = unsatisfiedDeps
    , whySelfFindings = selfFindings
    }

inspectDirectDep :: RepoConfig -> HealthGraph -> Text -> Text -> Maybe WhyDependency
inspectDirectDep cfg graph startId depId =
  case Map.lookup depId (healthGraphIssues graph) of
    Just dep | isSatisfiedIssue dep -> Nothing
    mDep ->
      let (findings, decisions) = walkBranch cfg graph startId depId
      in Just WhyDependency
          { whyDepId = depId
          , whyDepTitle = healthIssueTitle <$> mDep
          , whyDepStatus = healthIssueStatus <$> mDep
          , whyDepRemoved = maybe False healthIssueRemoved mDep
          , whyDepClaim = mDep >>= healthIssueActiveClaim
          , whyDepFindings = findings
          , whyDepWaitingOnUser = decisions
          }

walkBranch :: RepoConfig -> HealthGraph -> Text -> Text -> ([HealthFinding], [WaitingOnUser])
walkBranch cfg graph startId firstDep =
  go (Seq.singleton (firstDep, [startId, firstDep])) (Set.singleton startId) [] []
 where
  issues = healthGraphIssues graph
  go Seq.Empty _ foundF foundD =
    (reverse foundF, reverse foundD)
  go ((cur, path) :<| rest) visited foundF foundD
    | cur `Set.member` visited = go rest visited foundF foundD
    | otherwise =
        let visited' = Set.insert cur visited
        in case classifyDeadEnd cfg graph cur of
            Just (kind, reason) ->
              let mIssue = Map.lookup cur issues
                  f = HealthFinding
                    { findingKind = kind
                    , findingSeverity = SeverityError
                    , findingRoot = cur
                    , findingRootTitle = healthIssueTitle <$> mIssue
                    , findingWaiting = [startId]
                    , findingPath = path
                    , findingMessage = shortId cur <> " " <> reason
                    , findingHint = deadEndHint cfg kind cur
                    }
              in go rest visited' (f : foundF) foundD
            Nothing -> case Map.lookup cur issues of
              Nothing -> go rest visited' foundF foundD
              Just issue
                | isSatisfiedIssue issue -> go rest visited' foundF foundD
                | isWaitingOnUser cfg issue ->
                    let d = WaitingOnUser cur (healthIssueTitle issue) [startId]
                    in go rest visited' foundF (d : foundD)
                | isPassThrough cfg graph issue ->
                    let nexts = healthIssueDependsOn issue
                        (cycleFs, nextQueue) = foldl' (stepNext path) ([], rest) nexts
                    in go nextQueue visited' (cycleFs <> foundF) foundD
                | otherwise -> go rest visited' foundF foundD
  stepNext path (cfs, q) nxt
    | nxt `elem` path =
        let f = HealthFinding
              { findingKind = FindingCycle
              , findingSeverity = SeverityError
              , findingRoot = nxt
              , findingRootTitle = healthIssueTitle <$> Map.lookup nxt issues
              , findingWaiting = [startId]
              , findingPath = path <> [nxt]
              , findingMessage = shortId nxt <> " is in a dependency cycle"
              , findingHint = Just "Break the dependency cycle with `gremlin issue unlink`."
              }
        in (f : cfs, q)
    | otherwise = (cfs, q :|> (nxt, path <> [nxt]))

summarizeDepReason :: WhyDependency -> Text
summarizeDepReason dep =
  let sid = shortId (whyDepId dep)
      statusPart = case (whyDepRemoved dep, whyDepStatus dep) of
        (True, _) -> "removed"
        (False, Nothing) -> "missing"
        (False, Just st) -> st <> maybe ", unclaimed" (\c -> ", claimed by " <> liveLeaseAgentId c) (whyDepClaim dep)
      tailPart = case (whyDepFindings dep, whyDepWaitingOnUser dep) of
        (f : _, _)
          | findingRoot f == whyDepId dep -> ": " <> findingCode f
          | otherwise -> " -> " <> shortId (findingRoot f) <> ": " <> findingCode f
        ([], d : _)
          | waitingDecisionId d == whyDepId dep -> ": waiting on user"
          | otherwise -> " -> " <> shortId (waitingDecisionId d) <> ": waiting on user"
        ([], []) -> ""
  in "depends on " <> sid <> " (" <> statusPart <> tailPart <> ")"

severityText :: HealthSeverity -> Text
severityText SeverityError = "error"
severityText SeverityWarning = "warning"

findingToJson :: HealthFinding -> Value
findingToJson f@HealthFinding {..} = object
  [ "code" .= findingCode f
  , "severity" .= severityText findingSeverity
  , "root" .= findingRoot
  , "root_title" .= findingRootTitle
  , "waiting" .= findingWaiting
  , "path" .= findingPath
  , "message" .= findingMessage
  , "hint" .= findingHint
  ]

waitingOnUserToJson :: WaitingOnUser -> Value
waitingOnUserToJson WaitingOnUser {..} = object
  [ "root" .= waitingDecisionId
  , "title" .= waitingDecisionTitle
  , "waiting" .= waitingIssues
  , "count" .= length waitingIssues
  ]

healthReportToJson :: HealthReport -> Value
healthReportToJson HealthReport {..} = object
  [ "findings" .= map findingToJson reportFindings
  , "waiting_on_user" .= map waitingOnUserToJson reportWaitingOnUser
  , "summary" .= object
      [ "errors" .= summaryErrors reportSummary
      , "warnings" .= summaryWarnings reportSummary
      , "waiting_on_user" .= summaryDecisionsWaitingOnUser reportSummary
      , "decisions_waiting_on_user" .= summaryDecisionsWaitingOnUser reportSummary
      , "issues_waiting_on_user" .= summaryIssuesWaitingOnUser reportSummary
      ]
  ]

whyReportToJson :: [LiveLease] -> WhyReport -> Value
whyReportToJson allLeases WhyReport {..} = object
  [ "id" .= whyIssueId
  , "title" .= whyIssueTitle
  , "status" .= whyIssueStatus
  , "archived" .= whyIssueArchived
  , "removed" .= whyIssueRemoved
  , "ready" .= whyReady
  , "reasons" .= map renderWhyReasonText whyReasons
  , "claims" .= map (leaseJsonSummary allLeases) whyClaims
  , "unsatisfied_prerequisites" .= map depToJson whyUnsatisfiedDeps
  , "self_findings" .= map findingToJson whySelfFindings
  ]
 where
  depToJson WhyDependency {..} = object
    [ "id" .= whyDepId
    , "title" .= whyDepTitle
    , "status" .= whyDepStatus
    , "removed" .= whyDepRemoved
    , "claim" .= fmap (leaseJsonSummary allLeases) whyDepClaim
    , "findings" .= map findingToJson whyDepFindings
    , "waiting_on_user" .= map waitingOnUserToJson whyDepWaitingOnUser
    ]

leaseJsonSummary :: [LiveLease] -> LiveLease -> Value
leaseJsonSummary allLeases lease = object
  [ "id" .= liveLeaseId lease
  , "agent_id" .= liveLeaseAgentId lease
  , "fingerprint" .= liveLeaseFingerprint lease
  , "expires_at" .= renderUtc (liveLeaseExpiresAt lease)
  , "state" .= claimStateText (claimState allLeases lease)
  ]

renderHealthHuman :: HealthReport -> Text
renderHealthHuman HealthReport {..} =
  let summaryLine =
        "Health summary: "
          <> Text.pack (show (summaryErrors reportSummary)) <> " error(s), "
          <> Text.pack (show (summaryWarnings reportSummary)) <> " warning(s), "
          <> Text.pack (show (summaryDecisionsWaitingOnUser reportSummary)) <> " decision(s) waiting on user ("
          <> Text.pack (show (summaryIssuesWaitingOnUser reportSummary)) <> " active issue(s))."
      grouped = groupByCode reportFindings
      findingSections = concatMap renderGroup grouped
      waitingSection = if null reportWaitingOnUser then [] else
        "" : "Waiting on user (by impact):" :
        [ "  - " <> shortId (waitingDecisionId w) <> " \"" <> waitingDecisionTitle w <>
          "\" (" <> Text.pack (show (length (waitingIssues w))) <> " active issue(s): " <>
          renderIdSample (waitingIssues w) <> ")"
        | w <- reportWaitingOnUser
        ]
      body = if null reportFindings && null reportWaitingOnUser
        then ["No dependency health issues found."]
        else findingSections <> waitingSection
  in Text.intercalate "\n" (summaryLine : body)
 where
  groupByCode findings =
    let byCode = Map.fromListWith (<>)
          [(findingCode f, [f]) | f <- findings]
        groups =
          [ ( code
            , maximum (map findingSeverity items)
            , sortOn (\x -> (Down (length (findingWaiting x)), findingRoot x)) items
            )
          | (code, items) <- Map.toList byCode
          ]
    in sortOn (\(code, sev, items) -> (Down sev, Down (maximum (0 : map (length . findingWaiting) items)), code)) groups
  renderGroup (code, sev, items) =
    "" : (severityText sev <> "[" <> code <> "] (" <> Text.pack (show (length items)) <> "):") :
    concatMap renderFinding items
  renderFinding f =
    let titlePart = maybe "" (\t -> " \"" <> t <> "\"") (findingRootTitle f)
        pathPart = if length (findingPath f) > 1
          then ["    path: " <> Text.intercalate " -> " (map shortId (findingPath f))]
          else []
        waitPart = if length (findingWaiting f) > 1
          then ["    waiting: " <> renderIdSample (findingWaiting f)]
          else []
        hintPart = maybe [] (\h -> ["    hint: " <> h]) (findingHint f)
    in ("  - " <> shortId (findingRoot f) <> titlePart <> ": " <> findingMessage f) :
       (pathPart <> waitPart <> hintPart)

renderWhyHuman :: WhyReport -> Text
renderWhyHuman WhyReport {..} =
  let header = shortId whyIssueId <> " \"" <> whyIssueTitle <> "\" (" <> whyIssueStatus <> ")"
      verdict = if whyReady
        then "ready: yes (available in `gremlin issue ready`)"
        else "ready: no"
      reasonLines = map (("  - " <>) . renderWhyReasonText) whyReasons
      selfLines = if null whySelfFindings then [] else
        "notes:" : map (\f -> "  - warning[" <> findingCode f <> "]: " <> findingMessage f) whySelfFindings
  in Text.intercalate "\n" (header : verdict : reasonLines <> selfLines)

renderMutationWarningHuman :: HealthFinding -> Text
renderMutationWarningHuman f =
  let titlePart = maybe "" (\t -> " \"" <> t <> "\"") (findingRootTitle f)
      prefix = "warning[" <> findingCode f <> "]: " <> shortId (findingRoot f) <> titlePart
      detail = "  " <> findingMessage f
      hint = maybe "" (\h -> "\n  " <> h) (findingHint f)
  in prefix <> "\n" <> detail <> hint

virtAddIssue :: Text -> Text -> Text -> [Text] -> HealthGraph -> HealthGraph
virtAddIssue iid title status tags graph =
  let issue = HealthIssue
        { healthIssueId = iid
        , healthIssueTitle = title
        , healthIssueStatus = status
        , healthIssueArchived = False
        , healthIssueRemoved = False
        , healthIssueTags = Set.fromList tags
        , healthIssueDependsOn = []
        , healthIssueActiveClaim = Nothing
        , healthIssueAllClaims = []
        }
  in graph {healthGraphIssues = Map.insert iid issue (healthGraphIssues graph)}

virtSetStatus :: Text -> Text -> Bool -> HealthGraph -> HealthGraph
virtSetStatus iid status clearArchive graph =
  graph {healthGraphIssues = Map.adjust update iid (healthGraphIssues graph)}
 where
  update issue = issue
    { healthIssueStatus = status
    , healthIssueArchived = if clearArchive then False else healthIssueArchived issue
    }

virtLink :: Bool -> Text -> Text -> HealthGraph -> HealthGraph
virtLink add sourceId targetId graph =
  graph {healthGraphIssues = Map.adjust update sourceId (healthGraphIssues graph)}
 where
  update issue = issue
    { healthIssueDependsOn =
        if add
          then if targetId `elem` healthIssueDependsOn issue
                 then healthIssueDependsOn issue
                 else healthIssueDependsOn issue <> [targetId]
          else filter (/= targetId) (healthIssueDependsOn issue)
    }

virtTag :: Bool -> Text -> [Text] -> HealthGraph -> HealthGraph
virtTag add iid tags graph =
  graph {healthGraphIssues = Map.adjust update iid (healthGraphIssues graph)}
 where
  tagSet = Set.fromList tags
  update issue = issue
    { healthIssueTags =
        if add
          then Set.union (healthIssueTags issue) tagSet
          else Set.difference (healthIssueTags issue) tagSet
    }

virtRemove :: Text -> HealthGraph -> HealthGraph
virtRemove iid graph =
  graph {healthGraphIssues = Map.adjust update iid (healthGraphIssues graph)}
 where
  update issue = issue
    { healthIssueRemoved = True
    , healthIssueArchived = False
    , healthIssueTags = Set.empty
    , healthIssueActiveClaim = Nothing
    , healthIssueAllClaims = []
    }

virtReleaseClaim :: Text -> Text -> Text -> HealthGraph -> HealthGraph
virtReleaseClaim iid fingerprint agentId graph =
  graph {healthGraphIssues = Map.adjust update iid (healthGraphIssues graph)}
 where
  update issue =
    let remaining = filter (\l -> not (liveLeaseFingerprint l == fingerprint && liveLeaseAgentId l == agentId))
          (healthIssueAllClaims issue)
    in issue
        { healthIssueAllClaims = remaining
        , healthIssueActiveClaim = winningClaim remaining remaining
        }

virtTagRename :: Text -> Text -> [Text] -> HealthGraph -> HealthGraph
virtTagRename oldTag newTag issueIds graph =
  foldl' (\g iid -> virtTag True iid [newTag] (virtTag False iid [oldTag] g)) graph issueIds

virtTagRemove :: Text -> [Text] -> HealthGraph -> HealthGraph
virtTagRemove tag issueIds graph =
  foldl' (\g iid -> virtTag False iid [tag] g) graph issueIds

renderIdSample :: [Text] -> Text
renderIdSample ids =
  let shown = map shortId (take 8 ids)
      suffix = if length ids > 8 then " (+" <> Text.pack (show (length ids - 8)) <> " more)" else ""
  in Text.intercalate ", " shown <> suffix

shortId :: Text -> Text
shortId value = if Text.length value > 8 && not ("refs/" `Text.isPrefixOf` value)
  then Text.take 8 value else value

renderUtc :: UTCTime -> Text
renderUtc = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

minimumByKey :: Ord k => (a -> k) -> [a] -> a
minimumByKey _ [] = error "minimumByKey: empty list"
minimumByKey key (x : xs) = go x (key x) xs
 where
  go best _ [] = best
  go best bestK (y : ys) =
    let ky = key y
    in if ky < bestK then go y ky ys else go best bestK ys
