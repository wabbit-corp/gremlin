module Gremlin.Projection
  ( appendPayload
  , ensureProjection
  , loadVerifiedEvents
  , rebuildProjection
  , newEntityId
  ) where

import qualified Control.Exception as Exception
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON, Value, withObject, (.:), (.:?), (.!=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Gremlin.Config
  ( applyConfigSetting
  , configKeyDefaultJson
  , currentKeyVersion
  , loadRepoConfig
  , validateConfigCombination
  , validateConfigEventValue
  )
import Gremlin.Crypto (randomBytes, sha256)
import Gremlin.Database
import Gremlin.Event
import Gremlin.Identity (Identity, encodeBase64Url, loadPublicIdentity)
import Gremlin.Repository
import Gremlin.Trust
import Gremlin.Types (Role (..), VisibilityMode (..))
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>))

appendPayload :: Repository -> Identity -> TrustContext -> Value -> IO Text
appendPayload repo identity context payload = do
  ensureWriterCompatible context
  let state = trustContextState context
      epoch = trustStateEpoch state
  tipDocuments <- readRefDocuments repo "refs/gremlin/data/"
  parents <- traverse (\(_, _, bytes) -> do
    document <- either (ioError . userError) pure (decodeSignedDocument bytes)
    signedDocumentId document) tipDocuments
  key <- case trustStateVisibility state of
    Public -> pure Nothing
    Private -> Just <$> deriveEventKey context epoch
  document <- createDataEvent identity (trustStateRepository state)
    (trustStateVisibility state) key parents (trustStateId state) epoch (addSchema payload)
  eventId <- signedDocumentId document
  _ <- writeEventCommit repo DataEvents (encodeSignedDocument document)
  pure eventId

newEntityId :: IO Text
newEntityId = encodeHex <$> randomBytes 16
 where
  alphabet = "0123456789abcdef"
  encodeHex = Text.pack . concatMap (\byte ->
    [alphabet !! fromIntegral (byte `div` 16), alphabet !! fromIntegral (byte `mod` 16)]) . BS.unpack

rebuildProjection :: Repository -> TrustContext -> Database -> IO Int
rebuildProjection repo context database = withFileLock
  (repositoryCommonGitDir repo </> "gremlin" </> "projection.lock") Exclusive $ \_ ->
  rebuildProjectionUnlocked repo context database

ensureProjection :: Repository -> TrustContext -> Database -> IO Int
ensureProjection repo context database = do
  schema <- metadataValue database "projection_schema"
  unless (schema == Just projectionSchemaId) $
    ioError (userError "projection schema is incompatible; rebuild the disposable cache")
  currentTips <- listRefTips repo "refs/gremlin/data/"
  expected <- projectionFingerprintFor context currentTips
  projectionCountIfCurrent context database expected >>= \case
    Just count -> pure count
    Nothing -> withFileLock
      (repositoryCommonGitDir repo </> "gremlin" </> "projection.lock") Exclusive $ \_ -> do
        lockedTips <- listRefTips repo "refs/gremlin/data/"
        lockedExpected <- projectionFingerprintFor context lockedTips
        projectionCountIfCurrent context database lockedExpected >>= \case
          Just count -> pure count
          Nothing -> do
            incremental <- extendProjection repo context database lockedExpected lockedTips
            maybe (rebuildProjectionAt repo context database lockedExpected lockedTips) pure incremental

projectionCountIfCurrent :: TrustContext -> Database -> Text -> IO (Maybe Int)
projectionCountIfCurrent context database expected = do
  stored <- metadataValue database "projection_refs"
  repository <- metadataValue database "repository_id"
  epoch <- metadataValue database "active_epoch"
  count <- metadataCount database "projection_event_count"
  let state = trustContextState context
  pure $ case (stored, repository, epoch, count) of
    (Just actual, Just repositoryId, Just storedEpoch, Just eventCount)
      | actual == expected
      , repositoryId == trustStateRepository state
      , storedEpoch == Text.pack (show (trustStateEpoch state)) -> Just eventCount
    _ -> Nothing

rebuildProjectionUnlocked :: Repository -> TrustContext -> Database -> IO Int
rebuildProjectionUnlocked repo context database = do
  tips <- listRefTips repo "refs/gremlin/data/"
  refRevision <- projectionFingerprintFor context tips
  rebuildProjectionAt repo context database refRevision tips

loadVerifiedEvents :: Repository -> TrustContext -> IO [DataEvent]
loadVerifiedEvents repo context = do
  tips <- listRefTips repo "refs/gremlin/data/"
  if null tips
    then pure []
    else do
      stored <- readEventsBetween repo (map snd tips) []
      eventKeys <- Map.traverseWithKey (\epoch _ -> deriveEventKey context epoch) (trustContextEpochSecrets context)
      events <- traverse (openStoredEvent context eventKeys) stored
      validateEventGraph context events
      topologicalEvents events

rebuildProjectionAt :: Repository -> TrustContext -> Database -> Text ->
  [(Text, Text)] -> IO Int
rebuildProjectionAt repo context database refRevision tips = do
  stored <- readEventsBetween repo (map snd tips) []
  eventKeys <- Map.traverseWithKey (\epoch _ -> deriveEventKey context epoch) (trustContextEpochSecrets context)
  events <- traverse (openStoredEvent context eventKeys) stored
  validateEventGraph context events
  orderedEvents <- topologicalEvents events
  let suppressedDocumentAdditives = concurrentDocumentAdditives orderedEvents
      suppressedIssueMutations = concurrentIssueMutations orderedEvents
  frontier <- dataFrontierAt repo tips
  execute database "BEGIN IMMEDIATE" []
  (clearProjection database >> forM_ orderedEvents
      (applyEvent context database suppressedDocumentAdditives suppressedIssueMutations) >>
    writeProjectionMetadata database context refRevision tips frontier (length events) >>
    execute database "COMMIT" [])
    `catchProjection` execute database "ROLLBACK" []
  pure (length events)

openStoredEvent :: TrustContext -> Map.Map Int BS.ByteString ->
  (Text, BS.ByteString) -> IO DataEvent
openStoredEvent context eventKeys (_oid, bytes) = do
  let state = trustContextState context
  document <- either (ioError . userError) pure (decodeSignedDocument bytes)
  (actor, trustId) <- either (ioError . userError) pure
    (AesonTypes.parseEither (withObject "data event" (\value -> (,)
      <$> value .: "actor" <*> value .: "trust")) (signedDocumentValue document))
  eventState <- maybe (ioError (userError "data event refers to an unknown trust state")) pure
    (Map.lookup trustId (trustContextStates context))
  member <- maybe (ioError (userError ("unknown event actor: " <> Text.unpack actor))) pure
    (Map.lookup actor (trustStateMembers eventState))
  public <- loadPublicIdentity (Text.unpack (trustMemberPublicKey member))
  result <- openDataEvent
    (\fingerprint -> if fingerprint == actor then Just public else Nothing)
    (\epoch -> Map.lookup epoch eventKeys) document
  event <- either (ioError . userError) pure result
  unless (dataEventRepository event == trustStateRepository state) $
    ioError (userError "data event belongs to another repository")
  unless (dataEventEpoch event <= trustStateEpoch eventState) $
    ioError (userError "data event uses an epoch newer than its trust state")
  pure event

projectionFingerprintFor :: TrustContext -> [(Text, Text)] -> IO Text
projectionFingerprintFor context tips =
  encodeBase64Url <$> sha256 (TextEncoding.encodeUtf8 (Text.intercalate "\NUL"
    (trustStateId (trustContextState context) :
      [refName <> "=" <> objectId | (refName, objectId) <- tips])))

extendProjection :: Repository -> TrustContext -> Database -> Text ->
  [(Text, Text)] -> IO (Maybe Int)
extendProjection repo context database refRevision currentTips = do
  storedTrust <- metadataValue database "projection_trust"
  storedTips <- metadataPairs database "projection_tips"
  storedFrontier <- metadataPairs database "projection_frontier"
  storedCount <- metadataCount database "projection_event_count"
  projectedRows <- query database "SELECT COUNT(*) FROM applied_events" []
  let state = trustContextState context
      projectedCount = case projectedRows of
        [[SqlInteger value]] -> Just (fromIntegral value)
        _ -> Nothing
  case (storedTrust, storedTips, storedFrontier, storedCount, projectedCount) of
    (Just trustId, Just oldTips, Just oldFrontier, Just oldCount, Just actualCount)
      | trustId == trustStateId state && oldCount == actualCount -> do
          fastForward <- tipsAdvanceSafely repo oldTips currentTips
          if not fastForward then pure Nothing else do
            stored <- readEventsBetween repo (map snd currentTips) (map snd oldTips)
            eventKeys <- Map.traverseWithKey (\epoch _ -> deriveEventKey context epoch)
              (trustContextEpochSecrets context)
            events <- traverse (openStoredEvent context eventKeys) stored
            duplicates <- anyM (eventAlreadyApplied database . dataEventId) events
            unless (Set.size (Set.fromList (map dataEventId events)) == length events && not duplicates) $
              ioError (userError "duplicate data-event identifier")
            let frontierIds = Set.fromList (map snd oldFrontier)
            if not (incrementalBoundarySafe frontierIds events)
              then pure Nothing
              else do
                validateIncrementalAuthorization context events
                ordered <- topologicalEventsFrom frontierIds events
                let suppressed = concurrentDocumentAdditives ordered
                    suppressedIssues = concurrentIssueMutations ordered
                frontier <- dataFrontierAt repo currentTips
                execute database "BEGIN IMMEDIATE" []
                (forM_ ordered (applyEvent context database suppressed suppressedIssues) >>
                  writeProjectionMetadata database context refRevision currentTips frontier
                    (oldCount + length events) >>
                  execute database "COMMIT" [])
                  `catchProjection` execute database "ROLLBACK" []
                pure (Just (oldCount + length events))
    _ -> pure Nothing

tipsAdvanceSafely :: Repository -> [(Text, Text)] -> [(Text, Text)] -> IO Bool
tipsAdvanceSafely repo oldTips currentTips = do
  let current = Map.fromList currentTips
      unique pairs = Map.size (Map.fromList pairs) == length pairs
  if not (unique oldTips && unique currentTips) ||
      any (`Map.notMember` current) (map fst oldTips)
    then pure False
    else and <$> traverse (\(refName, oldOid) -> case Map.lookup refName current of
      Nothing -> pure False
      Just newOid | newOid == oldOid -> pure True
      Just newOid -> commitDescendsFrom repo oldOid newOid) oldTips

incrementalBoundarySafe :: Set.Set Text -> [DataEvent] -> Bool
incrementalBoundarySafe oldFrontier events =
  all (all (`Set.member` known) . dataEventParents) events &&
  all ((== oldFrontier) . Set.fromList . dataEventParents) roots
 where
  eventIds = Set.fromList (map dataEventId events)
  known = oldFrontier <> eventIds
  roots = filter (all (`Set.notMember` eventIds) . dataEventParents) events

validateIncrementalAuthorization :: TrustContext -> [DataEvent] -> IO ()
validateIncrementalAuthorization context events = forM_ events $ \event -> do
  eventState <- maybe (ioError (userError "data event refers to an unknown trust state")) pure
    (Map.lookup (dataEventTrust event) (trustContextStates context))
  let currentState = trustContextState context
      stillTrusted = Map.member (dataEventActor event) (trustStateMembers currentState)
      obsoleteProtocol = trustStateProtocol eventState /= trustStateProtocol currentState
  unless (stillTrusted && not obsoleteProtocol) $
    ioError (userError (if obsoleteProtocol
      then "data event using an obsolete repository protocol is outside its activation frontier: " <>
        Text.unpack (dataEventId event)
      else "data event by a revoked identity is outside the revocation frontier: " <>
        Text.unpack (dataEventId event)))

eventAlreadyApplied :: Database -> Text -> IO Bool
eventAlreadyApplied database identifier =
  not . null <$> query database "SELECT 1 FROM applied_events WHERE event_id=?" [SqlText identifier]

anyM :: (a -> IO Bool) -> [a] -> IO Bool
anyM _ [] = pure False
anyM predicate (value : rest) = predicate value >>= \case
  True -> pure True
  False -> anyM predicate rest

dataFrontierAt :: Repository -> [(Text, Text)] -> IO [(Text, Text)]
dataFrontierAt repo tips = do
  documents <- readRefDocumentsAt repo tips
  traverse (\(refName, _oid, bytes) -> do
    document <- either (ioError . userError) pure (decodeSignedDocument bytes)
    identifier <- signedDocumentId document
    pure (refName, identifier)) documents

writeProjectionMetadata :: Database -> TrustContext -> Text -> [(Text, Text)] ->
  [(Text, Text)] -> Int -> IO ()
writeProjectionMetadata database context revision tips frontier count = do
  let state = trustContextState context
  writeMetadata database "projection_revision" revision
  writeMetadata database "projection_refs" revision
  writeMetadata database "projection_schema" projectionSchemaId
  writeMetadata database "projection_trust" (trustStateId state)
  writeMetadata database "projection_tips" (encodePairs tips)
  writeMetadata database "projection_frontier" (encodePairs frontier)
  writeMetadata database "repository_id" (trustStateRepository state)
  writeMetadata database "active_epoch" (Text.pack (show (trustStateEpoch state)))
  writeMetadata database "projection_event_count" (Text.pack (show count))

writeMetadata :: Database -> Text -> Text -> IO ()
writeMetadata database key value = execute database
  "INSERT INTO metadata(key,value) VALUES (?,?) ON CONFLICT(key) DO UPDATE SET value=excluded.value"
  [SqlText key, SqlText value]

metadataPairs :: Database -> Text -> IO (Maybe [(Text, Text)])
metadataPairs database key = metadataValue database key >>= \case
  Nothing -> pure Nothing
  Just value -> pure $ do
    pairs <- Aeson.decodeStrict' (TextEncoding.encodeUtf8 value)
    if Map.size (Map.fromList pairs) == length pairs then Just pairs else Nothing

metadataCount :: Database -> Text -> IO (Maybe Int)
metadataCount database key = metadataValue database key >>= \case
  Nothing -> pure Nothing
  Just value -> pure $ case reads (Text.unpack value) of
    [(count, "")] | count >= 0 -> Just count
    _ -> Nothing

encodePairs :: [(Text, Text)] -> Text
encodePairs = TextEncoding.decodeUtf8 . LBS.toStrict . Aeson.encode

validateEventGraph :: TrustContext -> [DataEvent] -> IO ()
validateEventGraph context events = do
  let byId = Map.fromList [(dataEventId event, event) | event <- events]
      currentState = trustContextState context
      currentMembers = trustStateMembers currentState
      observed = ancestorClosure byId (trustStateDataFrontier currentState)
  unless (Map.size byId == length events) (ioError (userError "duplicate data-event identifier"))
  forM_ (Map.elems (trustContextStates context)) $ \state ->
    forM_ (trustStateDataFrontier state) $ \frontierId ->
      unless (Map.member frontierId byId) $
        ioError (userError ("trust frontier refers to a missing data event: " <> Text.unpack frontierId))
  forM_ events $ \event -> do
    forM_ (dataEventParents event) $ \parent -> unless (Map.member parent byId) $
      ioError (userError ("data event has a missing parent: " <> Text.unpack parent))
    eventState <- maybe (ioError (userError "data event refers to an unknown trust state")) pure
      (Map.lookup (dataEventTrust event) (trustContextStates context))
    let stillTrusted = Map.member (dataEventActor event) currentMembers
        wasObserved = dataEventId event `Set.member` observed
        obsoleteProtocol = trustStateProtocol eventState /= trustStateProtocol currentState
    unless ((stillTrusted && not obsoleteProtocol) || wasObserved) $
      ioError (userError (if obsoleteProtocol
        then "data event using an obsolete repository protocol is outside its activation frontier: " <>
          Text.unpack (dataEventId event)
        else "data event by a revoked identity is outside the revocation frontier: " <>
          Text.unpack (dataEventId event)))

-- Compute every event observed by the current trust frontier once.  Testing
-- each event with a separate ancestry walk makes cold recovery quadratic for a
-- long history; this work-list visits each event and parent edge at most once.
ancestorClosure :: Map.Map Text DataEvent -> [Text] -> Set.Set Text
ancestorClosure byId = go Set.empty
 where
  go seen [] = seen
  go seen (candidate : pending)
    | candidate `Set.member` seen = go seen pending
    | otherwise = case Map.lookup candidate byId of
        Nothing -> go seen pending
        Just event -> go (Set.insert candidate seen) (dataEventParents event <> pending)

topologicalEvents :: [DataEvent] -> IO [DataEvent]
topologicalEvents = topologicalEventsFrom Set.empty

topologicalEventsFrom :: Set.Set Text -> [DataEvent] -> IO [DataEvent]
topologicalEventsFrom initiallyApplied events
  | Map.size byId /= length events = ioError (userError "duplicate data-event identifier")
  | otherwise = go initialReady indegrees [] 0
 where
  byId = Map.fromList [(dataEventId event, event) | event <- events]
  eventIds = Map.keysSet byId
  pendingParents event =
    [parent | parent <- dataEventParents event,
      parent `Set.member` eventIds, parent `Set.notMember` initiallyApplied]
  indegrees = Map.map (length . pendingParents) byId
  children = Map.fromListWith (<>)
    [(parent, [dataEventId event]) | event <- events, parent <- pendingParents event]
  initialReady = Map.keysSet (Map.filter (== 0) indegrees)
  go ready degrees ordered processed
    | Set.null ready =
        if processed == length events then pure (reverse ordered)
        else ioError (userError "data-event graph contains a cycle")
    | otherwise =
        let levelIds = Set.toAscList ready
            levelEvents = [event | identifier <- levelIds, Just event <- [Map.lookup identifier byId]]
            (nextDegrees, nextReady) = foldl' releaseChildren (degrees, Set.empty) levelIds
        in go nextReady nextDegrees (reverse levelEvents <> ordered)
             (processed + length levelEvents)
  releaseChildren state identifier = foldl' releaseOne state
    (Map.findWithDefault [] identifier children)
  releaseOne (degrees, ready) child =
    let nextDegree = Map.findWithDefault 0 child degrees - 1
        updated = Map.insert child nextDegree degrees
    in (updated, if nextDegree == 0 then Set.insert child ready else ready)

-- Keep rollback local to this module without exposing a transaction primitive.
catchProjection :: IO a -> IO b -> IO a
catchProjection action rollback = Exception.onException action (rollback >> pure ())

applyEvent :: TrustContext -> Database -> Set.Set Text -> Set.Set (Text, Text) -> DataEvent -> IO ()
applyEvent context database suppressedDocumentAdditives suppressedIssueMutations event = do
  already <- query database "SELECT 1 FROM applied_events WHERE event_id = ?" [SqlText (dataEventId event)]
  unless (not (null already)) $ do
    operation <- parseRequired "operation" (dataEventPayload event)
    applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event operation
      (dataEventPayload event)
    agentId <- parseValue (withObject "event" (.:? "agent_id")) (dataEventPayload event)
    execute database
      "INSERT INTO applied_events(event_id, actor, agent_id, trust_id) VALUES (?, ?, ?, ?)"
      [ SqlText (dataEventId event), SqlText (dataEventActor event)
      , maybe SqlNull SqlText (agentId :: Maybe Text), SqlText (dataEventTrust event)
      ]

applyOperation :: TrustContext -> Database -> Set.Set Text -> Set.Set (Text, Text) -> DataEvent -> Text -> Value -> IO ()
applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event operation value = do
  validateOperationShape operation value
  case suppressedIdentifier of
   Just identifier | (dataEventId event, identifier) `Set.member` suppressedIssueMutations ->
    recordConflict "issue" identifier operation expectedRevision Nothing
      "concurrent issue removal supersedes this mutation"
   _ -> apply
 where
  apply = case operation of
   "issue.add" -> do
    identifier <- required "id"
    title <- required "title"
    body <- required "body"
    created <- required "created_at"
    status <- optionalDefault "status" ("backlog" :: Text)
    unless (status `elem` editableStatuses) $
      ioError (userError ("invalid initial issue status: " <> Text.unpack status))
    tags <- optionalDefault "tags" []
    anchors <- optionalDefault "anchors" []
    repositoryState <- optional "repository_state" :: IO (Maybe Value)
    (creationBranch, creationCommit, creationDirty) <- maybe
      (pure (Nothing, Nothing, Nothing)) parseRepositoryState repositoryState
    existing <- query database "SELECT revision FROM issues WHERE id=?" [SqlText identifier]
    if null existing then do
      execute database
        "INSERT INTO issues(id,title,body,status,priority,revision,created_at,updated_at,creation_branch,creation_commit,creation_dirty) VALUES (?,?,?,?,NULL,?,?,?,?,?,?)"
        [ SqlText identifier, SqlText title, SqlText body, SqlText status, SqlText (dataEventId event)
        , SqlText created, SqlText created, maybe SqlNull SqlText creationBranch
        , maybe SqlNull SqlText creationCommit
        , maybe SqlNull (SqlInteger . fromIntegral . fromEnum) creationDirty
        ]
      forM_ (tags :: [Text]) (insertIssueTag identifier)
      forM_ (anchors :: [Value]) (insertAnchor identifier)
      index "issue" identifier title body
    else recordConflict "issue" identifier operation Nothing (rowRevision existing) "issue identifier already exists"
   "issue.batch" -> do
    items <- required "items"
    forM_ (items :: [Value]) $ \item -> do
      nestedOperation <- parseRequired "operation" item
      unless (nestedOperation `elem` ["issue.add", "issue.link"])
        (ioError (userError "batch items must be issue.add or issue.link records"))
      applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event nestedOperation item
   "issue.lifecycle.batch" -> do
    items <- required "items"
    forM_ (items :: [Value]) $ \item -> do
      nestedOperation <- parseRequired "operation" item
      unless (nestedOperation `elem` ["issue.archive", "issue.unarchive"])
        (ioError (userError "issue lifecycle batch items must archive or unarchive issues"))
      applyOperation context database suppressedDocumentAdditives suppressedIssueMutations event nestedOperation item
   "issue.edit" -> do
    identifier <- required "id"
    current <- requireIssue identifier
    title <- optional "title"
    body <- optional "body"
    status <- optional "status"
    anchors <- optional "anchors"
    updated <- required "updated_at"
    (oldTitle, oldBody) <- case current of
      [SqlText currentTitle, SqlText currentBody] -> pure (currentTitle, currentBody)
      _ -> ioError (userError "invalid issue projection")
    expected <- Just <$> required "base_revision"
    let statusValid = maybe True (`elem` editableStatuses) (status :: Maybe Text)
    proceed <- if statusValid
      then checkRevision "issue" "issues" identifier operation expected
      else recordConflict "issue" identifier operation expected Nothing
        "event contains an invalid issue status" >> pure False
    when proceed $ do
      let newTitle = fromMaybe oldTitle title
          newBody = fromMaybe oldBody body
      execute database "UPDATE issues SET title=?,body=?,status=COALESCE(?,status),revision=?,updated_at=? WHERE id=?"
        [SqlText newTitle, SqlText newBody, maybe SqlNull SqlText status,
         SqlText (dataEventId event), SqlText updated, SqlText identifier]
      forM_ (anchors :: Maybe [Value]) $ \newAnchors -> do
        execute database "DELETE FROM issue_anchors WHERE issue_id=?" [SqlText identifier]
        forM_ newAnchors (insertAnchor identifier)
      reindex "issue" identifier newTitle newBody
   "issue.comment" -> do
    identifier <- required "id"
    commentId <- required "comment_id"
    body <- required "body"
    created <- required "created_at"
    origin <- optionalDefault "origin" ("agent" :: Text)
    agentId <- optional "agent_id"
    _ <- requireIssue identifier
    unless (origin `elem` ["agent", "user"]) $
      ioError (userError "issue comment origin must be agent or user")
    when (origin == "user" && agentId /= (Nothing :: Maybe Text)) $
      ioError (userError "user-originated issue comments cannot name an agent")
    let actor = if origin == "user" then "user" else dataEventActor event
        projectedAgent = if origin == "user" then SqlNull else maybe SqlNull SqlText agentId
    existing <- query database
      "SELECT issue_id,body,actor,agent_id FROM issue_comments WHERE id=?" [SqlText commentId]
    case existing of
      [] -> execute database "INSERT INTO issue_comments(id,issue_id,body,actor,agent_id,created_at) VALUES (?,?,?,?,?,?)"
        [SqlText commentId, SqlText identifier, SqlText body, SqlText actor, projectedAgent, SqlText created]
      [[SqlText oldIssue, SqlText oldBody, SqlText oldActor, oldAgent]]
        | (oldIssue, oldBody, oldActor, oldAgent) ==
            (identifier, body, actor, projectedAgent) -> pure ()
      _ -> recordConflict "issue" identifier operation Nothing Nothing
        "comment ID was reused with different contents"
   "issue.reject" -> do
    identifier <- required "id"
    commentId <- required "comment_id"
    body <- required "body"
    origin <- required "origin"
    updated <- required "updated_at"
    expected <- Just <$> required "base_revision"
    unless ((origin :: Text) == "user") $
      ioError (userError "issue rejection origin must be user")
    _ <- requireIssue identifier
    existing <- query database
      "SELECT issue_id,body,actor,agent_id FROM issue_comments WHERE id=?" [SqlText commentId]
    case existing of
      [[SqlText oldIssue, SqlText oldBody, SqlText "user", SqlNull]]
        | (oldIssue, oldBody) == (identifier, body) -> pure ()
      [] -> do
        current <- query database "SELECT status,revision FROM issues WHERE id=?" [SqlText identifier]
        proceed <- checkRevision "issue" "issues" identifier operation expected
        when proceed $ case current of
          [[SqlText status, SqlText actual]]
            | status `elem` ["done", "cancelled"] ->
                recordConflict "issue" identifier operation expected (Just actual)
                  "terminal issue cannot be rejected"
            | otherwise -> do
                execute database "UPDATE issues SET status='cancelled',revision=?,updated_at=? WHERE id=?"
                  [SqlText (dataEventId event), SqlText updated, SqlText identifier]
                execute database "INSERT INTO issue_comments(id,issue_id,body,actor,agent_id,created_at) VALUES (?,?,?,?,?,?)"
                  [SqlText commentId, SqlText identifier, SqlText body, SqlText "user", SqlNull, SqlText updated]
          _ -> pure ()
      _ -> recordConflict "issue" identifier operation Nothing Nothing
        "comment ID was reused with different contents"
   "issue.tag" -> do
    identifier <- required "id"
    add <- required "add"
    tags <- required "tags"
    _ <- requireIssue identifier
    forM_ (tags :: [Text]) $ \tag -> if add then insertIssueTag identifier tag else
      execute database "DELETE FROM issue_tags WHERE issue_id=? AND tag=?" [SqlText identifier, SqlText tag]
   "issue.link" -> do
    identifier <- required "id"
    add <- required "add"
    kind <- required "kind"
    target <- required "target"
    let (sourceId, relationKind, targetId) = if kind == "blocks"
          then (target, "depends-on", identifier) else (identifier, kind, target)
    _ <- requireIssue sourceId
    _ <- if add then requireIssue targetId else requireAnyIssue targetId
    validateRelationKind relationKind
    if add then do
      cyclic <- if relationKind == "depends-on" then dependencyCycle sourceId targetId else pure False
      if cyclic
        then recordConflict "issue" sourceId operation Nothing Nothing "dependency relation would create a cycle"
        else execute database
          "INSERT OR IGNORE INTO issue_relations(source_id,kind,target_id) VALUES (?,?,?)"
          [SqlText sourceId, SqlText relationKind, SqlText targetId]
    else execute database "DELETE FROM issue_relations WHERE source_id=? AND kind=? AND target_id=?"
      [SqlText sourceId, SqlText relationKind, SqlText targetId]
    reindexReference "issue" sourceId relationKind targetId add
   "issue.resolve" -> do
    changed <- setIssueStatus "done"
    when changed $ do
      identifier <- required "id"
      updated <- required "updated_at"
      agentId <- optional "agent_id"
      forced <- optionalDefault "force" False
      reason <- optional "reason"
      failures <- optionalDefault "failed_anchors" ([] :: [Text])
      execute database
        "INSERT INTO issue_resolutions(event_id,issue_id,actor,agent_id,forced,reason,failed_anchors,created_at) VALUES (?,?,?,?,?,?,?,?)"
        [ SqlText (dataEventId event), SqlText identifier, SqlText (dataEventActor event)
        , maybe SqlNull SqlText agentId, SqlInteger (if forced then 1 else 0), maybe SqlNull SqlText reason
        , SqlText (TextEncoding.decodeUtf8 (canonicalJson (Aeson.toJSON failures))), SqlText updated
        ]
   "issue.reopen" -> do
    changed <- setIssueStatus "ready"
    when changed $ do
      identifier <- required "id"
      execute database "UPDATE issues SET archived_at=NULL WHERE id=?" [SqlText identifier]
   "issue.archive" -> setIssueArchived True
   "issue.unarchive" -> setIssueArchived False
   "issue.remove" -> do
    identifier <- required "id"
    removedAt <- required "removed_at"
    reason <- required "reason"
    agentId <- optional "agent_id"
    expected <- Just <$> required "base_revision"
    current <- query database
      "SELECT status,revision,removed_at FROM issues WHERE id=?" [SqlText identifier]
    proceed <- checkRevision "issue" "issues" identifier operation expected
    when proceed $ case current of
      [[SqlText status, SqlText actual, SqlNull]]
        | status `elem` ["done", "cancelled"] -> do
            execute database
              "UPDATE issues SET title='',body='',archived_at=NULL,removed_at=?,removal_reason=?,removal_actor=?,removal_agent_id=?,revision=?,updated_at=? WHERE id=?"
              [ SqlText removedAt, SqlText reason, SqlText (dataEventActor event)
              , maybe SqlNull SqlText agentId, SqlText (dataEventId event)
              , SqlText removedAt, SqlText identifier
              ]
            deleteIssueChildren identifier
        | otherwise -> recordConflict "issue" identifier operation expected
            (Just actual) "only terminal issues can be removed"
      [[_, SqlText actual, SqlText _]] -> recordConflict "issue" identifier operation expected
        (Just actual) "issue is already removed"
      _ -> pure ()
   "doc.add" -> do
    identifier <- required "id"
    path <- required "path"
    title <- optional "title"
    content <- required "content"
    updated <- required "updated_at"
    tags <- optionalDefault "tags" []
    existing <- query database "SELECT id,revision FROM documents WHERE id=? OR path=?" [SqlText identifier, SqlText path]
    if null existing then do
      execute database "INSERT INTO documents(id,path,title,content,revision,updated_at) VALUES (?,?,?,?,?,?)"
        [SqlText identifier, SqlText path, maybe SqlNull SqlText title, SqlText content,
         SqlText (dataEventId event), SqlText updated]
      forM_ (tags :: [Text]) (insertDocTag identifier)
      index "doc" identifier (fromMaybe path title) content
    else recordConflict "doc" identifier operation Nothing (rowRevision2 existing) "document identifier or path already exists"
   "doc.edit" -> do
    identifier <- required "id"
    content <- required "content"
    updated <- required "updated_at"
    expected <- Just <$> required "base_revision"
    proceed <- checkRevision "doc" "documents" identifier operation expected
    when proceed $ do
      execute database "UPDATE documents SET content=?,revision=?,updated_at=? WHERE id=?"
        [SqlText content, SqlText (dataEventId event), SqlText updated, SqlText identifier]
      rows <- query database "SELECT COALESCE(title,path) FROM documents WHERE id=?" [SqlText identifier]
      case rows of
        [[SqlText title]] -> reindex "doc" identifier title content
        _ -> ioError (userError "unknown document")
   "doc.move" -> do
    identifier <- required "id"
    path <- required "path"
    updated <- required "updated_at"
    expected <- Just <$> required "base_revision"
    proceed <- checkRevision "doc" "documents" identifier operation expected
    when proceed $ do
      duplicate <- query database "SELECT id,revision FROM documents WHERE path=? AND id<>?" [SqlText path, SqlText identifier]
      if not (null duplicate)
        then recordConflict "doc" identifier operation expected (rowRevision2 duplicate) "document path already exists"
        else do
          execute database "UPDATE documents SET path=?,revision=?,updated_at=? WHERE id=?"
            [SqlText path, SqlText (dataEventId event), SqlText updated, SqlText identifier]
          rows <- query database "SELECT COALESCE(title,path),content FROM documents WHERE id=?" [SqlText identifier]
          case rows of
            [[SqlText displayTitle, SqlText currentContent]] -> reindex "doc" identifier displayTitle currentContent
            _ -> ioError (userError "unknown document")
   "doc.remove" -> do
    identifier <- required "id"
    expected <- Just <$> required "base_revision"
    proceed <- checkRevision "doc" "documents" identifier operation expected
    when proceed (deleteDocument identifier)
   "doc.tag" -> do
    identifier <- required "id"
    add <- required "add"
    tags <- required "tags"
    expected <- Just <$> required "base_revision"
    proceed <- if dataEventId event `Set.member` suppressedDocumentAdditives
      then recordConflict "doc" identifier operation expected Nothing
        "concurrent document removal supersedes this mutation" >> pure False
      else checkRevision "doc" "documents" identifier operation expected
    when proceed $ forM_ (tags :: [Text]) $ \tag -> if add then insertDocTag identifier tag else
      execute database "DELETE FROM document_tags WHERE document_id=? AND tag=?" [SqlText identifier, SqlText tag]
   "doc.link" -> do
    identifier <- required "id"
    add <- required "add"
    kind <- required "kind"
    target <- required "target"
    expected <- Just <$> required "base_revision"
    validateRelationKind kind
    proceed <- if dataEventId event `Set.member` suppressedDocumentAdditives
      then recordConflict "doc" identifier operation expected Nothing
        "concurrent document removal supersedes this mutation" >> pure False
      else checkRevision "doc" "documents" identifier operation expected
    when proceed $ do
      if add then execute database
        "INSERT OR IGNORE INTO references_index(source_type,source_id,kind,target) VALUES ('doc',?,?,?)"
        [SqlText identifier, SqlText kind, SqlText target]
      else execute database "DELETE FROM references_index WHERE source_type='doc' AND source_id=? AND kind=? AND target=?"
        [SqlText identifier, SqlText kind, SqlText target]
      reindexReference "doc" identifier kind target add
   "review.open" -> do
    identifier <- required "id"
    targetKind <- required "target_kind"
    targetId <- required "target_id"
    quote <- required "quote"
    prefix <- optionalDefault "prefix" ""
    suffix <- optionalDefault "suffix" ""
    body <- required "body"
    created <- required "created_at"
    agentId <- optional "agent_id"
    unless ((targetKind :: Text) `elem` ["doc", "issue", "file"]) $
      ioError (userError "review.open target_kind must be doc, issue, or file")
    execute database
      "INSERT OR REPLACE INTO margin_reviews(id,target_kind,target_id,quote,prefix,suffix,body,actor,agent_id,status,resolution_note,revision,created_at,updated_at,resolved_at,resolved_by) VALUES (?,?,?,?,?,?,?,?,?,'open',NULL,?,?,?,NULL,NULL)"
      [SqlText identifier, SqlText targetKind, SqlText targetId, SqlText quote, SqlText prefix,
       SqlText suffix, SqlText body, SqlText (dataEventActor event), maybe SqlNull SqlText agentId,
       SqlText (dataEventId event), SqlText created, SqlText created]
   "review.reply" -> do
    replyId <- required "id"
    reviewId <- required "review_id"
    body <- required "body"
    created <- required "created_at"
    agentId <- optional "agent_id"
    existing <- query database "SELECT 1 FROM margin_reviews WHERE id=?" [SqlText reviewId]
    unless (null existing) $ do
      execute database
        "INSERT OR REPLACE INTO margin_review_replies(id,review_id,body,actor,agent_id,created_at) VALUES (?,?,?,?,?,?)"
        [SqlText replyId, SqlText reviewId, SqlText body, SqlText (dataEventActor event),
         maybe SqlNull SqlText agentId, SqlText created]
      execute database
        "UPDATE margin_reviews SET updated_at=? WHERE id=?"
        [SqlText created, SqlText reviewId]
   "review.resolve" -> do
    reviewId <- required "id"
    note <- optional "resolution_note"
    resolvedAt <- required "resolved_at"
    execute database
      "UPDATE margin_reviews SET status='resolved',resolution_note=?,revision=?,updated_at=?,resolved_at=?,resolved_by=? WHERE id=?"
      [maybe SqlNull SqlText note, SqlText (dataEventId event), SqlText resolvedAt, SqlText resolvedAt,
       SqlText (dataEventActor event), SqlText reviewId]
   "review.reopen" -> do
    reviewId <- required "id"
    reopenedAt <- required "reopened_at"
    execute database
      "UPDATE margin_reviews SET status='open',resolution_note=NULL,revision=?,updated_at=?,resolved_at=NULL,resolved_by=NULL WHERE id=?"
      [SqlText (dataEventId event), SqlText reopenedAt, SqlText reviewId]
   "secret.set" -> do
    name <- required "name"
    description <- optional "description"
    epoch <- required "epoch"
    nonce <- required "nonce"
    ciphertext <- required "ciphertext"
    cipherSuite <- required "cipher_suite"
    unless ((cipherSuite :: Text) == "xchacha20-poly1305-ietf-v1") $
      ioError (userError "unsupported secret-value cipher suite")
    execute database
      "INSERT INTO secrets(name,description,epoch,nonce,ciphertext,revision) VALUES (?,?,?,?,?,?) ON CONFLICT(name) DO UPDATE SET description=excluded.description,epoch=excluded.epoch,nonce=excluded.nonce,ciphertext=excluded.ciphertext,revision=excluded.revision"
      [SqlText name, maybe SqlNull SqlText description, SqlInteger epoch, SqlText nonce,
       SqlText ciphertext, SqlText (dataEventId event)]
    reindex "secret" name name (fromMaybe "" description)
   "secret.remove" -> do
    name <- required "name"
    execute database "DELETE FROM secrets WHERE name=?" [SqlText name]
    execute database "DELETE FROM search_index WHERE entity_type='secret' AND entity_id=?" [SqlText name]
   "tag.rename" -> do
    oldTag <- required "tag"
    replacement <- required "replacement"
    issueIds <- required "issue_ids"
    documentIds <- required "document_ids"
    forM_ (issueIds :: [Text]) $ \identifier -> do
      active <- query database "SELECT 1 FROM issues WHERE id=? AND removed_at IS NULL"
        [SqlText identifier]
      unless (null active) $ renameTag "issue_tags" "issue_id" identifier oldTag replacement
    forM_ (documentIds :: [Text]) $ \identifier ->
      renameTag "document_tags" "document_id" identifier oldTag replacement
   "tag.remove" -> do
    tag <- required "tag"
    issueIds <- required "issue_ids"
    documentIds <- required "document_ids"
    forM_ (issueIds :: [Text]) $ \identifier ->
      execute database "DELETE FROM issue_tags WHERE issue_id=? AND tag=?"
        [SqlText identifier, SqlText tag]
    forM_ (documentIds :: [Text]) $ \identifier ->
      execute database "DELETE FROM document_tags WHERE document_id=? AND tag=?"
        [SqlText identifier, SqlText tag]
   "config.set" -> do
    eventState <- maybe (ioError (userError "config.set refers to an unknown trust state")) pure
      (Map.lookup (dataEventTrust event) (trustContextStates context))
    member <- maybe (ioError (userError ("unknown event actor: " <> Text.unpack (dataEventActor event)))) pure
      (Map.lookup (dataEventActor event) (trustStateMembers eventState))
    when (trustStateRolesEnabled eventState && trustMemberRole member /= RoleAdmin) $
      ioError (userError "config.set requires an administrator when roles are enabled")
    key <- required "key"
    keyVersion <- required "key_version"
    reset <- required "reset"
    rawVal <- optionalDefault "value" Aeson.Null
    expected <- optional "base_revision"
    updated <- required "updated_at"
    supportedVersion <- either (ioError . userError . Text.unpack) pure (currentKeyVersion key)
    unless ((keyVersion :: Int) == supportedVersion) $
      ioError (userError ("config key '" <> Text.unpack key <> "' (version " <>
        show keyVersion <> ") requires a newer version of Gremlin"))
    normalizedValue <- if reset
      then pure Aeson.Null
      else either (ioError . userError . Text.unpack) pure
        (validateConfigEventValue key keyVersion rawVal)
    existing <- query database "SELECT revision FROM settings WHERE key=?" [SqlText key]
    let actualRevision = rowRevision existing
    if actualRevision /= expected
      then recordConflict "config" key operation expected actualRevision
        "config setting changed since this mutation was created"
      else do
        currentCfg <- loadRepoConfig database
        let candidateCfg = if reset
              then applyConfigSetting key keyVersion (configKeyDefaultJson key) currentCfg
              else applyConfigSetting key keyVersion normalizedValue currentCfg
        case candidateCfg >>= validateConfigCombination of
          Left message -> recordConflict "config" key operation expected actualRevision message
          Right () ->
            if reset
              then execute database "DELETE FROM settings WHERE key=?" [SqlText key]
              else execute database
                "INSERT INTO settings(key,key_version,value,revision,updated_at) VALUES (?,?,?,?,?) ON CONFLICT(key) DO UPDATE SET key_version=excluded.key_version,value=excluded.value,revision=excluded.revision,updated_at=excluded.updated_at"
                [ SqlText key
                , SqlInteger (fromIntegral keyVersion)
                , SqlText (TextEncoding.decodeUtf8 (canonicalJson normalizedValue))
                , SqlText (dataEventId event)
                , SqlText updated
                ]
   _ -> ioError (userError ("unsupported event operation: " <> Text.unpack operation))
  suppressedIdentifier
    | operation `elem`
        [ "issue.edit", "issue.comment", "issue.reject", "issue.tag", "issue.link"
        , "issue.resolve", "issue.reopen", "issue.archive", "issue.unarchive"
        ] = AesonTypes.parseMaybe (withObject "issue mutation" (.: "id")) value
    | otherwise = Nothing
  expectedRevision = AesonTypes.parseMaybe
    (withObject "issue mutation" (.:? "base_revision")) value >>= id
  required :: FromJSON a => Text -> IO a
  required field = parseRequired field value
  optional :: FromJSON a => Text -> IO (Maybe a)
  optional field = parseValue (withObject "event" (.:? Key.fromText field)) value
  optionalDefault :: FromJSON a => Text -> a -> IO a
  optionalDefault field fallback = parseValue
    (withObject "event" (\objectValue -> objectValue .:? Key.fromText field .!= fallback)) value
  parseRepositoryState :: Value -> IO (Maybe Text, Maybe Text, Maybe Bool)
  parseRepositoryState stateValue = parseValue (withObject "repository state" $ \fields -> do
    rejectUnknownFields "repository state" ["format", "branch", "commit", "worktree_dirty"] fields
    format <- fields .: "format"
    unless (format == (1 :: Int)) (fail "unsupported repository-state format")
    (,,) <$> fields .:? "branch" <*> fields .:? "commit" <*> (Just <$> fields .: "worktree_dirty")) stateValue
  requireIssue identifier = do
    rows <- query database "SELECT title,body FROM issues WHERE id=? AND removed_at IS NULL"
      [SqlText identifier]
    case rows of
      [row] -> pure row
      _ -> ioError (userError ("unknown issue: " <> Text.unpack identifier))
  requireAnyIssue identifier = do
    rows <- query database "SELECT title,body FROM issues WHERE id=?" [SqlText identifier]
    case rows of
      [row] -> pure row
      _ -> ioError (userError ("unknown issue: " <> Text.unpack identifier))
  insertIssueTag identifier tag = execute database
    "INSERT OR IGNORE INTO issue_tags(issue_id,tag) VALUES (?,?)" [SqlText identifier, SqlText tag]
  insertAnchor identifier anchor = do
    parseValue (withObject "source anchor" $ \fields ->
      rejectUnknownFields "source anchor" ["path", "snippet", "predicate"] fields) anchor
    path <- parseRequired "path" anchor
    snippet <- parseRequired "snippet" anchor
    predicate <- parseRequired "predicate" anchor
    unless ((predicate :: Text) == "absent") $
      ioError (userError "unsupported source-anchor predicate")
    execute database "INSERT OR IGNORE INTO issue_anchors(issue_id,path,snippet,predicate) VALUES (?,?,?,'absent')"
      [SqlText identifier, SqlText path, SqlText snippet]
  insertDocTag identifier tag = execute database
    "INSERT OR IGNORE INTO document_tags(document_id,tag) VALUES (?,?)" [SqlText identifier, SqlText tag]
  index entity identifier title body = execute database
    "INSERT INTO search_index(entity_type,entity_id,title,body) VALUES (?,?,?,?)"
    [SqlText entity, SqlText identifier, SqlText title, SqlText body]
  reindex entity identifier title body = do
    execute database "DELETE FROM search_index WHERE entity_type=? AND entity_id=?" [SqlText entity, SqlText identifier]
    index entity identifier title body
  reindexReference sourceType sourceId kind target add = do
    let referenceId = sourceType <> ":" <> sourceId <> ":" <> kind <> ":" <> target
    execute database "DELETE FROM search_index WHERE entity_type='reference' AND entity_id=?"
      [SqlText referenceId]
    when add (index "reference" referenceId (kind <> " reference") (sourceId <> " " <> target))
  setIssueStatus status = do
    validateProjectedStatus status
    identifier <- required "id"
    updated <- required "updated_at"
    _ <- requireIssue identifier
    expected <- Just <$> required "base_revision"
    proceed <- checkRevision "issue" "issues" identifier operation expected
    when proceed $ execute database "UPDATE issues SET status=?,revision=?,updated_at=? WHERE id=?"
      [SqlText status, SqlText (dataEventId event), SqlText updated, SqlText identifier]
    pure proceed
  setIssueArchived archive = do
    identifier <- required "id"
    updated <- required "updated_at"
    expected <- Just <$> required "base_revision"
    current <- query database
      "SELECT status,archived_at,removed_at FROM issues WHERE id=?" [SqlText identifier]
    proceed <- checkRevision "issue" "issues" identifier operation expected
    when proceed $ case current of
      [[SqlText status, archivedAt, SqlNull]]
        | archive && status `notElem` ["done", "cancelled"] ->
            recordConflict "issue" identifier operation expected expected
              "only terminal issues can be archived"
        | archive && archivedAt /= SqlNull ->
            recordConflict "issue" identifier operation expected expected
              "issue is already archived"
        | not archive && archivedAt == SqlNull ->
            recordConflict "issue" identifier operation expected expected
              "issue is not archived"
        | otherwise -> execute database
            "UPDATE issues SET archived_at=?,revision=?,updated_at=? WHERE id=?"
            [ if archive then SqlText updated else SqlNull, SqlText (dataEventId event)
            , SqlText updated, SqlText identifier
            ]
      _ -> recordConflict "issue" identifier operation expected Nothing
        "issue does not exist or is removed"
  checkRevision entity table identifier operationName expected = do
    rows <- query database ("SELECT revision FROM " <> table <> " WHERE id=?") [SqlText identifier]
    case rows of
      [[SqlText actual]]
        | maybe True (== actual) expected -> pure True
        | otherwise -> recordConflict entity identifier operationName expected (Just actual)
            "entity changed since this mutation was created" >> pure False
      _ -> recordConflict entity identifier operationName expected Nothing "entity does not exist" >> pure False
  recordConflict entity identifier operationName expected actual detail = execute database
    "INSERT OR REPLACE INTO conflicts(event_id,entity_type,entity_id,operation,expected_revision,actual_revision,detail) VALUES (?,?,?,?,?,?,?)"
    [ SqlText (dataEventId event), SqlText entity, SqlText identifier, SqlText operationName
    , maybe SqlNull SqlText expected, maybe SqlNull SqlText actual, SqlText detail
    ]
  rowRevision [[SqlText revision]] = Just revision
  rowRevision _ = Nothing
  rowRevision2 ((_:SqlText revision:_):_) = Just revision
  rowRevision2 _ = Nothing
  validateProjectedStatus status = unless
    (status `elem` validStatuses) $
      ioError (userError ("invalid projected issue status: " <> Text.unpack status))
  validStatuses = ["backlog", "ready", "in_progress", "blocked", "done", "cancelled"]
  editableStatuses = ["backlog", "ready", "in_progress", "blocked", "cancelled"]
  validateRelationKind kind = unless
    (kind `elem` ["depends-on", "duplicate-of", "related-to", "references"]) $
      ioError (userError ("invalid projected relation kind: " <> Text.unpack kind))
  dependencyCycle source target
    | source == target = pure True
    | otherwise = not . null <$> query database
        "WITH RECURSIVE reachable(id) AS (SELECT target_id FROM issue_relations WHERE source_id=? AND kind='depends-on' UNION SELECT r.target_id FROM issue_relations r JOIN reachable p ON r.source_id=p.id WHERE r.kind='depends-on') SELECT 1 FROM reachable WHERE id=? LIMIT 1"
        [SqlText target, SqlText source]
  deleteDocument identifier = do
    execute database "DELETE FROM document_tags WHERE document_id=?" [SqlText identifier]
    execute database "DELETE FROM references_index WHERE source_type='doc' AND source_id=?" [SqlText identifier]
    execute database "DELETE FROM search_index WHERE entity_type='doc' AND entity_id=?" [SqlText identifier]
    execute database "DELETE FROM search_index WHERE entity_type='reference' AND entity_id LIKE ?"
      [SqlText ("doc:" <> identifier <> ":%")]
    execute database "DELETE FROM documents WHERE id=?" [SqlText identifier]
  deleteIssueChildren identifier = do
    execute database "DELETE FROM issue_tags WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_anchors WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_comments WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_resolutions WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM issue_claims WHERE issue_id=?" [SqlText identifier]
    execute database "DELETE FROM search_index WHERE entity_type='issue' AND entity_id=?"
      [SqlText identifier]
    execute database
      "DELETE FROM search_index WHERE entity_type='reference' AND (entity_id LIKE ? OR entity_id LIKE ?)"
      [SqlText ("issue:" <> identifier <> ":%"), SqlText ("issue:%:" <> identifier)]
  renameTag table ownerColumn identifier oldTag replacement = do
    existing <- query database
      ("SELECT 1 FROM " <> table <> " WHERE " <> ownerColumn <> "=? AND tag=?")
      [SqlText identifier, SqlText oldTag]
    unless (null existing) $ do
      execute database ("DELETE FROM " <> table <> " WHERE " <> ownerColumn <> "=? AND tag=?")
        [SqlText identifier, SqlText oldTag]
      execute database
        ("INSERT OR IGNORE INTO " <> table <> "(" <> ownerColumn <> ",tag) VALUES (?,?)")
        [SqlText identifier, SqlText replacement]

concurrentDocumentAdditives :: [DataEvent] -> Set.Set Text
concurrentDocumentAdditives events = Set.fromList
  [ dataEventId additive
  | additive <- events
  , Just (operation, identifier, Just baseRevision) <- [documentMutation additive]
  , operation `elem` ["doc.tag", "doc.link"]
  , removal <- events
  , Just ("doc.remove", removalIdentifier, Just removalBase) <- [documentMutation removal]
  , identifier == removalIdentifier
  , baseRevision == removalBase
  , concurrent additive removal
  ]
 where
  byId = Map.fromList [(dataEventId event, event) | event <- events]
  concurrent first second =
    not (eventAncestor byId (dataEventId first) (dataEventId second)) &&
    not (eventAncestor byId (dataEventId second) (dataEventId first))

concurrentIssueMutations :: [DataEvent] -> Set.Set (Text, Text)
concurrentIssueMutations events = Set.fromList
  [ (dataEventId mutation, primaryIdentifier)
  | (mutation, primaryIdentifier, touchedIdentifiers) <- concatMap issueMutations events
  , (removal, removedIdentifier) <- removals
  , removedIdentifier `elem` touchedIdentifiers
  , concurrent mutation removal
  ]
 where
  removals = [(event, removed) | event <- events,
    Just removed <- [issueRemoval (dataEventPayload event)]]
  byId = Map.fromList [(dataEventId event, event) | event <- events]
  concurrent first second =
    not (eventAncestor byId (dataEventId first) (dataEventId second)) &&
    not (eventAncestor byId (dataEventId second) (dataEventId first))
  issueMutations event = map (\(primary, touched) -> (event, primary, touched))
    (go (dataEventPayload event))
  go payload = case operation payload of
    Just "issue.lifecycle.batch" -> concatMap go (items payload)
    Just "issue.link" -> case (identifier payload, target payload) of
      (Just source, Just destination) -> [(source, [source, destination])]
      _ -> []
    Just name
      | "issue." `Text.isPrefixOf` name
      , name `notElem` ["issue.add", "issue.batch", "issue.remove"] ->
          maybe [] (\value -> [(value, [value])]) (identifier payload)
    _ -> []
  issueRemoval payload = case operation payload of
    Just "issue.remove" -> identifier payload
    _ -> Nothing
  operation = AesonTypes.parseMaybe (withObject "issue operation" (.: "operation"))
  identifier = AesonTypes.parseMaybe (withObject "issue operation" (.: "id"))
  target = AesonTypes.parseMaybe (withObject "issue relation" (.: "target"))
  items payload = fromMaybe []
    (AesonTypes.parseMaybe (withObject "issue batch" (.: "items")) payload)

documentMutation :: DataEvent -> Maybe (Text, Text, Maybe Text)
documentMutation event = AesonTypes.parseMaybe (withObject "document mutation" $ \fields ->
  (,,) <$> fields .: "operation" <*> fields .: "id" <*> fields .:? "base_revision")
  (dataEventPayload event)

eventAncestor :: Map.Map Text DataEvent -> Text -> Text -> Bool
eventAncestor byId ancestor descendant = go Set.empty descendant
 where
  go seen current
    | current == ancestor = True
    | current `Set.member` seen = False
    | otherwise = case Map.lookup current byId of
        Nothing -> False
        Just event -> any (go (Set.insert current seen)) (dataEventParents event)

parseRequired :: FromJSON a => Text -> Value -> IO a
parseRequired field = parseValue (withObject "event" (.: Key.fromText field))

parseValue :: (Value -> AesonTypes.Parser a) -> Value -> IO a
parseValue parser value = either (ioError . userError) pure (AesonTypes.parseEither parser value)

addSchema :: Value -> Value
addSchema (Aeson.Object fields) = Aeson.Object
  (KeyMap.insertWith (\_ old -> old) "schema" (Aeson.toJSON (1 :: Int)) fields)
addSchema value = value

metadataValue :: Database -> Text -> IO (Maybe Text)
metadataValue database key = query database "SELECT value FROM metadata WHERE key=?" [SqlText key] >>= \case
  [] -> pure Nothing
  [[SqlText value]] -> pure (Just value)
  _ -> ioError (userError ("invalid projection metadata: " <> Text.unpack key))

validateOperationShape :: Text -> Value -> IO ()
validateOperationShape operation value = parseValue (withObject "event operation" $ \fields -> do
  schema <- fields .: "schema"
  allowed <- maybe (fail ("unsupported schema " <> show (schema :: Int) <> " for " <> Text.unpack operation)) pure
    (Map.lookup (operation, schema) operationFields)
  rejectUnknownFields ("event operation " <> Text.unpack operation) allowed fields) value

operationFields :: Map.Map (Text, Int) [Text]
operationFields = Map.fromList
  [ (("issue.add", 1), common ["id", "title", "body", "tags", "anchors", "created_at", "repository_state"])
  , (("issue.add", 2), common ["id", "title", "body", "status", "tags", "anchors", "created_at", "repository_state"])
  , (("issue.batch", 1), common ["items"])
  , (("issue.lifecycle.batch", 1), common ["items"])
  , (("issue.edit", 1), common ["id", "title", "body", "anchors", "status", "base_revision", "updated_at"])
  , (("issue.comment", 1), common ["id", "comment_id", "body", "origin", "created_at"])
  , (("issue.reject", 1), common ["id", "comment_id", "body", "origin", "base_revision", "updated_at"])
  , (("issue.tag", 1), common ["id", "add", "tags", "base_revision", "updated_at"])
  , (("issue.link", 1), common ["id", "add", "kind", "target", "updated_at"])
  , (("issue.resolve", 1), common ["id", "base_revision", "updated_at", "force", "reason", "failed_anchors"])
  , (("issue.reopen", 1), common ["id", "base_revision", "updated_at"])
  , (("issue.archive", 1), common ["id", "base_revision", "updated_at"])
  , (("issue.unarchive", 1), common ["id", "base_revision", "updated_at"])
  , (("issue.remove", 1), common ["id", "base_revision", "removed_at", "reason"])
  , (("doc.add", 1), common ["id", "path", "title", "content", "tags", "updated_at"])
  , (("doc.edit", 1), common ["id", "content", "base_revision", "updated_at"])
  , (("doc.move", 1), common ["id", "path", "base_revision", "updated_at"])
  , (("doc.remove", 1), common ["id", "base_revision", "updated_at"])
  , (("doc.tag", 1), common ["id", "add", "tags", "base_revision", "updated_at"])
  , (("doc.link", 1), common ["id", "add", "kind", "target", "base_revision", "updated_at"])
  , (("review.open", 1), common ["id", "target_kind", "target_id", "quote", "prefix", "suffix", "body", "created_at"])
  , (("review.reply", 1), common ["id", "review_id", "body", "created_at"])
  , (("review.resolve", 1), common ["id", "resolution_note", "resolved_at"])
  , (("review.reopen", 1), common ["id", "reopened_at"])
  , (("secret.set", 1), common ["name", "description", "epoch", "nonce", "ciphertext", "cipher_suite"])
  , (("secret.remove", 1), common ["name"])
  , (("tag.rename", 1), common ["tag", "replacement", "issue_ids", "document_ids", "updated_at"])
  , (("tag.remove", 1), common ["tag", "issue_ids", "document_ids", "updated_at"])
  , (("config.set", 1), common ["key", "key_version", "reset", "value", "base_revision", "updated_at"])
  ]
 where
  common fields = "schema" : "operation" : "agent_id" : fields
