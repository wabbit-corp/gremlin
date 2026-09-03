module Gremlin.Projection
  ( appendPayload
  , rebuildProjection
  , newEntityId
  ) where

import qualified Control.Exception as Exception
import Control.Monad (forM_, unless)
import Data.Aeson (FromJSON, Value, withObject, (.:), (.:?), (.!=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Gremlin.Crypto (randomBytes, sha256)
import Gremlin.Database
import Gremlin.Event
import Gremlin.Identity (Identity, encodeBase64Url, loadPublicIdentity)
import Gremlin.Repository
import Gremlin.Trust
import Gremlin.Types (VisibilityMode (..))

appendPayload :: Repository -> Identity -> TrustContext -> Value -> IO Text
appendPayload repo identity context payload = do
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
    (trustStateVisibility state) key parents (trustStateId state) epoch payload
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
rebuildProjection repo context database = do
  stored <- readEvents repo DataEvents
  eventKeys <- Map.traverseWithKey (\epoch _ -> deriveEventKey context epoch) (trustContextEpochSecrets context)
  events <- traverse (openOne eventKeys) stored
  validateEventGraph context events
  orderedEvents <- topologicalEvents events
  revision <- encodeBase64Url <$> sha256
    (TextEncoding.encodeUtf8 (Text.intercalate "\NUL" (map dataEventId orderedEvents)))
  execute database "BEGIN IMMEDIATE" []
  (clearProjection database >> forM_ orderedEvents (applyEvent database) >>
    execute database "INSERT INTO metadata(key,value) VALUES ('projection_revision',?)" [SqlText revision] >>
    execute database "COMMIT" [])
    `catchProjection` execute database "ROLLBACK" []
  pure (length events)
 where
  state = trustContextState context
  openOne eventKeys (_oid, bytes) = do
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

validateEventGraph :: TrustContext -> [DataEvent] -> IO ()
validateEventGraph context events = do
  let byId = Map.fromList [(dataEventId event, event) | event <- events]
  unless (Map.size byId == length events) (ioError (userError "duplicate data-event identifier"))
  forM_ events $ \event -> do
    forM_ (dataEventParents event) $ \parent -> unless (Map.member parent byId) $
      ioError (userError ("data event has a missing parent: " <> Text.unpack parent))
    let currentMembers = trustStateMembers (trustContextState context)
        stillTrusted = Map.member (dataEventActor event) currentMembers
        frontier = trustStateDataFrontier (trustContextState context)
        wasObserved = any (isAncestor byId (dataEventId event) Set.empty) frontier
    unless (stillTrusted || wasObserved) $
      ioError (userError ("data event by a revoked identity is outside the revocation frontier: " <>
        Text.unpack (dataEventId event)))
 where
  isAncestor byId target seen candidate
    | target == candidate = True
    | candidate `Set.member` seen = False
    | otherwise = case Map.lookup candidate byId of
        Nothing -> False
        Just event -> any (isAncestor byId target (Set.insert candidate seen)) (dataEventParents event)

topologicalEvents :: [DataEvent] -> IO [DataEvent]
topologicalEvents = go Set.empty []
 where
  go _ ordered [] = pure (reverse ordered)
  go applied ordered remaining = case ready of
    [] -> ioError (userError "data-event graph contains a cycle")
    _ -> go (applied <> Set.fromList (map dataEventId ready)) (reverse ready <> ordered) waiting
   where
    ready = sortOn dataEventId
      [event | event <- remaining, all (`Set.member` applied) (dataEventParents event)]
    readyIds = Set.fromList (map dataEventId ready)
    waiting = filter (not . (`Set.member` readyIds) . dataEventId) remaining

-- Keep rollback local to this module without exposing a transaction primitive.
catchProjection :: IO a -> IO b -> IO a
catchProjection action rollback = Exception.onException action (rollback >> pure ())

applyEvent :: Database -> DataEvent -> IO ()
applyEvent database event = do
  already <- query database "SELECT 1 FROM applied_events WHERE event_id = ?" [SqlText (dataEventId event)]
  unless (not (null already)) $ do
    operation <- parseRequired "operation" (dataEventPayload event)
    applyOperation database event operation (dataEventPayload event)
    execute database
      "INSERT INTO applied_events(event_id, actor, trust_id) VALUES (?, ?, ?)"
      [SqlText (dataEventId event), SqlText (dataEventActor event), SqlText (dataEventTrust event)]

applyOperation :: Database -> DataEvent -> Text -> Value -> IO ()
applyOperation database event operation value = case operation of
  "issue.add" -> do
    identifier <- required "id"
    title <- required "title"
    body <- required "body"
    created <- required "created_at"
    tags <- optionalDefault "tags" []
    anchors <- optionalDefault "anchors" []
    execute database
      "INSERT INTO issues(id,title,body,status,priority,revision,created_at,updated_at) VALUES (?,?,?,'backlog',NULL,?,?,?)"
      [SqlText identifier, SqlText title, SqlText body, SqlText (dataEventId event), SqlText created, SqlText created]
    forM_ (tags :: [Text]) (insertIssueTag identifier)
    forM_ (anchors :: [Value]) (insertAnchor identifier)
    index "issue" identifier title body
  "issue.batch" -> do
    items <- required "items"
    forM_ (items :: [Value]) $ \item -> do
      nestedOperation <- parseRequired "operation" item
      unless (nestedOperation `elem` ["issue.add", "issue.link"])
        (ioError (userError "batch items must be issue.add or issue.link records"))
      applyOperation database event nestedOperation item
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
    _ <- requireIssue identifier
    execute database "INSERT INTO issue_comments(id,issue_id,body,actor,created_at) VALUES (?,?,?,?,?)"
      [SqlText commentId, SqlText identifier, SqlText body, SqlText (dataEventActor event), SqlText created]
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
    _ <- requireIssue identifier
    if add then execute database
      "INSERT OR IGNORE INTO issue_relations(source_id,kind,target_id) VALUES (?,?,?)"
      [SqlText identifier, SqlText kind, SqlText target]
    else execute database "DELETE FROM issue_relations WHERE source_id=? AND kind=? AND target_id=?"
      [SqlText identifier, SqlText kind, SqlText target]
  "issue.resolve" -> setIssueStatus "done"
  "issue.reopen" -> setIssueStatus "ready"
  "doc.add" -> do
    identifier <- required "id"
    path <- required "path"
    title <- optional "title"
    content <- required "content"
    updated <- required "updated_at"
    tags <- optionalDefault "tags" []
    execute database "INSERT INTO documents(id,path,title,content,revision,updated_at) VALUES (?,?,?,?,?,?)"
      [SqlText identifier, SqlText path, maybe SqlNull SqlText title, SqlText content,
       SqlText (dataEventId event), SqlText updated]
    forM_ (tags :: [Text]) (insertDocTag identifier)
    index "doc" identifier (fromMaybe path title) content
  "doc.edit" -> do
    identifier <- required "id"
    content <- required "content"
    updated <- required "updated_at"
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
    execute database "UPDATE documents SET path=?,revision=?,updated_at=? WHERE id=?"
      [SqlText path, SqlText (dataEventId event), SqlText updated, SqlText identifier]
  "doc.remove" -> deleteEntity "documents" "doc"
  "doc.tag" -> do
    identifier <- required "id"
    add <- required "add"
    tags <- required "tags"
    forM_ (tags :: [Text]) $ \tag -> if add then insertDocTag identifier tag else
      execute database "DELETE FROM document_tags WHERE document_id=? AND tag=?" [SqlText identifier, SqlText tag]
  "doc.link" -> do
    identifier <- required "id"
    add <- required "add"
    kind <- required "kind"
    target <- required "target"
    if add then execute database
      "INSERT OR IGNORE INTO references_index(source_type,source_id,kind,target) VALUES ('doc',?,?,?)"
      [SqlText identifier, SqlText kind, SqlText target]
    else execute database "DELETE FROM references_index WHERE source_type='doc' AND source_id=? AND kind=? AND target=?"
      [SqlText identifier, SqlText kind, SqlText target]
  "secret.set" -> do
    name <- required "name"
    description <- optional "description"
    epoch <- required "epoch"
    nonce <- required "nonce"
    ciphertext <- required "ciphertext"
    execute database
      "INSERT INTO secrets(name,description,epoch,nonce,ciphertext,revision) VALUES (?,?,?,?,?,?) ON CONFLICT(name) DO UPDATE SET description=excluded.description,epoch=excluded.epoch,nonce=excluded.nonce,ciphertext=excluded.ciphertext,revision=excluded.revision"
      [SqlText name, maybe SqlNull SqlText description, SqlInteger epoch, SqlText nonce,
       SqlText ciphertext, SqlText (dataEventId event)]
    reindex "secret" name name (fromMaybe "" description)
  "secret.remove" -> do
    name <- required "name"
    execute database "DELETE FROM secrets WHERE name=?" [SqlText name]
    execute database "DELETE FROM search_index WHERE entity_type='secret' AND entity_id=?" [SqlText name]
  _ -> ioError (userError ("unsupported event operation: " <> Text.unpack operation))
 where
  required :: FromJSON a => Text -> IO a
  required field = parseRequired field value
  optional :: FromJSON a => Text -> IO (Maybe a)
  optional field = parseValue (withObject "event" (.:? Key.fromText field)) value
  optionalDefault :: FromJSON a => Text -> a -> IO a
  optionalDefault field fallback = parseValue
    (withObject "event" (\objectValue -> objectValue .:? Key.fromText field .!= fallback)) value
  requireIssue identifier = do
    rows <- query database "SELECT title,body FROM issues WHERE id=?" [SqlText identifier]
    case rows of
      [row] -> pure row
      _ -> ioError (userError ("unknown issue: " <> Text.unpack identifier))
  insertIssueTag identifier tag = execute database
    "INSERT OR IGNORE INTO issue_tags(issue_id,tag) VALUES (?,?)" [SqlText identifier, SqlText tag]
  insertAnchor identifier anchor = do
    path <- parseRequired "path" anchor
    snippet <- parseRequired "snippet" anchor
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
  setIssueStatus status = do
    identifier <- required "id"
    updated <- required "updated_at"
    _ <- requireIssue identifier
    execute database "UPDATE issues SET status=?,revision=?,updated_at=? WHERE id=?"
      [SqlText status, SqlText (dataEventId event), SqlText updated, SqlText identifier]
  deleteEntity table entity = do
    identifier <- required "id"
    execute database "DELETE FROM search_index WHERE entity_type=? AND entity_id=?" [SqlText entity, SqlText identifier]
    execute database ("DELETE FROM " <> table <> " WHERE id=?") [SqlText identifier]

parseRequired :: FromJSON a => Text -> Value -> IO a
parseRequired field = parseValue (withObject "event" (.: Key.fromText field))

parseValue :: (Value -> AesonTypes.Parser a) -> Value -> IO a
parseValue parser value = either (ioError . userError) pure (AesonTypes.parseEither parser value)
