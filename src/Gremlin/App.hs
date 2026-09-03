module Gremlin.App
  ( runGremlin
  ) where

import Control.Concurrent (threadDelay)
import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket, catch, displayException, onException)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (FromJSON (..), Value, object, withObject, (.:), (.:?), (.!=), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit)
import Data.Graph (SCC (..), stronglyConnComp)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Gremlin.Crypto (aeadDecrypt, aeadEncrypt, randomBytes)
import Gremlin.CLI (gremlinCommand)
import Gremlin.Database
import Gremlin.Event (canonicalJson)
import Gremlin.Identity
import Gremlin.Lease
import Gremlin.Projection
import Gremlin.Repository
import Gremlin.Trust
import Gremlin.Types
import Gremlin.Web (serveGremlin)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getHomeDirectory
  , removeFile
  , renameFile
  )
import System.Environment (lookupEnv)
import System.FileLock (SharedExclusive (Exclusive), tryLockFile, unlockFile)
import System.FilePath ((</>), isAbsolute, makeRelative, normalise, takeDirectory)
import System.IO (hIsTerminalDevice, stderr, stdin)
import Wabbit.CLI
  ( CommandAliasSchema (..)
  , CommandSchema (..)
  , CompletionArtifact (..)
  , CompletionRenderMode (StaticCompletions)
  , CompletionShell (..)
  , commandSchema
  , completionArtifact
  , renderHelpAt
  )

data BatchSpec = BatchSpec ![BatchIssue] ![BatchRelation]
data BatchIssue = BatchIssue !Text !Text !Text ![Text]
data BatchRelation = BatchRelation !Text !Text !Text

instance FromJSON BatchSpec where
  parseJSON = withObject "Gremlin issue batch" $ \value -> do
    version <- value .: "version"
    unless (version == (1 :: Int)) (fail "batch version must be 1")
    BatchSpec <$> value .: "issues" <*> value .:? "relations" .!= []

instance FromJSON BatchIssue where
  parseJSON = withObject "batch issue" $ \value -> BatchIssue
    <$> value .: "name" <*> value .: "title" <*> value .:? "body" .!= ""
    <*> value .:? "tags" .!= []

instance FromJSON BatchRelation where
  parseJSON = withObject "batch relation" $ \value -> BatchRelation
    <$> value .: "source" <*> value .: "kind" <*> value .: "target"

runGremlin :: GremlinRequest -> IO Int
runGremlin request@(GremlinRequest options _) =
  (dispatch request >> pure 0) `catch` \(failure :: IOException) -> do
    emitError options (Text.pack (displayException failure))
    pure 1

dispatch :: GremlinRequest -> IO ()
dispatch (GremlinRequest options command) = case command of
  Init public roles -> runInit options public roles
  Status -> withContext options $ \repo identity context database -> do
    events <- rebuildProjection repo context database
    leases <- activeLeases repo context
    emit options (object
      [ "repository" .= repositoryRoot repo
      , "repository_id" .= trustStateRepository (trustContextState context)
      , "identity" .= publicIdentityFingerprint (identityPublic identity)
      , "visibility" .= show (trustStateVisibility (trustContextState context))
      , "epoch" .= trustStateEpoch (trustContextState context)
      , "events" .= events
      , "active_claims" .= length leases
      , "claims" .= map leaseJson leases
      ])
  Doctor _ -> withContext options $ \repo _ context database -> do
    count <- rebuildProjection repo context database
    emit options (object ["ok" .= True, "events_verified" .= count])
  Cache CacheRebuild -> withLockedContext options $ \repo _ context database -> do
    count <- rebuildProjection repo context database
    emit options (object ["rebuilt" .= True, "events" .= count])
  Sync syncCommand -> runSync options syncCommand
  Grep terms entityType tag limit -> withContext options $ \_ _ context database -> do
    void (rebuildProjectionFor context database)
    results <- search database terms entityType tag Nothing limit
    emitRows options ["type", "id", "title", "snippet"] results
  Serve port noOpen writeEnabled -> withContext options $ \repo _ context database -> do
    void (rebuildProjectionFor context database)
    serveGremlin repo context database port noOpen writeEnabled
  Issue issueCommand -> runIssue options issueCommand
  Doc docCommand -> runDoc options docCommand
  Secret secretCommand -> runSecret options secretCommand
  Export format output -> runExport options format output
  Backup backup -> runBackup options backup
  Admin admin -> runAdmin options admin
  Version -> TextIO.putStrLn "gremlin 0.1.0"
  Help path -> either (ioError . userError . show) TextIO.putStrLn (renderHelpAt gremlinCommand path)
  Completions shellName -> do
    shell <- case shellName of
      "bash" -> pure Bash
      "fish" -> pure Fish
      "zsh" -> pure Zsh
      _ -> ioError (userError "shell must be bash, fish, or zsh")
    artifact <- either (ioError . userError . show) pure
      (completionArtifact shell StaticCompletions "gremlin" gremlinCommand)
    TextIO.putStr (artifactContent artifact)
  Schema path -> do
    schema <- either (ioError . userError . Text.unpack) pure
      (resolveCommandSchema path (commandSchema gremlinCommand))
    BS.putStr (LBS.toStrict (Aeson.encode schema))
    TextIO.putStrLn ""
 where
  rebuildProjectionFor context database = do
    repo <- discoverRepository (globalRepo options)
    rebuildProjection repo context database

runInit :: GlobalOptions -> Bool -> Bool -> IO ()
runInit options public roles = withRepositoryLock options $ \repo0 -> do
  ensureRuntimeLayout repo0
  existing <- listRefTips repo0 "refs/gremlin/trust/"
  unless (null existing) (ioError (userError "Gremlin is already initialized in this repository"))
  identity <- selectedIdentity options
  replica <- newEntityId
  repo <- ensureReplica repo0 replica
  context <- initializeTrust repo identity (if public then Public else Private) roles
  writeAnchor context
  key <- projectionKey context
  withDatabase (databasePath repo) key $ \database -> do
    initializeSchema database
    void (rebuildProjection repo context database)
  emit options (object
    [ "initialized" .= True
    , "repository_id" .= trustStateRepository (trustContextState context)
    , "replica_id" .= replica
    , "visibility" .= if public then ("public" :: Text) else "private"
    ])

runSync :: GlobalOptions -> SyncCommand -> IO ()
runSync options syncCommand = withRepositoryLock options $ \repo0 -> do
  _ <- ensureLocalReplica repo0
  identity <- selectedIdentity options
  originalRefs <- listRefTips repo0 "refs/gremlin/"
  let pull remote = syncPullRefs repo0 remote
      verify = do
        repo <- discoverRepository (globalRepo options)
        context <- loadTrust repo identity
        validateAnchor context
        key <- projectionKey context
        count <- withDatabase (databasePath repo) key $ \database -> initializeSchema database >> rebuildProjection repo context database
        writeAnchor context
        pure count
      push remote = verify >> syncPushRefs repo0 remote
      pullVerified remote = (do
        pulled <- pull remote
        void verify
        pure pulled) `onException` restoreRefs repo0 originalRefs
  (pulled, pushed) <- case syncCommand of
    SyncPull remote -> (,0) <$> pullVerified remote
    SyncPush remote -> (0,) <$> push remote
    SyncBoth remote -> do
      pulled <- pullVerified remote
      pushed <- syncPushRefs repo0 remote
      pure (pulled, pushed)
  emit options (object ["pulled_refs" .= pulled, "pushed_refs" .= pushed])

runIssue :: GlobalOptions -> IssueCommand -> IO ()
runIssue options command = case command of
  IssueAdd title body bodyFile tags allowCompound reason -> withMutation options $ \repo identity context database -> do
    issueTitle <- maybe (ioError (userError "issue title is required")) pure title
    rawBody <- readOptionalContent body bodyFile
    issueBody <- normalizeIssueBody repo rawBody
    let compound = looksCompound issueBody
    when (compound && not allowCompound) $
      ioError (userError "body appears to contain multiple issues; use `issue batch` or --allow-compound --reason ...")
    when (compound && allowCompound && maybe True Text.null reason) $
      ioError (userError "--reason is required with --allow-compound")
    identifier <- newEntityId
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("issue.add" :: Text), "id" .= identifier, "title" .= issueTitle,
       "body" .= issueBody, "tags" .= normalizeTags tags, "anchors" .= issueAnchors issueBody,
       "created_at" .= now])
    refresh repo context database
    emit options (object ["id" .= identifier, "title" .= issueTitle])
  IssueBatch path -> withMutationIdentity options $ \repo identity context database -> do
    bytes <- BS.readFile path
    BatchSpec issues relations <- either (ioError . userError) pure (Aeson.eitherDecodeStrict' bytes)
    validateBatch issues relations
    now <- timestamp
    identifiers <- traverse (const newEntityId) issues
    let names = [name | BatchIssue name _ _ _ <- issues]
        identifierMap = Map.fromList (zip names identifiers)
    issueOperations <- traverse (batchIssueValue repo now identifierMap) issues
    relationOperations <- traverse (batchRelationValue identifierMap) relations
    let items = issueOperations <> relationOperations
    _ <- appendPayload repo identity context (object ["operation" .= ("issue.batch" :: Text), "items" .= items])
    refresh repo context database
    emit options (object ["created" .= length issues, "relations" .= length relations,
      "issues" .= object [AesonKey.fromText name .= identifier | (name, identifier) <- Map.toList identifierMap]])
  IssueList status tag -> withContext options $ \repo _ context database -> do
    refresh repo context database
    rows <- listIssues database status tag False
    emitRows options issueListFields rows
  IssueReady status tag -> withContext options $ \repo _ context database -> do
    refresh repo context database
    rows <- readyIssues repo context database status tag
    emitRows options issueListFields rows
  IssueShow reference -> withContext options $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveIssue database reference
    rows <- query database "SELECT id,title,body,status,created_at,updated_at FROM issues WHERE id=?" [SqlText identifier]
    tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag" [SqlText identifier]
    comments <- query database "SELECT id,body,actor,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id" [SqlText identifier]
    outgoing <- query database "SELECT kind,target_id FROM issue_relations WHERE source_id=? ORDER BY kind,target_id" [SqlText identifier]
    incoming <- query database "SELECT kind,source_id FROM issue_relations WHERE target_id=? ORDER BY kind,source_id" [SqlText identifier]
    anchors <- query database "SELECT path,snippet,predicate FROM issue_anchors WHERE issue_id=? ORDER BY path,snippet" [SqlText identifier]
    claims <- filter ((== identifier) . leaseIssue) <$> activeLeases repo context
    case globalMessageFormat options of
      Json -> emit options (issueDetailsJson rows tags comments outgoing incoming anchors claims)
      JsonLines -> emit options (issueDetailsJson rows tags comments outgoing incoming anchors claims)
      _ -> emitRows options issueFields rows
  IssueEdit reference title body bodyFile status -> withMutationIdentity options $ \repo identity context database -> do
    forM_ status validateStatus
    identifier <- resolveIssue database reference
    changedBody <- case (body, bodyFile) of
      (Nothing, Nothing) -> pure Nothing
      _ -> Just <$> (readOptionalContent body bodyFile >>= normalizeIssueBody repo)
    when (all not [isJust title, isJust changedBody, isJust status]) (ioError (userError "no issue fields were changed"))
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("issue.edit" :: Text), "id" .= identifier, "title" .= title,
       "body" .= changedBody, "anchors" .= fmap issueAnchors changedBody,
       "status" .= status, "updated_at" .= now])
    renewed <- renewOwnClaim options repo context identity identifier
    refresh repo context database
    currentStatus <- query database "SELECT status FROM issues WHERE id=?" [SqlText identifier]
    statusValue <- case currentStatus of
      [[SqlText value]] -> pure value
      _ -> ioError (userError "invalid issue projection")
    emit options (object
      [ "id" .= identifier
      , "updated" .= True
      , "status" .= statusValue
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ])
  IssueComment reference message file -> withMutationIdentity options $ \repo identity context database -> do
    identifier <- resolveIssue database reference
    body <- readRequiredContent message file
    comment <- newEntityId
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("issue.comment" :: Text), "id" .= identifier,
       "comment_id" .= comment, "body" .= body, "created_at" .= now])
    renewed <- renewOwnClaim options repo context identity identifier
    refresh repo context database
    emit options (object
      [ "comment_id" .= comment
      , "issue_id" .= identifier
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ])
  IssueClaim requested duration -> withLockedContext options $ \repo identity context database -> do
    refresh repo context database
    agent <- requireAgentId options
    identifier <- case requested of
      Just reference -> resolveIssue database reference
      Nothing -> do
        rows <- readyIssues repo context database Nothing Nothing
        case rows of
          (SqlText value : _):_ -> pure value
          _ -> ioError (userError "no ready issue is available")
    statusRows <- query database "SELECT status FROM issues WHERE id=?" [SqlText identifier]
    case statusRows of
      [[SqlText value]] | value `elem` ["done", "cancelled"] ->
        ioError (userError "cannot claim a done or cancelled issue")
      [[SqlText _]] -> pure ()
      _ -> ioError (userError "invalid issue projection")
    lease <- claimIssue repo context identity agent identifier duration
    emit options (leaseJson lease)
  IssueRelease reference -> withLockedContext options $ \repo identity context database -> do
    refresh repo context database
    identifier <- resolveIssue database reference
    agent <- requireAgentId options
    lease <- releaseIssue repo context identity agent identifier
    emit options (leaseJson lease)
  IssueTag add reference tags -> issueSimple options reference "issue.tag"
    ["add" .= add, "tags" .= normalizeTags tags]
  IssueLink add reference kind target -> withMutationIdentity options $ \repo identity context database -> do
    identifier <- resolveIssue database reference
    targetId <- resolveIssue database target
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("issue.link" :: Text), "id" .= identifier, "add" .= add,
       "kind" .= Text.pack (show kind), "target" .= targetId, "updated_at" .= now])
    renewed <- renewOwnClaim options repo context identity identifier
    refresh repo context database
    emit options (object
      [ "id" .= identifier
      , "target" .= targetId
      , "updated" .= True
      , "claim_renewed" .= isJust renewed
      , "claim" .= fmap leaseJson renewed
      ])
  IssueResolve reference force reason -> do
    when (force && maybe True Text.null reason) (ioError (userError "--reason is required with --force"))
    withMutationIdentity options $ \repo identity context database -> do
      identifier <- resolveIssue database reference
      failures <- failingAnchors repo database identifier
      when (not (null failures) && not force) $ ioError (userError
        ("source snippets still exist: " <> Text.unpack (Text.intercalate ", " failures) <>
         "; update the source or use --force --reason ..."))
      now <- timestamp
      _ <- appendPayload repo identity context (object
        ["operation" .= ("issue.resolve" :: Text), "id" .= identifier,
         "updated_at" .= now, "force" .= force, "reason" .= reason,
         "failed_anchors" .= failures])
      released <- releaseOwnClaim options repo context identity identifier
      refresh repo context database
      emit options (object
        [ "id" .= identifier
        , "status" .= ("done" :: Text)
        , "forced" .= force
        , "claim_released" .= isJust released
        , "claim" .= fmap leaseJson released
        ])
  IssueReopen reference -> issueSimple options reference "issue.reopen" []
  IssueLint reference -> withContext options $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveIssue database reference
    rows <- query database "SELECT body FROM issues WHERE id=?" [SqlText identifier]
    case rows of
      [[SqlText body]] -> do
        _ <- normalizeIssueBody repo body
        failures <- failingAnchors repo database identifier
        let compound = looksCompound body
        emit options (object
          [ "id" .= identifier
          , "ok" .= (not compound && null failures)
          , "compound" .= compound
          , "resolution_ready" .= null failures
          , "source_anchor_failures" .= failures
          ])
      _ -> ioError (userError "invalid issue projection")
  IssueGrep terms tag status limit -> withContext options $ \repo _ context database -> do
    refresh repo context database
    rows <- search database terms (Just "issue") tag status limit
    emitRows options ["type", "id", "title", "snippet"] rows
issueSimple :: GlobalOptions -> Text -> Text -> [Pair] -> IO ()
issueSimple options reference operation fields = withMutationIdentity options $ \repo identity context database -> do
  identifier <- resolveIssue database reference
  now <- timestamp
  _ <- appendPayload repo identity context (object
    (["operation" .= operation, "id" .= identifier, "updated_at" .= now] <> fields))
  renewed <- renewOwnClaim options repo context identity identifier
  refresh repo context database
  emit options (object
    [ "id" .= identifier
    , "updated" .= True
    , "claim_renewed" .= isJust renewed
    , "claim" .= fmap leaseJson renewed
    ])

runDoc :: GlobalOptions -> DocCommand -> IO ()
runDoc options command = case command of
  DocAdd path title file tags -> withMutationIdentity options $ \repo identity context database -> do
    virtualPath <- normalizeDocPath repo path
    content <- maybe (readStdinOrEmpty) TextIO.readFile file
    identifier <- newEntityId
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("doc.add" :: Text), "id" .= identifier, "path" .= virtualPath,
       "title" .= title, "content" .= content, "tags" .= normalizeTags tags, "updated_at" .= now])
    refresh repo context database
    emit options (object ["id" .= identifier, "path" .= virtualPath])
  DocList tag -> withContext options $ \repo _ context database -> do
    refresh repo context database
    rows <- case tag of
      Nothing -> query database "SELECT id,path,COALESCE(title,''),updated_at FROM documents ORDER BY path" []
      Just value -> query database "SELECT d.id,d.path,COALESCE(d.title,''),d.updated_at FROM documents d JOIN document_tags t ON t.document_id=d.id WHERE t.tag=? ORDER BY d.path" [SqlText value]
    emitRows options ["id", "path", "title", "updated_at"] rows
  DocShow reference -> withContext options $ \repo _ context database -> do
    refresh repo context database
    identifier <- resolveDocument database reference
    query database "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents WHERE id=?" [SqlText identifier] >>=
      emitRows options ["id", "path", "title", "content", "updated_at"]
  DocEdit reference content file -> withMutationIdentity options $ \repo identity context database -> do
    identifier <- resolveDocument database reference
    newContent <- readRequiredContent content file
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("doc.edit" :: Text), "id" .= identifier, "content" .= newContent, "updated_at" .= now])
    refresh repo context database
    emit options (object ["id" .= identifier, "updated" .= True])
  DocMove reference path -> withMutationIdentity options $ \repo identity context database -> do
    identifier <- resolveDocument database reference
    virtualPath <- normalizeDocPath repo path
    now <- timestamp
    _ <- appendPayload repo identity context (object
      ["operation" .= ("doc.move" :: Text), "id" .= identifier, "path" .= virtualPath, "updated_at" .= now])
    refresh repo context database
    emit options (object ["id" .= identifier, "path" .= virtualPath])
  DocRemove reference -> docSimple options reference "doc.remove" []
  DocTag add reference tags -> docSimple options reference "doc.tag" ["add" .= add, "tags" .= normalizeTags tags]
  DocLink add reference kind target -> docSimple options reference "doc.link"
    ["add" .= add, "kind" .= Text.pack (show kind), "target" .= target]

docSimple :: GlobalOptions -> Text -> Text -> [Pair] -> IO ()
docSimple options reference operation fields = withMutationIdentity options $ \repo identity context database -> do
  identifier <- resolveDocument database reference
  now <- timestamp
  _ <- appendPayload repo identity context (object
    (["operation" .= operation, "id" .= identifier, "updated_at" .= now] <> fields))
  refresh repo context database
  emit options (object ["id" .= identifier, "updated" .= True])

runSecret :: GlobalOptions -> SecretCommand -> IO ()
runSecret options command = case command of
  SecretSet name value file -> withMutationIdentity options $ \repo identity context database -> do
    plaintext <- Text.encodeUtf8 <$> readRequiredContent value file
    let state = trustContextState context
        epoch = trustStateEpoch state
        associated = Text.encodeUtf8 (trustStateRepository state <> "\NUL" <> name)
    nonce <- randomBytes 24
    key <- deriveSecretKey context epoch
    ciphertext <- aeadEncrypt key nonce associated plaintext
    _ <- appendPayload repo identity context (object
      ["operation" .= ("secret.set" :: Text), "name" .= name, "description" .= (Nothing :: Maybe Text),
       "epoch" .= epoch, "nonce" .= encodeBase64Url nonce, "ciphertext" .= encodeBase64Url ciphertext])
    refresh repo context database
    emit options (object ["name" .= name, "set" .= True])
  SecretGet name -> withContext options $ \repo _ context database -> do
    refresh repo context database
    rows <- query database "SELECT epoch,nonce,ciphertext FROM secrets WHERE name=?" [SqlText name]
    case rows of
      [[SqlInteger epoch, SqlText nonceText, SqlText ciphertextText]] -> do
        nonce <- either (ioError . userError) pure (decodeBase64Url nonceText)
        ciphertext <- either (ioError . userError) pure (decodeBase64Url ciphertextText)
        key <- deriveSecretKey context (fromIntegral epoch)
        let associated = Text.encodeUtf8 (trustStateRepository (trustContextState context) <> "\NUL" <> name)
        plaintext <- aeadDecrypt key nonce associated ciphertext >>= maybe
          (ioError (userError "secret authentication failed")) pure
        BS.putStr plaintext
      _ -> ioError (userError ("unknown secret: " <> Text.unpack name))
  SecretList -> withContext options $ \repo _ context database -> do
    refresh repo context database
    query database "SELECT name,COALESCE(description,''),epoch FROM secrets ORDER BY name" [] >>=
      emitRows options ["name", "description", "epoch"]
  SecretRemove name -> withMutationIdentity options $ \repo identity context database -> do
    _ <- appendPayload repo identity context (object ["operation" .= ("secret.remove" :: Text), "name" .= name])
    refresh repo context database
    emit options (object ["name" .= name, "removed" .= True])

runAdmin :: GlobalOptions -> AdminCommand -> IO ()
runAdmin options command = case command of
  AdminList -> withContext options $ \_ _ context _ ->
    emit options (Aeson.toJSON (map memberJson (Map.elems (trustStateMembers (trustContextState context)))))
  AdminShow reference -> withContext options $ \_ _ context _ -> do
    member <- resolveMember context reference
    emit options (memberJson member)
  AdminTrust path role -> withTrustMutation options $ \repo identity context -> do
    when (not (trustStateRolesEnabled (trustContextState context)) && isJust role) $
      ioError (userError "--role is only valid after `gremlin admin roles enable`")
    public <- loadPublicIdentity path
    updated <- trustIdentity repo identity context public role
    writeAnchor updated
    emit options (object ["trusted" .= publicIdentityFingerprint public, "trust" .= trustStateId (trustContextState updated)])
  AdminRevoke reference -> withTrustMutation options $ \repo identity context -> do
    member <- resolveMember context reference
    updated <- revokeIdentity repo identity context (trustMemberFingerprint member)
    writeAnchor updated
    removeProjection repo
    emit options (object ["revoked" .= trustMemberFingerprint member, "epoch" .= trustStateEpoch (trustContextState updated)])
  AdminRotate -> withTrustMutation options $ \repo identity context -> do
    updated <- rotateTrust repo identity context
    writeAnchor updated
    removeProjection repo
    emit options (object ["rotated" .= True, "epoch" .= trustStateEpoch (trustContextState updated)])
  AdminRolesEnable -> withTrustMutation options $ \repo identity context -> do
    updated <- enableRoles repo identity context
    writeAnchor updated
    emit options (object ["roles_enabled" .= trustStateRolesEnabled (trustContextState updated)])
  AdminRoleSet reference role -> withTrustMutation options $ \repo identity context -> do
    member <- resolveMember context reference
    updated <- setMemberRole repo identity context (trustMemberFingerprint member) role
    writeAnchor updated
    emit options (object ["member" .= trustMemberFingerprint member, "role" .= show role,
      "trust" .= trustStateId (trustContextState updated)])
  AdminGc -> withLockedContext options $ \repo _ context database -> do
    count <- rebuildProjection repo context database
    void (gitText repo ["gc", "--auto"])
    emit options (object ["verified_events" .= count, "git_gc" .= True])
  AdminAnchorShow -> do
    repo <- discoverRepository (globalRepo options)
    identity <- selectedIdentity options
    context <- loadTrust repo identity
    stored <- readAnchor context
    emit options (object ["repository_id" .= trustStateRepository (trustContextState context),
      "anchored_trust" .= stored, "current_trust" .= trustStateId (trustContextState context)])
  AdminAnchorAccept -> withRepositoryLock options $ \repo -> do
    identity <- selectedIdentity options
    context <- loadTrust repo identity
    writeAnchor context
    emit options (object ["accepted" .= trustStateId (trustContextState context)])
  AdminReconcile -> ioError (userError "automatic trust reconciliation is not implemented; no trust refs were changed")

runExport :: GlobalOptions -> OutputFormat -> Maybe FilePath -> IO ()
runExport options format output = withContext options $ \repo _ context database -> do
  refresh repo context database
  issues <- query database "SELECT id,title,body,status,created_at,updated_at FROM issues ORDER BY created_at,id" []
  docs <- query database "SELECT id,path,COALESCE(title,''),content,updated_at FROM documents ORDER BY path" []
  secrets <- query database "SELECT name,COALESCE(description,''),epoch FROM secrets ORDER BY name" []
  let rendered = case format of
        OutputJson -> Text.decodeUtf8 (LBS.toStrict (Aeson.encode (object
          [ "issues" .= rowsJson issueFields issues
          , "documents" .= rowsJson ["id", "path", "title", "content", "updated_at"] docs
          , "secret_metadata" .= rowsJson ["name", "description", "epoch"] secrets
          ]))) <> "\n"
        OutputMarkdown -> renderMarkdown issues docs secrets
  maybe (TextIO.putStr rendered) (`TextIO.writeFile` rendered) output

runBackup :: GlobalOptions -> BackupCommand -> IO ()
runBackup options backup = do
  repo <- discoverRepository (globalRepo options)
  case backup of
    BackupCreate path -> do
      refs <- fmap fst <$> listRefTips repo "refs/gremlin/"
      when (null refs) (ioError (userError "repository has no Gremlin refs"))
      void (gitText repo (["bundle", "create", path] <> map Text.unpack refs))
      emit options (object ["created" .= path, "refs" .= length refs])
    BackupVerify path -> do
      void (gitText repo ["bundle", "verify", path])
      emit options (object ["verified" .= path])
    BackupRestore path -> withRepositoryLock options $ \lockedRepo -> do
      current <- listRefTips lockedRepo "refs/gremlin/"
      unless (null current) (ioError (userError "backup restore requires a repository with no existing Gremlin refs"))
      headsText <- gitText lockedRepo ["bundle", "list-heads", path]
      let refs = [refName | line <- Text.lines headsText,
            let (_oid, remainder) = Text.breakOn " " line,
            let refName = Text.strip remainder,
            "refs/gremlin/" `Text.isPrefixOf` refName]
      when (null refs) (ioError (userError "backup contains no Gremlin refs"))
      let refspecs = [Text.unpack refName <> ":" <> Text.unpack refName | refName <- refs]
          rollback = forM_ refs $ \refName -> void (gitText lockedRepo ["update-ref", "-d", Text.unpack refName])
      (do
        void (gitText lockedRepo (["fetch", "--atomic", path] <> refspecs))
        identity <- selectedIdentity options
        context <- loadTrust lockedRepo identity
        key <- projectionKey context
        withDatabase (databasePath lockedRepo) key $ \database -> do
          initializeSchema database
          void (rebuildProjection lockedRepo context database)
        void (ensureLocalReplica lockedRepo)
        writeAnchor context) `onException` rollback
      emit options (object ["restored" .= path, "refs" .= length refs])

withContext :: GlobalOptions -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withContext options action = do
  repo <- discoverRepository (globalRepo options)
  ensureRuntimeLayout repo
  identity <- selectedIdentity options
  context <- loadTrust repo identity
  validateAnchor context
  key <- projectionKey context
  withDatabase (databasePath repo) key $ \database -> do
    initializeSchema database
    void (rebuildProjection repo context database)
    action repo identity context database

withLockedContext :: GlobalOptions -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withLockedContext options action = withRepositoryLock options $ \repo -> do
  _ <- ensureLocalReplica repo
  withContext options action

withMutation :: GlobalOptions -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withMutation = withMutationIdentity

withMutationIdentity :: GlobalOptions -> (Repository -> Identity -> TrustContext -> Database -> IO a) -> IO a
withMutationIdentity = withLockedContext

withTrustMutation :: GlobalOptions -> (Repository -> Identity -> TrustContext -> IO a) -> IO a
withTrustMutation options action = withRepositoryLock options $ \repo -> do
  repoWithReplica <- ensureLocalReplica repo
  identity <- selectedIdentity options
  context <- loadTrust repoWithReplica identity
  validateAnchor context
  key <- projectionKey context
  withDatabase (databasePath repoWithReplica) key $ \database -> do
    initializeSchema database
    void (rebuildProjection repoWithReplica context database)
  action repoWithReplica identity context

withRepositoryLock :: GlobalOptions -> (Repository -> IO a) -> IO a
withRepositoryLock options action = do
  repo <- discoverRepository (globalRepo options)
  ensureRuntimeLayout repo
  let path = repositoryCommonGitDir repo </> "gremlin" </> "writer.lock"
      attempts = max 1 (globalLockTimeoutSeconds options * 10)
      acquire 0 = ioError (userError "timed out waiting for Gremlin writer lock")
      acquire remaining = tryLockFile path Exclusive >>= maybe
        (threadDelay 100000 >> acquire (remaining - 1)) pure
  bracket (acquire attempts) unlockFile (const (action repo))

selectedIdentity :: GlobalOptions -> IO Identity
selectedIdentity options = do
  environmentPath <- lookupEnv "GREMLIN_IDENTITY"
  path <- case globalIdentity options <|> environmentPath of
    Just selected -> pure selected
    Nothing -> ensureDefaultIdentity
  loadIdentity path

ensureLocalReplica :: Repository -> IO Repository
ensureLocalReplica repo@Repository {repositoryReplicaId = Just _} = pure repo
ensureLocalReplica repo = newEntityId >>= ensureReplica repo

restoreRefs :: Repository -> [(Text, Text)] -> IO ()
restoreRefs repo originals = do
  current <- listRefTips repo "refs/gremlin/"
  let originalMap = Map.fromList originals
  forM_ current $ \(refName, currentOid) -> case Map.lookup refName originalMap of
    Nothing -> void (gitText repo ["update-ref", "-d", Text.unpack refName, Text.unpack currentOid])
    Just originalOid -> when (originalOid /= currentOid) $
      void (gitText repo ["update-ref", Text.unpack refName, Text.unpack originalOid, Text.unpack currentOid])
  forM_ originals $ \(refName, originalOid) -> unless (refName `elem` map fst current) $
    void (gitText repo ["update-ref", Text.unpack refName, Text.unpack originalOid])

projectionKey :: TrustContext -> IO (Maybe BS.ByteString)
projectionKey context = case trustStateVisibility (trustContextState context) of
  Private -> Just <$> deriveDatabaseKey context
  Public -> pure Nothing

databasePath :: Repository -> FilePath
databasePath repo = repositoryRuntimeDir repo </> "db.sqlite3"

refresh :: Repository -> TrustContext -> Database -> IO ()
refresh repo context database = void (rebuildProjection repo context database)

removeProjection :: Repository -> IO ()
removeProjection repo = forM_ [databasePath repo, databasePath repo <> "-wal", databasePath repo <> "-shm"] $ \path ->
  doesFileExist path >>= \exists -> when exists (removeFile path)

resolveIssue :: Database -> Text -> IO Text
resolveIssue database = resolveBy database "issues" "id"

resolveDocument :: Database -> Text -> IO Text
resolveDocument database reference = do
  exact <- query database "SELECT id FROM documents WHERE id=? OR path=?" [SqlText reference, SqlText reference]
  case exact of
    [[SqlText identifier]] -> pure identifier
    [] -> resolveBy database "documents" "id" reference
    _ -> ioError (userError "ambiguous document reference")

resolveBy :: Database -> Text -> Text -> Text -> IO Text
resolveBy database table column reference = do
  rows <- query database ("SELECT " <> column <> " FROM " <> table <> " WHERE " <> column <> " LIKE ? ORDER BY " <> column)
    [SqlText (reference <> "%")]
  case rows of
    [[SqlText identifier]] -> pure identifier
    [] -> ioError (userError ("unknown reference: " <> Text.unpack reference))
    _ -> ioError (userError ("ambiguous reference: " <> Text.unpack reference))

resolveMember :: TrustContext -> Text -> IO TrustMember
resolveMember context reference = do
  isFile <- doesFileExist (Text.unpack reference)
  lookupValue <- if isFile || "ssh-ed25519 " `Text.isPrefixOf` reference
    then publicIdentityFingerprint <$> loadPublicIdentity (Text.unpack reference)
    else pure reference
  case filter (matches lookupValue) (Map.elems (trustStateMembers (trustContextState context))) of
    [member] -> pure member
    [] -> ioError (userError ("unknown trusted identity: " <> Text.unpack lookupValue))
    _ -> ioError (userError ("ambiguous identity prefix: " <> Text.unpack lookupValue))
 where
  matches lookupValue member = lookupValue `Text.isPrefixOf` trustMemberFingerprint member

listIssues :: Database -> Maybe Text -> Maybe Text -> Bool -> IO [[SqlValue]]
listIssues database status tag readyOnly = query database sql parameters
 where
  sql = "SELECT DISTINCT i.id,i.title,i.status,i.updated_at FROM issues i" <>
    (if isJust tag then " JOIN issue_tags t ON t.issue_id=i.id" else "") <>
    " WHERE (? IS NULL OR i.status=?)" <>
    (if isJust tag then " AND t.tag=?" else "") <>
    (if readyOnly then " AND NOT EXISTS (SELECT 1 FROM issue_relations r JOIN issues blocker ON blocker.id=r.target_id WHERE r.source_id=i.id AND r.kind='depends-on' AND blocker.status NOT IN ('done','cancelled'))" else "") <>
    " ORDER BY i.updated_at,i.id"
  parameters = [maybe SqlNull SqlText status, maybe SqlNull SqlText status] <> maybe [] (pure . SqlText) tag

readyIssues :: Repository -> TrustContext -> Database -> Maybe Text -> Maybe Text -> IO [[SqlValue]]
readyIssues repo context database status tag = do
  rows <- listIssues database (Just (fromMaybe "ready" status)) tag True
  claimed <- map leaseIssue <$> activeLeases repo context
  pure [row | row@(SqlText identifier : _) <- rows, identifier `notElem` claimed]

search :: Database -> [Text] -> Maybe Text -> Maybe Text -> Maybe Text -> Int -> IO [[SqlValue]]
search database terms entityType tag status limit = do
  let fts = Text.intercalate " AND " (map quoteFts terms)
  rows <- query database
    "SELECT entity_type,entity_id,title,snippet(search_index,3,'[',']','...',24) FROM search_index WHERE search_index MATCH ? AND (? IS NULL OR entity_type=?) LIMIT ?"
    [SqlText fts, maybe SqlNull SqlText entityType, maybe SqlNull SqlText entityType, SqlInteger (fromIntegral (max 1 limit))]
  filterMRows matches rows
 where
  matches (SqlText "issue" : SqlText identifier : _) = do
    tagOk <- case tag of
      Nothing -> pure True
      Just value -> fmap (not . null) (query database "SELECT 1 FROM issue_tags WHERE issue_id=? AND tag=?" [SqlText identifier, SqlText value])
    statusOk <- case status of
      Nothing -> pure True
      Just value -> fmap (not . null) (query database "SELECT 1 FROM issues WHERE id=? AND status=?" [SqlText identifier, SqlText value])
    pure (tagOk && statusOk)
  matches (SqlText "doc" : SqlText identifier : _) = case tag of
    Nothing -> pure (not (isJust status))
    Just value -> fmap (not . null) (query database "SELECT 1 FROM document_tags WHERE document_id=? AND tag=?" [SqlText identifier, SqlText value])
  matches _ = pure (not (isJust tag || isJust status))

filterMRows :: (a -> IO Bool) -> [a] -> IO [a]
filterMRows predicate = foldr (\value rest -> do
  keep <- predicate value
  values <- rest
  pure (if keep then value : values else values)) (pure [])

quoteFts :: Text -> Text
quoteFts value = "\"" <> Text.replace "\"" "\"\"" value <> "\""

readOptionalContent :: Maybe Text -> Maybe FilePath -> IO Text
readOptionalContent (Just _) (Just _) = ioError (userError "choose either an inline value or a file")
readOptionalContent (Just value) Nothing = pure value
readOptionalContent Nothing (Just path) = TextIO.readFile path
readOptionalContent Nothing Nothing = readStdinOrEmpty

readRequiredContent :: Maybe Text -> Maybe FilePath -> IO Text
readRequiredContent value file = do
  result <- readOptionalContent value file
  when (Text.null result) (ioError (userError "content is required"))
  pure result

readStdinOrEmpty :: IO Text
readStdinOrEmpty = hIsTerminalDevice stdin >>= \terminal -> if terminal then pure "" else TextIO.getContents

normalizeIssueBody :: Repository -> Text -> IO Text
normalizeIssueBody repo body = do
  let root = Text.pack (repositoryRoot repo)
      aliases = if "/private/" `Text.isPrefixOf` root then [root, Text.drop 8 root] else [root]
      normalized = foldl (\current alias -> Text.replace (alias <> "/") "" current) body aliases
  when ("](/" `Text.isInfixOf` normalized) $
    ioError (userError "issue contains an absolute path outside this repository; use a repository-relative path")
  pure normalized

normalizeDocPath :: Repository -> FilePath -> IO FilePath
normalizeDocPath repo path
  | "gremlin:/" `Text.isPrefixOf` Text.pack path = pure path
  | isAbsolute path = do
      let relative = normalise (makeRelative (repositoryRoot repo) path)
      when (".." `elem` splitPathParts relative) (ioError (userError "document path is outside this repository"))
      pure relative
  | otherwise = pure (normalise path)
 where
  splitPathParts = Text.splitOn "/" . Text.pack

looksCompound :: Text -> Bool
looksCompound body = length headings > 1 || length issueLines > 1
 where
  linesOfBody = Text.lines body
  headings = filter ("## " `Text.isPrefixOf`) linesOfBody
  issueLines = filter (\line -> " — " `Text.isInfixOf` line && Text.length line < 240) linesOfBody

issueAnchors :: Text -> [Value]
issueAnchors body = map toValue (if null paragraphPairs then wholeBodyPair else paragraphPairs)
 where
  paragraphPairs =
    [ (path, snippet)
    | paragraph <- Text.splitOn "\n\n" body
    , Just path <- [markdownTarget paragraph]
    , Just snippet <- [passageSnippet paragraph]
    ]
  wholeBodyPair = case (markdownTarget body, passageSnippet body) of
    (Just path, Just snippet) -> [(path, snippet)]
    _ -> []
  toValue (path, snippet) =
    object ["path" .= path, "snippet" .= snippet, "predicate" .= ("absent" :: Text)]
  markdownTarget paragraph = do
    let (_, afterOpen) = Text.breakOn "](" paragraph
    if Text.null afterOpen then Nothing else do
      let target = Text.takeWhile (/= ')') (Text.drop 2 afterOpen)
      if Text.null target || any (`Text.isPrefixOf` target) ["http://", "https://", "gremlin:/"]
        then Nothing else Just target
  passageSnippet paragraph = smartQuote <|> asciiQuote
   where
    smartQuote = between "Passage: “" "”" paragraph
    asciiQuote = between "Passage: \"" "\"" paragraph
  between begin end textValue =
    let (_, found) = Text.breakOn begin textValue
        remainder = Text.drop (Text.length begin) found
        (result, closing) = Text.breakOn end remainder
    in if Text.null found || Text.null result || Text.null closing then Nothing else Just result
failingAnchors :: Repository -> Database -> Text -> IO [Text]
failingAnchors repo database identifier = do
  rows <- query database "SELECT path,snippet FROM issue_anchors WHERE issue_id=? AND predicate='absent'" [SqlText identifier]
  fmap concat $ traverse check rows
 where
  check [SqlText referencedPath, SqlText snippet] = do
    let path = sourcePath referencedPath
        parts = Text.splitOn "/" path
    if isAbsolute (Text.unpack path) || ".." `elem` parts then
      ioError (userError "unsafe source-anchor path in issue")
    else do
      let absolute = repositoryRoot repo </> Text.unpack path
      exists <- doesFileExist absolute
      if not exists then pure [] else do
        content <- TextIO.readFile absolute
        pure [referencedPath | snippet `Text.isInfixOf` content]
  check _ = ioError (userError "invalid source-anchor projection")
  sourcePath value = stripFragment (stripLine value)
  stripLine value = case Text.breakOnEnd ":" value of
    (prefix, suffix) | not (Text.null prefix) && not (Text.null suffix) && Text.all isDigit suffix -> Text.dropEnd 1 prefix
    _ -> value
  stripFragment = Text.takeWhile (/= '#')

normalizeTags :: [Text] -> [Text]
normalizeTags = unique . filter (not . Text.null) . map (Text.toLower . Text.strip)
 where
  unique [] = []
  unique (value : rest) = value : unique (filter (/= value) rest)

validateStatus :: Text -> IO ()
validateStatus status = unless (status `elem` ["backlog", "ready", "in_progress", "blocked", "done", "cancelled"]) $
  ioError (userError "status must be backlog, ready, in_progress, blocked, done, or cancelled")

validateBatch :: [BatchIssue] -> [BatchRelation] -> IO ()
validateBatch issues relations = do
  when (null issues) (ioError (userError "batch issues must not be empty"))
  let names = [name | BatchIssue name _ _ _ <- issues]
  when (any Text.null names) (ioError (userError "batch issue names must not be empty"))
  unless (length names == Map.size (Map.fromList [(name, ()) | name <- names]))
    (ioError (userError "batch issue names must be unique"))
  forM_ relations $ \(BatchRelation source kind target) -> do
    unless (source `elem` names && target `elem` names)
      (ioError (userError "batch relation refers to an unknown local issue name"))
    unless (kind `elem` ["blocks", "depends-on", "duplicate-of", "related-to", "references"])
      (ioError (userError ("unsupported batch relation kind: " <> Text.unpack kind)))
  let dependencies name =
        [ target | BatchRelation source "depends-on" target <- relations, source == name ] <>
        [ source | BatchRelation source "blocks" target <- relations, target == name ]
      graph = stronglyConnComp [(name, name, dependencies name) | name <- names]
  when (any cyclic graph) (ioError (userError "batch dependency graph contains a cycle"))
 where
  cyclic (CyclicSCC _) = True
  cyclic (AcyclicSCC _) = False

batchIssueValue :: Repository -> Text -> Map.Map Text Text -> BatchIssue -> IO Value
batchIssueValue repo now identifiers (BatchIssue name title body tags) = do
  normalized <- normalizeIssueBody repo body
  identifier <- maybe (ioError (userError "invalid batch issue name")) pure (Map.lookup name identifiers)
  pure (object ["operation" .= ("issue.add" :: Text), "id" .= identifier,
    "title" .= title, "body" .= normalized, "tags" .= normalizeTags tags,
    "anchors" .= issueAnchors normalized, "created_at" .= now])

batchRelationValue :: Map.Map Text Text -> BatchRelation -> IO Value
batchRelationValue identifiers (BatchRelation source kind target) = do
  sourceId <- lookupName source
  targetId <- lookupName target
  pure (object ["operation" .= ("issue.link" :: Text), "id" .= sourceId,
    "add" .= True, "kind" .= kind, "target" .= targetId])
 where
  lookupName name = maybe (ioError (userError "invalid batch relation")) pure (Map.lookup name identifiers)

requireAgentId :: GlobalOptions -> IO Text
requireAgentId options = case globalAgentId options of
  Just value -> pure value
  Nothing -> lookupEnv "GREMLIN_AGENT_ID" >>= maybe
    (ioError (userError "claims require --agent-id or GREMLIN_AGENT_ID")) (pure . Text.pack)

renewOwnClaim :: GlobalOptions -> Repository -> TrustContext -> Identity -> Text -> IO (Maybe Lease)
renewOwnClaim options repo context identity identifier = do
  environmentAgent <- lookupEnv "GREMLIN_AGENT_ID"
  case globalAgentId options <|> (Text.pack <$> environmentAgent) of
    Nothing -> pure Nothing
    Just agent -> do
      leases <- activeLeases repo context
      let fingerprint = publicIdentityFingerprint (identityPublic identity)
          held = any (\lease -> leaseIssue lease == identifier &&
            leaseFingerprint lease == fingerprint && leaseAgentId lease == agent) leases
      if held then Just <$> claimIssue repo context identity agent identifier 7200 else pure Nothing

releaseOwnClaim :: GlobalOptions -> Repository -> TrustContext -> Identity -> Text -> IO (Maybe Lease)
releaseOwnClaim options repo context identity identifier = do
  environmentAgent <- lookupEnv "GREMLIN_AGENT_ID"
  case globalAgentId options <|> (Text.pack <$> environmentAgent) of
    Nothing -> pure Nothing
    Just agent -> do
      leases <- activeLeases repo context
      let fingerprint = publicIdentityFingerprint (identityPublic identity)
          held = any (\lease -> leaseIssue lease == identifier &&
            leaseFingerprint lease == fingerprint && leaseAgentId lease == agent) leases
      if held then Just <$> releaseIssue repo context identity agent identifier else pure Nothing

timestamp :: IO Text
timestamp = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime

leaseJson :: Lease -> Value
leaseJson lease = object
  [ "id" .= leaseId lease
  , "issue" .= leaseIssue lease
  , "agent_id" .= leaseAgentId lease
  , "fingerprint" .= leaseFingerprint lease
  , "issued_at" .= show (leaseIssuedAt lease)
  , "expires_at" .= show (leaseExpiresAt lease)
  , "counter" .= leaseCounter lease
  , "released" .= leaseReleased lease
  ]

memberJson :: TrustMember -> Value
memberJson member = object
  ["fingerprint" .= trustMemberFingerprint member, "public_key" .= trustMemberPublicKey member,
   "role" .= show (trustMemberRole member)]

emit :: GlobalOptions -> Value -> IO ()
emit options value = case globalMessageFormat options of
  Json -> json
  JsonLines -> json
  Short -> TextIO.putStrLn (shortValue value)
  Human -> TextIO.putStrLn (humanValue value)
 where
  json = BS.putStr (LBS.toStrict (Aeson.encode value)) >> TextIO.putStrLn ""

emitRows :: GlobalOptions -> [Text] -> [[SqlValue]] -> IO ()
emitRows options fields rows = case globalMessageFormat options of
  Json -> emit options (Aeson.toJSON (rowsJson fields rows))
  JsonLines -> forM_ (rowsJson fields rows) (emit options)
  _ -> if null rows then TextIO.putStrLn "No results." else forM_ rows (TextIO.putStrLn . Text.intercalate "\t" . map sqlText)

emitError :: GlobalOptions -> Text -> IO ()
emitError options message = case globalMessageFormat options of
  Json -> json
  JsonLines -> json
  _ -> TextIO.hPutStrLn stderr ("gremlin: " <> message)
 where
  json = BS.hPutStr stderr (LBS.toStrict (Aeson.encode (object ["error" .= message]))) >> TextIO.hPutStrLn stderr ""

rowsJson :: [Text] -> [[SqlValue]] -> [Value]
rowsJson fields = map (rowJson fields)

rowJson :: [Text] -> [SqlValue] -> Value
rowJson fields values = object
  [AesonKey.fromText field .= sqlJson value | (field, value) <- zip fields values]

issueFields :: [Text]
issueFields = ["id", "title", "body", "status", "created_at", "updated_at"]

issueListFields :: [Text]
issueListFields = ["id", "title", "status", "updated_at"]

issueDetailsJson
  :: [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]]
  -> [[SqlValue]] -> [Lease] -> Value
issueDetailsJson rows tags comments outgoing incoming anchors claims = case rows of
  [[SqlText identifier, SqlText title, SqlText body, SqlText status,
    SqlText createdAt, SqlText updatedAt]] -> object
      [ "id" .= identifier
      , "title" .= title
      , "body" .= body
      , "status" .= status
      , "created_at" .= createdAt
      , "updated_at" .= updatedAt
      , "tags" .= [tag | [SqlText tag] <- tags]
      , "comments" .= rowsJson ["id", "body", "actor", "created_at"] comments
      , "relations" .=
          (map (relationJson "outgoing" "target_id") outgoing <>
           map (relationJson "incoming" "source_id") incoming)
      , "source_anchors" .= rowsJson ["path", "snippet", "predicate"] anchors
      , "claims" .= map leaseJson claims
      ]
  _ -> object ["error" .= ("invalid issue projection" :: Text)]
 where
  relationJson :: Text -> Text -> [SqlValue] -> Value
  relationJson direction endpoint [SqlText kind, SqlText identifier] = object
    ["direction" .= direction, "kind" .= kind, AesonKey.fromText endpoint .= identifier]
  relationJson direction _ values = object
    ["direction" .= direction, "error" .= ("invalid relation projection" :: Text),
     "values" .= map sqlJson values]

sqlJson :: SqlValue -> Value
sqlJson SqlNull = Aeson.Null
sqlJson (SqlInteger value) = Aeson.toJSON value
sqlJson (SqlText value) = Aeson.toJSON value
sqlJson (SqlBlob _) = Aeson.String "<binary>"

sqlText :: SqlValue -> Text
sqlText SqlNull = ""
sqlText (SqlInteger value) = Text.pack (show value)
sqlText (SqlText value) = value
sqlText (SqlBlob _) = "<binary>"

shortValue :: Value -> Text
shortValue = Text.decodeUtf8 . canonicalJson

humanValue :: Value -> Text
humanValue = shortValue

renderMarkdown :: [[SqlValue]] -> [[SqlValue]] -> [[SqlValue]] -> Text
renderMarkdown issues docs secrets = Text.unlines $
  ["# Gremlin export", "", "## Issues", ""] <>
  concatMap issueBlock issues <>
  ["## Documents", ""] <> concatMap docBlock docs <>
  ["## Secret metadata", ""] <> map secretLine secrets
 where
  issueBlock [SqlText identifier, SqlText title, SqlText body, SqlText status, _, _] =
    ["### " <> title <> " (`" <> identifier <> "`)", "", "Status: " <> status, "", body, ""]
  issueBlock _ = []
  docBlock [SqlText _, SqlText path, SqlText title, SqlText content, _] =
    ["### " <> (if Text.null title then path else title), "", "Path: `" <> path <> "`", "", content, ""]
  docBlock _ = []
  secretLine (SqlText name : _) = "- `" <> name <> "`"
  secretLine _ = ""

resolveCommandSchema :: [Text] -> CommandSchema -> Either Text CommandSchema
resolveCommandSchema [] schema = Right schema
resolveCommandSchema (segment : rest) schema = case filter matches (schemaCommandSubcommands schema) of
  [child] -> resolveCommandSchema rest child
  [] -> Left ("unknown command path segment: " <> segment)
  _ -> Left ("ambiguous command path segment: " <> segment)
 where
  matches child = schemaCommandName child == segment ||
    any ((== segment) . schemaCommandAliasName) (schemaCommandAliases child)

anchorPath :: TrustContext -> IO FilePath
anchorPath context = do
  home <- getHomeDirectory
  pure (home </> ".gremlin" </> "repos" </>
    Text.unpack (trustStateRepository (trustContextState context)) </> "anchor.json")

readAnchor :: TrustContext -> IO (Maybe Text)
readAnchor context = do
  path <- anchorPath context
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    bytes <- BS.readFile path
    value <- either (ioError . userError) pure (Aeson.eitherDecodeStrict' bytes :: Either String Value)
    either (ioError . userError) pure (AesonTypes.parseEither
      (withObject "rollback anchor" $ \fields -> do
        repository <- fields .: "repository"
        unless (repository == trustStateRepository (trustContextState context))
          (fail "rollback anchor belongs to another repository")
        Just <$> fields .: "trust") value)

validateAnchor :: TrustContext -> IO ()
validateAnchor context = readAnchor context >>= \case
  Nothing -> pure ()
  Just anchored -> unless (Map.member anchored (trustContextStates context)) $
    ioError (userError
      "trust history is older than the local rollback anchor; inspect with `gremlin admin anchor show` and explicitly accept only if expected")

writeAnchor :: TrustContext -> IO ()
writeAnchor context = do
  path <- anchorPath context
  createDirectoryIfMissing True (takeDirectory path)
  suffix <- newEntityId
  let temporary = path <> "." <> Text.unpack suffix <> ".tmp"
      state = trustContextState context
      body = LBS.toStrict (Aeson.encode (object
        ["format" .= (1 :: Int), "repository" .= trustStateRepository state,
         "trust" .= trustStateId state]))
  BS.writeFile temporary body
  renameFile temporary path
