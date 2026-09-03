module Gremlin.CLI
  ( gremlinCommand
  ) where

import Data.Text (Text)
import Control.Applicative ((<|>))
import Wabbit.CLI
import Gremlin.Types

gremlinCommand :: Command IO GremlinRequest
gremlinCommand = mustCommand "gremlin" "Encrypted repository-local issue tracking and working memory."
  (GremlinRequest <$> globalOptions <*> subcommands topLevel) [] True
 where
  topLevel =
    [ leaf "init" "Initialize Gremlin in this repository."
        (Init <$> switch "public" "Store ordinary records without encryption."
              <*> switch "roles" "Enable member/admin roles immediately.")
    , leaf "status" "Show repository, trust, cache, and claim status." (pure Status)
    , leaf "doctor" "Validate storage, cryptography, refs, and the local cache."
        (Doctor <$> switch "pre-commit" "Run checks appropriate to a Git pre-commit hook.")
    , leaf "cache" "Manage the disposable query cache."
        (Cache <$> subcommands [leaf "rebuild" "Rebuild the SQL projection from canonical events." (pure CacheRebuild)])
    , syncCommand
    , leafAliases "grep" "Search issues, documents, secret metadata, and references."
        (Grep <$> nonEmptyArguments "query" "Search words or quoted phrases."
              <*> optionalText "type" "Restrict results to an entity type."
              <*> optionalText "tag" "Restrict results to a tag."
              <*> defaultInt "limit" "Maximum result count." 50)
        [commandAlias "search" False Nothing]
    , leaf "serve" "Serve the local Gremlin browser UI."
        (Serve <$> defaultInt "port" "Loopback port; zero chooses an available port." 0
               <*> switch "no-open" "Do not open the system browser."
               <*> switch "write" "Enable ordinary issue and document writes.")
    , issueCommand
    , docCommand
    , secretCommand
    , leaf "export" "Export non-secret records."
        (Export <$> defaultChoice "format" "Export format." "markdown"
              [("markdown", OutputMarkdown), ("json", OutputJson)]
                <*> optionalPath "output" "Write to this file instead of stdout.")
    , backupCommand
    , adminCommand
    , leaf "help" "Show help for a command path."
        (Help <$> arguments "command" (Just "Command path.") Normal)
    , leaf "completions" "Generate shell completion."
        (Completions <$> positionalText "shell" "Shell name.")
    , leaf "schema" "Print the machine-readable CLI schema."
        (Schema <$> arguments "command" (Just "Optional command path.") Normal)
    , leaf "version" "Show the Gremlin version." (pure Version)
    ]

globalOptions :: Opts IO GlobalOptions
globalOptions = GlobalOptions
  <$> globalOptionalPath "repo" "Operate on the repository containing this path."
  <*> globalOptionalPath "identity" "Use this OpenSSH Ed25519 private key."
  <*> globalOptionalText "agent-id" "Identify this agent instance."
  <*> globalDefaultChoice "message-format" "Diagnostic and result format." "human"
        [("human", Human), ("short", Short), ("json", Json), ("json-lines", JsonLines)]
  <*> globalDefaultInt "lock-timeout" "Maximum seconds to wait for a local writer lock." 30
  <*> (orFalse (globalFlag (Just "historical") "Permit explicit read-only historical inspection."
        Nothing [] Normal Nothing))

syncCommand :: Command IO GremlinCommand
syncCommand = leaf "sync" "Synchronize Gremlin refs with a Git remote."
  ((Sync <$> subcommands
    [ leaf "pull" "Fetch and integrate Gremlin refs." (SyncPull <$> remoteOption)
    , leaf "push" "Publish local Gremlin refs." (SyncPush <$> remoteOption)
    ]) `orElse` (Sync . SyncBoth <$> remoteOption))

issueCommand :: Command IO GremlinCommand
issueCommand = leaf "issue" "Manage issues and agent work claims." (Issue <$> subcommands
  [ leaf "add" "Create exactly one issue."
      ((\namedTitle body bodyFile tags allowCompound reason positionalTitle ->
          IssueAdd (namedTitle <|> positionalTitle) body bodyFile tags allowCompound reason)
        <$> optionalText "title" "Issue title."
        <*> optionalText "body" "Markdown issue body."
        <*> optionalPath "body-file" "Read the Markdown body from a file."
        <*> repeatedText "tag" "Attach a tag."
        <*> switch "allow-compound" "Override a compound-issue analyzer result."
        <*> optionalText "reason" "Reason for a compound override."
        <*> optionalPositionalTitle)
  , leaf "batch" "Create an explicitly structured JSON issue graph." (IssueBatch <$> positionalPath "path" "Batch JSON file.")
  , leaf "list" "List issues." (IssueList <$> optionalStatus "Filter by workflow state." <*> optionalText "tag" "Filter by tag.")
  , leaf "ready" "List unblocked, unclaimed work." (IssueReady <$> optionalStatus "Filter by workflow state." <*> optionalText "tag" "Filter by tag.")
  , leaf "show" "Show an issue with tags, comments, relations, source anchors, and active claims." (IssueShow <$> issueId)
  , leaf "edit" "Edit issue fields; matching agent activity renews its claim."
      (IssueEdit <$> issueId <*> optionalText "title" "New title."
        <*> optionalText "body" "New body." <*> optionalPath "body-file" "Read body from a file."
        <*> optionalStatus "New workflow state.")
  , leaf "comment" "Add an issue comment; matching agent activity renews its claim."
      (IssueComment <$> issueId <*> optionalText "message" "Comment text; mutually exclusive with --file."
        <*> optionalPath "file" "Read comment text from a file; mutually exclusive with --message.")
  , leaf "claim" "Claim or renew an issue, or atomically choose ready work; each signed renewal has a new ID and incremented counter."
      (IssueClaim <$> optionalPositional "issue" "Issue ID or unambiguous prefix."
        <*> defaultInt "for" "Lease duration in seconds." 7200)
  , leaf "release" "Release this agent's issue claim." (IssueRelease <$> issueId)
  , leaf "tag" "Add tags to an issue." (IssueTag True <$> issueId <*> nonEmptyArguments "tag" "Tag to add." )
  , leaf "untag" "Remove tags from an issue." (IssueTag False <$> issueId <*> nonEmptyArguments "tag" "Tag to remove.")
  , leaf "link" "Add an issue relation." (IssueLink True <$> issueId <*> relation <*> issueTarget)
  , leaf "unlink" "Remove an issue relation." (IssueLink False <$> issueId <*> relation <*> issueTarget)
  , leaf "resolve" "Resolve after source-anchor checks; preview them with `gremlin issue lint`."
      (IssueResolve <$> issueId <*> switch "force" "Override failed source predicates."
        <*> optionalText "reason" "Required reason for a forced resolution.")
  , leaf "reopen" "Reopen a resolved issue." (IssueReopen <$> issueId)
  , leaf "lint" "Preview issue structure, portable paths, and source-anchor resolution checks." (IssueLint <$> issueId)
  , leafAliases "grep" "Search issues."
      (IssueGrep <$> nonEmptyArguments "query" "Search words or quoted phrases."
        <*> optionalText "tag" "Filter by tag." <*> optionalStatus "Filter by status."
        <*> defaultInt "limit" "Maximum result count." 50)
      [commandAlias "search" False Nothing]
  ])
 where
  issueId = positionalText "issue" "Issue ID or unambiguous prefix."
  issueTarget = positionalText "target" "Target issue ID."
  relation = positionalChoice "relation" "Relation kind."
    [("blocks", Blocks), ("depends-on", DependsOn), ("duplicate-of", DuplicateOf),
     ("related-to", RelatedTo), ("references", References)]
  -- Retains the optional positional form while preferring --title in scripts.
  optionalPositionalTitle = orNone (argument nonEmptyStringArgument (Just "title") (Just "Optional title.") Normal)

optionalStatus :: Text -> Opts IO (Maybe Text)
optionalStatus description = orNone (namedChoice "status"
  (description <> " Accepted values: backlog, ready, in_progress, blocked, done, cancelled.")
  [("backlog", "backlog"), ("ready", "ready"), ("in_progress", "in_progress"),
   ("blocked", "blocked"), ("done", "done"), ("cancelled", "cancelled")])

docCommand :: Command IO GremlinCommand
docCommand = leafAliases "doc" "Manage the virtual document tree." (Doc <$> subcommands
  [ leaf "add" "Add a stored or repository-backed document."
      (DocAdd <$> positionalPath "path" "Virtual or repository path."
        <*> optionalText "title" "Document title." <*> optionalPath "file" "Read content from a file."
        <*> repeatedText "tag" "Attach a tag.")
  , leaf "list" "List documents." (DocList <$> optionalText "tag" "Filter by tag.")
  , leaf "show" "Show a document." (DocShow <$> documentId)
  , leaf "edit" "Edit a document." (DocEdit <$> documentId <*> optionalText "content" "New Markdown content." <*> optionalPath "file" "Read content from a file.")
  , leaf "move" "Move a virtual document." (DocMove <$> documentId <*> positionalPath "path" "New virtual path.")
  , leaf "remove" "Tombstone a document." (DocRemove <$> documentId)
  , leaf "tag" "Add document tags." (DocTag True <$> documentId <*> nonEmptyArguments "tag" "Tag to add.")
  , leaf "untag" "Remove document tags." (DocTag False <$> documentId <*> nonEmptyArguments "tag" "Tag to remove.")
  , leaf "link" "Add a document relation." (DocLink True <$> documentId <*> relation <*> target)
  , leaf "unlink" "Remove a document relation." (DocLink False <$> documentId <*> relation <*> target)
  ]) [commandAlias "document" False Nothing]
 where
  documentId = positionalText "document" "Document ID or path."
  target = positionalText "target" "Relation target."
  relation = positionalChoice "relation" "Relation kind."
    [("blocks", Blocks), ("depends-on", DependsOn), ("duplicate-of", DuplicateOf),
     ("related-to", RelatedTo), ("references", References)]

secretCommand :: Command IO GremlinCommand
secretCommand = leaf "secret" "Manage encrypted secret values." (Secret <$> subcommands
  [ leaf "set" "Create or replace a secret value."
      (SecretSet <$> positionalText "name" "Secret name."
        <*> optionalText "value" "Secret value; prefer stdin or --file in shared shells."
        <*> optionalPath "file" "Read the value from a file.")
  , leaf "get" "Write exactly one secret value to stdout." (SecretGet <$> positionalText "name" "Secret name.")
  , leaf "list" "List secret names and descriptions, never values." (pure SecretList)
  , leaf "remove" "Tombstone a secret." (SecretRemove <$> positionalText "name" "Secret name.")
  ])

backupCommand :: Command IO GremlinCommand
backupCommand = leaf "backup" "Create, verify, or restore Gremlin backups." (Backup <$> subcommands
  [ leaf "create" "Create a backup bundle." (BackupCreate <$> positionalPath "path" "Backup path.")
  , leaf "verify" "Verify a backup bundle." (BackupVerify <$> positionalPath "path" "Backup path.")
  , leaf "restore" "Restore a verified backup bundle." (BackupRestore <$> positionalPath "path" "Backup path.")
  ])

adminCommand :: Command IO GremlinCommand
adminCommand = leaf "admin" "Manage trust, encryption epochs, and canonical storage." (Admin <$> subcommands
  [ leaf "list" "List trusted identities." (pure AdminList)
  , leaf "show" "Show one trusted identity." (AdminShow <$> positionalText "key" "Fingerprint or prefix.")
  , leaf "trust" "Trust an OpenSSH Ed25519 public key."
      (AdminTrust <$> positionalPath "key" "Public key file or key text."
        <*> orNone (namedChoice "role" "Initial role in role mode." [("member", RoleMember), ("admin", RoleAdmin)]))
  , leaf "revoke" "Revoke an identity and rotate the epoch." (AdminRevoke <$> positionalText "key" "Fingerprint or prefix.")
  , leaf "rotate" "Rotate the active repository epoch." (pure AdminRotate)
  , leaf "reconcile" "Join concurrent trust heads." (pure AdminReconcile)
  , leaf "roles" "Manage optional governance roles." (subcommands
      [ leaf "enable" "Enable member/admin roles." (AdminRolesEnable <$ unit)
      ])
  , leaf "role" "Change trusted identity roles." (subcommands
      [ leaf "set" "Set an identity role."
          (AdminRoleSet <$> positionalText "key" "Fingerprint or prefix."
            <*> positionalChoice "role" "Role." [("member", RoleMember), ("admin", RoleAdmin)])
      ])
  , leaf "gc" "Verify, snapshot, and compact canonical storage." (pure AdminGc)
  , leaf "anchor" "Inspect or replace the local rollback anchor." (subcommands
      [ leaf "show" "Show the local rollback anchor." (pure AdminAnchorShow)
      , leaf "accept" "Explicitly replace the local rollback anchor." (pure AdminAnchorAccept)
      ])
  ])

leaf :: Text -> Text -> Opts IO a -> Command IO a
leaf name header options = mustCommand name header options [] True

leafAliases :: Text -> Text -> Opts IO a -> [CommandAlias] -> Command IO a
leafAliases name header options aliases = mustCommand name header options aliases True

mustCommand :: Text -> Text -> Opts IO a -> [CommandAlias] -> Bool -> Command IO a
mustCommand name header options aliases hasHelp = either (error . show) id
  (command name header options aliases hasHelp)

switch :: Text -> Text -> Opts IO Bool
switch name description = orFalse (flag (Just name) description Nothing [] Normal Nothing)

namedText :: Text -> Text -> Opts IO Text
namedText name description = option nonEmptyStringArgument (Just name) description Nothing [] Nothing Normal Nothing

optionalText :: Text -> Text -> Opts IO (Maybe Text)
optionalText name = orNone . namedText name

repeatedText :: Text -> Text -> Opts IO [Text]
repeatedText name = repeated . namedText name

namedPath :: Text -> Text -> Opts IO FilePath
namedPath name description = option pathArgument (Just name) description Nothing [] Nothing Normal Nothing

optionalPath :: Text -> Text -> Opts IO (Maybe FilePath)
optionalPath name = orNone . namedPath name

defaultInt :: Text -> Text -> Int -> Opts IO Int
defaultInt name description fallback = withDefault
  (option intArgument (Just name) description Nothing [] Nothing Normal Nothing) fallback

namedChoice :: Text -> Text -> [(Text, a)] -> Opts IO a
namedChoice name description choices = option (choiceArgument name choices)
  (Just name) description Nothing [] Nothing Normal Nothing

defaultChoice :: Show a => Text -> Text -> Text -> [(Text, a)] -> Opts IO a
defaultChoice name description fallback choices = withDefault
  (namedChoice name description choices)
  (case lookup fallback choices of Just value -> value; Nothing -> error "invalid CLI default")

positionalText :: Text -> Text -> Opts IO Text
positionalText name description = argument nonEmptyStringArgument (Just name) (Just description) Normal

optionalPositional :: Text -> Text -> Opts IO (Maybe Text)
optionalPositional name description = orNone (positionalText name description)

positionalPath :: Text -> Text -> Opts IO FilePath
positionalPath name description = argument pathArgument (Just name) (Just description) Normal

positionalChoice :: Text -> Text -> [(Text, a)] -> Opts IO a
positionalChoice name description choices = argument (choiceArgument name choices) (Just name) (Just description) Normal

nonEmptyArguments :: Text -> Text -> Opts IO [Text]
nonEmptyArguments name description = validate "Expected at least one value."
  (not . null) (arguments name (Just description) Normal)

remoteOption :: Opts IO Text
remoteOption = withDefault (namedText "remote" "Git remote name.") "origin"

globalOptionalText :: Text -> Text -> Opts IO (Maybe Text)
globalOptionalText name description = orNone (globalOption nonEmptyStringArgument
  (Just name) description Nothing [] Nothing Normal Nothing)

globalOptionalPath :: Text -> Text -> Opts IO (Maybe FilePath)
globalOptionalPath name description = orNone (globalOption pathArgument
  (Just name) description Nothing [] Nothing Normal Nothing)

globalDefaultInt :: Text -> Text -> Int -> Opts IO Int
globalDefaultInt name description fallback = withDefault (globalOption intArgument
  (Just name) description Nothing [] Nothing Normal Nothing) fallback

globalDefaultChoice :: Show a => Text -> Text -> Text -> [(Text, a)] -> Opts IO a
globalDefaultChoice name description fallback choices = withDefault
  (globalOption (choiceArgument name choices) (Just name) description Nothing [] Nothing Normal Nothing)
  (case lookup fallback choices of Just value -> value; Nothing -> error "invalid global CLI default")
