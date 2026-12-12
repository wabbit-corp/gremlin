module Gremlin.CLI
  ( gremlinCommand
  , gremlinUsageHints
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Control.Applicative ((<|>))
import Data.List.NonEmpty (NonEmpty (..))
import Wabbit.CLI
import Gremlin.CLI.Types
import Gremlin.TagExpression (parseTagExpression, renderTagParseError)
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
        ((\(preCommit, repair) -> Doctor preCommit repair) . maybe (False, False) id <$>
          atMostOneOf
            [ orNone ((True, False) <$ flag (Just "pre-commit")
                "Run checks appropriate to a Git pre-commit hook." Nothing [] Normal Nothing)
            , orNone ((False, True) <$ flag (Just "repair")
                "Repair disposable and interrupted local state, then validate it." Nothing [] Normal Nothing)
            ])
    , leaf "cache" "Manage the disposable query cache."
        (Cache <$> subcommands [leaf "rebuild" "Rebuild the SQL projection from canonical events." (pure CacheRebuild)])
    , configCommand
    , syncCommand
    , leafAliases "grep" "Search issues, documents, secret metadata, and references."
        (Grep <$> arguments "query" (Just "Optional search words or quoted phrases.") Normal
              <*> optionalText "type" "Restrict results to an entity type."
              <*> tagFilter
              <*> archiveSelection
              <*> positiveInt "limit" "Maximum result count." 50)
        [commandAlias "search" False Nothing]
    , leaf "serve" "Register repositories with the background Gremlin browser UI."
        (Serve
          <$> (maybe ServeAdd id <$> atMostOneOf
                [ orNone (ServeRemove <$ flag (Just "remove") "Stop watching the current repository." Nothing [] Normal Nothing)
                , orNone (ServeStop <$ flag (Just "stop") "Stop the Gremlin web daemon." Nothing [] Normal Nothing)
                ])
          <*> nonNegativeInt "port" "Loopback port for a newly started daemon; zero chooses an available port." 0
          <*> switch "no-open" "Do not open the system browser.")
    , leaf "tui" "Browse and search issues in an interactive, read-only terminal UI."
        (Tui . Text.unwords <$> arguments "query" (Just "Optional initial search words.") Normal
          <*> tagFilter <*> optionalStatus "Initial workflow filter; defaults to open (including backlog)."
          <*> archiveSelection)
    , issueCommand
    , tagCommand
    , docCommand
    , reviewCommand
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
        (Completions <$> positionalChoice "shell" "Shell name."
          [("bash", "bash"), ("fish", "fish"), ("zsh", "zsh")])
    , leaf "schema" "Print the machine-readable CLI schema."
        (Schema <$> arguments "command" (Just "Optional command path.") Normal)
    , leaf "version" "Show the Gremlin version." (pure Version)
    ]

globalOptions :: Opts IO GlobalOptions
globalOptions = GlobalOptions
  <$> ((<|>) <$> globalOptionalPath "repo" "Operate on the repository containing this path."
        <*> optionalEnvironmentPath "GREMLIN_REPO" "Fallback repository path." "PATH")
  <*> ((<|>) <$> globalOptionalPath "identity" "Use this OpenSSH Ed25519 private key."
        <*> optionalEnvironmentPath "GREMLIN_IDENTITY" "Fallback OpenSSH Ed25519 private key." "PATH")
  <*> ((<|>) <$> globalOptionalText "agent-id" "Identify this agent instance."
        <*> optionalEnvironmentText "GREMLIN_AGENT_ID" "Fallback agent identity." "ID")
  <*> messageFormat
  <*> globalDefaultInt "lock-timeout" "Maximum seconds to wait for a local writer lock." 30
  <*> (orFalse (globalFlag (Just "historical") "Permit explicit read-only historical inspection."
        Nothing [] Normal Nothing))

configCommand :: Command IO GremlinCommand
configCommand = leaf "config" "Inspect and update repository-local Gremlin settings." (Config <$> subcommands
  [ leaf "list" "List all known repository settings and their effective values." (pure ConfigList)
  , leaf "get" "Show one repository setting." (ConfigGet <$> positionalText "key" "Setting key.")
  , leaf "set" "Set a repository setting."
      (ConfigSet <$> positionalText "key" "Setting key." <*> positionalText "value" "Setting value.")
  , leaf "unset" "Revert a repository setting to its built-in default."
      (ConfigUnset <$> positionalText "key" "Setting key.")
  ])

syncCommand :: Command IO GremlinCommand
syncCommand = leaf "sync" "Synchronize Gremlin refs with a Git remote."
  ((Sync <$> subcommands
    [ leaf "pull" "Fetch and integrate Gremlin refs." (SyncPull <$> remoteOption)
    , leaf "push" "Publish local Gremlin refs." (SyncPush <$> remoteOption)
    ]) `orElse` (Sync . SyncBoth <$> remoteOption))

issueCommand :: Command IO GremlinCommand
issueCommand = leaf "issue" "Manage issues and agent work claims." (Issue <$> subcommands
  [ leafAliases "add" "Create one issue with --title, --body/--body-file, optional --status, and repeatable --tag."
      (IssueAdd <$> atMostOneOf
        [ optionalText "title" "Issue title; mutually exclusive with a positional title."
        , optionalPositionalTitle
        ]
        <*> optionalText "body" "Markdown issue body."
        <*> optionalPath "body-file" "Read the Markdown body from a file."
        <*> repeatedText "tag" "Attach a tag."
        <*> optionalEditableStatus "Initial workflow state; defaults to backlog."
        <*> switch "allow-compound" "Override a compound-issue analyzer result."
        <*> optionalText "reason" "Reason for a compound override.")
      [commandAlias "create" False Nothing]
  , leaf "batch" "Create an explicitly structured JSON issue graph."
      (IssueBatch <$> positionalPath "path" "Batch JSON file." <*> healthForceSwitch)
  , leaf "list" "List issues, optionally filtered by status or Boolean tag expression."
      (IssueList <$> optionalStatus "Filter by workflow state." <*> tagFilter
        <*> archiveSelection
        <*> optionalPositiveInt "limit" "Maximum result count; omit for every matching issue."
        <*> issueSortOption)
  , leaf "ready" "List ready, unblocked, unclaimed work."
      (IssueReady <$> tagFilter
        <*> optionalPositiveInt "limit" "Maximum result count; omit for every available issue."
        <*> issueSortOption)
  , leafAliases "show" "Show an issue with tags, comments, relations, source anchors, and active claims." (IssueShow <$> issueId)
      [commandAlias "get" False Nothing, commandAlias "view" False Nothing]
  , leafAliases "edit" "Edit issue fields; matching agent activity renews its claim."
      (IssueEdit <$> issueId <*> optionalText "title" "New title."
        <*> optionalText "body" "New body." <*> optionalPath "body-file" "Read body from a file."
        <*> optionalEditableStatus "New workflow state; use `issue resolve` to mark work done."
        <*> healthForceSwitch)
      [commandAlias "update" False Nothing]
  , leaf "comment" "Add a comment with ISSUE --message TEXT or ISSUE --file PATH; matching agent activity renews its claim."
      (IssueComment <$> issueId <*> orNone (option nonEmptyStringArgument
        (Just "message") "Comment message; mutually exclusive with --file."
        Nothing [longAlias "body"] Nothing Normal Nothing)
        <*> optionalPath "file" "Read comment message from a file; mutually exclusive with --message.")
  , leaf "claim" "Claim or renew an issue, or atomically choose ready work; each signed renewal has a new ID and incremented counter."
      (IssueClaim <$> optionalPositional "issue" "Issue ID or unambiguous prefix."
        <*> withDefault (option intArgument (Just "for") "Lease duration in seconds."
          Nothing [longAlias "ttl"] Nothing Normal Nothing) 7200)
  , leaf "release" "Release this agent's issue claim." (IssueRelease <$> issueId <*> healthForceSwitch)
  , leaf "tag" "Add tags to an issue." (IssueTag True <$> issueId <*> nonEmptyArguments "tag" "Tag to add." <*> healthForceSwitch)
  , leaf "untag" "Remove tags from an issue." (IssueTag False <$> issueId <*> nonEmptyArguments "tag" "Tag to remove." <*> healthForceSwitch)
  , leaf "link" "Add an issue relation." (IssueLink True <$> issueId <*> relation <*> issueTarget <*> healthForceSwitch)
  , leaf "unlink" "Remove an issue relation." (IssueLink False <$> issueId <*> relation <*> issueTarget <*> pure False)
  , leaf "resolve" "Resolve after source-anchor checks; preview them with `gremlin issue lint`."
      (IssueResolve <$> issueId <*> switch "force" "Override failed source predicates."
        <*> optionalText "reason" "Required reason for a forced resolution.")
  , leaf "reopen" "Reopen a resolved issue." (IssueReopen <$> issueId <*> healthForceSwitch)
  , leaf "archive" "Archive closed issues by ID or with --status/--before selectors."
      (IssueArchive True
        <$> arguments "issue" (Just "Issue IDs or unambiguous prefixes.") Normal
        <*> optionalArchiveStatus
        <*> optionalText "before" "Only archive issues last updated before this date or age (for example 2026-08-01 or 90d)."
        <*> switch "dry-run" "Show matching issues without archiving them.")
  , leaf "unarchive" "Restore archived issues to ordinary closed-issue views."
      (IssueArchive False <$> nonEmptyArguments "issue" "Issue ID or unambiguous prefix."
        <*> pure Nothing <*> pure Nothing <*> pure False)
  , leaf "remove" "Replace a closed issue with a signed logical tombstone."
      (IssueRemove <$> issueId <*> namedText "reason" "Audit reason for removing the issue." <*> healthForceSwitch)
  , leaf "lint" "Preview issue structure, portable paths, and source-anchor resolution checks." (IssueLint <$> issueId)
  , leaf "health" "Audit dependency dead ends, workflow status consistency, and user-waiting impact."
      (IssueHealth <$> tagFilter <*> optionalHealthSeverity <*> archiveSelection
        <*> switch "check" "Exit 1 when any finding at or above --severity (default error) exists.")
  , leaf "why" "Explain why an issue is or is not eligible for `issue ready`." (IssueWhy <$> issueId)
  , leafAliases "grep" "Search issues."
      (IssueGrep <$> arguments "query" (Just "Optional search words or quoted phrases.") Normal
        <*> tagFilter
        <*> optionalStatus "Filter by status."
        <*> archiveSelection
        <*> positiveInt "limit" "Maximum result count." 50)
      [commandAlias "search" False Nothing]
  ])
 where
  issueId = positionalText "issue" "Issue ID or unambiguous prefix."
  issueTarget = positionalText "target" "Target issue ID."
  relation = positionalText "relation"
    "Relation kind (defaults: blocks, blocked-by, depends-on, duplicate-of, related-to, references; configurable via `gremlin config`)."
  -- Retains the optional positional form while preferring --title in scripts.
  optionalPositionalTitle = orNone (argument nonEmptyStringArgument (Just "title") (Just "Optional title.") Normal)

tagCommand :: Command IO GremlinCommand
tagCommand = leaf "tag" "Inspect and consolidate issue and document tags." (Tag <$> subcommands
  [ leaf "list" "List tag usage counts." (TagList <$> switch "include-archived" "Include archived issues in counts.")
  , leaf "rename" "Rename a tag across current issues and documents."
      (TagRename <$> positionalText "old" "Existing tag." <*> positionalText "new" "Replacement tag."
        <*> switch "include-archived" "Also rename the tag on archived issues."
        <*> healthForceSwitch)
  , leaf "remove" "Remove a tag across current issues and documents."
      (TagRemove <$> positionalText "tag" "Tag to remove."
        <*> switch "include-archived" "Also remove the tag from archived issues."
        <*> healthForceSwitch)
  ])

healthForceSwitch :: Opts IO Bool
healthForceSwitch = switch "force"
  "Proceed even when health.on_mutation=refuse rejects a new dependency-health error."

issueSortOption :: Opts IO IssueSort
issueSortOption = defaultChoice "sort" "Result ordering: updated or impact." "updated"
  [("updated", SortUpdated), ("impact", SortImpact)]

optionalHealthSeverity :: Opts IO (Maybe HealthSeverity)
optionalHealthSeverity = orNone (namedChoice "severity"
  "Minimum finding severity: error or warning."
  [("error", SeverityError), ("warning", SeverityWarning)])

optionalStatus :: Text -> Opts IO (Maybe Text)
optionalStatus description = orNone (namedChoice "status"
  (description <> " Use open for all nonterminal states. Accepted values: open, backlog, ready, in_progress, blocked, done, cancelled.")
  [("open", "open"), ("backlog", "backlog"), ("ready", "ready"), ("in_progress", "in_progress"),
   ("blocked", "blocked"), ("done", "done"), ("cancelled", "cancelled")])

optionalEditableStatus :: Text -> Opts IO (Maybe Text)
optionalEditableStatus description = orNone (namedChoice "status"
  (description <> " Accepted values: backlog, ready, in_progress, blocked, cancelled.")
  [("backlog", "backlog"), ("ready", "ready"), ("in_progress", "in_progress"),
   ("blocked", "blocked"), ("cancelled", "cancelled")])

optionalArchiveStatus :: Opts IO (Maybe Text)
optionalArchiveStatus = orNone (namedChoice "status"
  "Archive only this terminal workflow state."
  [("done", "done"), ("cancelled", "cancelled")])

archiveSelection :: Opts IO ArchiveSelection
archiveSelection = maybe ExcludeArchived id <$> atMostOneOf
  [ orNone (IncludeArchived <$ flag (Just "include-archived")
      "Include archived issues." Nothing [] Normal Nothing)
  , orNone (OnlyArchived <$ flag (Just "archived-only")
      "Return only archived issues." Nothing [] Normal Nothing)
  ]

docCommand :: Command IO GremlinCommand
docCommand = leafAliases "doc" "Manage the virtual document tree." (Doc <$> subcommands
  [ leaf "add" "Index a repository Markdown path, or store a virtual path with --file; repeat --tag as needed."
      (DocAdd <$> positionalPath "path" "Virtual or repository path."
        <*> optionalText "title" "Document title." <*> optionalPath "file" "Read content from a file."
        <*> repeatedText "tag" "Attach a tag.")
  , leaf "list" "List documents, optionally filtered by a Boolean tag expression."
      (DocList <$> tagFilter <*> optionalPositiveInt "limit" "Maximum result count; omit for every matching document.")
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
  documentId = positionalText "document" "Document ID, repository path, or gremlin:/path (also /path for a virtual document)."
  target = positionalText "target" "Relation target."
  relation = positionalText "relation"
    "Relation kind (defaults: blocks, blocked-by, depends-on, duplicate-of, related-to, references; configurable via `gremlin config`)."

reviewCommand :: Command IO GremlinCommand
reviewCommand = leafAliases "review" "Manage anchored margin reviews on documents, files, and issues (enable via `gremlin config set reviews.enabled true`)." (Review <$> subcommands
  [ leaf "list" "List margin reviews (defaults to open reviews unless --status or --all is given)."
      (ReviewList
        <$> optionalText "target" "Filter to a document ID/path, issue ID, or repository Markdown path."
        <*> orNone (namedChoice "status" "Filter by review status." [("open", "open"), ("resolved", "resolved")])
        <*> switch "all" "Include both open and resolved reviews.")
  , leaf "show" "Show one margin review and all its replies."
      (ReviewShow <$> reviewId)
  , leaf "open" "Open an anchored margin review on a quoted passage."
      (ReviewOpen
        <$> positionalText "target" "Target document ID/path, issue ID, or repository Markdown path."
        <*> namedText "quote" "Exact quoted passage to anchor the review."
        <*> optionalText "prefix" "Optional leading text before the quote for disambiguation."
        <*> optionalText "suffix" "Optional trailing text after the quote for disambiguation."
        <*> namedText "body" "Review comment text.")
  , leaf "reply" "Add a reply to an existing margin review."
      (ReviewReply <$> reviewId <*> namedText "body" "Reply text.")
  , leaf "resolve" "Resolve a margin review."
      (ReviewResolve <$> reviewId <*> optionalText "note" "Optional resolution note.")
  , leaf "reopen" "Reopen a resolved margin review."
      (ReviewReopen <$> reviewId)
  ]) [commandAlias "reviews" False Nothing]
 where
  reviewId = positionalText "review" "Margin review ID or unique prefix."

secretCommand :: Command IO GremlinCommand
secretCommand = leaf "secret" "Manage encrypted secret values." (Secret <$> subcommands
  [ leaf "set" "Create or replace a secret value."
      (SecretSet <$> positionalText "name" "Secret name."
        <*> optionalText "value" "Secret value in argv; requires --allow-insecure-value."
        <*> optionalPath "file" "Read the value from a file."
        <*> switch "allow-insecure-value" "Acknowledge that --value may be exposed in process listings and shell history."
        <*> optionalText "description" "Searchable non-secret description.")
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
  , leaf "roles" "Manage optional governance roles." (subcommands
      [ leaf "enable" "Enable member/admin roles." (AdminRolesEnable <$ unit)
      ])
  , leaf "role" "Change trusted identity roles." (subcommands
      [ leaf "set" "Set an identity role."
          (AdminRoleSet <$> positionalText "key" "Fingerprint or prefix."
            <*> positionalChoice "role" "Role." [("member", RoleMember), ("admin", RoleAdmin)])
      ])
  , leaf "gc" "Verify the event graph, rebuild the cache, and run Git object maintenance." (pure AdminGc)
  , leaf "deinit" "Remove Gremlin from this local Git repository and all attached worktrees."
      (AdminDeinit
        <$> switch "dry-run" "Show the exact local state that would be removed."
        <*> optionalText "confirm" "Required repository ID for destructive removal.")
  , leaf "anchor" "Inspect or replace the local rollback anchor." (subcommands
      [ leaf "show" "Show the local rollback anchor." (pure AdminAnchorShow)
      , leaf "accept" "Replace the rollback anchor using compare-and-accept semantics."
          (AdminAnchorAccept
            <$> namedText "expected-anchored" "Currently stored trust ID (use 'none' when absent)."
            <*> namedText "reason" "Audit reason for accepting the new trust head.")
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

tagFilter :: Opts IO TagFilter
tagFilter = TagFilter
  <$> repeatedText "tag" "Require this tag; repeat to require every named tag."
  <*> orNone (option tagExpressionArgument (Just "tags")
        "Boolean tag expression using AND, OR, and parentheses; AND binds more tightly."
        Nothing [] (Just "expression") Normal Nothing)

tagExpressionArgument :: Argument IO TagExpression
tagExpressionArgument = validatedArgument "tag expression" $ \input -> pure $
  case parseTagExpression input of
    Right expression -> valid expression
    Left detail -> invalid (ValidationFailed ("Invalid tag expression: " <> renderTagParseError detail) :| [])

namedPath :: Text -> Text -> Opts IO FilePath
namedPath name description = option pathArgument (Just name) description Nothing [] Nothing Normal Nothing

optionalPath :: Text -> Text -> Opts IO (Maybe FilePath)
optionalPath name = orNone . namedPath name

defaultInt :: Text -> Text -> Int -> Opts IO Int
defaultInt name description fallback = withDefault
  (option intArgument (Just name) description Nothing [] Nothing Normal Nothing) fallback

positiveInt :: Text -> Text -> Int -> Opts IO Int
positiveInt name description fallback = validate "Expected a positive integer." (> 0)
  (defaultInt name description fallback)

optionalPositiveInt :: Text -> Text -> Opts IO (Maybe Int)
optionalPositiveInt name description = orNone $ validate "Expected a positive integer." (> 0)
  (option intArgument (Just name) description Nothing [] Nothing Normal Nothing)

nonNegativeInt :: Text -> Text -> Int -> Opts IO Int
nonNegativeInt name description fallback = validate "Expected a non-negative integer." (>= 0)
  (defaultInt name description fallback)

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

optionalEnvironmentText :: Text -> Text -> Text -> Opts IO (Maybe Text)
optionalEnvironmentText name description metavar = orNone
  (validate "Environment value must not be empty." (not . Text.null) (env name description metavar))

optionalEnvironmentPath :: Text -> Text -> Text -> Opts IO (Maybe FilePath)
optionalEnvironmentPath name description metavar = fmap Text.unpack <$>
  optionalEnvironmentText name description metavar

globalDefaultInt :: Text -> Text -> Int -> Opts IO Int
globalDefaultInt name description fallback = withDefault (globalOption intArgument
  (Just name) description Nothing [] Nothing Normal Nothing) fallback

messageFormat :: Opts IO (Maybe MessageFormat)
messageFormat = global $ atMostOneOf
  [ orNone (option (choiceArgument "message-format"
      [("human", Human), ("short", Short), ("json", Json), ("json-lines", JsonLines)])
      (Just "message-format") "Diagnostic and result format." Nothing [] Nothing Normal Nothing)
  , orNone (Json <$ flag (Just "json") "Emit JSON results and diagnostics."
      Nothing [] Normal Nothing)
  ]

-- Semantic guidance supplements the CLI library's spelling suggestions.
gremlinUsageHints :: [Text] -> [ParseIssue] -> [Text]
gremlinUsageHints args issues = concatMap hint issues
 where
  path = commandPathForArgs gremlinCommand args
  hint (UnknownOption "--format" _) =
    ["Use --json or --message-format json for JSON results; export --format selects the exported document format."]
  hint (UnknownSubcommand (Just "claim") _ _ []) =
    ["Use gremlin issue claim ISSUE to claim or renew work, gremlin issue release ISSUE to release it, and gremlin status to list active claims."]
  hint (UnknownOption "--include-comments" _) | path == ["issue", "show"] =
    ["gremlin issue show ISSUE already includes comments."]
  hint (UnknownOption "--resolution" _) | path == ["issue", "resolve"] =
    ["Use gremlin issue comment ISSUE --message TEXT for the completion summary, then gremlin issue resolve ISSUE --reason TEXT."]
  hint (UnexpectedArgument _) | path == ["issue", "lint"] =
    ["Run gremlin issue lint ISSUE once for each issue."]
  hint (UnexpectedArgument _) | path == ["issue", "add"], "--tag" `elem` args =
    ["Repeat --tag for each label: --tag atlas --tag schema --tag ingestion."]
  hint (MutuallyExclusiveInputs inputs) | path == ["issue", "add"], any (Text.isPrefixOf "--title") inputs =
    ["Supply either --title TEXT or one positional title, not both. Repeat --tag for each label."]
  hint _ = []
