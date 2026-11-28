---
name: gremlin
description: Operate the Gremlin repository-local issue tracker and working-memory CLI. Use when asked to use Gremlin, triage or claim repository work, record issues or Markdown documents, search project memory, handle Gremlin secrets, coordinate agents through claims, inspect Gremlin health, or administer Gremlin trust and synchronization.
---

# Gremlin workflow

Treat Gremlin's signed Git refs as canonical and its SQLCipher database as a
disposable query cache. Use the `gremlin` CLI only—never edit `.gremlin/`,
`refs/gremlin/*`, or the database directly.

Exclude `.gremlin/` from broad filesystem reads, recursive source scans,
linters, and indexes; do not print or inspect its files. For a source inventory,
prefer `rg --files -g '!**/.gremlin/**' -g '!**/.git/**'` rather than an
unfiltered `find .`. Repository-wide Git ref walks such as `git log --all` also
include Gremlin's internal event commits, so use branch-scoped project-history
commands or explicitly exclude `refs/gremlin/*` when source history is the goal.

## Establish context

1. Run `gremlin --message-format json status` from the repository, pass the
   global `--repo PATH` option, or set `GREMLIN_REPO` as a fallback for commands
   launched outside the checkout.
2. If Gremlin is uninitialized, run `gremlin init` only when initialization is
   part of the user's request or established repository workflow. Do not create
   a new trust root merely to inspect a repository. Use `--public` only when the
   user explicitly wants public records.
3. Run `gremlin doctor` when status reports trouble, state looks stale, or a
   command fails for storage, trust, cryptographic, or projection reasons. Use
   `gremlin doctor --pre-commit` in a pre-commit hook to also reject staged
   `.gremlin` runtime files. Use `gremlin doctor --repair` after an interrupted
   operation or when replica, checkpoint, staging-ref, daemon-state, or cache
   files are malformed. It quarantines malformed local checkpoints and rebuilds
   from canonical refs, so review its reported repairs. Use `gremlin cache
   rebuild` only for a disposable-cache problem.
4. Prefer `--json` (equivalent to `--message-format json`) or
   `--message-format json-lines` when consuming output in an
   agent or script. Use `gremlin help COMMAND...` or `gremlin schema COMMAND...`
   instead of guessing syntax.

Ordinary commands do not contact a remote. Do not treat skill invocation alone
as permission to synchronize. When remote collaboration is requested or is an
established repository workflow, run `gremlin sync pull` before selecting work
and `gremlin sync push` after mutations. Never substitute ordinary Git ref
commands for `gremlin sync`.

## Identify and claim agent work

Choose one stable, non-secret agent ID for the current agent/task. Use a logical
identifier such as `codex-ch02-review`, not a slash-prefixed task path such as
`/root/ch02_review`, because issue text treats absolute-looking tokens as paths.
Pass the ID with the global `--agent-id ID` option on claim-related commands and
later issue mutations. `GREMLIN_AGENT_ID` is acceptable only when the execution
environment is known to preserve it; do not assume shell exports survive
between agent tool calls or conversation turns.

Use this sequence for coordinated work:

1. Search first with `gremlin issue grep [QUERY...]`, inspect an issue with
   `gremlin issue show ISSUE`, or select from `gremlin issue ready`.
2. Claim the chosen issue using `gremlin --agent-id ID issue claim ISSUE`. Omit
   `ISSUE` to atomically choose ready work. Claims default to two hours; use
   `--for SECONDS` when another duration is justified.
3. Set `in_progress` explicitly when work begins if the repository uses workflow
   states: `gremlin --agent-id ID issue edit ISSUE --status in_progress`.
4. Record useful progress with comments or edits. Mutations made with the same
   agent ID renew that agent's existing claim. Use `gremlin --agent-id ID issue
   comment ISSUE --message TEXT`, or `--file PATH` for substantial Markdown.
5. For an issue with source anchors, preview resolution checks with
   `gremlin issue lint ISSUE`.
6. Resolve with `gremlin --agent-id ID issue resolve ISSUE`; successful
   resolution releases the matching claim. Use `issue release` when abandoning
   work and `issue reopen` if completed work becomes active again.

Claims are advisory coordination, not authorization. Never impersonate another
agent ID or take over an active claim silently. If an apparently stale claim
blocks work, inspect status and coordinate before proceeding. Synchronized
offline claims can be `contested-winner` or `contested-loser`; a losing claimant
must stop and must not treat its still-visible signed lease as ownership.

## Create and maintain issues

An issue represents one independently actionable concern. Use tags such as
`task`, `bug`, `review`, `documentation`, or `decision` as searchable labels;
they have no hidden semantics. Valid workflow states are `backlog`, `ready`,
`in_progress`, `blocked`, `done`, and `cancelled`.

- Search for duplicates before adding an issue.
- Use `gremlin issue add --title TITLE --body-file PATH --tag TAG` for substantial
  Markdown. It creates exactly one issue.
- Do not feed a file containing multiple issues to `issue add`, and do not invent
  an `issue import` command. Use `gremlin issue batch PATH` only for a deliberate
  versioned JSON issue graph whose issue boundaries and relations are explicit.
- Use `--allow-compound --reason TEXT` only for a genuine single concern that the
  compound analyzer misclassified. Do not use it to bypass issue separation.
- Express dependencies with `issue link ISSUE blocked-by TARGET` (equivalently,
  `depends-on`) or the inverse `issue link ISSUE blocks TARGET`; use
  `duplicate-of`, `related-to`, or `references` when those meanings fit.
- Run `gremlin issue lint ISSUE` after materially restructuring an issue body or
  before resolving an issue with source anchors.
- Archive old terminal work with `issue archive`. For bulk cleanup, preview the
  exact selection first, for example `gremlin issue archive --status done
  --before 90d --dry-run`, then repeat without `--dry-run`. Normal views exclude
  archived issues; use `--include-archived` or `--archived-only` deliberately.
  `issue unarchive ISSUE...` reverses archival, while reopening also unarchives.
- Use `issue remove ISSUE --reason TEXT` only for a done or cancelled,
  unclaimed issue that should become a logical tombstone. Removal does not erase
  the canonical signed event history and must never be represented as secret
  redaction or secure deletion.

Before adding or editing issue text, scan it for absolute paths. Convert paths
inside the current repository to repository-relative paths. Do not preserve a
path outside the repository as though it were a valid source link; ask for a
portable reference or describe it without a machine-specific link.
Numeric count separators and explicit JSON-pointer/coordinate prose are not
filesystem paths; absolute Markdown file links remain invalid.

When resolution should prove that obsolete source text disappeared, put the
exact source substring and its repository-relative Markdown link in the same
paragraph:

```markdown
Undefined error term in the parser documentation.
Passage: “the exact source substring that must disappear”
[Parser.hs](src/Parser.hs:384)
```

`issue resolve` checks such source anchors. Update the source before resolving.
Use `--force --reason TEXT` only when the predicate is genuinely inapplicable,
and state the concrete reason; never use it merely to clear an inconvenient
check.

## Search and documents

For an interactive human terminal, `gremlin tui` browses issues with live
search, Boolean tag/state filters and rendered Markdown/comments. It is
read-only and requires a TTY. Use `/` to search, `?` for keys and `q` to quit.
Keep using JSON CLI queries for agent automation rather than driving the TUI.

- Use `gremlin issue grep [QUERY...]` for issues only. Repeat `--tag TAG` to
  require every supplied tag, or use `--tags 'bug AND (urgent OR review)'` for
  a Boolean expression. `AND` binds more tightly than `OR`; parentheses and
  quoted tag names are supported. A text query is optional with filters.
- Use `gremlin grep [QUERY...]` for issues, documents, secret metadata, and
  references. Narrow with `--type`, `--tag`, `--tags`, `--status` where
  supported, and `--limit`. `issue list`, `issue ready`, and `doc list` accept
  the same tag filters and optional `--limit`. Ready limits exclude claims and
  blockers before counting results. `issue list --status open` and
  `issue grep --status open` select all nonterminal workflow states; `open`
  cannot be assigned as an issue state.
- Use `gremlin tag list` to inspect current issue/document usage, and `tag
  rename OLD NEW` or `tag remove TAG` to consolidate it. These repository-wide
  mutations exclude archived issues unless `--include-archived` is supplied.
- Store durable Markdown working memory with `gremlin doc`. Documents form a
  virtual tree and may use a virtual path such as `gremlin:/notes/parser.md` or a
  repository-relative path. Notes, decisions, and artifacts are document tags,
  not separate command groups. Document-reference operands accept
  `/notes/parser.md` as shorthand for `gremlin:/notes/parser.md`; this does not
  change filesystem `--file` operands or creation paths.
- Prefer an issue for actionable work and a document for reusable context,
  rationale, plans, or reference material. Link related records when useful.

Do not put secret values in issues, comments, documents, tags, filenames, search
queries, exports, or agent-visible logs.

## Handle secrets

`gremlin secret list` and unified grep expose metadata only. Retrieve a secret
only when it is necessary for the user's task.

- Prefer stdin or `--file` for `secret set`. Plaintext `--value` is rejected
  unless the caller also supplies `--allow-insecure-value`, because argv may
  appear in shell history or process listings.
- Never run `gremlin secret get NAME` bare in a captured terminal because it
  writes exactly the value to stdout. Connect it directly to the intended
  consumer without echoing it, and ensure shell tracing is disabled.
- Never quote, summarize, log, index, export, or persist a retrieved value in
  Gremlin records.

## Governance, serving, and recovery

Use `gremlin admin` commands only for requested governance work. Adding trust
grants repository-key access. Revocation rotates the encryption epoch as part of
the same operation; do not rotate again unless separately needed. Diagnose a
rollback warning before using `admin anchor accept`, because acceptance replaces
the local rollback checkpoint. Acceptance is compare-and-accept: pass the exact
stored value from `admin anchor show` as `--expected-anchored` (or `none`) and
record an audit explanation with `--reason`.

`gremlin serve` registers the current repository with a background, loopback-only
daemon and normally opens its browser UI. Running it in another repository adds
that repository to the same UI. Use `--no-open` when only the URL is wanted,
`gremlin serve --remove` to stop watching the current repository, and
`gremlin serve --stop` to terminate the daemon. With no attached browser event
streams, the daemon exits after 15 minutes. The UI never reveals secret values.
Its comment and reject controls are explicitly user-originated signed actions;
they are not agent activity and do not renew claims.

Use `gremlin admin deinit` only when the user explicitly asks to remove Gremlin
from the repository; it is never a cleanup substitute for archiving or
tombstoning records. Run `gremlin admin deinit --dry-run` first and present its
repository ID and scope. Execute `--confirm REPOSITORY-ID` only after the user
has confirmed that destructive scope. Deinitialization removes local canonical
refs, every attached worktree cache, local checkpoints, reflogs, and daemon
registration. It preserves the shared identity and does not touch remotes,
independent clone refs, or backups; removing the shared per-repository
checkpoint resets this machine's rollback memory for other local clones. It
also leaves unreachable objects for normal Git garbage collection. Resume an
interrupted attempt with the same confirmed ID rather than editing refs or
deinitialization markers directly.

Before backup recovery, run `gremlin backup verify PATH`; restore only the exact
verified bundle the user selected. Prefer `gremlin export` for portable,
non-secret review material. Exports never include decrypted secret values.
