---
name: gremlin
description: >-
  Operate the Gremlin repository-local issue tracker and working-memory CLI
  safely. Use when asked to use Gremlin, triage or claim repository work, record
  issues or Markdown documents, search project memory, audit dependency health,
  handle Gremlin secrets, coordinate agents (including subagents) through
  claims, inspect Gremlin health, or administer Gremlin configuration, trust,
  and synchronization. Also use whenever a repository has a `.gremlin/`
  directory or `refs/gremlin/*` refs and the task touches its issues, docs, or
  source inventory.
---

# Gremlin workflow

Treat Gremlin's signed Git refs as canonical and its SQLCipher database as a
disposable query cache. Use the `gremlin` CLI only—never edit `.gremlin/`,
`refs/gremlin/*`, or the database directly (no Write/Edit on those paths, no
`git update-ref` on Gremlin refs).

Exclude `.gremlin/` from broad filesystem reads, recursive source scans,
linters, and indexes; do not print or inspect its files. For a source inventory,
prefer `rg --files -g '!**/.gremlin/**' -g '!**/.git/**'` rather than an
unfiltered `find .`. With the Grep and Glob tools, scope the search to source
directories or add a `!**/.gremlin/**` glob. When you delegate a broad search or
review to a subagent (Explore, general-purpose, a worktree agent), tell it to
exclude `.gremlin/` too—it does not inherit this skill. Repository-wide Git ref
walks such as `git log --all` also include Gremlin's internal event commits, so
use branch-scoped project-history commands or explicitly exclude
`refs/gremlin/*` when source history is the goal.

## Establish context

1. Run `gremlin --json status` (equivalent to `--message-format json`) from the
   repository, or pass the global `--repo PATH` option. Bash tool calls do not
   keep exported variables between calls, so prefer `--repo` over `GREMLIN_REPO`
   for commands launched outside the checkout (a worktree, a scratch directory).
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
   from canonical refs, so review its reported repairs and relay them to the
   user. Use `gremlin cache rebuild` only for a disposable-cache problem.
4. Prefer `--json` (or `--message-format json-lines`) when consuming output
   yourself, unless the repository already configures `output.message_format` to
   `json` via `gremlin config`. Use `gremlin help COMMAND...` or
   `gremlin schema COMMAND...` instead of guessing syntax.

Ordinary commands do not contact a remote. Do not treat skill invocation alone
as permission to synchronize. When remote collaboration is requested or is an
established repository workflow, run `gremlin sync pull` before selecting work
and `gremlin sync push` after mutations. Never substitute ordinary Git ref
commands (`git push`/`git fetch` of `refs/gremlin/*`) for `gremlin sync`.

## Identify and claim agent work

Choose one stable, non-secret agent ID for the current agent/task. Use a logical
identifier such as `codex-ch02-review`, not a slash-prefixed task path such as
`/root/ch02_review`, because issue text treats absolute-looking tokens as paths.
Pass the ID with the global `--agent-id ID` option on every claim-related
command and later issue mutation. Do not rely on `GREMLIN_AGENT_ID`: Bash tool
calls do not preserve shell exports between calls or across turns.

When you hand Gremlin work to subagents or other sessions, give each one its
own distinct agent ID (for example `codex-ch02-review-parser`) and include the
ID, the issue, and the `--agent-id` rule in its brief. Never let two agents
share an ID, and never reuse a subagent's ID yourself after it finishes.

Use this sequence for coordinated work:

1. Search first with `gremlin issue grep [QUERY...]`, inspect an issue with
   `gremlin issue show ISSUE`, check why an issue is blocked with
   `gremlin issue why ISSUE`, or select from `gremlin issue ready` (use
   `--sort impact` to prioritize work that unblocks the most active issues).
2. Claim the chosen issue using `gremlin --agent-id ID issue claim ISSUE`. Omit
   `ISSUE` to atomically choose ready work. Claims default to two hours; use
   `--for SECONDS` when another duration is justified (a long build or test
   run).
3. Set `in_progress` explicitly when work begins if the repository uses workflow
   states: `gremlin --agent-id ID issue edit ISSUE --status in_progress`.
4. Record useful progress with comments or edits. Mutations made with the same
   agent ID renew that agent's existing claim. Use `gremlin --agent-id ID issue
   comment ISSUE --message TEXT`, or `--file PATH` for substantial Markdown.
5. For an issue with source anchors, preview resolution checks with
   `gremlin issue lint ISSUE`.
6. Resolve with `gremlin --agent-id ID issue resolve ISSUE`; successful
   resolution releases the matching claim. Use `issue release` when abandoning
   work (including when the user redirects you mid-task) and `issue reopen` if
   completed work becomes active again.

Claims are advisory coordination, not authorization. Never impersonate another
agent ID or take over an active claim silently. If an apparently stale claim
blocks work, inspect status and ask the user before proceeding. Synchronized
offline claims can be `contested-winner` or `contested-loser`; a losing claimant
must stop and must not treat its still-visible signed lease as ownership.

## Create and maintain issues

An issue represents one independently actionable concern. Valid workflow states
are `backlog`, `ready`, `in_progress`, `blocked`, `done`, and `cancelled`.
Tags such as `task`, `bug`, `review`, `documentation`, or `decision` are
searchable labels (only the configurable `health.decision_tag`, defaulting to
`decision`, participates in dependency-health waiting-on-user checks).

- Search for duplicates before adding an issue.
- Use `gremlin issue add --title TITLE --body-file PATH --tag TAG [--status STATUS]`
  for substantial Markdown. It creates exactly one issue (defaulting to
  `backlog`; pass `--status ready` or `--status blocked` when appropriate).
  Write the body to a file in the session scratchpad directory (not inside the
  repository, so it never gets staged) and pass that path.
- Do not feed a file containing multiple issues to `issue add`, and do not invent
  an `issue import` command. When review findings or a plan produce several
  concerns, add them one `issue add` at a time, or use `gremlin issue batch
  PATH` only for a deliberate versioned JSON issue graph whose issue boundaries,
  statuses, and relations are explicit.
- Use `--allow-compound --reason TEXT` only for a genuine single concern that the
  compound analyzer misclassified. Do not use it to bypass issue separation.
- Express dependencies with `issue link ISSUE blocked-by TARGET` (equivalently,
  `depends-on`, `depends_on`, or `blocked_by`) or the inverse `issue link ISSUE
  blocks TARGET`; use `duplicate-of`, `related-to`, or `references` when those
  meanings fit. A prerequisite satisfies `issue ready` only when it is `done`
  (and not removed); `cancelled` prerequisites block dependents until unlinked
  or reopened. `issue unlink` also works when the target is a removed tombstone.
- Pay attention to dependency-health warnings emitted by mutations (on stderr in
  human mode, or under `"warnings"` in JSON mode). When a repository configures
  `health.on_mutation = refuse`, mutations that introduce new error-level dead
  ends are rejected; fix the dependency graph rather than reaching for `--force`.
- Run `gremlin issue health` (or `gremlin issue health --check` in scripts) to
  audit dependency dead ends, status inconsistencies, and user-waiting impact,
  and `gremlin issue why ISSUE` to inspect why a specific issue is not ready.
- Run `gremlin issue lint ISSUE` after materially restructuring an issue body or
  before resolving an issue with source anchors.
- Archive old terminal work with `issue archive`. For bulk cleanup, preview the
  exact selection first, for example `gremlin issue archive --status done
  --before 90d --dry-run`, show the user the selection, then repeat without
  `--dry-run`. Normal views exclude archived issues; use `--include-archived` or
  `--archived-only` deliberately. `issue unarchive ISSUE...` reverses archival,
  while reopening also unarchives.
- Use `issue remove ISSUE --reason TEXT` only for a done or cancelled,
  unclaimed issue that should become a logical tombstone. Removal does not erase
  the canonical signed event history and must never be represented as secret
  redaction or secure deletion.

Before adding or editing issue text, scan it for absolute paths. Your file tools
work with absolute paths, so they leak into drafted text easily. Convert paths
inside the current repository to repository-relative paths. Do not preserve a
path outside the repository (including the scratchpad) as though it were a
valid source link; ask for a portable reference or describe it without a
machine-specific link.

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

## Decisions for the user

A question only the user can settle (a design choice, a Spec ruling, scope) is
one issue tagged `decision` with status `blocked` while it waits (configurable
per repository via `health.decision_tag` and `health.user_wait_status`, or
disabled with `gremlin config set health.decision_tag none`), so it stays out of
agents' `issue ready` queue and is recognized by `gremlin issue health` as
waiting on the user rather than a dead end. The open set, sorted by impact, is
the user's inbox:
`gremlin issue list --tags decision --status blocked --sort impact`.

- Before asking the user anything, search it (`gremlin issue grep --tag
  decision QUERY`). Ask in chat as usual, but file the question first if it is
  new (using `gremlin issue add --status blocked --tag decision ...`), and point
  to the existing issue if it is not.
- Body, written for the user in plain language: "In short" (the question in
  one or two sentences), the background explained without jargon (define each
  term, include a small example), each option with its consequences, and a
  recommendation. Link sources with repo-relative paths.
- The user may answer in chat or as a comment in `gremlin serve`; read comments
  with `issue show`. Record a chat answer verbatim as a comment, note where it
  was applied (Spec section, plan, commit), then `issue resolve`.
- Area tags (for example `effects`, `native`, `language`) go on decisions and
  tasks alike; `task` marks ordinary work.

## Search, configuration, and documents

- Use `gremlin issue grep [QUERY...]` for issues only. Repeat `--tag TAG` to
  require every supplied tag, or use `--tags 'bug AND (urgent OR review)'` for
  a Boolean expression. `AND` binds more tightly than `OR`; parentheses and
  quoted tag names are supported. A text query is optional with filters.
- Use `gremlin grep [QUERY...]` for issues, documents, secret metadata, and
  references. Narrow with `--type`, `--tag`, `--tags`, `--status` where
  supported, and `--limit`. `issue list`, `issue ready`, and `doc list` accept
  the same tag filters; the list commands also accept `--limit`. `issue list`
  and `issue ready` also accept `--sort updated|impact`, and their JSON output
  includes `tags`, `relations`, `claims`, and `unblocks_count` in one call.
- Use `gremlin config list`, `config get KEY`, `config set KEY VALUE`, and
  `config unset KEY` to inspect or change signed repository settings (such as
  `output.message_format`, `health.decision_tag`, `health.user_wait_status`,
  `health.on_mutation`, `health.lease_ref_warning_threshold`, and
  `relations.*_aliases`). Do not change repository configuration unless asked.
- Use `gremlin tag list` to inspect current issue/document usage, and `tag
  rename OLD NEW` or `tag remove TAG` to consolidate it. These repository-wide
  mutations exclude archived issues unless `--include-archived` is supplied.
- Store durable Markdown working memory with `gremlin doc`. Documents form a
  virtual tree and may use a virtual path such as `gremlin:/notes/parser.md` or
  a repository-relative path. Lookup operands also accept `/notes/parser.md` as
  shorthand for `gremlin:/notes/parser.md`; `--file` and creation paths still
  use actual paths. Notes, decisions, and artifacts are document tags, not
  separate command groups.
- Prefer an issue for actionable work and a document for reusable context,
  rationale, plans, or reference material. Link related records when useful.
- Gremlin documents are the repository's shared memory; your own auto-memory
  directory is private to you. Put project knowledge other agents and
  collaborators need in Gremlin, and keep only personal working preferences in
  your memory files. Do not mirror one into the other.

Do not put secret values in issues, comments, documents, tags, filenames, search
queries, exports, Bash command descriptions, or agent-visible logs.

## Handle secrets

`gremlin secret list` and unified grep expose metadata only. Retrieve a secret
only when it is necessary for the user's task.

- Prefer stdin or `--file` for `secret set`. Plaintext `--value` is rejected
  unless the caller also supplies `--allow-insecure-value`, because argv may
  appear in shell history or process listings.
- Never run `gremlin secret get NAME` bare: everything a Bash tool call writes
  to stdout or stderr is captured into the conversation transcript, and the
  command writes exactly the value to stdout. Pipe or redirect it directly into
  the intended consumer (for example `gremlin secret get NAME | tool
  --password-stdin`) so nothing reaches your output, and ensure shell tracing
  (`set -x`) is disabled. Do not run it in the background where its output is
  logged.
- Never quote, summarize, log, index, export, or persist a retrieved value in
  Gremlin records, memory files, commit messages, or your replies.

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
that repository to the same UI. From an agent session use `--no-open` and give
the user the URL (or open it in the in-app browser if they ask to see it);
`gremlin serve --remove` stops watching the current repository, and
`gremlin serve --stop` terminates the daemon. With no attached browser event
streams, the daemon exits after 15 minutes. The UI never reveals secret values.
Its comment and reject controls are explicitly user-originated signed actions;
they are not agent activity and do not renew claims. Never click them yourself
through a browser tool to act on the user's behalf.

`gremlin tui` opens an interactive, read-only terminal browser for people; it
requires a real TTY and is not for non-interactive agent runs.

Use `gremlin admin deinit` only when the user explicitly asks to remove Gremlin
from the repository; it is never a cleanup substitute for archiving or
tombstoning records. Run `gremlin admin deinit --dry-run` first and present its
repository ID and scope. Execute `--confirm REPOSITORY-ID` only after the user
has confirmed that destructive scope in chat. Deinitialization removes local
canonical refs, every attached worktree cache, local checkpoints, reflogs, and
daemon registration. It preserves the shared identity and does not touch
remotes, independent clone refs, or backups; removing the shared
per-repository checkpoint resets this machine's rollback memory for other local
clones. It also leaves unreachable objects for normal Git garbage collection.
Resume an interrupted attempt with the same confirmed ID rather than editing
refs or deinitialization markers directly.

Before backup recovery, run `gremlin backup verify PATH`; restore only the exact
verified bundle the user selected. Prefer `gremlin export` for portable,
non-secret review material. Exports never include decrypted secret values.
