---
name: gremlin
description: Operate the Gremlin repository-local issue tracker and working-memory CLI. Use when asked to use Gremlin, triage or claim repository work, record issues or Markdown documents, search project memory, handle Gremlin secrets, coordinate agents through claims, inspect Gremlin health, or administer Gremlin trust and synchronization.
---

# Gremlin workflow

Treat Gremlin's signed Git refs as canonical and its SQLCipher database as a
disposable query cache. Use the `gremlin` CLI only—never edit `.gremlin/`,
`refs/gremlin/*`, or the database directly.

## Establish context

1. Run `gremlin --message-format json status` from the repository or pass the
   global `--repo PATH` option.
2. If Gremlin is uninitialized, run `gremlin init` only when initialization is
   part of the user's request or established repository workflow. Do not create
   a new trust root merely to inspect a repository. Use `--public` only when the
   user explicitly wants public records.
3. Run `gremlin doctor` when status reports trouble, state looks stale, or a
   command fails for storage, trust, cryptographic, or projection reasons. Use
   `gremlin cache rebuild` only for a disposable-cache problem.
4. Prefer `--message-format json` or `json-lines` when consuming output in an
   agent or script. Use `gremlin help COMMAND...` or `gremlin schema COMMAND...`
   instead of guessing syntax.

Ordinary commands do not contact a remote. Do not treat skill invocation alone
as permission to synchronize. When remote collaboration is requested or is an
established repository workflow, run `gremlin sync pull` before selecting work
and `gremlin sync push` after mutations. Never substitute ordinary Git ref
commands for `gremlin sync`.

## Identify and claim agent work

Choose one stable, non-secret agent ID for the current agent/task. Pass it with
the global `--agent-id ID` option on claim-related commands and later issue
mutations. `GREMLIN_AGENT_ID` is acceptable only when the execution environment
is known to preserve it; do not assume shell exports survive between agent tool
calls or conversation turns.

Use this sequence for coordinated work:

1. Search first with `gremlin issue grep QUERY...`, inspect an issue with
   `gremlin issue show ISSUE`, or select from `gremlin issue ready`.
2. Claim the chosen issue using `gremlin --agent-id ID issue claim ISSUE`. Omit
   `ISSUE` to atomically choose ready work. Claims default to two hours; use
   `--for SECONDS` when another duration is justified.
3. Set `in_progress` explicitly when work begins if the repository uses workflow
   states: `gremlin --agent-id ID issue edit ISSUE --status in_progress`.
4. Record useful progress with comments or edits. Mutations made with the same
   agent ID renew that agent's existing claim.
5. For an issue with source anchors, preview resolution checks with
   `gremlin issue lint ISSUE`.
6. Resolve with `gremlin --agent-id ID issue resolve ISSUE`; successful
   resolution releases the matching claim. Use `issue release` when abandoning
   work and `issue reopen` if completed work becomes active again.

Claims are advisory coordination, not authorization. Never impersonate another
agent ID or take over an active claim silently. If an apparently stale claim
blocks work, inspect status and coordinate before proceeding.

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
- Express dependencies with `issue link ISSUE blocks|depends-on TARGET`; use
  `duplicate-of`, `related-to`, or `references` when those meanings fit.
- Run `gremlin issue lint ISSUE` after materially restructuring an issue body or
  before resolving an issue with source anchors.

Before adding or editing issue text, scan it for absolute paths. Convert paths
inside the current repository to repository-relative paths. Do not preserve a
path outside the repository as though it were a valid source link; ask for a
portable reference or describe it without a machine-specific link.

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

- Use `gremlin issue grep QUERY...` for issues only.
- Use `gremlin grep QUERY...` for issues, documents, secret metadata, and
  references. Narrow with `--type`, `--tag`, `--status` where supported, and
  `--limit`.
- Store durable Markdown working memory with `gremlin doc`. Documents form a
  virtual tree and may use a virtual path such as `gremlin:/notes/parser.md` or a
  repository-relative path. Notes, decisions, and artifacts are document tags,
  not separate command groups.
- Prefer an issue for actionable work and a document for reusable context,
  rationale, plans, or reference material. Link related records when useful.

Do not put secret values in issues, comments, documents, tags, filenames, search
queries, exports, or agent-visible logs.

## Handle secrets

`gremlin secret list` and unified grep expose metadata only. Retrieve a secret
only when it is necessary for the user's task.

- Prefer stdin or `--file` for `secret set`; avoid a plaintext `--value` in shell
  history or process listings.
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
the local rollback checkpoint.

`gremlin serve` starts a foreground, loopback-only browser and normally opens it.
Use `--no-open` when only the URL is wanted. The current web UI is read-only and
never reveals secret values; do not pass `--write` in this release.

Before backup recovery, run `gremlin backup verify PATH`; restore only the exact
verified bundle the user selected. Prefer `gremlin export` for portable,
non-secret review material. Exports never include decrypted secret values.
