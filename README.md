<p align="center">
  <img src="assets/gremlin-icon.png" alt="Gremlin logo" width="128" />
</p>

<h1 align="center">Gremlin</h1>

<p align="center">
  <strong>An encrypted, repository-local issue tracker and working-memory system for people and coding agents.</strong>
</p>

<p align="center">
  <a href="#comparison">Comparison</a> ·
  <a href="#quick-start">Quick Start</a> ·
  <a href="#installation">Installation</a> ·
  <a href="#interfaces">TUI &amp; Web UI</a> ·
  <a href="#architecture--storage">Architecture</a> ·
  <a href="DESIGN.md">Design Spec</a>
</p>

<p align="center">
  <img src="https://img.shields.io/badge/language-Haskell-5e5086" alt="Language: Haskell" />
  <img src="https://img.shields.io/badge/storage-Git%20Refs%20%2B%20SQLCipher-1f6f78" alt="Storage: Git Refs + SQLCipher" />
  <img src="https://img.shields.io/badge/license-AGPL--3.0--or--later-blue" alt="License: AGPL-3.0-or-later" />
</p>

---

Gremlin stores signed, encrypted issues, Markdown working-memory documents, secrets, and agent work leases directly alongside your Git repository in dedicated Git refs (`refs/gremlin/*`), paired with an untracked, disposable SQLCipher query cache (`.gremlin/db.sqlite3`).

It is built in Haskell with `wabbit-cli` for fast local workflows, multi-agent coordination, and explicit, verifiable Git synchronization—with zero external SaaS dependencies. See [DESIGN.md](DESIGN.md) for the complete storage, trust, concurrency, and command contracts.

## Highlights

- **Git-native & encrypted by default:** Canonical signed events live in `refs/gremlin/*` (encrypted with XChaCha20-Poly1305 in private repos); the local SQLCipher index is completely disposable and rebuildable.
- **Built for humans and coding agents:** Structured `--json` and `--message-format json-lines` output, machine-readable `gremlin schema`, atomic work claims/leases, and a bundled agent skill ([skills/gremlin/SKILL.md](skills/gremlin/SKILL.md)).
- **Rich interactive views:** Read-only ncurses-style terminal browser (`gremlin tui`) and a live-updating, multi-repository loopback web UI (`gremlin serve`) with triage, Decisions inbox, Dependency Health, Repo & Trust inspector, `⌘P`/`⌘K` quick jump, and cross-artifact backlinks.
- **File & AI conversation indexing:** Automatic `Mentioned in` backlinks across issues, docs, Git commits, tiered repository files, and local coding-agent transcripts (Codex, Claude Code, Antigravity, and T3 Code) with subagent lineage folding, O(1) peek, and native deep-links.
- **Working memory & secrets:** Track actionable issues alongside virtual or repository-linked Markdown documents (`gremlin doc`) and encrypted secret values (`gremlin secret`).
- **Explicit sync & trust governance:** Ordinary commands never touch remotes. `gremlin sync` validates remote history in isolation before updating canonical refs, backed by Ed25519 trust roots, key rotation, and rollback anchors.

## Table of Contents

- [Comparison](#comparison)
- [Quick Start](#quick-start)
- [Installation](#installation)
- [Core Workflows](#core-workflows)
  - [Issues, Dependencies & Batch Graphs](#issues-dependencies--batch-graphs)
  - [Search & Tag Management](#search--tag-management)
  - [Documents & Secrets](#documents--secrets)
  - [Multi-Agent Coordination & Scripting](#multi-agent-coordination--scripting)
- [Interfaces](#interfaces)
  - [Terminal UI (`gremlin tui`)](#terminal-ui-gremlin-tui)
  - [Web UI (`gremlin serve`)](#web-ui-gremlin-serve)
- [Sync, Governance & Lifecycle](#sync-governance--lifecycle)
- [Architecture & Storage](#architecture--storage)
- [Agent Integration](#agent-integration)
- [Development & Testing](#development--testing)
- [License](#license)

## Comparison

How Gremlin compares with similar local-first, Git-native issue trackers and agent-coordination tools (see [DESIGN.md](DESIGN.md) for the prior-art decision record):

![Git-Native & Agent-First Issue Trackers comparison matrix](assets/comparison-matrix.png)

<details>
<summary>View accessible text comparison table</summary>

| Capability | **Gremlin** | **Beads (`bd`)** | **Grite** | **clu** | **git-bug** | **Radicle** | **Fossil** |
| --- | --- | --- | --- | --- | --- | --- | --- |
| **Canonical storage** | Git refs (`refs/gremlin/*`) | Dolt SQL DB (`refs/dolt/*`) | Git refs (event log) | Local SQLite (`.clu/`) | Git refs (immutable DAG) | Git refs (`refs/cobs`) | Single SQLite repo DB |
| **Keeps Git worktree clean** | Yes (`.git/info/exclude`) | Yes (ignored `.beads/` + `refs/dolt/*`) | Yes (refs + local cache) | Partial (local-only `.clu/`) | Yes | Yes | N/A (replaces Git) |
| **Local query index** | SQLCipher (rebuildable FTS5) | Dolt (embedded / server) | Disposable projection | SQLite | Bleve / local cache | Local COB cache | SQLite |
| **Payload encryption (at rest & remote)** | **Yes** (XChaCha20-Poly1305 + key envelopes) | No (repo/FS ACLs) | No (plaintext refs) | No (local only) | No (needs `git-remote-gcrypt`) | Public default; private add-ons | No (repo ACLs) |
| **Signing, trust & key rotation** | **Yes** (mandatory Ed25519, rotation, anchors) | No | Actor attribution | No | Optional GPG/SSH | **Yes** (Ed25519 DIDs & delegates) | Optional PGP |
| **Dependency graph & ready queue** | **Yes** (`ready`, impact sort, `health` / `why`) | **Yes** (`bd ready`, rich link types) | **Yes** | **Yes** (`clu ready`, auto-unblock) | No (labels only) | No (labels only) | No (custom fields) |
| **Agent claims / leases** | **Yes** (signed TTL leases + contest resolution) | **Yes** (`bd update --claim`) | **Yes** (advisory TTL leases) | **Yes** (atomic local SQLite claims) | No | No | No |
| **Source-anchor resolution lint** | **Yes** (blocks `resolve` on stale passages) | No | No | No | No | No | No |
| **Durable Markdown docs / memory** | **Yes** (virtual `doc` tree + repo MD) | Partial (`bd remember` notes) | No | Partial (claim context & audit logs) | No | No | **Yes** (built-in wiki & technotes) |
| **Backlinks & repo file index** | **Yes** (issues, docs, commits & tiered repo files + autolinks) | No (issue links only) | No | No | No | Partial (patch & commit refs) | Partial (wiki & commit links) |
| **AI conversation indexing** | **Yes** (Codex, Claude Code, Antigravity & T3 Code: lineage, peek, deep-links) | No | No | No | No | No | No |
| **Encrypted secrets store** | **Yes** (`gremlin secret`, never in UI/export) | No | No | No | No | No | No |
| **Agent-friendly CLI & schema** | `--json`, `json-lines`, `schema` | `--json` + harness setup | `--json` | `--json` | `--format json` | CLI + JSON | CLI / SQL / HTTP |
| **Terminal UI (TUI)** | Read-only Brick TUI (`gremlin tui`) | Community / external | No | No | **Interactive** view + edit | Community TUI | No |
| **Web UI** | **Yes** (live multi-repo UI: triage, Decisions, Health, `⌘P`/`⌘K`) | External / optional | No | No | **Full** GraphQL UI + code | **Full** Explorer / Garden | **Full** built-in web UI |
| **Sync & external bridges** | Explicit `gremlin sync` via Git remotes | **Dolt 3-way SQL** sync (`refs/dolt/*`) | Git refs sync | Local-only (no sync) | Git refs + **GH / GL / Jira bridges** | **P2P gossip** node (`rad sync`) | `fossil sync` (HTTP/SSH) |
| **Language & license** | Haskell · AGPL-3.0 | Go · MIT | Rust · MIT/Apache | Rust · MIT | Go · GPL-3.0 | Rust · MIT/Apache | C · BSD-2 |

</details>

## Quick Start

Initialize Gremlin inside any Git repository and start tracking work:

```sh
# 1. Initialize encrypted local storage (use --public for unencrypted ordinary records)
gremlin init

# 2. Add, triage, and inspect issues
gremlin issue add --title "Fix parser recovery" --body "One focused problem." --status ready --tag bug
gremlin issue list --status open
gremlin issue health

# 3. Query ready work and claim it as an agent
gremlin --json issue ready --limit 5 --sort impact
gremlin --agent-id codex-1 issue claim

# 4. Search with Boolean tag expressions or across all records
gremlin issue grep parser --tag bug --tag urgent
gremlin issue grep --tags 'bug AND (urgent OR documentation)'
gremlin grep recovery

# 5. Open the terminal browser or live web UI
gremlin tui
gremlin serve
```

## Installation

Prebuilt standalone binaries (with `sqlcipher`, `libsodium`, OpenSSL `libcrypto`, and `libgmp` statically linked) are published on the [GitHub Releases](https://github.com/wabbit-corp/gremlin/releases) page for Linux (`x86_64`), macOS (`arm64`), and Windows (`x86_64`).

### Build from Source

Prerequisites:

- **GHC** 9.14.1+ and **Cabal** 3.16+
- **SQLCipher** 4.5+ (`pkg-config` discoverable)
- **libsodium** 1.0.18+ (`pkg-config` discoverable)
- **OpenSSH** (`ssh-keygen`)

On macOS with Homebrew:

```sh
brew install sqlcipher libsodium
```

On Debian/Ubuntu:

```sh
sudo apt-get install -y libsqlcipher-dev libsodium-dev libssl-dev libgmp-dev pkg-config openssh-client
```

On Windows with MSYS2 (UCRT64):

```sh
pacman -S mingw-w64-ucrt-x86_64-sqlcipher mingw-w64-ucrt-x86_64-libsodium mingw-w64-ucrt-x86_64-openssl mingw-w64-ucrt-x86_64-gmp mingw-w64-ucrt-x86_64-zlib mingw-w64-ucrt-x86_64-pkgconf
```

Build and install into `$HOME/.local/bin`:

```sh
cabal build all
cabal install exe:gremlin --installdir "$HOME/.local/bin" --overwrite-policy=always
```

To produce a standalone binary with static C dependencies locally, run `./scripts/build-static.sh [OUTPUT_PATH]`. Ensure `$HOME/.local/bin` is on your `PATH`.

### Shell Completions

Generate completion scripts for `bash`, `fish`, or `zsh` and place or source them using your shell's standard completion setup:

```sh
gremlin completions bash
gremlin completions fish
gremlin completions zsh
```

## Core Workflows

### Issues, Dependencies & Batch Graphs

- **Workflow states:** `backlog`, `ready`, `in_progress`, `blocked`, `done`, and `cancelled`. On `issue list` and `issue grep`, `--status open` is a convenience filter matching every nonterminal workflow state (it is not a stored state).
- **Aliases:** `issue create`, `get`/`view`, and `update` are aliases for `add`, `show`, and `edit`. Comments accept `--body` as well as `--message`; claims accept `--ttl` as well as `--for`.
- **Comments & provenance:** Add discussion with `gremlin issue comment ISSUE --message TEXT` (or `--file PATH`). Issue creation automatically records the current Git branch, exact `HEAD` commit, and worktree dirty state.
- **Dependencies & relations:** Link issues with `gremlin issue link ISSUE blocked-by TARGET` or `depends-on` (plus underscore variants and configured aliases; all store the same dependency relation), `blocks`, `duplicate-of`, `related-to`, or `references`. A prerequisite satisfies `issue ready` only when it is `done` (and not removed); `issue unlink` also allows removing links whose target is a removed tombstone.
- **Dependency health & diagnostics:** Run `gremlin issue health` (or `--check` in CI/scripts, exiting `1` on findings at or above `--severity`, default `error`) to detect unclaimed `backlog` dead ends, `cancelled` or removed prerequisites, misfiled decisions, status/claim mismatches, and waiting-on-user impact. Run `gremlin issue why ISSUE` to see why an issue is or is not eligible for `issue ready`. Mutations automatically check for newly introduced health findings (warnings on stderr in human mode, `"warnings"` in JSON mode, or refused without `--force` when `health.on_mutation=refuse`).
- **Impact sorting & bulk JSON:** `issue list` and `issue ready` accept `--sort updated|impact` to order by transitive active dependents (`unblocks_count`). Their `--json` output (and `export --format json`) includes `tags`, `relations`, `claims`, and `unblocks_count` in one call.
- **Repository configuration (`gremlin config`):** Store signed, versioned repository settings with `gremlin config list|get|set|unset` (`output.message_format`, `health.decision_tag`—default `decision`, opt out with `none`, `health.user_wait_status`, `health.on_mutation`, `health.lease_ref_warning_threshold`, and `relations.*_aliases`).
- **Source anchors & lint:** Reference repository-relative paths and obsolete passages in an issue body; `gremlin issue lint ISSUE` previews anchor checks before `gremlin issue resolve ISSUE`.

**Deliberate bulk creation (`issue batch`):** `issue add` always creates one focused issue. To create an explicit issue graph in a single signed, encrypted event, pass a versioned JSON file to `gremlin issue batch issues.json`:

```json
{
  "version": 1,
  "issues": [
    {"name": "parser", "title": "Fix parser", "body": "...", "tags": ["bug"]},
    {"name": "tests", "title": "Add coverage", "body": "..."}
  ],
  "relations": [
    {"source": "tests", "kind": "depends-on", "target": "parser"}
  ]
}
```

**Archiving & logical removal:**

- **Archive** is a reversible visibility layer over terminal states (`done` / `cancelled`). Normal views omit archived issues unless `--include-archived`, `--archived-only`, or the web Archive view is selected:
  ```sh
  gremlin issue archive ISSUE...
  gremlin issue archive --status done --before 90d --dry-run
  gremlin issue archive --status done --before 90d
  gremlin issue unarchive ISSUE...
  ```
- **Logical tombstone:** `gremlin issue remove ISSUE --reason TEXT` replaces a done or cancelled, unclaimed issue with a signed tombstone. Direct lookup still reports its ID, provenance, and reason while normal views and search omit it. The historical event remains in canonical Git refs; removal is not secure erasure.

### Search & Tag Management

- `gremlin issue grep [QUERY...]` searches issues; `gremlin grep [QUERY...]` searches issues, documents, secret metadata, and references.
- Repeat `--tag TAG` to require every named tag, or pass `--tags` for Boolean expressions with case-insensitive `AND`, `OR`, parentheses, and quoted tag names (`AND` binds more tightly). Text queries are optional when filters alone identify the records.
- `issue list`, `issue ready`, and `doc list` accept the same tag filters and an optional `--limit` (ready-work limits apply after excluding active claims and blockers).
- Inspect and consolidate tags across current issues and documents in one signed operation (archived issues are excluded unless `--include-archived` is passed):
  ```sh
  gremlin tag list
  gremlin tag rename OLD NEW
  gremlin tag remove TAG
  ```

### Documents & Secrets

- **Working memory (`gremlin doc`):** Store durable Markdown notes, plans, or decisions in a virtual tree (`gremlin:/plans/queue.md`) or index repository-relative Markdown files. Lookups accept `/plans/queue.md` as shorthand for `gremlin:/plans/queue.md`; `--file` operands always use filesystem paths.
- **Encrypted secrets (`gremlin secret`):** Store secret values via stdin or `--file` (`secret set`), list metadata only (`secret list`), or stream a single value directly to stdout (`secret get NAME`). Plaintext `--value` requires explicit `--allow-insecure-value`, and neither exports nor UIs ever expose secret values.

### Multi-Agent Coordination & Scripting

- **Structured output:** Pass global `--json` (or `--message-format json`) for structured results and diagnostics, or `--message-format json-lines` for streaming rows. Inspect command contracts programmatically with `gremlin schema [COMMAND...]`.
- **Run from anywhere:** Target any repository with `--repo PATH` or `GREMLIN_REPO`. Missing repositories return the stable `not_repository` diagnostic instead of prompting initialization.
- **Advisory work claims:** Pass `--agent-id ID` (or `GREMLIN_AGENT_ID`) when claiming and updating issues. `gremlin issue claim` with no issue ID atomically selects ready work; subsequent mutations by the same agent renew its lease. Concurrent offline claims remain visible after sync, with a deterministic `contested-winner` and `contested-loser`.

## Interfaces

### Terminal UI (`gremlin tui`)

`gremlin tui` opens a read-only, ncurses-style issue browser styled in charcoal, gold, and teal, combining a live-searchable list with a rendered Markdown reader (headings, emphasis, code blocks, lists, task checkboxes, links, tables, and comments).

Start directly with a query or filter—for example `gremlin tui parser --tag bug` or `gremlin tui --status backlog` (the default Open scope includes backlog).

| Key | Action |
| --- | --- |
| `/` | Live search as you type |
| `t` | Boolean tag filter |
| `s` | Cycle workflow status filter |
| `a` | Include or isolate archived work |
| `↑`/`↓` or `j`/`k` | Navigate issues |
| `Tab` | Switch focus between list and reader |
| `Enter` | Full-width reading view |
| `PgUp` / `PgDn` / `Home` / `End` | Scroll reader |
| `?` / `q` | Show help / quit |

Narrow terminals automatically show one pane at a time. Search runs off the UI thread and displays up to 500 matches with the total count. Local repository changes refresh the view in place while preserving selection and reader scroll. The TUI requires a real TTY and never loads secrets, mutates records, starts a web daemon, or contacts Git remotes.

### Web UI (`gremlin serve`)

`gremlin serve` registers the current repository with a single background, per-user loopback daemon and opens the browser UI. Running `gremlin serve` in additional repositories adds them to the same UI, with a top bar to switch between watched repositories (selection is pinned per tab).

- **Live in-place updates:** Filesystem notifications (coalesced ~1/s, with a 30s reconciliation scan and polling fallback) stream over an authenticated, same-origin event stream and patch the page in place—preserving scroll position, sidebar state, filters, theme, focus, and in-progress drafts.
- **Views & navigation:** Browse Open work (with `Updated`/`Impact` sort, Boolean `tags:(...)` filters, and quick-filter chips), **Decisions** waiting on human input, **Dependency Health**, Backlog, All, Archive, **Documents** (project memory + repo Markdown with TOC), **Repo & Trust**, and **Commits**. Press `⌘P` / `⌘K` (or `/` and `?`) for instant quick jump and keyboard navigation.
- **Backlinks, file index & AI conversations:** Every issue, document, and commit surfaces `Mentioned in` backlinks across other issues/docs, Git commits, tiered repository files (docs + source code), and local coding-agent conversations (Codex, Claude Code, Antigravity, and T3 Code) with folded subagent lineage, fast byte-offset peek, native app deep-links, and per-source/per-repo indexing controls under `/repo`.
- **User actions:** Humans can create, edit, re-tag, link/unlink, transition status, answer & unblock decisions, resolve (with live source-anchor checks), reopen, archive/unarchive, comment, and reject issues directly from the browser. Browser actions emit signed events with explicit `user` provenance and never renew an agent claim; closed or archived issues keep obsolete drafts visible with submission disabled.
- **Daemon lifecycle:** The CLI verifies a daemon challenge before sending its control credential. Use `gremlin serve --no-open` to print the URL without opening a browser, `gremlin serve --remove` to unregister the current repository, and `gremlin serve --stop` to shut down the daemon. With no attached browser tabs, the daemon exits automatically after 15 minutes.

## Sync, Governance & Lifecycle

- **Explicit synchronization:** Run `gremlin sync pull`, `gremlin sync push`, or `gremlin sync`. Pulls validate the proposed remote state in isolation before performing an atomic canonical-ref update. Ordinary commands never contact a remote.
- **Trust & rollback protection:** Manage trusted Ed25519 keys, optional member/admin roles, and encryption-epoch rotation with `gremlin admin`. Rollback anchors are clone-local, while a per-user governance checkpoint serializes trust changes across multiple local clones: data work proceeds independently while clones share a trust head, and after a local trust change stale clones must synchronize before writing.
- **Backups & exports:** Create and verify portable encrypted bundles with `gremlin backup create|verify|restore`, or emit non-secret Markdown/JSON snapshots with `gremlin export`.
- **Health & repair:** Run `gremlin doctor` (or `gremlin doctor --pre-commit` in a Git hook) to validate refs, trust, crypto, and cache state. Use `gremlin doctor --repair` after an interrupted operation or malformed local state to revalidate canonical refs, rebuild the disposable cache, repair local replica state, and clean staging debris (it never fabricates missing events or merges trust forks).
- **Complete local removal (`admin deinit`):** Preview the exact scope and confirm with the repository ID:
  ```sh
  gremlin admin deinit --dry-run
  gremlin admin deinit --confirm <repository-id>
  ```
  Deinitialization unregisters the repo from the browser daemon, deletes local Gremlin refs and checkpoints, removes `.gremlin/` caches across attached worktrees, and removes Gremlin's exact `.git/info/exclude` entry. It preserves `~/.gremlin/keys/`, never contacts remotes, independent clones, or backups, and leaves unreachable objects for normal Git garbage collection. Removing this machine's shared rollback checkpoint for the repository ID causes any other local clone to establish a fresh checkpoint on next access. An interrupted deinitialization is safe to rerun with the same confirmation.

## Architecture & Storage

| Component | Location | Role |
| --- | --- | --- |
| Identity key | `~/.gremlin/keys/id_default` | Auto-created OpenSSH Ed25519 key; seed deterministically converts to X25519 for key-envelope decryption. |
| Canonical history | `refs/gremlin/data/<replica>`<br>`refs/gremlin/trust/<replica>` | Signed canonical event chains. Private repos encrypt ordinary event payloads with XChaCha20-Poly1305. |
| Work claims | `refs/gremlin/leases/...` | Signed, replaceable advisory issue leases. |
| Query cache | `<repo>/.gremlin/db.sqlite3` | Rebuildable SQLCipher projection. Added to `.git/info/exclude` (never edits `.gitignore`). |

Canonical records carry a small signed compatibility contract and exact operation schema numbers. Unsupported readers and writers fail closed, while changes to the disposable cache schema simply rebuild the database—Gremlin does not expose a general migration framework.

Gremlin relies on Git and SQLite's normal durability settings rather than enforcing a custom `fsync` policy. If a process stops mid-operation, rerun the interrupted `init`, `sync pull`, or `backup restore`, or run `gremlin doctor --repair`.

## Agent Integration

This repository ships a ready-to-use agent skill at [skills/gremlin/SKILL.md](skills/gremlin/SKILL.md) covering safe repository discovery, agent claim lifecycles, user-decision inbox workflow, dependency health, source-anchor linting, secret handling, and governance guardrails. Install it for Codex, Claude Code, and Antigravity with:

```sh
./scripts/install-skills.sh --all
```

Use `--codex`, `--claude`, or `--antigravity` to target individual runtimes, `--dry-run` to preview diffs, and `--check` to detect drift.

## Development & Testing

Build and run the Haskell test suite:

```sh
cabal build all
cabal test all
```

### Optional UI & TUI Regression Suites

Build the `gremlin` executable first (or set `GREMLIN_BINARY` to select a prebuilt binary):

- **Real-browser live updates** (requires Node.js, Playwright, and Google Chrome):
  ```sh
  node --test test/live-ui.test.cjs
  ```
- **Large-queue backlog visibility & pagination**:
  ```sh
  node --test test/backlog-ui.test.cjs
  ```
- **POSIX TUI integration tests** (requires Python 3 and [`pyte`](https://github.com/selectel/pyte)):
  ```sh
  python3 test/tui.test.py
  ```

### Current Scope & Future Work

Signed trust-fork merges and signed snapshot compaction remain future work; the CLI does not expose placeholder commands for them.

## License

Licensed under **AGPL-3.0-or-later** — see [LICENSE](LICENSE). The vendored `wabbit-cli` package in [vendor/wabbit-cli](vendor/wabbit-cli) is licensed under MIT ([vendor/wabbit-cli/LICENSE](vendor/wabbit-cli/LICENSE)).  
Copyright © Wabbit Consulting Corporation.
