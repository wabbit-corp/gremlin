# Gremlin

Gremlin is an encrypted, repository-local issue tracker and working-memory
system for people and coding agents. Canonical signed events live in dedicated
Git refs; an untracked, disposable SQLCipher database provides indexed queries.

The CLI is implemented in Haskell with `wabbit-cli`. See [DESIGN.md](DESIGN.md)
for the storage, trust, concurrency, and command contracts.

## Storage at a glance

- `~/.gremlin/keys/id_default` is an automatically created OpenSSH Ed25519
  identity. Its seed is deterministically converted to X25519 for key-envelope
  decryption.
- `refs/gremlin/data/<replica>` and `refs/gremlin/trust/<replica>` contain the
  signed canonical history. Private repositories encrypt ordinary event
  payloads with XChaCha20-Poly1305.
- `refs/gremlin/leases/...` contains signed, replaceable issue claims.
- `REPO/.gremlin/db.sqlite3` is a rebuildable SQLCipher projection. Gremlin adds
  `.gremlin/` to `.git/info/exclude`; it does not edit `.gitignore`.

Canonical records carry a small signed compatibility contract and exact
operation schema numbers. Unsupported readers and writers fail closed; changes
to the disposable database schema simply rebuild the cache. Gremlin does not
expose a general migration framework.

Gremlin follows Git and SQLite's normal durability settings; it does not force
an `fsync` policy of its own. If a process or machine stops mid-operation, rerun
the interrupted `init`, `sync pull`, or `backup restore`. Use
`gremlin doctor --repair` when local state is malformed or abandoned: it
revalidates canonical refs, rebuilds the disposable database, repairs local
replica state, and cleans recoverable staging debris. It does not fabricate
missing events or merge trust forks.

## Quick start

```sh
gremlin init
gremlin issue add --title "Fix parser recovery" --body "One focused problem." --tag bug
gremlin issue edit <issue> --status ready
gremlin --json issue ready --limit 5
gremlin issue list --status open
GREMLIN_AGENT_ID=codex-1 gremlin issue claim
gremlin issue grep parser
gremlin issue grep parser --tag bug --tag urgent
gremlin issue grep --tags 'bug AND (urgent OR documentation)'
gremlin grep recovery
gremlin issue archive --status done --before 90d --dry-run
gremlin tag list
gremlin serve
gremlin tui
```

## Terminal browser

`gremlin tui` opens a read-only, ncurses-style issue browser: a searchable list
and a Markdown reader, styled in charcoal, gold and teal. Start with a query or
filters, for example `gremlin tui parser --tag bug` or
`gremlin tui --status backlog`. The default Open scope includes backlog.

Press `/` to search as you type, `t` for a Boolean tag filter, `s` to cycle
workflow states, and `a` to include or isolate archived work. Use arrows or
`j`/`k` to navigate, `Tab` to focus the reader, and `Enter` for a full-width
reading view. `PgUp`/`PgDn`, `Home` and `End` scroll; `?` shows the keys and `q`
quits. Narrow terminals show one pane at a time.

Headings, emphasis, code blocks, lists, task checkboxes, links, tables and
comments are rendered directly in the terminal. Local changes refresh the
results while preserving selection and reader scroll. Search runs off the UI
thread and displays up to 500 matches with the total count; narrow the filters
for larger queues. The TUI neither loads secrets nor mutates canonical records,
starts a web daemon, or synchronizes remotes. It requires a real terminal; use
the JSON CLI commands for scripts.

The web UI also has a direct **Backlog** view. Status summaries filter the
listing instead of jumping to a potentially missing group, and Previous/Next
controls expose queues larger than the 300-issue page size.

Repeated `--tag` options require every named tag. `--tags` accepts Boolean
expressions with case-insensitive `AND` and `OR`, parentheses, and quoted tag
names; `AND` binds more tightly. The text query is optional when filters alone
identify the desired issues. `issue list`, `issue ready`, and `doc list` accept
the same tag filters and an optional `--limit`. Ready-work limits apply after
excluding claims and blockers. `--status open` on issue list/grep means every
nonterminal workflow state; it is a filter, not a stored state.

Use global `--json` for structured results and diagnostics, or
`--message-format json-lines` for streaming rows. `issue create`, `get`/`view`,
and `update` are visible aliases for `add`, `show`, and `edit`. Comments accept
`--body` as well as `--message`; claims accept `--ttl` as well as `--for`.
Document lookups accept `/plans/queue.md` as shorthand for
`gremlin:/plans/queue.md`; file operands still use actual filesystem paths.

Run Gremlin from anywhere with the global `--repo PATH` option, or set
`GREMLIN_REPO` as its fallback. Repository discovery failures use the stable
`not_repository` diagnostic instead of suggesting initialization.

`gremlin serve` registers the current repository with one background, per-user
loopback daemon. Running it in another repository adds that repository to the
same UI, whose top bar switches between watched repositories. The browser
updates automatically when another local Gremlin process commits a change in
the selected repository. Updates patch the existing page in place, preserving
the reading position, sidebar scroll, collapsed folders, filters, theme, focus,
and unfinished comments/rejection explanations. A closed or archived issue
keeps an obsolete response draft visible with submission disabled. Repository
selection is pinned per tab. It uses an authenticated, same-origin event stream;
the CLI verifies a daemon challenge before sending its control credential. It
does not poll or synchronize Git remotes. Use `gremlin serve --remove` to
unregister the current repository and `gremlin serve --stop` to stop the daemon.
A daemon with no attached browser tabs exits after 15 minutes.

The workspace groups issues by status and filters them as you type by title,
body, tag, or ID; the filter, tag, and view are part of the address. Documents
has its own page listing project-memory documents and repository Markdown.
Issue pages show relations by title and status, put the comment form after the
discussion, and keep rejection behind a separate disclosure; a rejected
submission returns to the page with its text intact. On narrow screens the
navigation sits behind a Menu button. Markdown follows CommonMark line breaks:
a single newline continues the paragraph, and a line ending in two spaces or a
backslash is a hard break.

Local updates use filesystem notifications, coalesced into the browser event
stream about once per second. A reconciliation scan every 30 seconds recovers
missed notifications; systems where native watching cannot start fall back to
polling. Validated lease objects and the Markdown directory inventory are cached
in memory, with trust/ref changes, expiry, and file additions/removals handled
without changing any repository or encrypted-cache formats.

`issue add` always creates one issue. For deliberate bulk creation, use a
versioned graph:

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

Pass it to `gremlin issue batch issues.json`. The graph is validated and
committed as one encrypted event. Issue creation records the current Git branch,
exact `HEAD` commit, and whether the worktree has tracked or untracked changes,
providing lightweight source-state provenance.

Add discussion with `gremlin issue comment ISSUE --message TEXT`, or pass a file
with `--file PATH`. Dependencies may be written naturally as `ISSUE blocked-by
TARGET` or as `ISSUE depends-on TARGET`; both store the same dependency
relation. The inverse form is `ISSUE blocks TARGET`.

Archive is a reversible visibility layer over terminal workflow state. Normal
lists, searches, and the web application's Open and All views omit archived
issues; use `--include-archived`, `--archived-only`, or the web Archive view to
inspect them. Archive issues explicitly, or select older terminal work in one
signed batch:

```sh
gremlin issue archive ISSUE...
gremlin issue archive --status done --before 90d --dry-run
gremlin issue archive --status done --before 90d
gremlin issue unarchive ISSUE...
```

`gremlin issue remove ISSUE --reason TEXT` replaces a done or cancelled,
unclaimed issue with a signed logical tombstone. Direct lookup reports its ID,
removal provenance, and reason, while normal views and search omit it. The old
event remains in canonical Git history; removal is not secure erasure.

`gremlin tag list` reports issue and document usage. `gremlin tag rename OLD
NEW` and `gremlin tag remove TAG` update every current matching record in one
signed operation. Archived issues are excluded unless `--include-archived` is
specified.

Synchronization is explicit: `gremlin sync pull`, `gremlin sync push`, or
`gremlin sync`. Pulls validate a proposed remote state in isolation before an
atomic canonical-ref update. Ordinary commands never contact a remote.

To remove Gremlin completely from the current local Git repository, preview the
scope and then confirm the exact repository ID:

```sh
gremlin admin deinit --dry-run
gremlin admin deinit --confirm <repository-id>
```

This unregisters the repository from the browser daemon, deletes local Gremlin
refs and checkpoints, removes every attached worktree's disposable `.gremlin/`
cache, and removes Gremlin's exact `info/exclude` entry. It preserves the shared
identity and never contacts or modifies remotes, independent clones, or backup
bundles. It does remove this machine's shared rollback checkpoint for the
repository ID, so another local clone will establish a fresh checkpoint on its
next access. Unreachable Git objects remain eligible for normal Git garbage
collection; the command does not risk unrelated recovery objects with an
immediate prune. An interrupted deinitialization is safe to rerun with the same
confirmation.

Rollback anchors are clone-local, while a per-user governance checkpoint
serializes trust changes made from multiple local clones. Data work may proceed
independently while clones share a trust head; after a local trust change, a
stale clone must synchronize before it can write. Concurrent offline claims remain visible, with a stable
winner reported as `contested-winner` and other claimants as
`contested-loser`.

## Install

After installing the development requirements below, install the executable in
your user PATH:

```sh
cabal install exe:gremlin --installdir "$HOME/.local/bin" --overwrite-policy=always
```

Ensure `$HOME/.local/bin` is on `PATH`. Generate completion source with one of
`gremlin completions bash`, `gremlin completions fish`, or
`gremlin completions zsh`, then place or source the output using that shell's
normal completion setup.

## Development

Requirements:

- GHC 9.14.1 and Cabal 3.16 or newer;
- SQLCipher 4.5 or newer;
- libsodium 1.0.18 or newer;
- OpenSSH `ssh-keygen`.

On macOS with Homebrew:

```sh
brew install sqlcipher libsodium
cabal build all
cabal test all
```

The optional real-browser regression test needs Node.js, Playwright available
to Node's module resolver, and Google Chrome. Build the executable first, then
run `node --test test/live-ui.test.cjs`. It creates temporary repositories and
an isolated daemon, exercises live updates and reconnection, and removes its
fixtures. `GREMLIN_BINARY` can select another prebuilt executable.

`node --test test/backlog-ui.test.cjs` additionally checks large-queue backlog
visibility and pagination. The optional POSIX TUI integration test uses a real
pseudo-terminal and the Python `pyte` emulator: run `python3 test/tui.test.py`
with `pyte` available. It covers live search, Markdown, comments, filters,
resizing, refresh, read-only refs, and restoration of terminal settings.

The browser can add user comments and reject issues with a required explanation.
Those signed events carry explicit `user` provenance and never renew an agent
claim. General browser editing, signed trust-fork merges, and signed snapshot
compaction remain future work; the CLI does not expose placeholder commands for
them.
