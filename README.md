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

## Quick start

```sh
gremlin init
gremlin issue add --title "Fix parser recovery" --body "One focused problem." --tag bug
gremlin issue edit <issue> --status ready
GREMLIN_AGENT_ID=codex-1 gremlin issue claim
gremlin issue grep parser
gremlin grep recovery
gremlin serve
```

The browser updates automatically when another local Gremlin process commits a
change. It uses an authenticated, same-origin event stream and does not poll or
synchronize Git remotes.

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
committed as one encrypted event.

Synchronization is explicit: `gremlin sync pull`, `gremlin sync push`, or
`gremlin sync`. Ordinary commands never contact a remote.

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

The current browser is read-only; `--write`, automatic trust-fork
reconciliation, and signed snapshot compaction are reserved for subsequent
delivery stages described in the design.
