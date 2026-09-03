# Gremlin design

Status: proposed design, version 0.2
Date: 2026-09-03

## 1. Summary

Gremlin is a repository-local issue tracker and working-memory system for people
and coding agents. It stores issues, source evidence, documents, and secrets
alongside a Git repository.

Gremlin has two persistent layers:

1. Immutable, signed events stored as Git objects behind dedicated Gremlin refs
   are the canonical source of truth. In a private repository their payloads
   are encrypted. Per-replica append refs avoid one shared mutation target and
   keep Gremlin operations out of the source working tree.
2. A local, untracked SQLite database is a queryable materialized view. Private
   repositories use SQLCipher. The database can always be rebuilt from the
   events and snapshots and is never part of the Git interchange format.

Every writer has an OpenSSH Ed25519 identity. The same key is used for
signatures and is deterministically converted to X25519 when Gremlin needs to
encrypt repository key material for that identity. Trust changes are signed and
stored in the repository. Trust is flat by default: every trusted identity has
the same authority. A repository may explicitly enable member/admin roles.

The initial implementation is a Haskell CLI named `gremlin`. It uses the local
`wabbit-cli` library and targets macOS and Linux first, while keeping the storage
and locking boundaries portable to Windows.

## 2. Goals

- Keep private issue-tracking and agent-working data safe when a repository is
  public or copied by an untrusted party.
- Work without a hosted service or network connection.
- Support several Gremlin processes in one repository, including at least eight
  coding agents operating from the same checkout or independent worktrees.
- Keep ordinary source branches and working trees clean while using Git's
  object storage and transfer protocol for Gremlin state.
- Preserve the author and causal history of every mutation.
- Make database loss, corruption, and staleness recoverable by replay.
- Use ordinary OpenSSH Ed25519 keys as identities.
- Allow an existing trusted identity to add readers/writers, rotate repository
  keys, and revoke identities.
- Keep normal operations non-interactive and agent-friendly.
- Keep source references portable by storing repository-relative paths.
- Leave room for a virtual filesystem view without requiring FUSE in version 1.

## 3. Non-goals

- Gremlin does not protect plaintext while a trusted process is actively using
  an unlocked repository.
- Gremlin does not make a recipient forget keys or data already received.
- Gremlin does not provide a globally witnessed transparency log. A new clone
  cannot independently detect a repository-wide rollback without an external
  anchor.
- Gremlin creates internal Git objects and refs for its own protocol, but does
  not create source-branch commits, automatically contact remotes, or resolve
  source-code conflicts.
- Version 1 does not implement per-secret recipient groups, a FUSE mount, a
  graphical interface, or a hosted synchronization service.
- The local SQLite file is not the authority when it disagrees with valid
  events.

## 4. Terminology

- **Identity**: an OpenSSH Ed25519 public/private key pair.
- **Fingerprint**: the SHA-256 fingerprint of the canonical OpenSSH public key.
- **Agent ID**: a caller-supplied name identifying one agent instance operating
  under a trusted identity. It is provenance and coordination metadata, not a
  cryptographic credential.
- **Replica ID**: a random identifier for one local Gremlin ref writer. It
  prevents independent clones or devices using the same identity from sharing
  an append target. It is neither a person nor an authorization credential.
- **Repository ID**: a random 128-bit identifier created by `gremlin init` and
  stored in the repository. It remains stable when the repository moves or its
  remotes change.
- **Epoch secret**: a random 256-bit secret created at initialization and after
  rotation. It is the root key material for one encryption epoch. User-facing
  text may call this the repository key; it is not a human password.
- **Trust event**: a public, signed change to recipients, roles, or encryption
  epochs. Wrapped secrets inside it remain encrypted.
- **Data event**: an immutable, signed mutation to repository content.
- **Lease**: signed, expiring coordination state stored under a replaceable Git
  ref; unlike a data event, routine renewal is not permanent history.
- **Data frontier**: the set of maximal data-event IDs known at a point in time.
- **Materialized database**: the SQLite/SQLCipher projection built by replaying
  canonical data.
- **Private mode**: issue, document, and secret payloads are encrypted. This is
  the default.
- **Public mode**: non-secret payloads and the database are plaintext. Secret
  values remain encrypted.

## 5. Repository discovery and initialization

### 5.1 Global initialization

At process startup Gremlin ensures the following local layout exists:

```text
~/.gremlin/
  keys/
    id_default
    id_default.pub
  repos/
    <repository-id>/
      anchor.json
```

If `id_default` does not exist, Gremlin creates an Ed25519 key in OpenSSH
private-key format with no passphrase and writes its OpenSSH public key to
`id_default.pub`. On POSIX systems, `~/.gremlin` and `keys` use mode `0700` and
the private key uses `0600`. On Windows, Gremlin applies an ACL limited to the
current user. Creation is serialized by a local identity lock, writes to a
unique temporary path, and atomically renames completed key files into place.
Gremlin refuses to replace an existing file, follow a key-file symlink, or
accept a non-regular key file.

An unencrypted default key is intentional. The primary operating mode is local
automation by coding agents. Passphrase-protected explicitly selected identities
may be supported, but Gremlin must never introduce a prompt into a non-interactive
command unexpectedly.

### 5.2 Identity selection

Gremlin selects the current identity in this order:

1. `--identity PATH`
2. `GREMLIN_IDENTITY`
3. `~/.gremlin/keys/id_default`

Repository-specific identity preferences are a possible later convenience; the
initial implementation does not add an implicit selection layer.

Only Ed25519 identities are accepted in version 1. An identity available only
through `ssh-agent`, including a hardware-backed key whose private seed cannot
be exported, cannot derive the X25519 private key needed to decrypt repository
key material. Such identities are therefore not usable as full Gremlin
identities in version 1.

### 5.3 Repository discovery

Gremlin asks Git for the enclosing worktree root, equivalent to
`git rev-parse --show-toplevel`. It does not independently walk for `.git`
directories because worktrees and submodules may use `.git` files.

- A submodule is an independent repository when Gremlin runs inside it.
- Each worktree has its own `.gremlin/db.sqlite3`, while signed bootstrapping
  state in Gremlin's trust refs gives every worktree the same repository ID.
- Canonical ref mutation uses a repository-wide lock shared by all worktrees
  through the common Git directory. SQLite transactions and a busy timeout
  serialize projection rebuilds in each worktree.
- A directory outside a Git worktree produces a structured error.

Global initialization is automatic. `gremlin init` creates a new Gremlin
repository. `gremlin sync pull` may bootstrap an existing Gremlin repository
from a remote without first creating a competing local trust root. Other
repository commands explain which of those operations is required.

### 5.4 Repository layout

```text
REPO/.gremlin/
  db.sqlite3

COMMON-GIT-DIR/gremlin/
  replica-id
  writer.lock

refs/gremlin/
  data/<replica-id>
  trust/<replica-id>
  leases/<resource-id>/<claimant-id>
  snapshots/<snapshot-id>

refs/gremlin-remotes/<remote>/
  data/...
  trust/...
  leases/...
  snapshots/...
```

The entire worktree `.gremlin/` runtime directory is locally excluded through
the common Git `info/exclude`; Gremlin does not edit `.gitignore`. Nothing under
`REPO/.gremlin` is canonical or transferred. Lock and preference files live
under `~/.gremlin` or the common Git directory and are likewise not committed.

There is deliberately no plaintext password file. The self-signed trust-root
event and later trust events are Git objects reachable from `refs/gremlin/trust`
and together form the versioned password-envelope record. The root event
contains the public bootstrapping information: format and minimum-reader
versions, repository ID, visibility, initial feature flags, and initializing
identity. Security-sensitive configuration changes are later signed trust
events.

## 6. Cryptographic design

### 6.1 Algorithms

The version-1 algorithm suite is explicit and versioned:

- Ed25519 for signatures.
- The standard Ed25519-to-X25519 conversion implemented by libsodium for
  recipient encryption.
- Libsodium sealed boxes for encrypting key bundles to recipients. The signed
  enclosing trust event authenticates the sender and context.
- HKDF-SHA-256 for domain-separated subkeys.
- XChaCha20-Poly1305-IETF with random 192-bit nonces for data payloads,
  snapshots, and secret values.
- SHA-256 for fingerprints, content IDs, and integrity digests.
- RFC 8785 JSON Canonicalization Scheme (JCS) for signed JSON.

Each encrypted object records its suite and format version. Readers reject an
unknown suite rather than guessing.

The requested Ed25519/X25519 key reuse is a deliberate usability tradeoff.
Gremlin never stores the converted private X25519 key. It parses the Ed25519
seed into protected memory, derives X25519 for the operation, and clears the
temporary buffers on a best-effort basis.

### 6.2 Key hierarchy

For epoch `E`, Gremlin generates random `K_epoch` and derives independent keys:

```text
K_database = HKDF(K_epoch, repository-id || E || "gremlin/sqlcipher/v1")
K_events   = HKDF(K_epoch, repository-id || E || "gremlin/events/v1")
K_snapshot = HKDF(K_epoch, repository-id || E || "gremlin/snapshots/v1")
K_secrets  = HKDF(K_epoch, repository-id || E || "gremlin/secrets/default/v1")
```

Repository ID, epoch ID, format version, and purpose are bound into key
derivation. A key used for one purpose is never used directly for another.

The active and retained epoch secrets form a **key bundle**. A trust event
encrypts a key bundle independently to each recipient's derived X25519 public
key. New members receive all retained epochs by default so they can read
history and rebuild the database.

### 6.3 Secret-value encryption

Whole-database encryption does not prevent accidental exposure through a broad
query, search index, debug dump, or export bug. Each version of a secret is
therefore additionally encrypted with XChaCha20-Poly1305 and excluded from all
full-text indexes and ordinary exports.

Version 1 has one secret protection domain shared by every trusted identity.
The schema reserves a `protection_domain_id` so a later version can wrap random
per-secret data-encryption keys to narrower recipient groups. Fine-grained
secret access is not part of the version-1 authorization model.

### 6.4 Signed JSON

All parsers reject duplicate JSON keys, unexpected number representations in
signed headers, invalid UTF-8, oversized fields, and non-canonical encodings.
Binary values use unpadded base64url.

An event file has a top-level `signed` object and a detached `signature`. The
event ID is the lowercase base32 SHA-256 digest of the canonical `signed`
object. The filename must match this digest. The Ed25519 signature covers a
domain-separation prefix followed by the same canonical bytes.

For encrypted data events, the clear header is authenticated as AEAD associated
data. The signature also covers the nonce and ciphertext. Event type, title,
body, timestamps, paths, and entity IDs remain inside the encrypted payload in
private mode. Clear metadata is limited to what validation and decryption need:
format, repository ID, parents, trust basis, actor fingerprint, epoch, cipher
suite, nonce, and ciphertext.

## 7. Trust and authorization

### 7.1 Trust root

`gremlin init` creates:

1. a repository ID;
2. epoch zero and its random epoch secret;
3. a self-signed trust-root event naming the initializing identity;
4. an encrypted key bundle for that identity;
5. the initial empty data frontier;
6. an initial trust commit and per-replica trust ref;
7. the database and schema.

Possession of a repository checkout does not imply trust. Data mutations are
accepted only when signed by an identity authorized by the referenced trust
state and encrypted under an epoch valid for that state.

### 7.2 Flat mode: the default

Flat mode has one role: trusted. Every trusted identity may:

- read and write repository data;
- add another identity;
- rotate the epoch;
- revoke an identity;
- compact or rebuild canonical storage.

No governance transition may leave the repository with zero trusted
identities.

The `admin` word in command names groups governance operations; it does not
imply that an admin role is enabled.

`gremlin admin trust <key>` accepts an OpenSSH Ed25519 public-key file or public
key string. It creates a signed trust event containing the public identity and
an encrypted retained-epoch bundle for the recipient. Trust is transitive:
the newly trusted identity has the same authority as the signer.

### 7.3 Optional role mode

A repository may opt into role mode with `gremlin admin roles enable`. The
enabling operation is a signed trust transition. To avoid silently stripping
authority, every identity trusted at the transition becomes an admin.

Role mode has exactly two roles:

- **member**: read and write data;
- **admin**: member capabilities plus trust, revoke, rotate, role changes, and
  canonical compaction.

Gremlin refuses to demote or revoke the last admin. Database rebuilds and local
rollback-anchor management remain available to every trusted member because
they do not change canonical authorization.

After role mode is enabled, `gremlin admin trust <key>` creates a member unless
`--role admin` is supplied. Roles govern operations, not which ordinary
records a recipient can decrypt. Per-secret access groups remain a separate
future feature.

Version 1 does not disable role mode after it has been enabled. A later design
may add a safe, explicitly signed transition back to flat authority.

### 7.4 Rotation

`gremlin admin rotate`:

1. acquires the exclusive repository mutation lock;
2. reconciles all known canonical events;
3. generates a new epoch secret;
4. emits a signed rotation event with the current data frontier and a new
   encrypted retained-epoch bundle for every active recipient;
5. changes the materialized database key with SQLCipher rekey;
6. verifies SQLCipher and logical database integrity;
7. updates the local rollback anchor.

Trust events are authoritative. If the process fails after the rotation event
is durable but before the database is rekeyed, the next invocation tries the
current and immediately previous database keys, then completes the rekey or
rebuilds the database.

Historic data events stay encrypted under their original epochs. Current
recipients retain those keys until compaction policy permits their removal.

### 7.5 Revocation

`gremlin admin revoke <key>` is semantically one transition: remove the
identity and rotate. It creates a fresh epoch, wraps the retained key bundle to
the remaining identities, records the accepted data frontier, and rekeys the
database.

Revocation protects future state; it does not revoke history. A removed user
may retain:

- plaintext already observed;
- old epoch secrets;
- old SQLCipher database versions;
- old key envelopes and events in Git history.

A decentralized system has a subtler problem: a revoked identity still has its
old signing and encryption keys and could manufacture a new event that claims
to have been written before revocation. Gremlin prevents acceptance of that
event by recording the accepted data frontier in the signed revocation event.
Only old events in the transitive ancestor closure of that frontier count as
pre-revocation events. A newly manufactured descendant or a previously unseen
sibling event from the revoked identity is rejected even if its timestamp says
it is old.

This rule deliberately favors revocation over accepting late offline work. A
still-trusted identity can inspect and explicitly re-emit a legitimate stale
event under the current epoch. Work signed by a revoked identity requires an
explicit trusted import.

### 7.6 Concurrent trust changes

Trust events form their own parent-linked DAG. Local locking prevents concurrent
governance transitions in one shared repository, but independent replicas can
still create siblings. Gremlin does not silently choose between competing trust
heads. With more than one trust head it permits safe inspection but refuses new
mutations until `gremlin admin reconcile` creates a signed join transition.
Reconciliation shows the effective recipients and roles from each head and
normally creates a fresh epoch.

### 7.7 Rollback detection

Signatures prevent an untrusted Git writer from inventing a valid trust
transition, but signatures alone do not prevent replay of an older, valid
repository state. For example:

1. Alice observes trust head `T10`, where Bob has been revoked.
2. An attacker presents an old checkout ending at `T8`, where Bob is trusted.
3. Every signature in the old checkout is genuine, so cryptographic validation
   alone cannot identify it as stale.

After accepting a state, Gremlin stores its trust heads in
`~/.gremlin/repos/<repository-id>/anchor.json`, outside Git. On later access:

- the same trust head is accepted;
- a descendant of every pinned head is forward progress and advances the pin;
- a state that is an ancestor of a pinned head is reported as a rollback;
- an unrelated head is reported as a trust fork.

Gremlin refuses mutation, adoption of the presented trust state, and secret
access in a rollback or forked state. `--historical` permits explicit read-only
inspection without moving the pin; it may use the caller's historic envelope
solely to decrypt that historical view. `gremlin admin anchor accept` replaces
the local anchor after showing the exact old and new heads; it is a recovery
operation, not a normal checkout workflow.

The anchor also stores the latest observed data frontier as an advisory
data-loss check. Signed trust events bind important data frontiers, so removing
events required by a governance transition is always an integrity error.

This mechanism has intentional limits:

- A new machine with no prior anchor cannot tell that a valid old state was
  replayed.
- Deleting or modifying both the checkout and `~/.gremlin` defeats the local
  check.
- Replacing local Gremlin refs with intentionally old refs triggers rollback
  protection; use explicit historical mode.
- A transparency service or a separately synchronized signed anchor would be
  required for stronger cross-machine guarantees.

## 8. Canonical event model

### 8.1 One operation, one Git commit

Every successful durable mutation produces a Git commit whose tree contains a
single canonical event envelope blob. The commit is reachable from the current
replica's `refs/gremlin/data/<replica-id>` or
`refs/gremlin/trust/<replica-id>` append ref. A random encryption nonce makes
otherwise identical operations distinct. The protocol event ID remains the
SHA-256 digest of the signed envelope and is independent of whether the
repository uses SHA-1 or SHA-256 Git object IDs.

The commit parents are the Git commits containing the causal parent events. A
normal event therefore advances its replica ref with a compare-and-swap update
while joining every event head it observed. Concurrent replicas append to
different refs and do not contend on a shared branch. Git author, committer, and
message fields use non-sensitive protocol-neutral values; the signed envelope,
not Git commit metadata, is authoritative for actor and time.

A data event contains:

- global data parents, defining the causal frontier observed by the writer;
- the trust head and epoch under which the actor was authorized;
- the actor fingerprint;
- an encrypted or public payload;
- an Ed25519 signature.

The payload contains the operation type, entity/stream ID, entity parents,
timestamp, schema version, optional agent ID, and operation-specific data.
Durable claim acquisition and release audit events require the agent ID; other
mutations record it whenever the caller provides one. Lease renewal itself is
kept in the separate lease ref plane described below.

### 8.2 Replay and conflicts

Replay validates, then topologically orders events. Independent event IDs are
used only as a deterministic traversal tie-breaker; they do not silently decide
business conflicts.

Additive operations such as comments, tags, references, and audit entries
commute. A state-changing operation names the entity revision on which it was
based. Two sibling state changes create an explicit conflict record. Queries
surface the conflict, and a resolution event names every sibling it resolves.
Gremlin does not use timestamps for last-write-wins behavior.

Every command reconciles unseen events before reading or mutating. Invalid,
unauthorized, undecryptable, or causally incomplete events are quarantined in
the materialized view and reported; they are never silently ignored.

### 8.3 Packs, snapshots, and garbage collection

`gremlin admin gc` initially means compaction, not erasure:

- verify all reachable event objects and the current database;
- write a signed, encrypted snapshot object containing materialized state,
  entity heads, data frontier, and the covered event IDs;
- advance a `refs/gremlin/snapshots/<snapshot-id>` ref only after verification;
- optionally repack Git objects using Git's own packing machinery;
- retain trust events independently.

Snapshots retain covered event IDs and signatures. Git object pruning is never
treated as secure deletion, and Gremlin does not make an event unreachable
until the configured retention policy and every retained snapshot permit it.

Future GC may drop old payloads and epoch secrets only under an explicit
history-retention policy. That is outside version 1.

## 9. Concurrency, locking, and crash recovery

### 9.1 Local writer serialization

Canonical mutations use an OS advisory lock at
`COMMON-GIT-DIR/gremlin/writer.lock`, shared by every worktree attached to the
same common Git directory. POSIX uses `flock`-equivalent semantics; Windows uses
`LockFileEx`-equivalent semantics. The OS releases the lock when a process
exits. Lock acquisition uses bounded retries and a default 30-second deadline.
The deadline is configurable for agent workloads.

The critical section is intentionally short:

1. acquire the lock;
2. rescan Gremlin refs and replay newly visible events;
3. validate the command against current entity and trust heads;
4. construct, encrypt, and sign the event;
5. write the event blob, tree, and commit through Git's object plumbing;
6. advance the local replica ref with compare-and-swap `git update-ref`;
7. apply the event in one database transaction;
8. commit and release the lock.

Canonical ref durability happens before the database transaction. A crash
between steps 6 and 7 leaves a valid unapplied event, which the next invocation
replays. Unreferenced objects left by a crash before step 6 are harmless and may
later be pruned by Git. The reverse inconsistency—a committed database
transaction with no referenced event—cannot occur through Gremlin.

Eight agents may queue briefly on the repository lock, but they neither corrupt
a shared append target nor lose updates. Independent worktrees have separate
database projections while seeing canonical ref updates immediately through
the common Git directory. Independent clones converge only after explicit
synchronization and may expose real semantic conflicts.

### 9.2 Signed lease plane

Claims are operational leases rather than ordinary durable entity state. Each
claimant owns a ref under
`refs/gremlin/leases/<issue-id>/<claimant-id>`. The referenced object is signed
by a trusted identity and binds the repository, issue, identity fingerprint,
agent ID, issued time, expiry, and a monotonic renewal counter. Renewal updates
that claimant's ref instead of appending a permanent data event. Claim
acquisition and release may emit compact durable audit events, but routine
heartbeats do not grow issue history.

Processes sharing a common Git directory see lease ref changes immediately and
claim atomically under the repository lock. Independent clones cannot have a
globally atomic offline claim. After synchronization, concurrent live leases
make the claim `contested`; every reader chooses the same provisional winner by
lexicographically smallest signed lease-event ID while retaining and reporting
all contenders. A losing agent must stop or explicitly reclaim after the other
lease expires. CLI output distinguishes `local`, `synchronized`, and
`contested` claim state rather than promising stronger coordination than the
transport provides.

Lease time is advisory, not an authorization decision. Version 1 caps requested
durations, rejects implausibly future issue times within a bounded clock-skew
policy, and shows the signing identity whenever clock validity is uncertain.
Release writes a signed terminal lease before eventual garbage collection so a
stale fetched live lease cannot immediately resurrect. Sync fetches lease refs
with pruning only after their terminal state has been observed.

### 9.3 SQLite policy

Because the database is a local cache rather than a Git artifact, version 1 uses
WAL mode for better read/write overlap. SQLCipher encrypts database page data in
the WAL with the database key.

- Writes are short and serialized by the Gremlin lock.
- SQLite's busy timeout and a bounded retry loop remain enabled defensively.
- Foreign keys are enabled.
- Temporary storage is memory-backed where supported.
- `db.sqlite3`, WAL, SHM, and rollback-journal files remain local and ignored.
- A checkpoint is an optimization, not a correctness boundary; canonical
  events remain the recovery source if cache state is lost.

Gremlin never interpolates a key into SQL text. A thin binding calls the
SQLCipher key/rekey C API with byte buffers, and the first operation after open
sets the key. Private mode verifies that the connection is using SQLCipher and
performs a schema read before proceeding.

### 9.4 Database recovery

The database stores its schema version, repository ID, active epoch, applied
event IDs, and data frontier. At startup Gremlin compares these with canonical
storage. A clone with no database creates and populates it automatically.

- Missing events are applied incrementally.
- An impossible frontier, wrong repository ID, failed integrity check, or
  incompatible projection triggers a rebuild recommendation.
- `gremlin cache rebuild` verifies the complete event graph, then replaces the
  materialized contents in one SQLite transaction.
- The rebuilt file remains locally excluded from Git.

The database may be deleted without losing canonical data, except when a user
has manually inserted data outside Gremlin. Direct database writes are
unsupported.

## 10. Materialized database model

The physical schema is migration-controlled. IDs are opaque content or random
identifiers; paths are never primary keys. At minimum the projection contains:

### 10.1 Infrastructure

- `metadata`: repository ID, schema version, visibility, epoch, and frontier.
- `schema_migrations`: ordered projection migrations.
- `applied_events`: event ID, trust basis, actor, validation state, and apply
  time.
- `event_quarantine`: invalid or incomplete event diagnostics without decrypted
  secret material.
- `conflicts`: unresolved sibling revisions and their eventual resolution.
- `actors`: trusted public identities and display metadata.

### 10.2 Issues

- `issues`: title, Markdown body, workflow state, priority, assignee, due date,
  parent, and current revision. An issue is Gremlin's only work-item type.
- `issue_events`: creation, edits, state transitions, comments, and resolution
  evidence.
- `issue_relations`: duplicates, blocks, depends-on, relates-to, and parent/child
  relationships.
- `tags` and `issue_tags`.
- `issue_claims`: advisory, expiring claims used by people and agents to avoid
  duplicate work. A claim owner is the pair of trusted identity fingerprint and
  agent ID.
- `source_anchors` and `source_anchor_checks`.

Built-in workflow states are `backlog`, `ready`, `in_progress`, `blocked`,
`done`, and `cancelled`. The schema permits repository-defined states later.
Free-form tags such as `task`, `bug`, `documentation`, `review`, or `decision`
classify issues without creating parallel work-item hierarchies. Tags do not
silently change workflow semantics in version 1.

### 10.3 Coordination and references

- `references`: typed links from issues or documents to repository files,
  source anchors, commits, URLs, commands, test results, other issues, and other
  documents.

Gremlin does not provide an untyped "AI memory" table. Agent-created knowledge
uses issues, documents, tags, comments, relations, claims, and references. Every
mutation carries actor/event provenance.

An issue claim is the coordination primitive for concurrent agents. It names
the claiming identity and agent ID and has an expiry time; `issue release` ends
it early. The default duration is two hours, `--for` overrides it within a
configured cap, and issue activity carrying the same identity and agent ID
renews its lease ref. Claims are advisory rather than security locks, and an
expired claim may be replaced. They are atomic only among processes sharing a
common Git directory; synchronized independent clones may discover a contested
claim as described in section 9.2. Comments and issue relations carry handoff
context. There is no first-class session entity or telemetry stream in version
1.

`issue claim` requires an agent ID resolved from `--agent-id` or
`GREMLIN_AGENT_ID`. The ID is included in the signed, encrypted payload and is
scoped to the signing identity: two trusted identities may use the same local
agent name without becoming the same claimant. Release and automatic renewal
must match both fields. An agent ID is not accepted as authorization by itself.

`issue ready` returns `ready` issues whose blocking dependencies are complete and
which have no uncontested live claim by another claimant. `issue claim` without
an explicit issue atomically chooses from the same ready query in the shared
local repository. Filters and ordering are explicit and deterministic so racing
local agents receive different work when enough ready issues exist.

Agent runtimes must not assume that exporting an environment variable in one
short-lived shell affects later commands. They should retain a stable ID in
per-agent session memory and either pass `--agent-id ID` or inject
`GREMLIN_AGENT_ID=ID` into each Gremlin child process. A globally shared local
preference is inappropriate because concurrent subagents would claim work as
the same agent.

### 10.4 Documents and virtual nodes

- `nodes`: a virtual directory tree with stable ID, parent, name, and kind.
- `documents`: stored or repository-backed documents with media type, tags, and
  current revision.
- `document_tags`.
- `content_revisions`: immutable content or repository-path revisions.

Stored content has a virtual path such as `gremlin:/notes/release-check.md`.
Repository-backed content has a normalized reference such as
`repo:/docs/design.md`. A document record always preserves its path or virtual
node identity; content is not an anonymous Markdown blob.

A note is a document tagged `note`; a plan may be tagged `plan`; an
architectural decision may be tagged `decision`. These names do not introduce
separate storage or command hierarchies.

The tree model is the future FUSE boundary. A later adapter may use libfuse on
Linux, macFUSE on macOS, and WinFsp on Windows. Version 1 manipulates the tree
through `gremlin doc` and ordinary export commands; it has no mount or `fs`
command group.

### 10.5 Secrets

- `secrets`: name, description, protection domain, media type, and current
  version; never the plaintext value.
- `secret_versions`: nonce, ciphertext, creation actor/event, and retirement
  state.

Secret names and metadata are visible to trusted database readers. Values are
excluded from FTS, normal list output, logs, diagnostics, event summaries, and
default exports. `gremlin secret get NAME` is itself sufficient authorization
for a trusted caller and does not add an interactive confirmation. Machine
output writes only the value to stdout and diagnostics to stderr.

### 10.6 Indexed grep

FTS5 indexes issue titles/bodies/comments, document content, and secret names
and descriptions. Normalized indexes cover status, priority, tag, actor, entity
relations, repository paths, commits, and reference types. Secret values are
never indexed.

`gremlin grep QUERY...` searches every searchable entity and returns typed
results identifying an issue, document, secret metadata record, or reference.
`gremlin issue grep QUERY...` is exactly the same query engine with an issue
type filter; it is not a second search implementation. Both forms accept
filters such as `--tag`, `--status`, `--type`, and `--limit`.

The default query language supports words and quoted phrases and is backed by
indexes. Despite the familiar command name, it does not imply an unbounded
regular-expression scan. Results include entity type, stable ID, title or path,
matching excerpt, and score. Secret results expose only name and description;
searching or displaying secret values remains prohibited.

Search and jump-to-result must use normalized indexes rather than scanning
sibling nodes or walking the virtual tree from its root.

## 11. Issues and source evidence

### 11.1 Issue shape

An issue has a short title and a Markdown body. The prose may resemble:

```markdown
Search and jump-to-result are linear in catalog size. Search lacks appropriate
normalized indexes, and revealing a result scans sibling pages from offset zero
at every level. [CatalogOutcomeQueryRepository.kt](backend/src/CatalogOutcomeQueryRepository.kt#L418)
```

Structured source anchors are extracted from links and may also be supplied
directly by CLI options or JSON input.

### 11.2 Source anchors

An anchor records:

- a repository-relative POSIX path;
- an optional line/column range used only as a navigation hint;
- optional exact selected text;
- a SHA-256 hash of that text;
- bounded surrounding context;
- the Git commit observed when captured;
- a validation rule: `informational`, `must_change`, or `must_disappear`.

Line numbers are hints because edits move them. Validation searches the current
file for exact selected text and may use bounded context to explain a moved
match; it does not silently substitute fuzzy matching for a required predicate.

When `gremlin issue resolve` runs:

- `informational` anchors report their current location if found;
- `must_change` fails if the selected text and hash are unchanged;
- `must_disappear` fails if the exact selected text remains in the referenced
  file.

A failing required check blocks resolution. `--force --reason TEXT` permits an
override and records the failed checks, actor, and reason in the resolution
event. Automatically extracted snippets are `informational`; a caller must
explicitly opt into a blocking rule.

### 11.3 Path normalization

All issue-ingestion paths pass through one normalizer:

1. Parse structured anchor input and Markdown link destinations.
2. Recognize POSIX absolute paths, Windows drive paths, and UNC paths.
3. If an absolute path resolves inside the current repository, replace it with
   a repository-relative POSIX path.
4. Normalize `.` and separators and reject any result escaping the repository.
5. Resolve symlinks for containment checks and reject a repository path whose
   target escapes the repository, while preserving the lexical relative path.
6. Reject absolute paths outside the repository with a stable diagnostic and a
   suggested replacement mechanism.

Gremlin conservatively warns about absolute-looking paths in prose but rewrites
only syntactically identified paths. An explicit `--allow-external-path` stores
an external reference rather than pretending it is repository-relative.
Machine-readable diagnostics let an agent repair rejected input without asking
the user for routine permission.

### 11.4 Creation granularity and compound-issue detection

Version 1 has no general `issue import PATH` command. Its meaning is too easy to
misread, and arbitrary Markdown does not provide a reliable issue boundary.

`gremlin issue add` creates exactly one issue. A body file or stdin supplies the
content of that one issue; it is never interpreted as a batch. Structured JSON
input to `issue add` must contain exactly one issue object. Arrays and
multi-document streams are rejected.

`gremlin issue batch PATH` is a separate, deliberately plural interface. It
accepts a versioned JSON object containing an explicit array of issue objects
and optional relations between their caller-supplied local names. The entire
graph is schema-validated, path-normalized, checked for dependency cycles, and
written atomically as one event pack or not at all. It never accepts arbitrary
Markdown and never asks a model to invent record boundaries. Thus an agent can
create twenty known findings efficiently without accidentally treating one
twenty-section document as twenty issues.

Deciding whether prose describes one problem or several is semantic. Gremlin
therefore defines an optional issue analyzer interface for the singular
`issue add` path:

- built-in deterministic checks report strong structural signals such as
  several title-like findings or unrelated source-anchor clusters;
- an explicitly configured local or remote model may classify the input and
  return candidate split spans with confidence and explanations;
- private content is never sent to a remote analyzer unless that analyzer was
  explicitly enabled for the repository;
- a configured analyzer's high-confidence compound result rejects creation with
  a structured diagnostic and suggested splits;
- `--allow-compound --reason TEXT` overrides the result and records why;
- `gremlin issue lint ISSUE` runs the same analysis on an existing issue.

Gremlin never silently splits or creates several issues from unstructured
text. Without a configured model, ambiguous semantic cases produce warnings,
not invented boundaries.

## 12. Public mode

`gremlin init --public` changes confidentiality, not authorship:

- ordinary data-event payloads are canonical plaintext JSON;
- `db.sqlite3` is ordinary SQLite;
- every event and trust transition remains signed;
- secret values remain field-encrypted;
- secret-domain key material remains wrapped to trusted identities;
- path validation, conflict handling, and rollback detection are unchanged.

A repository cannot switch between public and private mode through an unsigned
configuration edit. A future signed migration may support mode conversion; it
must rewrite canonical payloads and the database and must warn that Git retains
old representations.

## 13. Command-line interface

The initial command tree is:

```text
gremlin [GLOBAL-OPTIONS] COMMAND

gremlin init [--public] [--roles]
gremlin status
gremlin doctor
gremlin cache rebuild
gremlin sync [--remote REMOTE]
gremlin sync pull|push [--remote REMOTE]
gremlin grep QUERY... [--type TYPE] [--tag TAG] [--limit N]
gremlin serve [--port PORT] [--no-open] [--write]

gremlin issue add [TITLE]
gremlin issue batch PATH
gremlin issue list
gremlin issue ready
gremlin issue show|edit|comment <issue>
gremlin issue claim [<issue>] [--for DURATION]
gremlin issue release <issue>
gremlin issue tag|untag <issue> <tag>...
gremlin issue link|unlink <issue> <relation> <target>
gremlin issue resolve <issue> [--force --reason TEXT]
gremlin issue reopen <issue>
gremlin issue lint <issue>
gremlin issue grep QUERY... [--tag TAG] [--status STATUS] [--limit N]

gremlin doc add|list|show|edit|move|remove
gremlin doc tag|untag|link|unlink
gremlin secret set|get|list|remove

gremlin export [--format markdown|json] [--output PATH]
gremlin backup create|verify|restore

gremlin admin list
gremlin admin show <key>
gremlin admin trust <key> [--role member|admin]
gremlin admin revoke <key>
gremlin admin rotate
gremlin admin roles enable
gremlin admin role set <key> member|admin
gremlin admin reconcile
gremlin admin gc
gremlin admin anchor show|accept

gremlin help [COMMAND...]
gremlin completions <shell>
gremlin schema [COMMAND...]
gremlin version
```

Global options are:

```text
--repo PATH
--identity PATH
--agent-id ID                 # defaults to GREMLIN_AGENT_ID
--message-format human|short|json|json-lines
--lock-timeout DURATION
--historical
```

`doc` is the primary spelling; `document` is a visible command alias. There is
no `note`, `task`, `session`, `decision`, or `artifact` command group. Those
concepts are represented by document tags, issue tags, claims, comments,
relations, and typed links.

`grep` is the primary searchable command name; `search` is a visible alias.
`issue grep` fixes the result type to issues while preserving the same query
and output contract.

Flat mode rejects role-specific flags with an explanation. Normal data changes,
secret retrieval, and explicitly named admin operations do not ask for an extra
confirmation. Commands with broad effects require explicit operands and produce
a signed audit event where applicable.

The CLI uses the Haskell `wabbit-cli` typed command model. All commands support
`--message-format human|short|json|json-lines`. Structured diagnostics have
stable codes, clear repair guidance, and never include decrypted secrets. Human
output goes to stdout, diagnostics to stderr, and scripting exit statuses
distinguish usage, repository discovery, initialization, trust, decryption,
conflict, validation, and busy-timeout failures.

Structured query results use named JSON objects rather than positional arrays.
`json` emits an array for multi-row queries and a single object for an entity
detail view; `json-lines` emits one named object per row. Field names are stable
within a command version so agents and scripts never need to infer column order.

Every repository command rescans and replays locally visible Gremlin refs.
`gremlin sync` is the only ordinary command that contacts a remote: with no
subcommand it performs pull then push, while `sync pull` and `sync push` expose
the halves for automation. The default remote is `origin`; no background or
implicit network synchronization occurs.

`sync pull` fetches `refs/gremlin/*` into a remote-tracking namespace, validates
all new objects before advancing local views, and preserves concurrent replica
heads. `sync push` publishes local replica refs with compare-and-swap behavior
and never force-pushes trust or data refs. `gremlin init` offers to configure an
appropriate fetch refspec, while `doctor` reports missing, overly broad, or
force-updating refspecs. A fresh ordinary clone can run `gremlin sync pull` to
discover and bootstrap an existing Gremlin repository without creating a new
trust root.

### 13.1 Local web interface

`gremlin serve` starts a foreground HTTP server on a randomly selected loopback
port and opens the system's default browser. `--port` requests a particular
loopback port, and `--no-open` prints the URL without launching a browser.
Version 1 refuses non-loopback bind addresses.

Open pages update automatically after another local Gremlin process commits a
projection change or advances a claim lease ref. The projection transaction
records a stable revision derived from its canonical data-event set; the browser
revision combines that value with the current local lease-ref tips. Each rendered
page includes the combined revision and opens an authenticated, same-origin
Server-Sent Events stream. The server checks it at short intervals and emits an
invalidation only after the other process's projection transaction or lease-ref
update completes; the browser then reloads the page. Rebuilding an unchanged
projection does not cause a refresh. This deliberately watches local state only.
It does not fetch, poll, or otherwise contact a Git remote.

The default UI is read-only and provides:

- an open-work-first repository workspace with live issue and claim counts;
- clickable open-issue tag facets and an all-issues view;
- issue detail pages with claims, comments, relations, source anchors, and
  resolution context;
- a persistent virtual document tree with a rendered page for every Markdown
  document;
- a separate repository tree for tracked and unignored Markdown files, rendered
  read-only without exposing `.gremlin`, symlinks, non-UTF-8 data, or oversized
  files;
- unified and issue-only grep;
- secret names and descriptions, never secret values.

The reading surface follows the repository-local `dtt-book` typography: bundled
TeX Gyre Pagella for prose and headings, system sans-serif for controls, and a
native monospace stack only for code, paths, and identifiers. Markdown is parsed
server-side into an escaped, deliberately bounded HTML subset; user content is
never inserted as raw HTML and no third-party browser assets are loaded.
The first visit follows the operating-system color preference; a persisted
in-app control can then select light or dark explicitly. The dark palette is
Roman and heroic without using pure black: charcoal surfaces, oxblood accents,
antique gold focus and warning details, and emerald/teal live and ready states.

`--write` enables ordinary issue and document mutations through the same
application service and event protocol as the CLI. It does not expose secret
retrieval, trust changes, rotation, revocation, GC, or rollback-anchor changes
in version 1.

The server generates a random per-process authorization token. The launch URL
exchanges it once for an `HttpOnly`, `SameSite=Strict` session cookie and then
redirects to a clean URL. The server validates `Host` and `Origin`, uses CSRF
tokens for writes, sends a restrictive Content Security Policy, embeds its
assets, loads no third-party scripts, and does not log query text or decrypted
content. Private keys and repository keys remain server-side and are never sent
to the browser.

## 14. Git behavior

Gremlin writes its own blobs, trees, commits, and refs through Git plumbing. It
never stages files, changes the checked-out source branch, invokes a source-tree
merge, or automatically contacts a remote. The materialized database is local
runtime state and must not be committed.

- Per-replica refs make concurrent ordinary writes independent. The signed
  event DAG, rather than a working-tree merge, exposes semantic siblings during
  replay.
- All attached worktrees share Gremlin refs through the common Git directory
  and therefore see local claims and durable events without source commits.
- Custom refs are not assumed to be fetched by ordinary `git clone`; explicit
  `gremlin sync pull` fetches and validates them.
- A fresh synchronized clone builds `db.sqlite3` from snapshots and reachable
  events on first use.
- `gremlin doctor` detects missing causal objects, stale projections, unsafe
  refspecs, non-fast-forward remote state, unexpected plaintext in a private
  database, and a runtime `.gremlin` directory at risk of being committed.
- Optional hooks may run `gremlin doctor --pre-commit`, but correctness must not
  depend on hooks because Git does not clone hook configuration.

Snapshots and Git object packs limit replay and transfer cost. Deleting the
worktree `.gremlin` directory or running `git clean -x` loses only that
worktree's cache; the next Gremlin command rebuilds it from refs.

### 14.1 Prior-art decision record

Gremlin deliberately follows several established patterns rather than treating
its storage design as novel:

- Grite validates a Git-ref event log with a disposable per-actor materialized
  view and distributed lease refs.
- git-bug and Radicle validate immutable operation DAGs represented directly by
  Git objects and refs, including deterministic causal reduction.
- Fossil validates the boundary between synchronized immutable ticket artifacts
  and reconstructible SQL query tables.
- Beads and clu validate dependency-aware ready work, atomic local claims, and
  compact agent-facing structured output.
- Entire validates keeping full agent-session telemetry separate from durable
  repository conclusions.

Gremlin remains separate because those systems do not combine mandatory
cryptographic authorship, encrypted canonical content safe to place beside a
public code repository, signed recipient governance and revocation frontiers,
documents and secrets, and source-anchor predicates that can block resolution.
The protocol therefore uses Git for content storage and transfer but retains
its own algorithm-versioned hashes, signatures, authorization, encryption, and
conflict semantics.

References:

- [Grite](https://github.com/neul-labs/grite)
- [git-bug data model](https://github.com/git-bug/git-bug/blob/trunk/doc/design/data-model.md)
- [Radicle protocol](https://radicle.dev/guides/protocol)
- [Fossil ticket system](https://www2.fossil-scm.org/home/doc/trunk/www/tickets.wiki)
- [Beads](https://github.com/gastownhall/beads)
- [clu](https://github.com/arjia-labs/clu)
- [Entire](https://github.com/entireio/cli)

## 15. Haskell implementation architecture

Gremlin is an independent Cabal project. During local development its
`cabal.project` may point at
`../../kappa-haskell/libraries/wabbit-cli`; release builds use a pinned source
or published package rather than depending on the full Kappa workspace.

Suggested module boundaries are:

```text
Gremlin.CLI
Gremlin.Application
Gremlin.Repository.Discovery
Gremlin.Repository.Layout
Gremlin.Identity.OpenSSH
Gremlin.Crypto
Gremlin.Trust
Gremlin.Event.Format
Gremlin.Event.Replay
Gremlin.Git.Object
Gremlin.Git.Ref
Gremlin.Git.Sync
Gremlin.Lock
Gremlin.Lease
Gremlin.Database.SQLCipher
Gremlin.Database.Schema
Gremlin.Database.Rebuild
Gremlin.Domain.Issue
Gremlin.Domain.Document
Gremlin.Domain.Secret
Gremlin.Web.Server
Gremlin.Web.Assets
Gremlin.Diagnostics
```

The application layer depends on small capability records for filesystem,
clock, randomness, Git, locking, cryptography, and database operations. This
keeps deterministic replay and trust validation testable without building a
large effect framework.

The expected native boundary is:

- libsodium for Ed25519/X25519 conversion, signatures, sealed boxes, random
  bytes, and XChaCha20-Poly1305;
- SQLCipher Community Edition for encrypted SQLite;
- a narrow direct FFI for the SQLite operations Gremlin needs, linked against
  SQLCipher and calling `sqlite3_key_v2` with a byte buffer;
- a portable Haskell file-lock package backed by OS locks.

SQLCipher and libsodium versions are pinned in release builds. Release artifacts
must not accidentally link ordinary SQLite in private mode. Startup verifies
the SQLCipher capability and fails closed.

The first implementation targets the GHC/Cabal toolchain already used by
`kappa-haskell`. CI covers current macOS and Linux on x86-64 and ARM64. Windows
path, ACL, atomic-replacement, and locking abstractions are implemented without
POSIX assumptions, but Windows release support may follow after the initial
storage protocol stabilizes.

## 16. Threat model

### 16.1 Protected against

- A public-repository reader learning private issue, document, or secret
  contents from the current tree.
- A repository writer forging another trusted actor's events.
- Tampering with encrypted event headers or payloads.
- A revoked identity reading data created under later epochs.
- Accidental secret inclusion in ordinary search and export paths.
- Database loss, corruption, or stale cache state.
- Replay of an older trust state on a machine that has previously pinned a newer
  state.

### 16.2 Not protected against

- Malware or another process with the user's permissions reading unlocked
  plaintext or the unencrypted default private key.
- A trusted identity intentionally disclosing data.
- Recovery of already shared history after revocation.
- Rollback on a new machine without an external anchor.
- Denial of service by deleting files, introducing conflicts, or withholding
  Git updates.
- Traffic analysis from Git metadata, file counts, actor fingerprints, event
  graph shape, and ciphertext sizes.
- Secure deletion from Git history or storage media.

Private payload padding may be considered later if event sizes reveal too much.
It is not a version-1 goal.

## 17. Migrations and compatibility

Canonical formats and database projections evolve separately:

- Readers declare a supported canonical format range.
- Writers never emit a newer format unless the repository has explicitly
  migrated.
- Database migrations are disposable projection changes and may choose a full
  rebuild.
- Canonical migrations emit signed superseding records; they do not edit old
  signed events in place.
- Unknown required features fail closed. Unknown optional payload fields are
  preserved when an event is packed or exported.
- Crypto-suite replacement is a signed governance migration with new epochs.

## 18. Verification strategy

Before version 1 is considered usable, tests must cover:

- OpenSSH Ed25519 generation, parsing, fingerprints, signing, and conversion
  compatibility with libsodium.
- Published cryptographic test vectors and cross-process round trips.
- Canonical JSON stability, duplicate-key rejection, and signature failure on
  every mutated signed field.
- Deterministic and idempotent event replay under randomized event order.
- Trust-chain, flat-mode, role-mode, rotation, revocation-frontier, fork, and
  rollback state-machine properties.
- Eight or more writer processes contending across one checkout and attached
  worktrees without lost or partially applied operations.
- Fault injection after every filesystem and database step in the mutation and
  rotation protocols.
- SQLCipher verification, rekey, wrong-key behavior, integrity checks, and
  rebuild after corruption.
- Git-ref synchronization producing disjoint events, entity conflicts, trust
  forks, contested leases, non-fast-forward refs, missing objects, and a stale
  or absent database cache.
- Absolute POSIX, drive-letter, UNC, symlink, `..`, worktree, and submodule path
  cases.
- Resolution predicates after line movement, exact snippet changes, deletion,
  and forced resolution.
- Tests scanning private database, journal, event, diagnostic, log, and export
  artifacts for known plaintext canaries.
- Public-mode plaintext records with encrypted secret values.
- Unified and issue-only grep returning identical issue results for the same
  query and filters, with secret-value canaries absent from all indexes.
- Web-server loopback enforcement, one-time token exchange, cookie flags, Host
  and Origin validation, CSRF rejection, CSP headers, and secret-value
  non-disclosure.
- Golden human, JSON, and JSON-lines diagnostics with secret redaction.

## 19. Delivery stages

### Stage 1: foundations

- Cabal project and `wabbit-cli` command tree.
- Repository discovery and safe global/repository initialization.
- OpenSSH identity handling and libsodium conversion.
- Signed trust root, flat trust, encrypted epoch bundles.
- Git object/ref storage, per-replica append refs, and explicit sync.
- SQLCipher connection verification and initial schema.

### Stage 2: canonical records

- Event format, locking, atomic writes, replay, and rebuild.
- Issues, tags, dependency-aware ready work, signed claim leases, relations,
  relative-path rewriting, source anchors, and snippet validation.
- Explicit structured issue batches with atomic graph validation.
- Documents, document tags, virtual nodes, and typed references.
- Compound-issue structural checks and the optional analyzer interface.
- Indexed unified/issue grep and machine-readable output.

### Stage 3: collaboration and lifecycle

- Trust additions, rotation, revocation frontier, optional role mode, and trust
  reconciliation.
- Rollback anchors and historical mode.
- Secret-value encryption and sanitized exports.
- Git-conflict diagnostics and recovery tests.
- Loopback web UI with read-only default and explicitly enabled ordinary writes.

### Stage 4: scale and portability

- Signed snapshots, Git object packing, and `admin gc`.
- macOS/Linux release packaging and concurrency/fault test matrix.
- Windows build, ACL, path, locking, and atomic-replacement verification.
- Virtual filesystem export/import boundary; native mounts remain a later
  project.

## 20. Security references

- [Libsodium: Ed25519 to Curve25519](https://doc.libsodium.org/advanced/ed25519-curve25519)
- [Libsodium: sealed boxes](https://doc.libsodium.org/public-key_cryptography/sealed_boxes)
- [Libsodium: authenticated encryption](https://doc.libsodium.org/secret-key_cryptography/aead)
- [SQLCipher API](https://www.zetetic.net/sqlcipher/sqlcipher-api/)
- [SQLCipher design](https://www.zetetic.net/sqlcipher/design/)
- [SQLite locking](https://www.sqlite.org/lockingv3.html)
- [RFC 8785: JSON Canonicalization Scheme](https://www.rfc-editor.org/rfc/rfc8785)
