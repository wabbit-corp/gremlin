# Gremlin design

Status: implemented baseline with explicitly marked future work, version 0.2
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
   reachable events and is never part of the Git interchange format.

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
  general browser-based editor, or a hosted synchronization service. Its local
  browser UI supports the deliberately narrow user actions of commenting on and
  rejecting issues.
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
      governance-head
      governance-head.pending  # present only during a trust transition
      clones/
        <clone-id>/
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
  cache.lock

refs/gremlin/
  data/<replica-id>
  trust/<replica-id>
  leases/<resource-id>/<claimant-id>

refs/gremlin-remotes/<remote>/
  data/...
  trust/...
  leases/...
```

The entire worktree `.gremlin/` runtime directory is locally excluded through
the common Git `info/exclude`; Gremlin does not edit `.gitignore`. Nothing under
`REPO/.gremlin` is canonical or transferred. Lock and preference files live
under `~/.gremlin` or the common Git directory and are likewise not committed.

There is deliberately no plaintext password file. The self-signed trust-root
event and later trust events are Git objects reachable from `refs/gremlin/trust`
and together form the versioned password-envelope record. The root event
contains the public bootstrapping information: format, a signed protocol block
with minimum reader and writer levels and required feature names, repository ID,
visibility, and initializing identity. Security-sensitive configuration changes
are later signed trust events. Ordinary trust transitions preserve the protocol
block and may never lower its requirements.

### 5.5 Deinitialization

`gremlin admin deinit` is the destructive inverse of repository initialization.
It removes Gremlin from the current local Git repository and every worktree
attached to the same common Git directory. It is deliberately separate from
record tombstones: deinitialization removes the local canonical Gremlin refs,
not an event within them.

The operator first runs `gremlin admin deinit --dry-run`. This performs trust
and role validation but makes no repository changes. It reports the repository
ID, every ref namespace and local path in scope, and the state that is
intentionally outside scope. Destructive execution requires the exact ID:

```text
gremlin admin deinit --confirm <repository-id>
```

Flat-mode trusted members may deinitialize; when roles are enabled, the current
identity must be an administrator. The command does not require a healthy
projection or rollback anchor, but it does fully verify and decrypt the current
trust state before accepting a new deinitialization. This keeps a stale or
damaged disposable cache from preventing cleanup without allowing an untrusted
identity to erase the repository's local Gremlin namespace.

Execution unregisters the checkout from a running web daemon, obtains the
repository-wide writer lock and per-user governance lock, then:

1. removes `.gremlin/` from every attached worktree;
2. removes the exact `.gremlin/` entries Gremlin manages in the common Git
   `info/exclude` file while preserving every other line;
3. atomically deletes `refs/gremlin/*`, `refs/gremlin-remotes/*`, and any
   interrupted incoming or staging refs, then removes those namespaces' exact
   reflog directories if Git was configured to create them;
4. removes `COMMON-GIT-DIR/gremlin/` and the per-user
   `~/.gremlin/repos/<repository-id>/` checkpoints after releasing their lock
   files.

Before canonical refs are deleted, Gremlin writes a versioned marker under the
common Git Gremlin directory containing the repository ID and canonical local
paths. The marker contains no key material. It is deleted last, allowing the
same confirmed command to finish cleanup after a process kill even when the
trust refs have already disappeared. A mismatched checkout or repository ID is
always rejected.

Deinitialization never deletes `~/.gremlin/keys`, contacts or changes a Git
remote, finds independent clones, or deletes backup bundles. Those copies must
be handled separately. The per-user governance checkpoint is shared by
independent local clones with the same repository ID, so deleting the reported
`~/.gremlin/repos/<repository-id>/` directory also resets this machine's local
rollback memory for those copies; their signed refs and working files are not
changed, and their next Gremlin access establishes fresh local checkpoints.
This consequence is why confirmation uses the repository ID rather than a
generic yes/no switch. Git objects made unreachable by ref deletion are left to
normal Git garbage collection; Gremlin does not run an immediate prune because
that could destroy unrelated dangling objects used for source-history recovery.
Consequently this is complete operational removal from the selected local Git
repository, not a promise of forensic erasure from every storage medium.

## 6. Cryptographic design

### 6.1 Algorithms

The version-1 algorithm suite is explicit and versioned:

- Ed25519 for signatures.
- The standard Ed25519-to-X25519 conversion implemented by libsodium for
  recipient encryption.
- Libsodium sealed boxes for encrypting key bundles to recipients. The signed
  enclosing trust event authenticates the sender and context.
- HKDF-SHA-256 for domain-separated subkeys.
- XChaCha20-Poly1305-IETF with random 192-bit nonces for data payloads and
  secret values.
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

Signed-document parsers reject duplicate JSON keys and invalid UTF-8. Signatures
and IDs are calculated over RFC 8785 canonical bytes, so input JSON need not
already use canonical whitespace or key order. Binary values use unpadded
base64url. JSON numbers are interpreted with JCS's IEEE-754 semantics before
application code sees them; two decimal spellings that round to the same binary
number cannot acquire different meanings after sharing a signature transcript.

An event file has a versioned top-level envelope containing a `signed` object,
detached `signature`, canonicalization identifier, and signature-suite
identifier. Parsers reject unknown envelope fields. The event ID is `sha256:`
followed by the unpadded base64url SHA-256 digest of a versioned ID domain and
the canonical `signed` object. The Ed25519 signature covers the envelope,
canonicalization and signature-suite domains, object-type domain, and the same
canonical bytes.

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
5. builds and verifies a fresh SQLCipher projection under the new key;
6. atomically replaces the old disposable projection;
7. updates the local rollback anchor.

Trust events are authoritative. If the process fails after the rotation event
is durable but before the projection replacement, the next invocation derives
the current key from the trust head and rebuilds a fresh disposable database.

Historic data events stay encrypted under their original epochs. Current
recipients retain those keys until compaction policy permits their removal.

### 7.5 Revocation

`gremlin admin revoke <key>` is semantically one transition: remove the
identity and rotate. It creates a fresh epoch, wraps the retained key bundle to
the remaining identities, records the accepted data frontier, and atomically
rebuilds the database under the new key.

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
governance transitions in one shared repository. Clones on the same machine
also serialize trust changes through a repository-ID-scoped governance lock and
checkpoint. A clone behind that checkpoint must synchronize before changing
trust or writing data under a stale epoch, so two local clones cannot both
report a successful sibling transition.
Before writing a trust event Gremlin leaves a small pending-transition marker;
a killed process therefore blocks later trust changes until `doctor --repair`
reconciles the marker from the originating clone.
Independent machines can still create siblings. Gremlin does not silently
choose between competing trust heads: version 1 rejects a forked trust history
until an operator restores an agreed set of refs. A signed trust-merge workflow
is future work; there is deliberately no placeholder `admin reconcile` command.

### 7.7 Rollback detection

Signatures prevent an untrusted Git writer from inventing a valid trust
transition, but signatures alone do not prevent replay of an older, valid
repository state. For example:

1. Alice observes trust head `T10`, where Bob has been revoked.
2. An attacker presents an old checkout ending at `T8`, where Bob is trusted.
3. Every signature in the old checkout is genuine, so cryptographic validation
   alone cannot identify it as stale.

After accepting a state, Gremlin stores its trust and data frontier in
`~/.gremlin/repos/<repository-id>/clones/<clone-id>/anchor.json`, outside Git.
The clone ID is derived from the canonical common-Git-directory path, so one
clone advancing does not falsely classify an intentionally unsynchronized
local clone as rolled back. On later access:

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

The anchor also stores the latest observed data frontier. Every subsequently
accepted view must still reach each pinned data event; a missing event is a
rollback error even when the trust head has not changed. Successful mutations
advance this pin under the clone's repository lock. The separate machine-local
governance checkpoint serializes trust changes across clones without
conflating their data frontiers. Signed trust events additionally bind important
data frontiers, so removing events required by a governance transition is
always an integrity error.

A disposable sidecar maps the pinned event IDs to the Git commits whose
`event.json` documents produce those IDs. Gremlin verifies both that mapping and
commit ancestry before using it, reducing an ordinary rollback check to the
small pinned frontier. If the sidecar is absent, malformed, stale, or fails
verification, Gremlin scans canonical history and repairs the sidecar only
after the anchor has been proven reachable. Losing this cache affects latency,
not rollback protection.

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

The payload contains the operation type, operation schema version,
entity/stream ID, entity parents, timestamp, optional agent ID, and
operation-specific data. A known operation/schema pair rejects unknown fields;
a semantic extension therefore requires a new schema rather than being silently
ignored by an older reader.
Durable claim acquisition and release audit events require the agent ID; other
mutations record it whenever the caller provides one. Lease renewal itself is
kept in the separate lease ref plane described below.

### 8.2 Replay and conflicts

Replay validates, then topologically orders events. Independent event IDs are
used only as a deterministic traversal tie-breaker; they do not silently decide
business conflicts.

Additive operations such as comments, tags, references, and audit entries
commute while their target exists. Mutations name the entity revision on which
they were based. Concurrent document removal wins over tags or links based on
the removed revision. Issue removal has the same rule and suppresses concurrent
edits, comments, tags, links, claim changes, and lifecycle changes based on the
removed revision. The suppressed mutation is retained as an explicit conflict
rather than depending on event-ID order. Two sibling state changes
likewise create an explicit conflict record. Queries surface conflicts, and a
resolution event names every sibling it resolves. Gremlin does not use
timestamps for last-write-wins behavior.

Every command compares the projection fingerprint with the visible trust and
data refs and replays when needed. Invalid, unauthorized, undecryptable, or
causally incomplete remote history is rejected and reported. A local mutation
restores its previous refs and projection if validation fails, so a failed
command does not publish a poison event.

### 8.3 Git maintenance and future snapshots

`gremlin admin gc` verifies the reachable event graph, rebuilds the disposable
projection, and runs ordinary `git gc`. It does not create a Gremlin snapshot,
change Gremlin refs, or promise secure deletion.

Signed encrypted snapshots and history-retention policies are future work. If
added, a snapshot must retain covered event IDs and signatures, advance a
dedicated ref only after verification, and never describe Git pruning as secure
deletion.

## 9. Concurrency, locking, and crash recovery

### 9.1 Local writer serialization

Canonical mutations use an OS advisory lock at
`COMMON-GIT-DIR/gremlin/writer.lock`, shared by every worktree attached to the
same common Git directory. POSIX uses `flock`-equivalent semantics; Windows uses
`LockFileEx`-equivalent semantics. The OS releases the lock when a process
exits. Lock acquisition uses bounded retries and a default 30-second deadline.
The deadline is configurable for agent workloads.

Read paths take the same lock in shared mode, so they never inspect the middle
of a local multi-ref installation. Database handles also take a shared cache
generation lock; atomic cache replacement takes it exclusively. These locks do
not attempt to serialize an unrelated process invoking Git plumbing directly.

The critical section is intentionally short:

1. acquire the lock;
2. rescan Gremlin refs and replay newly visible events;
3. validate the command against current entity and trust heads;
4. construct, encrypt, and sign the event;
5. write the event blob, tree, and commit through Git's object plumbing;
6. advance the local replica ref with compare-and-swap `git update-ref`;
7. apply the event in one database transaction;
8. commit and release the lock.

Canonical ref installation happens before the database transaction. A crash
between steps 6 and 7 leaves a valid unapplied event, which the next invocation
replays. Unreferenced objects left by a crash before step 6 are harmless and may
later be pruned by Git. The reverse inconsistency—a committed database
transaction with no referenced event—cannot occur through Gremlin.

Gremlin does not override Git, SQLite, or the operating system's normal `fsync`
policy. Consequently it promises recoverability of whatever canonical refs the
filesystem reports after restart, not survival of the final acknowledged write
through arbitrary power loss. `gremlin doctor --repair` is the explicit local
recovery path: it validates canonical history, replaces the disposable cache,
repairs a missing or unsafe replica ID, removes abandoned staging refs and old
cache generations, quarantines malformed local checkpoints, and then rechecks
the result. It never invents missing canonical events or silently merges a trust
fork. Stale Gremlin ref lock files are removed only when they are at least five
minutes old and while the repository writer lock is held.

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
make the claim contested; every reader chooses the same provisional winner by
the lexicographically smallest stable `(identity fingerprint, agent ID)` pair
while retaining and reporting all contenders. The state is reported as
`contested-winner` or `contested-loser`; an uncontested lease is `active`. A
losing claimant cannot renew and must stop or wait for the winner to release or
expire.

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

The database stores its projection schema ID, repository ID, active epoch,
applied event IDs, projection revision, and canonical-ref fingerprint. At
startup Gremlin compares these with canonical storage. A clone with no database
creates and populates it automatically.

- An unchanged ref fingerprint reuses the existing projection.
- A fast-forward append whose new causal roots all follow the previously
  projected frontier validates and applies only the new events. Projection
  metadata records the prior Git tips and signed-event frontier needed to prove
  that this produces the same deterministic ordering as a complete replay.
- Deleted, rewound, divergent, malformed, or ambiguously ordered refs reject
  the incremental path and trigger deterministic replay from canonical history.
- An impossible frontier, wrong repository ID, failed integrity check, or
  incompatible projection causes the disposable cache to be rebuilt into a new
  file and atomically replaced.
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

- `metadata`: projection revision, visible-ref fingerprint, and event count.
- `applied_events`: event ID, trust basis, and actor.
- `conflicts`: unresolved sibling revisions.

### 10.2 Issues

- `issues`: title, Markdown body, workflow state, optional priority, timestamps,
  current revision, and the source branch, commit, and dirty-worktree flag
  captured at creation. It also records orthogonal archival state and logical
  removal tombstone metadata. An issue is Gremlin's only work-item type.
- `issue_comments` and `issue_resolutions`: discussion and resolution evidence.
- `issue_relations`: depends-on, duplicate-of, related-to, and references
  relationships. `blocked-by` is the user-facing synonym of `depends-on`, while
  `blocks` is normalized to inverse `depends-on` storage.
- `issue_tags`.
- `issue_claims`: advisory, expiring claims used by people and agents to avoid
  duplicate work. A claim owner is the pair of trusted identity fingerprint and
  agent ID.
- `issue_anchors`: portable file/snippet predicates checked at resolution.

Built-in workflow states are `backlog`, `ready`, `in_progress`, `blocked`,
`done`, and `cancelled`. The schema permits repository-defined states later.
Free-form tags such as `task`, `bug`, `documentation`, `review`, or `decision`
classify issues without creating parallel work-item hierarchies. Only the
configurable `health.decision_tag` (default `decision`, opt-out via
`gremlin config set health.decision_tag none`) participates in dependency-health
waiting-on-user checks alongside `health.user_wait_status` (default `blocked`).

Repository-level settings are stored as signed `config.set` data events carrying
both an envelope `schema` and a per-key `key_version` (projected into the
disposable `settings` table). Unknown `(key, key_version)` pairs fail closed on
replay; in role mode, configuration changes require an administrator.
Repositories using built-in defaults emit no `config.set` events.

Archival is reversible and orthogonal to workflow status. Only `done` or
`cancelled` issues may be archived, and normal list/search views omit them.
Reopening an issue clears its archival state. Logical removal is restricted to
unclaimed terminal issues and leaves only a minimal projection tombstone for
direct lookup; it is not secure erasure because signed canonical history
remains reachable through Git.

### 10.3 Coordination and references

- `references_index`: typed links from issues or documents to repository files,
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

`issue ready` returns `ready` issues whose blocking dependencies are `done` (and
not removed; `cancelled` prerequisites do not satisfy readiness) and which have
no uncontested live claim by another claimant. `issue claim` without an explicit
issue atomically chooses from the same ready query in the shared local
repository. Filters and ordering (`--sort updated|impact`) are explicit and
deterministic so racing local agents receive different work when enough ready
issues exist. `issue health` audits active (`ready`, `blocked`, `in_progress`)
dependency chains for dead ends, status/claim mismatches, and waiting-on-user
impact; `issue why ISSUE` explains why a specific issue is or is not eligible
for `issue ready`. Mutations evaluate newly introduced health findings before
committing according to `health.on_mutation` (`warn`, `off`, or `refuse` with
`--force`).

The optional `--limit N` is applied after excluding blocked and actively claimed
issues; it never loses result slots to unavailable work. Omitting the limit
returns every available issue.

Agent runtimes must not assume that exporting an environment variable in one
short-lived shell affects later commands. They should retain a stable ID in
per-agent session memory and either pass `--agent-id ID` or inject
`GREMLIN_AGENT_ID=ID` into each Gremlin child process. A globally shared local
preference is inappropriate because concurrent subagents would claim work as
the same agent.

### 10.4 Documents and virtual nodes

- `documents`: stored documents with a stable ID, virtual or repository-relative
  path, optional title, Markdown content, and current revision.
- `document_tags`.

Stored content has a virtual path such as `gremlin:/notes/release-check.md`.
Repository-backed content has a normalized reference such as
`repo:/docs/design.md`. A document record always preserves its path or virtual
node identity; content is not an anonymous Markdown blob.

Document-reference operands also accept `/plans/queue.md` as shorthand for
`gremlin:/plans/queue.md`. Exact stored IDs and paths take precedence. This is
lookup syntax, not an interpretation of absolute filenames supplied to `--file`
or of new document paths.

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

`gremlin grep [QUERY...]` searches every searchable entity and returns typed
results identifying an issue, document, secret metadata record, or reference.
`gremlin issue grep [QUERY...]` is exactly the same query engine with an issue
type filter; it is not a second search implementation. Both forms accept
filters such as `--tag`, `--tags`, `--status`, `--type`, and `--limit` where
applicable. `--tag` is repeatable and every supplied tag is required. `--tags`
accepts arbitrary parenthesized Boolean expressions over tag names using
case-insensitive `AND` and `OR`; `AND` binds more tightly than `OR`, and quoted
tag names may contain whitespace. Repeated `--tag` filters are ANDed with the
expression. A text query is optional when filters alone select the records.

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
directly by CLI options or JSON input. Markdown targets may append a terminal
line or line range and then a fragment, for example
`README.md:14-18#configuration`; path validation strips both suffixes before
checking the repository-relative file.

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

All issue-ingestion paths pass through one normalizer. Absolute paths rooted at
the current repository are first rewritten to repository-relative form.
Markdown link destinations are then treated as structured paths: POSIX,
Windows-drive, and UNC absolute paths outside the repository, plus any `..`
traversal, are rejected. Repository-relative source anchors also receive
containment and symlink checks.

Free prose receives a deliberately narrower check for unambiguous POSIX and
Windows-drive absolute paths. A standalone `/`, TeX commands such as `\cref`,
numeric separators such as `/166` or `/4,286,767`, explicit nearby JSON-pointer
or coordinate prose such as `/account` and `/rows/N`, and quoted compiler
diagnostics mentioning `../artifacts/...` are prose, not
source links, and are not rejected. Parent traversal and UNC paths remain
invalid when used as Markdown destinations. Machine-readable diagnostics let
an agent repair genuinely unsafe links without asking the user for routine
permission.

### 11.4 Creation granularity and compound-issue detection

Version 1 has no general `issue import PATH` command. Its meaning is too easy to
misread, and arbitrary Markdown does not provide a reliable issue boundary.

`gremlin issue add` creates exactly one issue. A body file or stdin supplies the
content of that one issue; it is never interpreted as a batch. Structured JSON
input to `issue add` must contain exactly one issue object. Arrays and
multi-document streams are rejected. Creation also captures the current source
branch when attached, exact `HEAD` commit when present, and whether tracked or
untracked work-in-progress changes are visible. These fields are provenance,
not a promise that the issue can reconstruct the worktree.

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
gremlin doctor [--pre-commit | --repair]
gremlin cache rebuild
gremlin config list
gremlin config get <key>
gremlin config set <key> <value>
gremlin config unset <key>
gremlin sync [--remote REMOTE]
gremlin sync pull|push [--remote REMOTE]
gremlin grep [QUERY...] [--type TYPE] [--tag TAG]... [--tags EXPR]
             [--include-archived | --archived-only] [--limit N]
gremlin serve [--port PORT] [--no-open]
gremlin serve --remove
gremlin serve --stop
gremlin tui [QUERY...] [--status STATUS] [--tag TAG]... [--tags EXPR]
             [--include-archived | --archived-only]

gremlin issue add [TITLE] [--status STATUS]
gremlin issue batch PATH [--force]
gremlin issue list [--status STATUS] [--tag TAG]... [--tags EXPR]
                   [--include-archived | --archived-only] [--limit N]
                   [--sort updated|impact]
gremlin issue ready [--tag TAG]... [--tags EXPR] [--limit N]
                    [--sort updated|impact]
gremlin issue show|edit <issue> [--force]
gremlin issue comment <issue> (--message TEXT | --file PATH)
gremlin issue claim [<issue>] [--for DURATION]
gremlin issue release <issue> [--force]
gremlin issue tag|untag <issue> <tag>... [--force]
gremlin issue link|unlink <issue> <relation> <target> [--force]
gremlin issue resolve <issue> [--force --reason TEXT]
gremlin issue reopen <issue> [--force]
gremlin issue archive [ISSUE...] [--status done|cancelled] [--before AGE|DATE]
                      [--dry-run]
gremlin issue unarchive <issue>...
gremlin issue remove <issue> --reason TEXT [--force]
gremlin issue lint <issue>
gremlin issue health [--tag TAG]... [--tags EXPR] [--severity error|warning]
                     [--include-archived] [--check]
gremlin issue why <issue>
gremlin issue grep [QUERY...] [--tag TAG]... [--tags EXPR] [--status STATUS]
                    [--include-archived | --archived-only] [--limit N]

gremlin tag list [--include-archived]
gremlin tag rename <old> <new> [--include-archived] [--force]
gremlin tag remove <tag> [--include-archived] [--force]

gremlin doc add|show|edit|move|remove
gremlin doc list [--tag TAG]... [--tags EXPR] [--limit N]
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
gremlin admin gc
gremlin admin anchor show
gremlin admin anchor accept --expected-anchored ID|none --reason TEXT

gremlin help [COMMAND...]
gremlin completions <shell>
gremlin schema [COMMAND...]
gremlin version
```

Global options are:

```text
--repo PATH                       # falls back to GREMLIN_REPO
--identity PATH
--agent-id ID                 # defaults to GREMLIN_AGENT_ID
--message-format human|short|json|json-lines
--json                            # shorthand for --message-format json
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

`issue create` aliases `issue add`; `issue get` and `issue view` alias `issue
show`; `issue update` aliases `issue edit`. Comments accept `--body` as a spelling
of `--message`, and claims accept `--ttl` as a spelling of `--for`. These are
visible semantic aliases, not deprecated compatibility commands. `--json` and
`--message-format` are mutually exclusive; `--format` belongs only to `export`.
Named and positional issue titles are also mutually exclusive, preventing an
extra bare tag from silently becoming an ignored title. Repeat `--tag` for
separate labels.

For `issue list` and `issue grep`, `--status open` selects `backlog`, `ready`,
`in_progress`, and `blocked`; it is not a writable workflow state. Archive and
tombstone visibility rules still apply. Usage errors show the active command's
grammar and help location, with targeted guidance for invalid command shapes.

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
JSON exports add an export format number, repository and trust identity,
projection revision, and an explicit `metadata-only` secret policy.

Every repository command checks locally visible Gremlin refs against the cached
projection fingerprint and replays only when canonical inputs changed.
`gremlin sync` is the only ordinary command that contacts a remote: with no
subcommand it performs pull then push, while `sync pull` and `sync push` expose
the halves for automation. The default remote is `origin`; no background or
implicit network synchronization occurs.

`sync pull` constructs the proposed state in a fresh temporary Git repository,
validates trust, rollback anchors, data replay, and leases there, then imports
only the verified objects under a unique local staging namespace. One
compare-and-swap ref transaction installs the exact validated
`refs/gremlin/*` set, including required deletions; a failed final projection
restores the previous canonical refs. `sync push` publishes local replica refs
with compare-and-swap behavior and never force-pushes trust or data refs. A
fresh ordinary clone can run `gremlin sync pull` to discover and bootstrap an
existing Gremlin repository without creating a new trust root.

### 13.0 Terminal interface

`gremlin tui` is a read-only Brick/Vty application in the existing executable.
It has a live search editor, Boolean tag editor, workflow/archive selectors,
issue list and scrollable Markdown/comments reader. It uses the web app's
charcoal/gold/teal palette and a single-pane mode on narrow terminals. The
default open filter includes backlog. A count makes the 500-result query bound
explicit; queries are parameterized, and no secret tables are read.

An asynchronous worker coalesces requests and ignores superseded replies.
Each data read opens the ordinary validated repository context and releases
its database connection and locks immediately; no lock survives a keystroke
wait. A two-second local ref-tip check triggers refreshes while retaining
selection and reader position. Startup reports repository/trust errors before
entering the alternate screen. Terminal state is restored on exit. Headings,
inline styles, code, quotes, lists, tables and links are rendered without HTML
or a shell pager, using cell-aware wrapping and filtering control characters
and bidi overrides from stored text. This is not a second canonical store or a
remote synchronization client. Mutations remain in the CLI/web UI for now.

### 13.1 Local web interface

`gremlin serve` registers the current repository with one background HTTP daemon
for the current operating-system user, then opens the system's default browser.
If no daemon exists, it starts one on a randomly selected loopback port. `--port`
requests a particular port only when starting a daemon; requesting a different
port while one is running is an error. `--no-open` prints the URL without
launching a browser. Running `serve` from another initialized repository adds it
to the same in-memory registry and browser UI. The repository switcher selects
which repository all relative UI routes address. Re-registering a logical
repository refreshes its checkout and identity association.

`gremlin serve --remove` unregisters the current repository without stopping the
daemon. `gremlin serve --stop` stops the daemon without requiring a repository.
The repository registry is intentionally scoped to a daemon lifetime; a later
daemon begins with the repository whose `serve` command launched it. Version 1
refuses non-loopback bind addresses.

The daemon counts active authenticated Server-Sent Events streams as attached
browser tabs. The count increases when a stream begins and decreases when it
disconnects. Once the count reaches zero, the daemon records that time; a newly
registered repository also refreshes the idle deadline. If no browser remains
attached for 15 minutes, the daemon gracefully shuts down. This prevents an
unobserved decrypted workspace service from remaining alive indefinitely.

Open pages update automatically after another local process changes visible
Gremlin refs, the projection, a claim lease, or a displayed repository Markdown
file. Native filesystem notifications advance process-local repository revision
counters, which one shared server-side watcher publishes about once per second.
The watcher reconciles ref tips and Markdown file stamps every 30 seconds to
recover missed events, and falls back to polling if native watching cannot start.
Markdown inventory discovery is cached; relevant file/directory events,
Git-ignore/index changes, and reconciliation invalidate the cache. Browser
tabs read the selected repository's in-memory revision through an authenticated
same-origin Server-Sent Events stream. A persistent stream sends revision IDs
and honors `Last-Event-ID` on reconnection. Selected-repository or registry
changes trigger a coalesced same-origin fetch of the current rendered page,
not a document reload; unrelated activity in another watched repository does
not trigger a refresh. This deliberately watches local state only. It does not
fetch, poll, or otherwise contact a Git remote.

Small, dependency-free JavaScript reconciles the existing DOM with that HTML.
Stable issue, comment, form and directory keys preserve node identity, collapsed
folders, the reading/scroll position, focused controls, text selections and
unfinished drafts. Browser-owned textarea state and pending form action IDs
are not overwritten by newly rendered templates. If a response becomes invalid
because the issue closes, is archived, or is removed, retain a nonempty draft
visibly but disable submission. Fetch failures leave the current page intact
and retry with bounded backoff; a back/forward-cache restore reconnects the
stream and catches up. This adds no alternate JSON view model or frontend
framework. Pages, links and forms carry an explicit repository selector so
selection cookies shared across tabs cannot redirect a refresh or user action
to another repository.

Native form submissions retain a same-origin `Origin` header via
`Referrer-Policy: same-origin`; off-origin referrers remain suppressed. The
server still requires the exact loopback origin and the form's CSRF token.

Validated leases are cached by ref/object ID and trust head. Disappeared refs are
removed from the cache, and expiry/current membership are checked on every read.
This optimization retains signature and authorization checks for all changed
objects, including released or expired leases. Issue-page claims and the
workspace sidebar share one lease snapshot per request. CLI commands reuse the
cache-authentication connection rather than opening and keying the same database
twice. Existing SQLCipher key encoding and all durable formats remain unchanged.

Each watched repository also retains an in-memory verified trust context keyed
by its Gremlin ref tips and local rollback-anchor digest. Requests with unchanged
keys reuse that context; a ref or anchor change performs normal trust and
rollback validation before replacing it. The SQLite projection follows the same
tip snapshot incrementally where safe. Consequently, ordinary page reads scale
with the small ref/frontier set rather than total event history, while daemon
startup, recovery, suspicious history changes, and explicit verification retain
the complete replay path.

Issue pages are bounded to 300 results with Previous/Next pagination rather
than silently hiding later workflow groups. A direct Backlog navigation item
and status-summary links select a workflow-specific view while preserving
search/tag filters; archived status links stay within the archive. Backlog is
also part of the default Open work scope.

The UI provides:

- an open-work-first repository workspace that groups issues by status, with
  live issue and claim counts;
- a text filter over issue titles, bodies, tags, and IDs, combined with
  clickable open-issue tag facets and open, all, and archived views; filters
  live in the address, and every count on a filtered page honors them;
- issue detail pages with claims, comments, relations shown by title and
  status, source anchors, and resolution context;
- a comment form after the discussion and a separately disclosed form to
  reject a non-terminal issue with a required explanation; a rejected
  submission re-renders the issue page with the unsent text and action ID;
- a documents page holding the persistent virtual document tree, with a
  rendered page for every Markdown document;
- a separate repository tree for tracked and unignored Markdown files, rendered
  read-only without exposing `.git`, `.gremlin`, symlink traversals, non-UTF-8
  data, or oversized files;
- a navigation drawer on narrow screens that works without JavaScript;
- unified and issue-only grep;
- secret names and descriptions, never secret values.

The reading surface follows the repository-local `dtt-book` typography: bundled
TeX Gyre Pagella for prose and headings, system sans-serif for controls, and a
native monospace stack only for code, paths, and identifiers. Markdown is parsed
server-side into an escaped, deliberately bounded HTML subset; user content is
never inserted as raw HTML and no third-party browser assets are loaded.
Paragraph line endings follow CommonMark: a single newline is a soft break, and
two trailing spaces or a trailing backslash make a hard break.
The first visit follows the operating-system color preference; a persisted
in-app control can then select light or dark explicitly. A small synchronous
script applies the saved choice before the first paint. The dark palette is
Roman and heroic without using pure black: charcoal surfaces, oxblood accents,
antique gold focus and warning details, and emerald/teal live and ready states.

The daemon generates independent random browser-authorization, control, and
CSRF tokens. Its reusable launch URL exchanges the browser token for an
`HttpOnly`, `SameSite=Strict` cookie and redirects to a clean URL. The selected
repository is stored in a second `HttpOnly`, same-site cookie. The port and
tokens are stored in `~/.gremlin/serve/daemon.json`, inside a mode-0700 directory
and in a mode-0600 file on POSIX systems; identities and decrypted repository
keys are never persisted there. CLI processes use the control token over
loopback to register, remove, inspect, or stop the daemon. Before sending that
token or repository metadata, a CLI sends a fresh nonce and verifies an
HMAC-SHA-256 challenge proof from the daemon. Control exchanges have a short
overall timeout and a bounded response size, so a stale or hostile listener on
the recorded port cannot indefinitely block a command or harvest credentials.

The server validates `Host`; browser writes additionally require an exact
same-origin `Origin` header and the per-process CSRF token. It sends a restrictive
Content Security Policy, embeds its assets, loads no third-party scripts, and
does not log query text or decrypted content. Private keys and repository keys
remain server-side and are never sent to the browser. A web comment is a signed
`issue.comment` carrying `origin: user`; rejection is one atomic signed
`issue.reject` event that both records the required user explanation and moves
the issue to `cancelled`. Web actions never identify as an agent and never renew
claim leases.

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
- A fresh synchronized clone builds `db.sqlite3` from reachable events on first
  use.
- `gremlin doctor` validates trust, signatures, encryption, the event graph,
  projection replay, and materialized conflicts. `doctor --pre-commit` uses the
  current projection when valid and additionally rejects staged `.gremlin`
  runtime files. `doctor --repair` exclusively cleans interrupted local state,
  reconstructs the disposable projection, and then performs the full checks.
- Optional hooks may run `gremlin doctor --pre-commit`, but correctness must not
  depend on hooks because Git does not clone hook configuration.
- `gremlin backup verify` first verifies the Git bundle, then imports it into a
  temporary repository, validates trust and claims, decrypts canonical data,
  and completes a fresh projection replay without changing the target refs.

Git object packs limit transfer cost. Deleting the worktree `.gremlin` directory
or running `git clean -x` loses only that worktree's cache; the next Gremlin
command rebuilds it from refs.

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
- Replay of an older trust state in a clone that has previously pinned a newer
  state, and accidental competing trust changes from local clones.

### 16.2 Not protected against

- Malware or another process with the user's permissions reading unlocked
  plaintext or the unencrypted default private key.
- A trusted identity intentionally disclosing data.
- Recovery of already shared history after revocation.
- Rollback on a new machine without an external anchor.
- Denial of service by deleting files, introducing conflicts, or withholding
  Git updates.
- Guaranteed persistence of the most recent acknowledged mutation across power
  loss beyond the durability guarantees already provided by Git, SQLite, the
  filesystem, and the operating system.
- Traffic analysis from Git metadata, file counts, actor fingerprints, event
  graph shape, and ciphertext sizes.
- Secure deletion from Git history or storage media.

Private payload padding may be considered later if event sizes reveal too much.
It is not a version-1 goal.

## 17. Migrations and compatibility

Canonical formats and database projections evolve separately. This is a small
compatibility guardrail, not a user-facing migration subsystem:

- Every trust state carries a signed protocol generation, minimum reader and
  writer levels, and sorted required feature names. Readers and writers fail
  before mutation when they cannot satisfy that contract.
- Trust requirements are monotonic. If a future signed transition activates a
  new protocol, its data frontier is the cutoff: old-protocol events outside
  that ancestor closure are rejected even when their key remains trusted.
- Every operation has an exact schema number. Known schemas reject unknown
  fields, and unknown required features fail closed.
- Database evolution changes the compiled projection schema ID. Because the
  database is disposable, Gremlin rebuilds it rather than carrying a general
  SQL migration framework.
- Canonical evolution emits newly versioned or superseding signed records; it
  never edits old signed events in place. Historical formats, once released,
  use explicit format dispatch rather than parser guessing.
- Crypto-suite replacement is a signed protocol change with new epochs.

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
- SQLCipher verification, wrong-key behavior, atomic key-rotation replacement,
  and rebuild after corruption.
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
- Web-daemon loopback enforcement, detached lifecycle, multi-repository
  registration and switching, authenticated control requests, browser presence
  accounting, idle shutdown, token exchange, Host/origin/CSRF validation, CSP
  headers, user-action provenance, and secret-value non-disclosure.
- Deinitialization dry runs, exact repository-ID confirmation, role checks,
  atomic namespace deletion, attached-worktree cleanup, unrelated ref and
  exclude preservation, remote/identity preservation, and resumption after ref
  deletion with only the local marker remaining.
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
- Reversible terminal-issue archival, explicit logical-removal tombstones, and
  repository-wide tag inventory, rename, and removal.
- Explicit structured issue batches with atomic graph validation.
- Documents, document tags, virtual nodes, and typed references.
- Compound-issue structural checks and the optional analyzer interface.
- Indexed unified/issue grep and machine-readable output.

### Stage 3: collaboration and lifecycle

- Trust additions, rotation, revocation frontier, optional role mode, and
  explicit rejection of unresolved trust forks.
- Rollback anchors and historical mode.
- Secret-value encryption and sanitized exports.
- Git-conflict diagnostics and recovery tests.
- Loopback, live-updating multi-repository web daemon with user comments and
  rejection.

### Stage 4: scale and portability

- Signed snapshots and retention policy; `admin gc` already performs verified
  Git object maintenance without changing canonical refs.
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
