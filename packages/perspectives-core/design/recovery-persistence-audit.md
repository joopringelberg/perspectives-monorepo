# Recovery and persistence audit

Status: source audit, limited automatic-copy improvement and proposed acceptance
tests; not a complete backup implementation.
No live installation, broker, restore, or desktop application was tested.

## Immediate findings

The desktop sidecar diagnostic also exposed a key ownership gap: MyContexts
currently writes installation values and Web Crypto keys in the frontend's
IndexedDB, while a Node PDR has a separate key-value implementation. A generic
Node serialization test did not preserve the synthetic non-extractable
CryptoKey as a CryptoKey. Do not store it as JSON or silently generate a
replacement. A native design must define how keys enter a protected platform
store, how the PDR obtains usable keys, and how recovery works on another
device. The current diagnostic deliberately accepts synthetic strings only.
Core key-value writes, deletes and clears now await their asynchronous
completion and propagate failures; this does not make the Node stub durable.
The Node runtime now has a key-value provider seam, selected before first
use; the sidecar exercises it with the synthetic-only adapter. This does not
provide native secret storage or move frontend installation values into the
sidecar.

An isolated macOS Keychain prototype stores the signing and transport JWKs in
one write-once entry and serves a host-selected account over dedicated child
process pipes. The Node prototype validates matching key pairs and imports
non-extractable private CryptoKeys; tests use synthetic keys and separate
temporary keychains, including a child restart and locked-keychain failure.
See the [desktop prototype](../../mycontexts-desktop/README.md#experimental-protected-identity-storage).
The test exercises the PDR's Node key-value seam with an in-memory metadata
stub; it is not integrated into installation or a running PDR, and is not a
hardware-backed-key claim: key material enters application memory. Production
access controls, process ownership, secure provisioning, other platforms and a
separate recovery/export workflow still require validation. Existing
non-extractable browser keys cannot simply be migrated without separately
available key material.

A native SQLite installation marker prototype records the user ID, device name
and installation phase with transactional writes. It is not integrated into
installation, does not contain credentials or PDR databases, and cannot prove
that a completed installation is recoverable. The standalone UI remains
blocked; see the [desktop prototype](../../mycontexts-desktop/README.md#installation-state-prototype).

The disposable desktop LevelDB adapter now supports existing-only opens, which
reject missing or empty databases instead of silently constructing a replacement.
It separately allows PouchDB to create dependent view indexes. Synthetic tests
exercise compiled-PDR access after process restart and selected revision,
deletion, attachment and view behavior. This is not a complete backend
contract, startup preflight, or proof of power-loss durability. Before using
such a mode for an installation, define which databases must already exist and
how installation, upgrades and recovery may explicitly create others; the
current PDR creates some stores lazily.

The diagnostic now requests synchronous LevelDB writes and guards selected
PouchDB callbacks against swallowed LevelDB read/write errors. It remains
unsuitable for production: the pinned adapter uses deprecated internals, and
other PouchDB error paths still require work. For example, its `allDocs`
implementation ignores errors while retrieving included document bodies.
Power-loss durability and cross-database consistency remain unproven.

1. A browser installation and its local recovery databases can be lost together
   when site storage is cleared. The management screen restores only the
   entities and models recovery databases, not a complete installation:
   [`Main.purs`](../src/core/Main.purs#L994),
   [`persistenceAPI.purs`](../src/core/persistence/persistenceAPI.purs#L323).
2. Automatic remote backup is optional, runs at startup and then every
   15 minutes while the runtime runs, and copies the ten inventoried databases
   sequentially. It does not include the browser key-value store. The four
   newly included stores can contain sensitive synchronization data and are
   copied to the already-configured remote server, subject to its database
   creation and access permissions. Individual database failures are logged
   and do not stop attempts for the other databases; the pass now reports an
   error if any copy fails. A successful pass is not recorded as a verified,
   consistent installation checkpoint.
   The initial dirty-resource flush now propagates errors and aborts the pass
   before database copying begins. The copy rejects PouchDB's per-document
   failures even when replication reports completion, and disables replication
   checkpoints so a later pass retries documents rejected by an earlier pass.
   This rescans source changes on each pass and may be expensive for large
   databases. It does not repair previously existing target corruption or
   prove that source and target are equivalent. Replication cancellation is
   not proof that every in-flight storage operation has stopped. The ordinary
   periodic flush still logs failures and leaves resources queued for retry. This stricter prerequisite
   does not stop concurrent writers or make the subsequent copy consistent.
   See [`Main.purs`](../src/core/Main.purs#L216) and
   [`backupUserDatabases`](../src/core/Main.purs#L511).
3. The local/remote CouchDB move copies eight databases, including causal and
   quarantine state, but not pending transactions or peer-delivery knowledge.
   The IndexedDB key-value store remains local. This is a migration path, not
   proof of a complete backup. See
   [`moveDataToRemote` / `moveDataToLocal`](../src/core/computedValues/couchdbExternalFunctions.purs#L1373).
4. Private keys used by the runtime are stored as non-extractable CryptoKeys.
   A database copy cannot simply export them. On the generated-key path the
   exported JWK keypair is also written to the key-value store under `keyPair`
   and passed to the installation UI for download; on the supplied-key path
   the code does not write that keypair entry. Both paths require an explicit
   security and recovery review. Establish whether a separate key file is
   available before promising recovery. Do not silently rotate keys.
   See [`configureInstallation.tsx`](../../mycontexts/src/configureInstallation.tsx#L290)
   and [`authenticate.purs`](../src/core/authentication/authenticate.purs#L178).
5. A consistent old snapshot is not by itself a safe restore-and-continue
   protocol: counters can be reused after restore. The current design forbids
   two live copies and records unresolved counter-reuse risk in
   [`delta-ordering.md`](../docsources/delta-ordering.md#L1147) and
   [issue I-15](../docsources/delta-ordering.md#L1663). Do not prescribe nonce
   rotation as a complete fix without proving resource-version and causal
   counter behavior with peers.

## Inventory

Database names below are prefixed by `systemIdentifier`, assembled by MyContexts
from the Perspectives user ID and device name
([`installationData.tsx`](../../mycontexts/src/installationData.tsx#L5)).
This is a minimum source inventory, not evidence that no other installation or
model-specific data exists.

| Suffix | Purpose / evidence | Automatic backup | Move local/remote |
|---|---|---:|---:|
| `_entities` | Context and role instances | Yes | Yes |
| `_models` | Compiled models and associated attachments | Yes | Yes |
| `_invertedqueries` | Inverted query data | Yes | Yes |
| `_post` | Outgoing messages awaiting broker receipts | Yes | Yes |
| `_deltastore` | Retained deltas and reconstruction history | Yes | Yes |
| `_resourceversions` | Resource version counters | Yes | Yes |
| `_pendingtransactions` | Blocked/failed incoming transactions, persisted before acknowledgement | Yes | No |
| `_peerdelivery` | Peer delivery knowledge | Yes | No |
| `_causal` | Installation identity and causal clocks | Yes | Yes |
| `_quarantinedtransactions` | Transactions held for incompatible causal epochs | Yes | Yes |

Names and roles: [`persistent.purs`](../src/core/instancePersistance/persistent.purs#L120),
[`deltaStore.purs`](../src/core/persistence/deltaStore.purs#L81),
[`resourceVersionStore.purs`](../src/core/persistence/resourceVersionStore.purs#L79),
[`pendingTransactionStore.purs`](../src/core/persistence/pendingTransactionStore.purs#L23),
[`peerDeliveryStore.purs`](../src/core/persistence/peerDeliveryStore.purs#L60),
[`causalStore.purs`](../src/core/persistence/causalStore.purs#L35),
and [`quarantineStore.purs`](../src/core/persistence/quarantineStore.purs#L29).

The automatic-copy coverage test replicates synthetic documents between isolated
in-memory PouchDB databases. It does not validate remote CouchDB permissions,
cross-store consistency, attachments, key recovery or restore-and-continue.

## Snapshot boundary and restored writers

The transaction ownership flag is not a snapshot barrier. Besides the
transaction runner, the runtime has independent persistence and synchronization
work:

* The periodic dirty-resource flush runs independently in
  [`Main.purs`](../src/core/Main.purs#L494). Transaction settlement can also
  enqueue work to run after its owning transaction.
* Incoming-message processing settles and retries pending records outside the
  ordinary transaction; broker receipts also delete outbox documents directly.
  See [`incomingPost.purs`](../src/core/amqpTransport/incomingPost.purs#L96)
  and [`incomingPost.purs`](../src/core/sync/incomingPost.purs#L57).
* Peer-delivery records are updated separately after an outbox packet is
  persisted ([`peerDeliveryStore.purs`](../src/core/persistence/peerDeliveryStore.purs#L139)).
  Model loading, upgrades, direct database operations and frontend key-value
  writes must also be stopped or accounted for.

The timed-transaction dispatcher now tracks its child fibers, including
unkeyed settled continuations, and can stop them after the dispatcher itself
has stopped. Focused tests cover child completion/failure, cancellation during
child registration and stopping the dispatcher before its children. Both test
PDR scaffold constructors retain the dispatcher and JIT-loader handles for
their own shutdown routines. This is not a production shutdown contract:
production startup still discards its dispatcher and other long-running fiber handles;
API request children, network and persistence work remain outside this
partial mechanism. A removed full-PDR scaffold shutdown test never passed, which
was a fault of the test. Its time limit stopped the PDR's background services
while the installation itself carried on. The next request for a model then waited
for a loader that no longer ran, and Node ended with exit code 0 because nothing
else was pending. Delaying the model repository beyond the time limit reproduced
this exactly; repeated installations in the desktop host did not stall. A time
limit around PDR startup must therefore end the whole process.
The deterministic runtime lifecycle harness now starts the local timed,
persistence, integrity and JIT-loader services against a bare state and stops
them without `setupUser`, model requests or broker startup. It checks that
tracked timed children are empty after shutdown. This provides a bounded
service-lifecycle test without the full-installation JIT dependency; it does
not exercise production startup, API/network services, or safe draining of
active writes.

The first desktop snapshot design should use a **verified offline boundary**
rather than assuming that a live transaction lock covers these writers: prevent
new requests and network admission, finish or safely retain in-flight work,
strictly flush dirty resources, stop and join every database and key-value
writer, and close their handles. Hold an installation-wide exclusive lease
through capture, including all cooperating processes and frontend writers.
Only after verifying these conditions may an implementation copy a complete
inventory and publish a checkpoint. Crash recovery and durable shutdown
evidence, non-cooperating writers, storage flush guarantees, and secure key
capture remain to be designed and tested. An unexpected process exit or
acquiring the existing diagnostic lease alone does not establish this boundary.
The persistence API now has a retryable operation for closing cached database
connectors after their users have stopped. It removes successfully closed
connectors and reports failures, leaving failed connectors available for retry.
It is not wired to runtime shutdown, does not stop or exclude writers, and
does not establish storage durability or close handles opened outside the cache.
The desktop installation-store prototype now records runtime-start and
clean-shutdown states and refuses snapshot eligibility after interruption.
It can also persistently mark a restored installation as requiring
reconciliation, or create a new restored marker with that block set in its
initial transaction. Neither mechanism is connected to the PDR, its processes,
backup or restore; a copied clean marker is not automatically recognized as
a restore. See the [desktop prototype](../../mycontexts-desktop/README.md#installation-state-prototype).
No snapshot mechanism is implemented yet.

The prototype can permanently retire a clean local writer and keeps it blocked
across reopen. This is not a distributed fence: an older copy of the marker
can still start, as a synthetic test demonstrates. Retirement does not close
the writer threads or recover later state and must not release a restored
writer. It is not connected to the desktop application.

The synthetic counter test in [`causalSync.purs`](../test/causalSync.purs)
models rollback of a role clock and resource version after later writes. Without
rotation, the next causal dot and resource version repeat; with a new
installation identity, the causal actor changes but the resource version still
repeats. This characterizes the local hazard, not a complete restore or peer
convergence test. Restored installations must remain unable to write until a
reconciliation protocol covers both counters, pending/outbox state and peers
that observed later writes. A strict resource flush alone is not that protocol.

### Current milestone blockers and next steps

The [desktop milestone plan](../../mycontexts-desktop/PLAN.md) determines the order
of work. Recovery after loss (M7) is described in [recovery](../docsources/recovery.md). The list
below records the requirements as they were before that;
shutdown and backup are covered by M3 and M5.

The native marker now supplies clean-shutdown, restored-profile and local
retirement guards, and the synthetic fixture exercises all ten inventoried
stores. None controls the running desktop PDR. Completing this milestone still
requires, in order:

1. Design the user-directed takeover decision as a Perspectives context shared
   with the relevant peers. A copied checkpoint cannot fence another copy;
   specify how devices discover and validate a decision, handle concurrent
   takeovers, and preserve changes from an offline superseded writer. Do not
   assume ordinary eventual context synchronization supplies instantaneous
   exclusive authority or proves all peers have received the decision.
2. Connect the desktop host and sidecar to an installation-wide lease and
   implement a complete shutdown: stop request and network admission, finish or
   retain in-flight work, stop and join every writer including child fibers,
   strictly flush dirty data and keys, then close and verify all handles. Do
   not record clean shutdown if any step fails or is unverified.
3. Implement an isolated, complete snapshot and restore with protected key
   recovery and an unpublished staging state. Verify failures and process
   interruptions cannot publish a partial checkpoint or start a restored
   installation.
4. Implement the chosen fencing protocol and an authoritative retained-history
   and delivery-state reconciliation protocol. Prove with peers that restoring
   an old checkpoint cannot reuse resource versions or causal dots, lose later
   writes, replay unsafe outbox state, or permit two active writers. Only then
   consider releasing the persistent reconciliation block.

The user, rather than a centralized service, is intended to choose the
replacement writer. Its decision and necessary evidence must survive outside
the restored checkpoint. Reconciliation must discover and recover later writes
and delivery state for every relevant resource and causal actor, not just peers
currently online or history that may have been pruned. Merely raising counters
to observed maxima does not reconstruct missing effects or settle outstanding
messages. Before releasing the write block, the protocol must explicitly
address an old offline writer, required effects, outbox and pending
transactions, and future counter allocations. It must either prevent
conflicting writes or preserve and resolve them; ordinary context propagation
alone does not provide an instantaneous fence. This protocol does not exist yet.

### Multiple installations and peer history

The AMQP sender publishes once to a Perspectives user's topic; the consumer
subscribes with that user's topic and the current installation's queue name
([`deltas.purs`](../src/core/sync/deltas.purs#L184),
[`incomingPost.purs`](../src/core/amqpTransport/incomingPost.purs#L249)).
Distinct queues bound to the same topic are the intended fan-out mechanism.
Peer delivery knowledge is keyed by user and resource, not by installation;
queued-to-user is not proof that each installation received or applied a
message. Queue creation for every subsequent installation and end-to-end
multi-installation recovery remain to be verified against a real broker.
The in-process stub tests only live subscribers: it is not a durable broker
and does not test offline retention, queue overflow or real acknowledgements.

Messages sent by peers can reach multiple queues, but local-only changes are
not thereby shared. Moreover, history requests are triggered by detected gaps,
address the author, and do not request the user's own transactions. They
cannot discover all missing data after restoring an old checkpoint, and a
peer cannot return history it never received or no longer retains. A bounded
batch now backs off only pending records whose current window was requested; a single
record with more than 100 gaps rotates through them on repeated requests, even
without a response. Proactive inventory, fallback to suitable peers, local-only
data, and outbox reconciliation remain open.

As a first discovery building block, `queuedPeerInventoryPage` reads a peer's
recorded per-resource delivery bounds in pages of at most 100 records and
fails on malformed records and cursors. It isolates destinations using the
same keys as existing delivery knowledge and does not skip the next record if
the cursor record disappears. The bound is on the number of documents, not
their byte size. This is a local read, not a network protocol: it has no
caller, authentication or stable cross-store snapshot. Records can change
between pages, so reaching the end does not prove a complete inventory. Its
versions mean "queued at least once", not received, retained, complete or
applied. A forgotten delivery record or an offline peer can leave the result
incomplete, and equal versions do not rule out conflicting content. No recovery
or activation decision may be based on this inventory alone.

### User-directed recovery context (design, not implemented)

> M7 implements recovery with a signed decision between PDRs instead of this context; see
> [recovery](../docsources/recovery.md). The context below could still be added on top of it.

The proposed register is an ordinary Perspectives context, with the owner as
the decision maker and explicitly selected peers able to retain and exchange
the parts of it needed for recovery. It should represent an installation
identity separately from its physical device, and record user-authorized
takeover decisions and their predecessors. The design must specify which
roles may consult, retain and update each item; sharing recovery metadata must
not disclose unrelated private data or broaden access to recovered history.

A restored copy must discover the context from outside its old snapshot,
retrieve newer decisions and recovery evidence, and remain write-blocked while
its takeover is reconciled. The context itself must not be the only copy of
the information needed to find and restore it. History discovery should
compare state with authorized, available peers, with explicit incomplete
results if a needed peer or history is unavailable. An offline old writer
may act before learning of the takeover, and two user decisions may be
concurrent: propagation alone resolves neither case. When the old writer's
unshared changes are available, retain them and provide an explicit
reconciliation path instead of silently discarding them. The protocol and
model have not yet been specified or tested end to end.

Before implementing an activation protocol, its offline contract must be
decided: an unreachable old copy cannot be stopped from making local edits
by any context or decision stored elsewhere. A distributed protocol can make
participating peers reject a superseded writer once they have verified the
takeover, but those peers must learn and enforce the decision; unavailable,
unaware or incompatible peers cannot provide that guarantee. An alternative
is to allow offline divergent writes and explicitly reconcile them later,
which is a different behavior from exclusive-writer fencing. In either case,
the protocol must specify the required witnesses, their discovery and durable
acknowledgments, and what happens if they or needed history are unavailable.
Until that contract is specified and implemented, the conservative default is
to keep the restored installation write-blocked if required evidence is
unavailable; this is not permission to discard changes or bypass the gate.

Additional recovery domains:

* **Key-value store:** installation identity, device, endpoint and credentials,
  completion/version markers, CryptoKeys and, on the generated-key path,
  exported JWKs. Review other `idb-keyval` keys
  and distinguish essential state from preferences before specifying an export.
  The current system can also hold a downloaded/generated keypair separately.
* **Attachments:** preserve bytes, content types and the document revision
  relationship; model artifacts are not necessarily recoverable from document
  JSON alone. Inventory external files and access rights separately.
* **Remote resources:** broker inbox, remote CouchDB/repository data and file
  services are not represented by a local database export. Their independent
  retention, ownership, credentials and recovery procedures remain to be audited.
* **Caches/indexes:** identify which can be rebuilt and prove the rebuild; until
  then include them rather than assuming they are disposable.

The test snapshot harness is useful starting material, not a production backup:
[`PDRInstance.js`](../test/layertests/PDRInstance.js) now dumps ten in-memory
databases and exports synthetic test keys. It invalidates an old completion
marker before rewriting, checks its versioned test identity and refuses missing
keys or reported document errors. Legacy six-database fixtures remain readable
for existing tests; they are incomplete and must not be used to establish
synchronization recovery. The harness does not quiesce writers, capture
tombstones or conflict branches, preserve revision metadata or protect keys.
Its restore is not atomic; it may leave test databases partially populated on
failure. These tests establish neither production snapshot consistency nor safe
peer continuity. Do not commit snapshots or real installation data.

## Contract for a first recovery implementation

* Capture a **consistent cut across stores**: stop or coordinate writers,
  flush dirty resources and in-flight work, and either capture all required
  stores at a common boundary or fail without publishing a usable checkpoint.
  Sequential replication while mutations continue is not sufficient evidence.
* Version the manifest and record the installation identity, schema/runtime
  versions, included databases, document/attachment inventories and integrity
  information. Clearly distinguish complete, failed and interrupted backups.
* Store a protected copy outside the browser profile/device failure domain.
  Define encryption, key recovery, access control, retention, deletion and
  user-visible backup status before using real data. Never log secrets.
* Resolve the non-extractable-key problem explicitly: support restoration from
  a separately protected existing key file or design a future key-backup
  workflow. A missing key must be reported, not silently replaced.
* Restore into a new isolated target, validate before activation, prevent a
  second live writer, and preserve the original until the restored instance
  passes checks. Define how to reconcile with peers and broker state. Block
  restore-and-write until the counter-reuse problem is addressed.
* Do not promise zero data loss: define a recovery-point objective and make
  the last verified backup time and errors visible.

## Acceptance tests

Use synthetic accounts and a separate broker/database namespace. No test may
clear a real browser profile, delete another installation or upload real data.

1. **Complete clean restore:** create entities, models with binary attachments,
   pending, quarantined and unsent transactions, peer-delivery, delta,
   resource-version and causal records. Capture; restore on a clean target
   using the protected key material; compare IDs, content, attachment bytes,
   relevant queries, identity and all recorded sync state.
2. **Consistency and failure:** attempt capture while writes, pending settlement
   and outbox changes occur. A published checkpoint must match a documented
   boundary. Inject failure for each database, attachment and final manifest;
   no partial snapshot may be reported or activated as complete.
3. **Recovery after storage loss:** remove only the synthetic source profile,
   restore on a clean target, restart twice, and prove that data and identity
   survive. Missing/corrupt backup, missing key and incompatible versions
   produce explicit actionable failures without altering the source.
4. **Peer continuity:** with two test peers, restore an older checkpoint after
   subsequent writes and deliveries; exercise pending retry, outbox replay,
   duplicate messages and history repair. Verify convergence and no reused
   resource/causal counters before allowing new writes. Test prevention of two
   simultaneously active copies.
5. **Backend contract:** run the same suite against the existing PouchDB
   implementation and any candidate adapter. Include missing versus deleted
   documents, revision conflicts, strict conditional writes, last-writer-wins
   writes, range/view results, attachments, crash/reopen and explicit errors.
   [`addDocument`](../src/core/persistence/persistenceAPI.purs#L419) resolves
   conflicts differently from the strict
   [`putDocumentWithAttachments`](../src/core/persistence/persistenceAPI.purs#L452);
   an adapter must not conflate the two.

## Recommended implementation order

1. Resolve snapshot consistency and restored-writer identity/counter semantics.
2. Add a complete, versioned inventory and shared contract tests around the
   existing PouchDB implementation, including explicit key recovery.
3. Implement independent backup, isolated restore and visible verification.
4. Only then evaluate another local backend or cloud backup adapter against
   the same tests. Keep local persistence, remote publication and transport
   interfaces separate; do not require a database replacement for desktop.
