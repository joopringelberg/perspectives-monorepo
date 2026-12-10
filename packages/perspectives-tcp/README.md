# perspectives-tcp

**Transaction Collection Point (TCP)** for the Perspectives Distributed Runtime.

The TCP is a Node.js server application that receives Perspectives transactions over RabbitMQ (AMQP) and stores the data in a relational database. The resulting database can be queried with any standard reporting tool (Power BI, Metabase, Grafana, etc.).

> **Compatibility:** The TCP can now decrypt current encrypted transaction
> envelopes and validate supported delta metadata. It applies supported
> projections atomically per message, tracks resource versions, and applies
> property checkpoints and subsequent property operations to its best-effort
> projection. It does not authenticate supplied checkpoint evidence or provide
> PDR-equivalent replication.

## Modern transaction migration

### History

Before this migration work, the latest package change in the monorepo history
was
[`ec78d505`](https://github.com/joopringelberg/perspectives-monorepo/commit/ec78d50551669f7819ca8a0afbfc118350ffb5dd)
on 2026-09-04 (UTC); it added `transportKey` to the TCP's public-key type,
but did not implement decryption. The latest processor change was
[`869ebbaf`](https://github.com/joopringelberg/perspectives-monorepo/commit/869ebbaf38)
on 2026-04-07, excluding view-only filler-chain columns from property updates.
The later [`b8b48afe`](https://github.com/joopringelberg/perspectives-monorepo/commit/b8b48afec35b516b44ee77846e77521bff8c5f4d)
on that date added SQL schema migration.

Since then, the PDR introduced encrypted AMQP payloads
([`21f62845`](https://github.com/joopringelberg/perspectives-monorepo/commit/21f62845f6)),
delta versioning ([`656d6b61`](https://github.com/joopringelberg/perspectives-monorepo/commit/656d6b6105)),
signed property checkpoints ([`87d5451f`](https://github.com/joopringelberg/perspectives-monorepo/commit/87d5451faf)),
and format 5, provenance and universe epochs
([`69f74c05`](https://github.com/joopringelberg/perspectives-monorepo/commit/69f74c05db3f0899812e50322efa21329eabcb12)).
Subsequent work added signed reader/transaction metadata, stricter replay and
property authority bundles. The current protocol and receiver rules are
described in [delta ordering](../perspectives-core/docsources/delta-ordering.md).

### Compatibility and trust boundary

* The PDR sends an `EncryptedTransactionForPeer`, not the plaintext
  `TransactionForPeer` assumed by [`tcp.ts`](src/tcp.ts). It encrypts the
  serialized transaction using AES-GCM and wraps the content key for each
  recipient using RSA-OAEP. A recipient without a transport public key is
  omitted from delivery ([sender](../perspectives-core/src/core/sync/deltas.purs),
  [crypto](../perspectives-core/src/core/authentication/authenticate.js)).
  Each TCP has a distinct Onlooker/User transport identity. Configure its
  unschemed identifier as `transport.recipientId`; the responsible operator
  must make the matching transport public key visible to senders through the
  applicable model perspectives. A queue CUID alone is not sufficient.
* The TCP reads the corresponding private RSA JWK from `transport.privateKeyFiles`.
  Paths are resolved relative to the config file. Keep the file owner-readable
  only and out of version control. The operator provisions the matching public
  JWK on the Onlooker identity. During rotation, add the new private-key file
  while retaining old keys until messages encrypted to the old public key are
  no longer in flight. Configure the active `universeEpoch` and `causalEpoch`;
  messages from other epochs are rejected.
* The decrypted envelope includes `universeEpoch` and `causalEpoch`. Ordinary
  deltas use format 5 with an explicit `deltaFamily`, signed universe and reader
  markers, resource versions, and role causal metadata. The TCP checks supported
  families, reader versions and epoch markers, and removes type-version suffixes
  before matching configured tables; for ordinary deltas it also checks that
  the causal actor identifier matches the declared author field. It validates
  required family fields, operation variants and checkpoint structure, without
  authenticating supplied evidence. Format-3 property checkpoints establish
  the supplied property state, which later add/remove operations update. The TCP trusts
  the supplied transaction state rather than relying on independent
  verification of delta signatures, checkpoint certificates/winners, or
  property authorization evidence. The optional `verifySignatures` setting can
  check supplied signatures, but does not establish publisher identity or
  change this trust contract. Structural and protocol validation remains
  necessary so malformed or unsupported data is rejected rather than
  misinterpreted. See
  [versioned deltas](../perspectives-core/src/core/sync/versionedDelta.purs)
  and [the receiver algorithm](../perspectives-core/docsources/delta-ordering.md#42-processing-sequence).
* [`processTransaction`](src/transaction/processor.ts) rejects malformed or
  unsupported deltas. SQL writes for a delivered message are applied in one
  database transaction; a failure rolls the projection back and nacks the
  AMQP message without requeue. Set `rabbitmq.deadLetterExchange` to retain
  rejected messages (and optionally set `deadLetterRoutingKey`). This does not
  make message delivery and SQL persistence distributed-transaction atomic.
* The TCP is deliberately a **best-effort projection** of received data, not a
  PDR replica: it does not request history or reconstruct data missed before it
  started or while it was unavailable. The SQL output represents received
  claims, not independently authorized or complete Universe state.
* The TCP keeps an internal `perspectives_tcp_resource_versions` table and
  tracks the highest projected version and known property values per universe
  epoch and resource key. Startup adds the nullable `property_values` column to
  an existing versions table.
  The `perspectives_tcp_processed_messages` table stores SHA-256 digests of
  committed encrypted message bodies; retain it with the projection state.
  Delivery handling, including local retries, is serialized within one
  process. Run only one TCP consumer against a given projection database;
  this local serialization is not a distributed lock. Version filtering
  prevents straightforward duplicate and stale redelivery, but does not
  implement PDR conflict resolution, detect every missing version, or recover
  messages that never reached the TCP.
* The TCP accepts the data publishers send; it does not enforce PDR property
  authorization. It may therefore ignore **property authorization provenance**
  and authority evidence for reporting. In a PDR, the signed witness and associated
  construction/binding evidence participate in authorization
  ([authorization](../perspectives-core/src/core/typeChecking/authorization.purs),
  [evidence collection](../perspectives-core/src/core/sync/deltas.purs)).
  Sender-side filtering still determines what the TCP receives. The TCP must
  not remove or rewrite provenance or authority evidence in sender output:
  provenance is inside the signed delta, and the same records may be needed by
  PDR peers.
* Ignoring provenance is not a substitute for transport protection,
  publisher authentication, or access control. Under the agreed
  gullible-receiver contract, the TCP accepts supplied publisher claims and
  does not establish publisher identity; transport encryption only protects
  delivery to the intended recipient. Restrict broker access and treat SQL
  rows as unverified claims. The optional `verifySignatures` setting is not an
  identity or authorization boundary. Protect the TCP private key, broker,
  reporting database and logs.

### Implementation status and remaining work

1. **Provision and decrypt (implemented).** Configure the Onlooker identifier,
   expected epochs and one or more RSA private JWK files. The TCP decrypts the
   AES-GCM/RSA-OAEP envelope, checks matching outer/inner metadata and epochs,
   and ignores encrypted history requests. Retaining previous private keys
   supports in-flight messages during operator-managed rotation.
2. **Validate protocol structure (implemented for supported families).** The parser requires
   current format/family markers, supported reader versions, matching universe
   and causal epochs, resource metadata, a structurally valid causal stamp,
   required family fields and supported operations. Checkpoint markers are
   checked structurally, but supplied winner/signature evidence is not
   independently verified. Unsupported or malformed data is rejected rather
   than silently misinterpreted.
3. **Apply the trust contract (documented).** The TCP intentionally accepts
   publisher claims and does not authenticate publisher identity or enforce
   PDR property authorization. Correct projection does not depend on
   independent verification of delta signatures, checkpoint certificates or
   winners, or property authorization evidence. Restrict broker access and
   treat SQL rows as unverified claims.
4. **Build the best-effort projection (partially implemented).** The TCP maps
   configured delta operations into SQL, persists the highest projected
   resource version and current property value sets, skips duplicates/stale
   versions, and applies each message atomically. A format-3 checkpoint replaces
   the known property state; subsequent add/remove/delete operations update
   that state. Configured SQL columns are scalar: a multi-valued property that
   matches a column is rejected instead of being silently truncated. Message
   handling is serialized within one TCP process. This does not provide
   distributed locking, PDR conflict resolution, or complete gap detection. Do
   not claim PDR convergence, full history, or repair of data not delivered.
5. **Make failures observable (partially implemented).** SQL failures roll
   back and receive bounded local retries; malformed/permanent failures reject
   immediately, and exhausted retries reject without requeue. The exact-body
   ledger and resource versions are committed atomically with projection.
   Configure a working `rabbitmq.deadLetterExchange` route to retain rejects.
   Operational metrics, built-in replay and live broker recovery tests remain
   absent.
6. **Test projection against the PDR (partially implemented).** The built-in Node tests
   cover envelope decryption, epoch checks, rotation fallback, history-request
   handling, basic delta parsing, SQL rollback, and duplicate/stale resource
   versions. They also cover commit/redelivery idempotency with retained
   adapter state, rollback followed by retry, acknowledgement uncertainty,
   bounded retry, permanent rejection and DLX queue arguments. A fixture
   generated by the PDR's property-history compaction
   verifies that supplied checkpoint state is projected and subsequent
   remove/add operations update it correctly. Add fixtures for other
   delta-family variants and missing-version handling. Tests with a real
   database across process restart and a live RabbitMQ broker are still needed.
   Checkpoint tests verify projection semantics, not certificates or winner
   authenticity.
   Compare only the documented best-effort projection, not full replica state.

### What the best-effort projection does not provide (item 4)

The existing projection, version tracking, property-state handling and
per-message SQL transaction are useful guarantees, but they have limits:

1. **No backfill or history repair.** The TCP never requests missing history
   from peers. Data that predates its subscription, or otherwise never reaches
   its queue, is not reconstructed. Downtime alone does not necessarily lose
   messages: an existing durable queue can retain messages for later delivery,
   subject to broker durability, retention and publisher settings.
2. **No complete gap detection.** In
   [`processTransaction`](src/transaction/processor.ts), the version filter
   skips versions less than or equal to the highest projected resource
   version. If version 7 arrives before versions 5 and 6, it does not report
   those missing versions. If version 6 arrives afterwards, it is skipped
   even though its changes were never applied. Version tracking is not proof
   of complete history.
3. **No PDR conflict resolution.** The TCP does not perform PDR causal merging
   or checkpoint-winner selection. It accepts supplied checkpoint state and
   filters operations by resource version. Concurrent or out-of-order
   deliveries are therefore not guaranteed to converge to the PDR's state.
4. **No distributed locking.** Serialization protects one TCP process only.
   Multiple consumers writing to the same projection database can race
   between reading and updating resource versions. Only one consumer may
   write to a given projection database.
5. **Scalar columns only.** A multi-valued property matching a configured
   column rejects the entire message rather than being truncated. Supporting
   such properties would require an explicit representation, such as a
   separate property-values table.
6. **Received claims, not independently verified state.** Checkpoint evidence
   and property authorization are not independently authenticated. This is
   the intentional trust contract described above, not a promise that SQL
   rows represent authoritative Universe state.

These limitations distinguish the reporting projection from a PDR replica.
History repair, convergence and independent authorization must not be inferred
from successful SQL projection.

### Failure recovery: crash windows and poison messages (item 5)

The current [`AMQPClient`](src/amqp/client.ts) first awaits message processing
(including SQL commit), then acknowledges the message to RabbitMQ:

```text
process message and commit SQL
acknowledge delivery to RabbitMQ
```

Those operations are not one atomic transaction. If the process crashes or the
connection drops after SQL commit but before the broker receives the
acknowledgement, RabbitMQ can redeliver an already-committed message. Resource
versions are intended to suppress duplicate projection, and their updates
share the SQL transaction with projection writes. This is an existing
mitigation. The TCP additionally writes the SHA-256 digest of the exact
encrypted broker body to `perspectives_tcp_processed_messages` in the same SQL
transaction as projection. A redelivery after commit is therefore skipped
without changing SQL, including empty transactions. If failure occurs before
SQL commit, both the projection and ledger insert roll back and a retry can
apply the message. An acknowledgement error is treated as an unknown outcome;
the consumer leaves the delivery unsettled for broker redelivery rather than
trying to settle it on a potentially replaced channel.
The ledger stores hashes, not message bodies, and is intentionally retained
with the projection database; dropping it is not part of routine cleanup.

A **poison message** is one that will keep failing without intervention, for
example malformed data, an unsupported operation, or a multi-valued property
mapped to a scalar column. The consumer immediately rejects explicitly
permanent format/decryption/projection errors without requeue. Other handler
and SQL errors are treated as transient and retried locally up to
`rabbitmq.maxProcessingAttempts` (default 3 total attempts), waiting
`rabbitmq.processingRetryDelayMs` (default 1000 ms, doubled per retry and
capped at 30 seconds). After exhaustion, the delivery is rejected without
requeue to avoid an endless retry loop. This policy bounds attempts per
delivery; a broker redelivery after a connection loss starts a new bounded
attempt sequence.

* **Retention remains an operator responsibility.** Without a working dead-letter route (configured
  here or by broker policy), a rejected message can be discarded. The error
  is logged, but a log is not a retained payload that can be recovered.
  Configuring an exchange alone is not enough: it needs a durable bound queue,
  permissions, and a retention/monitoring policy. Inspect `x-death` metadata
  and TCP logs together when diagnosing rejected deliveries.
* **No dedicated operational monitoring.** Retry, terminal rejection and
  acknowledgement-uncertainty events are logged, but there are no built-in
  metrics or alerts for dead-letter accumulation or recovery progress.
* **No built-in replay workflow.** After correcting a schema, configuration
  or implementation problem, operators have no TCP tooling to inspect and
  safely replay retained messages. Later projected resource versions may
  cause replayed older operations to be skipped, so simply resending them is
  not necessarily a repair.

**Operational procedure:** bind the configured dead-letter exchange and
routing key to a durable quarantine queue; configure broker-side retention,
access controls and alerts, and verify this route before production. Do not
bind the quarantine queue back to the source queue. For a poison message,
retain its exact body and headers, inspect logs and `x-death`, fix the cause,
then replay only if it never committed (the processed-message ledger makes
committed exact-body redelivery a no-op). If committed projection state itself
must be corrected, stop the consumer, back up the database, rebuild the
projection and both TCP state tables from the retained ordered input set, and
then resume consumption. Do not clear the ledger or lower resource versions
in a live database, and do not replay older messages into a later projection
expecting them to repair skipped gaps. This is a manual recovery procedure,
not a built-in replay command; it can only reconstruct data that was retained.

Unit tests cover retry decisions, rollback followed by successful retry,
same-body redelivery using retained adapter state, acknowledgement uncertainty,
and dead-letter queue arguments. These use in-memory adapters and mocked AMQP
channels. A real-database restart test and live RabbitMQ dead-letter/
connection-failure integration test are still needed to verify durable
cross-process state, broker-side retention and outage behavior.

### Test extensions and their scope (item 6)

The current tests provide useful coverage, including a PDR-generated property
checkpoint fixture. Further coverage should include:

1. **Other PDR-generated delta-family fixtures:** binding replacement/removal,
   context moves, role removal variants and external-role construction.
   Real producer output helps detect protocol drift that hand-written
   fixtures alone may miss.
2. **Missing-version and out-of-order delivery:** document the current
   behavior when version 7 precedes version 6, and test any future gap
   detection or recovery policy explicitly.
3. **Restart and redelivery:** unit simulations cover commit/redelivery,
   rollback then retry, and acknowledgement uncertainty. Add integration tests
   that restart against an actual persistent database and exercise connection
   loss with RabbitMQ.
4. **Rejection and dead-letter recovery, included in the same work:** verify
   permanent failures do not loop indefinitely, transient failures follow
   the chosen retry policy, and rejected payloads are retained through a
   working dead-letter route. Unit tests cover retry decisions and queue
   arguments; broker-level retention and recovery/replay remain to be tested.

These tests must validate the documented best-effort projection and recovery
contract, not claim equivalence with full PDR replication. Checkpoint
projection tests do not establish certificate or winner authenticity.

---

## Architecture

```
Perspectives peers
      │
      │  EncryptedTransactionForPeer (JSON / AMQP)
      ▼
 RabbitMQ broker  ──────────────────────────────►  Dead Letter Exchange
      │                                             (rejected messages)
      │
      ▼
 perspectives-tcp
   ├── AMQPClient       – subscribe, ack/nack, auto-reconnect
   ├── DeltaParser      – discriminate UniverseContextDelta / UniverseRoleDelta /
   │                       ContextDelta / RoleBindingDelta / RolePropertyDelta
   ├── Processor        – map each delta to INSERT / UPDATE / DELETE
   └── KnexAdapter      – execute SQL against any supported RDBMS
      │
      ▼
 Relational database  (PostgreSQL / MySQL / SQLite / MSSQL)
      │
      ▼
 Reporting tool  (Power BI, Metabase, …)
```

### Schema strategy – Smashed Role Chains

The preferred schema strategy (as described in the Perspectives issue) is **Smashed Role Chains**:

- One SQL table per observable Perspectives **role type**.
- Each table contains:
  - `id`         – role instance identifier (primary key)
  - `context_id` – reference to the owning context instance
  - `filler_id`  – reference to the role that fills this role (nullable)
  - One column per Perspectives property in scope
- One SQL table per observable **context type** (id + type columns).

This minimises the number of JOIN operations needed in reporting queries.

---

## Requirements

- Node.js ≥ 18
- A RabbitMQ broker (≥ 3.8) with the AMQP 0-9-1 port reachable from the server
- A relational database (PostgreSQL, MySQL/MariaDB, SQLite, or Microsoft SQL Server)

---

## Installation

```bash
# From the monorepo root
pnpm install

# From this package directory
pnpm build
```

Install the database driver that matches your database:

| Database            | Package             |
|---------------------|---------------------|
| PostgreSQL          | `pg`                |
| MySQL / MariaDB     | `mysql2`            |
| SQLite              | `better-sqlite3`    |
| Microsoft SQL Server| `tedious`           |

```bash
# Example: SQLite for local development
pnpm add better-sqlite3
```

---

## Configuration

Copy `config.example.json` to `config.json` and edit it:

```jsonc
{
  "cuid": "YOUR_TCP_CUID",           // queue in RabbitMQ that the TCP reads from
  "transport": {
    "recipientId": "YOUR_ONLOOKER_USER_GUID",
    "universeEpoch": "perspectives-universe-2",
    "causalEpoch": "perspectives-causal-1",
    "privateKeyFiles": ["./keys/tcp-transport-private.jwk"]
  },

  "rabbitmq": {
    "url": "amqp://user:pass@host:5672/mycontexts",
    "exchange": "amq.topic",         // default – matches the PDR STOMP plugin
    "prefetch": 10,
    "maxProcessingAttempts": 3,       // total attempts per delivery
    "processingRetryDelayMs": 1000,   // base exponential backoff
    "deadLetterExchange": "tcp.dead",
    "deadLetterRoutingKey": "quarantine"
  },

  "database": {
    "client": "better-sqlite3",      // or "pg", "mysql2", "mssql"
    "connection": { "filename": "./tcp-data.db" }
  },

  "verifySignatures": false,         // set true to verify ECDSA-P384 signatures
  "logLevel": "info",

  "schema": {
    "tables": [ /* see config.example.json */ ]
  }
}
```

### Configuration reference

| Field | Required | Description |
|-------|----------|-------------|
| `cuid` | ✓ | CUID used for the broker queue and routing key. |
| `transport.recipientId` | ✓ | Unshemed Onlooker/User GUID used to find the wrapped content key. |
| `transport.universeEpoch` | ✓ | Expected current PDR universe epoch; messages with another epoch are rejected. |
| `transport.causalEpoch` | ✓ | Expected current PDR causal epoch; messages with another epoch are rejected. |
| `transport.privateKeyFiles` | ✓ | Owner-only JSON RSA private JWK file paths. Keep previous files during key rotation. |
| `rabbitmq.url` | ✓ | AMQP connection URL (`amqp[s]://user:pass@host:port/vhost`) |
| `rabbitmq.exchange` | | Topic exchange name. Default: `amq.topic` |
| `rabbitmq.queue` | | Queue name. Default: `cuid` |
| `rabbitmq.routingKey` | | Routing key. Default: `cuid` |
| `rabbitmq.deadLetterExchange` | | Exchange for messages rejected without requeue; the exchange must already exist. Existing queues must be migrated to matching dead-letter arguments before enabling this option. |
| `rabbitmq.deadLetterRoutingKey` | | Optional routing key for dead-lettered messages; requires `deadLetterExchange`. |
| `rabbitmq.maxProcessingAttempts` | | Bounded local processing attempts, including the first; integer 1–10. Default: `3`. |
| `rabbitmq.processingRetryDelayMs` | | Base retry delay in ms, doubled for each attempt and capped at 30 seconds. Range: 0–30000. Default: `1000`. |
| `rabbitmq.prefetch` | | Consumer prefetch count. Default: `10` |
| `rabbitmq.reconnectDelayMs` | | Reconnect delay in ms. Default: `5000` |
| `database.client` | ✓ | Knex client name (see table above) |
| `database.connection` | ✓ | Knex connection config or connection string |
| `verifySignatures` | | Verify ECDSA-P384 delta signatures. Default: `false` |
| `logLevel` | | `error` \| `warn` \| `info` \| `debug`. Default: `info` |
| `schema.tables` | ✓ | Array of table definitions (see below) |

### Schema table definition

```jsonc
{
  "name": "deelnemers",              // SQL table name
  "roleType": "model://…#Deelnemer", // Perspectives role type URI (or contextType)
  "columns": [
    {
      "name": "naam",
      "type": "text",                // text | integer | boolean | datetime | real
      "propertyType": "model://…#Deelnemer$Naam"  // Perspectives property URI
    }
  ]
}
```

Standard columns (`id`, `context_id`, `filler_id`) are added automatically.

---

## Usage

```bash
# Start the TCP (reads config.json in current directory by default)
perspectives-tcp

# Use a custom config path
perspectives-tcp --config /etc/tcp/stadskamer.json

# Print the SQL CREATE TABLE script and exit (without starting the consumer)
perspectives-tcp --schema --config ./stadskamer.json
```

---

## Delta types processed

| Perspectives delta | Operation |
|-------------------|-----------|
| `UniverseContextDelta (ConstructEmptyContext)` | INSERT into context table |
| `UniverseRoleDelta (ConstructEmptyRole / ConstructExternalRole)` | INSERT into role table |
| `UniverseRoleDelta (RemoveRoleInstance / …)` | DELETE from role table |
| `ContextDelta (AddRoleInstancesToContext)` | UPSERT role row with `context_id` |
| `ContextDelta (MoveRoleInstancesToAnotherContext)` | UPDATE `context_id` |
| `RoleBindingDelta (SetFirstBinding / ReplaceBinding)` | UPDATE `filler_id` |
| `RoleBindingDelta (RemoveBinding)` | SET `filler_id = NULL` |
| `RolePropertyDelta (AddProperty / SetProperty)` | Update tracked state; project its scalar value |
| `RolePropertyDelta (RemoveProperty / DeleteProperty)` | Remove from tracked state; project remaining scalar value or NULL |
| `RolePropertyDelta (UploadFile)` | UPDATE column with file path/URL |

---

## Deployment

### Docker (example)

```dockerfile
FROM node:20-slim
WORKDIR /app
COPY package*.json ./
RUN npm ci --omit=dev
COPY dist/ dist/
CMD ["node", "dist/index.js", "--config", "/config/config.json"]
```

### Environment variables

You may interpolate credentials from environment variables in `config.json`
by passing the config through `envsubst` before startup:

```bash
envsubst < config.template.json > config.json
perspectives-tcp --config config.json
```

---

## Extending

### Custom database adapter

Implement the `DatabaseAdapter` interface in `src/database/adapter.ts` to
support a database not covered by Knex.

### Model-based schema generation (future work)

The current implementation requires the operator to define the schema manually
in `config.json`.  A future extension will auto-derive the schema from a
Perspectives DomeinFile (`.json`) by:

1. Loading the DomeinFile(s) specified in `config.models`.
2. Finding all role types reachable from the configured observer roles.
3. Generating a `schema.tables` configuration using the **Smashed Role Chains** strategy.

---

## License

GPL-3.0-or-later – see the root [LICENSE](../../LICENSE) directory.
