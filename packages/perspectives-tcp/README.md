# perspectives-tcp

**Transaction Collection Point (TCP)** for the Perspectives Distributed Runtime.

The TCP is a Node.js server application that receives Perspectives transactions over RabbitMQ (AMQP) and stores the data in a relational database. The resulting database can be queried with any standard reporting tool (Power BI, Metabase, Grafana, etc.).

> **Compatibility:** The current TCP predates the PDR's encrypted transport and
> modern delta protocol. It is not currently a reliable consumer of current PDR
> messages; the migration plan below must be completed before using it for
> reporting. The implementation and usage sections describe the existing TCP,
> not a claim of compatibility with the current PDR.

## Modern transaction migration

### History

The latest change to this package in the monorepo's history was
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
  TCP provisioning must therefore establish how its recipient identity and
  transport key become visible to every sender; a queue CUID alone is not
  sufficient. Confirm how Onlookers resolve to recipients and test this end to
  end before choosing the provisioning mechanism.
* The decrypted envelope includes `universeEpoch` and `causalEpoch`. Ordinary
  deltas use format 5 with an explicit `deltaFamily`, signed universe and reader
  markers, resource versions, and role causal metadata. Format-3 property
  checkpoints are a special supported case; a newer format requiring a newer
  reader must not be silently applied. The existing structural parser ignores
  these markers and the processor ignores ordering and checkpoints. See
  [versioned deltas](../perspectives-core/src/core/sync/versionedDelta.purs)
  and [the receiver algorithm](../perspectives-core/docsources/delta-ordering.md#42-processing-sequence).
* [`processTransaction`](src/transaction/processor.ts) skips invalid or
  unparseable deltas and catches individual SQL errors. It can therefore
  return successfully and cause an AMQP acknowledgement after only part of a
  transaction was projected. Delivery and SQL updates are not atomic.
* The TCP may ignore **property authorization provenance** only as a
  reporting-only projection of data from explicitly trusted publishers. That
  does not establish that the original author was authorized, nor does it
  make the TCP a PDR peer. In a PDR, the signed witness and associated
  construction/binding evidence participate in authorization
  ([authorization](../perspectives-core/src/core/typeChecking/authorization.purs),
  [evidence collection](../perspectives-core/src/core/sync/deltas.purs)).
  Sender-side filtering still determines what the TCP receives. Do not remove
  or rewrite provenance or authority evidence in sender output: provenance is
  inside the signed delta, and the same records may be needed by PDR peers.
* Ignoring provenance is not a substitute for transport protection,
  authentication, or access control. The current optional signature verifier
  accepts missing signatures, keys and unconvertible keys; even a valid
  signature against a key supplied in the message does not establish who owns
  that key. Define a trusted publisher/key provisioning and rotation policy,
  or explicitly rely on a separately authenticated and isolated ingestion
  channel. Do not present the existing `verifySignatures` option as a security
  boundary. Protect the TCP private key, broker, reporting database and logs.

### Proposed implementation sequence

1. **Agree on the contract.** Decide whether the TCP must converge with a
   PDR's visible state or is a best-effort projection, how a new or rebuilt TCP
   obtains an initial snapshot and missing history, and which publishers and
   model/schema versions are trusted. A TCP cannot assume that previously
   exchanged peer data was authorized merely because it was forwarded.
2. **Provision and decrypt.** Implement the current encrypted envelope and
   recipient-key lifecycle, including missing/wrong keys, rotation, and
   authenticated decryption failures. Preserve the plaintext signed delta
   strings verbatim. Account for encrypted history-request messages separately
   from transactions; do not treat them as reportable deltas.
3. **Validate and authenticate.** Validate the envelope, epochs, family,
   reader version and family-specific payloads before any SQL mutation.
   Handle format-3 checkpoints explicitly; retain unsupported future messages
   for upgrade rather than dropping them. If delta signatures are required,
   verify the PDR's actual signature encoding and algorithms over the exact
   signed string, fail closed, and bind author keys to configured trust anchors
   or implement the PDR's key verification policy. Do not infer identity trust
   from the embedded key alone.
4. **Build a durable projection.** Persist deduplication identities, per-key
   versions and the history needed for deterministic conflict resolution.
   Match PDR replay ordering, gap handling, causal deletion/reconstruction,
   construction baselines, checkpoint validation and property-history folding
   where convergence is required. In particular, relative add/remove operations
   and late conflict winners cannot be implemented as simple last-write-wins
   SQL updates. Support multivalued properties or explicitly reject models
   outside a documented scalar-only contract.
5. **Make delivery recoverable.** Apply projection changes, tracking metadata
   and durable pending/quarantine records atomically. Acknowledge only after
   commit or durable deferral; distinguish transient failures, invalid messages
   and newer formats. Prevent concurrent consumers from reordering updates.
   Design history request/replay or another supported resynchronization path,
   including recovery after database loss and publisher key changes.
6. **Test against the PDR.** Add fixtures generated by the current PDR and
   integration tests for encrypted delivery, key trust and rotation, all delta
   families, optional provenance, checkpoints, duplicate and reordered
   messages, version gaps, concurrent conflicts, deletion/recreation, database
   rollback, and restart/recovery. Compare the resulting SQL projection with
   the sender's visible state. The TCP currently has no configured test suite
   ([`package.json`](package.json)); cross-backend and broker tests will also
   be needed before deployment.

---

## Architecture

```
Perspectives peers
      │
      │  TransactionForPeer (JSON / AMQP)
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

  "rabbitmq": {
    "url": "amqp://user:pass@host:5672/mycontexts",
    "exchange": "amq.topic",         // default – matches the PDR STOMP plugin
    "prefetch": 10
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
| `cuid` | ✓ | CUID that identifies the secret queue this TCP reads from. It is NOT the identifier that peers use to send messages to; the mapping between the two is set up by BrokerServices. |
| `rabbitmq.url` | ✓ | AMQP connection URL (`amqp[s]://user:pass@host:port/vhost`) |
| `rabbitmq.exchange` | | Topic exchange name. Default: `amq.topic` |
| `rabbitmq.queue` | | Queue name. Default: `cuid` |
| `rabbitmq.routingKey` | | Routing key. Default: `cuid` |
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
| `RolePropertyDelta (AddProperty / SetProperty)` | UPDATE column |
| `RolePropertyDelta (RemoveProperty / DeleteProperty)` | SET column to NULL |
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
