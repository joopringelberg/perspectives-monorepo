Running testscripts for the PDR
======================

For a high-level discussion of the Node.js/testing architecture, including recommendations for mobile, see:
[`docsources/nodejs-testing-architecture.md`](../docsources/nodejs-testing-architecture.md)

---

## Quick start: running tests with `spago test`

The test suite is launched by `spago test --main Test.Main`.  Most test suites inside
`test/Main.purs` are commented out; uncomment the ones you want to run before invoking
the command.

Pure PureScript suites (no database, no network) — these run without any extra setup:

```bash
cd packages/perspectives-core
pnpm exec spago test --main Test.Main
```

### User-role filler replacement

The focused `Test.BindingReplacement` suite uses synthetic models and in-memory
PouchDB, without a broker or remote model repository. It checks initialization
deltas and their destinations after local-to-remote and remote-to-remote
replacement, local-user bookkeeping, binding/role removal, and no-op replacement.
It also verifies that invalid preferred role types are cleared, valid enumerated
and calculated preferences are retained, and live `Me` subscriptions receive
updated role-instance and role-type results at transaction finalization.
Recursive initialization checks cover first fill and replacement, multiple levels
and branches in other contexts, non-user intermediate roles, perspective filtering,
recipient routing, and clearing inherited local-user flags.

```bash
pnpm exec spago build --offline
ROLLUP_INPUT=./output/Test.BindingReplacement/index.js \
ROLLUP_OUTPUT=./dist/test.bindingReplacement.node.js \
pnpm exec rollup -c rollup.node.config.js
node dist/test.bindingReplacement.node.js
```

### Property authority bundles and incoming binding replay

The focused `Test.VerificationBundles` suite checks authority evidence for stored
exports, initial visibility, forwarding and checkpoints. Only bindings traversed
by the subject or object-to-storage chain are exported; storage's unrelated
outgoing binding is excluded, while a binding shared with the subject chain is
retained.

`Test.CausalSync` checks that missing fillers keep both first bindings and
replacements pending, without advancing the binding version, recording the delta
as applied, or changing the old binding. Retry succeeds once the filler exists.
Missing-resource cases disable automatic repair in their reader scope because
these synthetic fixtures have no repair worker.

```bash
pnpm exec spago build --offline
ROLLUP_INPUT=./output/Test.VerificationBundles/index.js \
ROLLUP_OUTPUT=./dist/test.verificationBundles.node.js \
pnpm exec rollup -c rollup.node.config.js
node dist/test.verificationBundles.node.js
ROLLUP_INPUT=./output/Test.CausalSync/index.js \
ROLLUP_OUTPUT=./dist/test.causalSync.node.js \
pnpm exec rollup -c rollup.node.config.js
node dist/test.causalSync.node.js
```

`Test.InheritedPropertyAuthorization` also checks the actual verified key-bundle
receive path for both identity keys, at first contact and with a known signing
key: absent provenance is logged at `Debug`, while ordinary peer key replay and
other bundle properties still warn. Unauthorized key writes and tampered
signatures remain rejected.

```bash
ROLLUP_INPUT=./output/Test.InheritedPropertyAuthorization/index.js \
ROLLUP_OUTPUT=./dist/test.inheritedPropertyAuthorization.node.js \
pnpm exec rollup -c rollup.node.config.js
node dist/test.inheritedPropertyAuthorization.node.js
```

Require the final `All N tests passed!` summary, not just exit code zero:
an unresolved Aff/AVar wait can otherwise let Node exit without finishing a suite.

---

## Isolated RepositoryTools publication

```bash
pnpm run test:publicationProvenance
```

This requires local routing for `perspectives.domains` and `joopringelberg.nl`,
the local CouchDB services and model databases, and an existing Alice snapshot
at `test/pdr-snapshot/universe/alice`. The snapshot is restored into process-local
memory databases; its files are not rewritten.

The runner compiles the current `repositoryTools@1.0.arc` source and
`publicationProvenance@1.0.arc`, renaming the latter uniquely on every run. It
executes `ManageCouchdb` and `PublishProbe`, then checks the actual published
DomeinFile, five concrete property-writing witnesses, and stored provenance for
the four shared writes. `TestSucceeded` is local-only in this fixture: the runner
checks that it has no recipients rather than requiring stored provenance.

Before constructing `PublishProbe`, Node setup creates a fresh repository
context and gives its Admin role to the newly created server's Admin. It settles
the binding and `NameSpace_` before setting the server registration's namespace,
so normal repository-creation states do not replace the isolated context with
a named repository. Setup uses the server Admin, not the publication Tester.
The existing model databases are reused.

Runs leave new server registrations, manifests, versioned manifests and probe
models in local CouchDB. Normal public publication can also update public
identity records. The runner never executes `Cleanup`, resets the universe,
deletes existing databases, or republishes an existing production model.

For a browser run, rebuild the core runtime and install the repaired
RepositoryTools model in the running PDR first. Compile and install
`src/model/testmodels/publicationProvenance@1.0.arc`; its entry action adds
**Publication provenance tests** to StartContexts. With a registered server whose
URL is `https://perspectives.domains/` and a `joopringelberg.nl` repository in which
you are Admin or Author, create a `PublishProbe` case in its Tests table and
execute `RunTest` as Tester. It publishes the test model itself.
This browser fixture is one-shot; do not rerun a completed case or reset only
`StartTest`. Prefer the uniquely renamed Node runner for repeat executions.

## Reboot provenance and completion without reboot operations

```bash
pnpm run test:rebootPropertyProvenance
```

This requires local routing, the existing Alice snapshot at
`test/pdr-snapshot/universe/alice`, and the affected models' stable mappings.
The runner compiles the current System, BrokerServices, RepositoryTools and
RebootUniverse sources, storing their types, stable-mapping sidecars and inverted
queries in process-local databases. It registers fixture app contexts without
installing models or executing their installation entry actions.
It also verifies Installer's self-creation and filling permissions, needed for
peers to replay the installation's Installer witness.

Thirty-eight concrete witnesses cover Installer registration metadata, credentials, server names, repository
namespaces, database endorsement, upgrade bookkeeping, broker configuration,
public pages and compiled conditions, the repository-registry name and the
owning app's completion flag. Each
witness must also be confirmed and not refuted by the receiver.
The runner executes only the final registry action's completion stage, not its
public-resource creation. It replaces the indexed app before completion and
checks that the original containing app receives `BigBangFinished`, the replacement
remains untouched, and the original Big Bang row's reactive `TestSucceeded` is
persisted. Completion must follow the test's `TestApp$Tests` binder, not a mutable
global app index.
The runner does not execute a full `RunTest`, Cleanup or Big Bang, publish models,
delete databases, or rewrite the snapshot.

## Broker-service lifecycle tests

Run `pnpm run test:brokerServiceSignup` with `perspectives.domains` served locally.
The suite restores fresh Alice and Bob PDRs for each termination scenario:
Bob's `EndSubscription`, and Alice's `Test_Leader_Terminates_Contract`.
Before Bob signs up, setup gives Alice temporary RabbitMQ administrator credentials
and signs her up to her own managed service using the normal `SignUp` action.
Setup waits for her RabbitMQ user and an active consumer on her queue. Her
subscription stays active throughout Bob's teardown; its RabbitMQ user and queue
are cleaned up when the scenario exits, including on failure.
Both scenarios then sign Bob up and create his CouchDB account. The latter runs
and polls `TestSucceeded` on Alice, because Bob's transport is intentionally
dismantled during termination. Both check Alice's contract removal and RabbitMQ
user/queue deletion independently of the model's success property.

`pnpm run test:amqp` retains the generic Bob-polled synchronisation tests; it no
longer owns broker-contract termination.

---

## Node.js-compatible PouchDB

The production build uses `pouchdb-browser` (backed by IndexedDB), which does **not**
work in Node.js.  A ready-made Node.js-compatible persistence module is provided:

```
src/core/persistence/persistenceAPI.node.js
```

It uses the `pouchdb` package (LevelDB backend) and removes all browser-only APIs.

### Install the Node.js PouchDB package

```bash
pnpm add --save-dev pouchdb
```

For tests that require no persistence across runs, add the in-memory adapter:

```bash
pnpm add --save-dev pouchdb-adapter-memory
```

### Point the bundler at the Node.js file

When building the test bundle (e.g. with rollup or esbuild), add an alias so that
imports of `persistenceAPI.js` resolve to `persistenceAPI.node.js`:

```js
// rollup alias example
alias({
  entries: [
    { find: './persistenceAPI.js', replacement: './persistenceAPI.node.js' }
  ]
})
```

---

## AffJax (HTTP client)

The production build depends on `affjax-web`, which uses the browser XHR2 API.  For
Node.js tests that need to make real HTTP requests (e.g. loading models from
`perspectives.domains`), switch the spago dependency to `affjax-node`:

```yaml
# spago.yaml — add for Node.js test builds, remove affjax-web
dependencies:
  - affjax-node   # instead of affjax-web
```

If you need cookie support (e.g. for a CouchDB session), use the `xhr2-cookies` fork of
`affjax-web` as described in the original note below.

---

## SSL / Certificate handling

### Disable TLS verification (quick, insecure)

```bash
export NODE_TLS_REJECT_UNAUTHORIZED="0"
```

### Trust the local mkcert CA (recommended)

```bash
export NODE_EXTRA_CA_CERTS="$(mkcert -CAROOT)/rootCA.pem"
```

Without this, connecting to a self-signed endpoint throws:

```
"request to https://perspectives.domains/models_perspectives_domains/ failed,
 reason: unable to verify the first certificate",
 "errno":"UNABLE_TO_VERIFY_LEAF_SIGNATURE"
```

---

## Legacy note: XHR cookies

*(Retained for historical reference.)*

An early fork of Affjax replaced the cookies-agnostic `xhr2` package with `xhr2-cookies`
to support cookie-based CouchDB authentication.  If you need cookies in Node.js tests,
use that fork and edit the two lines in `persistenceAPI.js`:

```js
// var PouchDB = require('pouchdb-browser').default;
var PouchDB = require('pouchdb');
```

For new test code, prefer `persistenceAPI.node.js` (which handles PouchDB switching
correctly) and use token-based CouchDB authentication instead of cookies.
