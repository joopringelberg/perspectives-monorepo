# Local agent task: end-to-end AMQP acknowledgement test

## Objective

Implement and run an end-to-end test of the PDR's late AMQP acknowledgement
policy (I-10 in `docsources/delta-ordering.md`, especially §§4.1 and 10.8).
Use the local workstation's existing PDR snapshots and a real RabbitMQ broker.
Exercise the actual `Perspectives.AMQP.IncomingPost.incomingPost` consumer,
including decryption, transaction execution, durable settlement, and broker
acknowledgement/redelivery. A mocked acknowledgement callback or a test of
the STOMP wrapper alone is not sufficient.

Work on the current review branch, incorporating any newer local changes.
This task does not include targeted provenance-evidence requests or the
separate two-PDR history-repair test (§10.8 test 8).

## Existing starting points

- `test/layertests/PDRInstance.purs`: snapshot-backed PDR startup,
  `startPDRInstanceFromSnapshotWithHook`, `runInPDR`, polling helpers, and
  `withTwoPDRsCachedNoBus` for real AMQP. The latter requires an unsubscribed
  rebooted Alice snapshot with existing broker management.
- `test/layertests/Layer3Scaffold.purs` and `test/amqpTests.purs`: existing
  real-AMQP integration setup and `pnpm run test:amqp` entry point.
- `test/layertests/subscribePDRtoAMQP.purs` and `RabbitMQCtl.purs`: broker
  subscription and local queue helpers. Inspect their cleanup behavior before
  using them: some helpers delete users/queues or purge queues.
- `src/core/amqpTransport/incomingPost.purs`: production consumer and its
  `NotYetReadable`, `Unreadable`, `ReadHistoryRequest`, and `ReadTransaction`
  branches.
- `src/core/amqpTransport/perspectives-stomp.purs` and
  `perspectives-stomp.js`: envelope decoding and `client-individual`
  subscription. `src/core/sync/pendingTransactions.purs` contains
  `settleIncomingTransaction` and the pending drain.
- `test/causalSync.purs` and `test/verificationBundles.purs`: examples of
  signed transactions, version gaps, and pending-store assertions.

`test/stompBroker.integration.mjs` already checks RabbitMQ's individual
acknowledgements and redelivery through the JavaScript wrapper. It **does not**
run the PDR consumer or prove that settlement precedes acknowledgement; do not
count it as the requested end-to-end test.

## Required scenarios

Use unique test-owned broker resources and observable synchronization points,
not fixed sleeps as proof of ordering. Observe the broker queue and/or actual
redelivery as well as PDR state. A publisher receipt only confirms broker
acceptance; it does not prove consumer settlement or acknowledgement.

1. **Executed transaction:** deliver a valid, signed and encrypted transaction
   through RabbitMQ. Verify the PDR applies it, then reconnect and verify it is
   not redelivered. Establish that acknowledgement cannot precede settlement,
   for example by pausing the relevant operation at a deterministic test-only
   barrier and observing the unacknowledged message before releasing it.
2. **Durably pending:** deliver a valid transaction blocked by a version gap
   (and, if practical, one whose execution throws). Verify the pending record
   is durable before the message is acknowledged, and that reconnect does not
   redeliver it. `settleIncomingTransaction` returns `false` for a pending
   transaction; this is still a successfully settled message and must be acked.
3. **Settlement storage failure:** inject a controlled failure when the pending
   record would be persisted. Verify the message remains unacknowledged, is
   redelivered after reconnect, and can be settled when the failure is removed.
   Verify redelivery does not duplicate the pending record or apply a delta
   twice. Do not rely solely on the log or on a simulated broker.
4. **Unreadable versus not yet readable:** verify that a missing transport
   private key leaves the message unacknowledged and causes redelivery after
   reconnect, while a permanently unreadable message is acknowledged and not
   redelivered. Cover the malformed-envelope decoder as well as the consumer's
   decryption path if the harness supports both.
5. **Individual acknowledgement:** leave one message unsettled, then process
   and acknowledge a later message. After reconnect, only the unsettled one
   should be redelivered. Verify that handling it does not terminate the
   consumer or lose the later message.

If feasible, also check the documented history-request acknowledgement
behavior, including an answer failure. Never use `nack` to force redelivery.

## Isolation and verification

- Use the workstation's existing snapshots as **read-only inputs**; do not
  commit snapshots, key material, credentials, or generated database contents.
  Keep test state and broker resources separate from any real installation.
- In-memory PouchDB databases persist until process exit. Run snapshot-based
  repetitions requiring isolation in fresh processes; do not assume PDR
  shutdown clears them.
- Ensure all test-created broker queues, users, connections, and fibers are
  cleaned up even on failure. Do not purge or delete unrelated resources.
- Prefer existing hooks and helpers. If failure injection needs a new seam,
  keep it narrowly scoped and avoid changing production acknowledgement
  behavior or adding a production-only bypass.
- Run the new focused test against the real broker and the relevant existing
  suite. `pnpm run test:amqp` requires local model routing; consult
  `localdevelopment/README.md` and the package scripts for prerequisites.
  Run the PureScript build and format changed PureScript files with
  `purs-tidy`.
- Update `docsources/delta-ordering.md` §10.8 only to describe coverage
  actually implemented and run. Report commands, results, prerequisites, and
  any scenarios still unverified.
