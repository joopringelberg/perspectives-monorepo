# Weekly Progress Report – 2026-12-01

### 🎯 Top Achievements

- **More recoverable peer synchronization (#573):** Incoming transactions that cannot yet apply are persisted and retried after startup or subsequent traffic. Signed history requests repair missing versions, and broker messages are acknowledged only after the transaction is safely settled.

- **Stronger property authorization (#573, #576):** Receivers verify signed property-provenance witnesses, and model compilation now warns when a receiving role may lack visibility into roles needed to verify those witnesses.

- **Safer reuse of resource identifiers (commit `6829a45`):** Synchronization now selects compatible causal construction and membership records, validates complete baselines, and prevents superseded removals from deleting recreated resources.

- **Preserved public bindings in model uploads (#576):** Repository uploads retain the ARC `bind publicrole` declaration instead of stripping it from the saved model source.

- **More reliable persistence testing (commit `dc50a94`):** The storage-failure test now triggers an isolated database-name error without disabling logging state, and verifies that stored and incoming deltas do not access storage unnecessarily.

### 🐛 Key Bugs Fixed

- **Blocked or failed peer transactions could be lost:** Durable pending records, retries, history requests, and delayed acknowledgements give peers a path to recover gaps without silently dropping transactions.

- **Reused identifiers could disclose incomplete history or be removed by stale deltas:** Compatible causal baselines are selected and checked before replay, and older removals cannot erase newly recreated resources.

- **Valid property updates could stall when receivers lacked provenance context:** Receiver verification is now supported by model-time warnings that identify potentially invisible query-path roles.

### 📊 Impact

Peers can recover missing synchronization history more safely, while signed provenance and complete construction baselines reduce authorization and resource-state divergence. The merged commit's Layer 1 build passed and all 77 tests succeeded; an earlier failed run had no job records available for diagnosis.

### ⚠️ Concerns

- **The provenance-path warning is intentionally approximate:** It does not cover binding/binder steps, non-role query steps, or filter dependencies, and the PR added no dedicated warning test or measurement against deployed models.

### 🎯 Focus for Next Week

- Run the compile-time warning against real models, assess its warning volume, and add focused tests for covered and omitted query patterns.

- Continue exercising multi-peer history recovery and reused-identifier baselines, especially restart, redelivery, and stale-removal cases.
