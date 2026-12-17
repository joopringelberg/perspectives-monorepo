# Weekly Progress Report – 2026-12-15

### 🎯 Top Achievements

- **Safer synchronization and authorization:** Core work refined provenance checks, receiver selection, and diagnostics, added query-dependency reindexing and privacy checks, and aligned System write permissions with their owning roles. One origin-filtered perspective synchronization failure remains open in #586.

- **Lower persistence overhead:** Public-resource handling now caches successful database checks, invalidates cached checks on HTTP 404, uses cached revisions during eviction, and avoids unchanged membership saves while retaining pending and newly constructed roles.

- **New PDR modelling tools:** Merged PR #583 adds a read-only MCP bridge for compiler diagnostics and model inspection, backed by an isolated Node PDR with fresh keys and in-memory storage; submitted models are not installed.

- **Broader modeler and end-user support:** Enumeration labels can be translated without changing stored values, and the ARC editor gained stable-identity review/preflight plus optional provenance-warning controls. The React chat was replaced with a local UI that preserves message format while supporting keyboard recording and independent attachments.

- **TCP transaction collection advanced on an unmerged branch:** The service gained current-envelope validation and decryption, atomic projection application, ordered recovery, projected-version tracking, and checkpoint property-state projection.

### 🐛 Key Bugs Fixed

- **Unnecessary persistence work:** Cached database checks and revisions avoid repeated network probes, and unchanged membership records are no longer saved.

- **Authority mismatches in System operations:** Clipboard/history and self-identity writes now use their owning authorities, obsolete grants and a legacy migration were removed, and a startup upgrade refreshes installed model permissions.

- **Chat UI constraints:** Removing the Chatscope dependency enabled locally controlled presentation, keyboard recording, and independent file attachments without changing the message format.

### 📊 Impact

The merged core and UI work improves permission alignment, synchronization diagnostics, persistence efficiency, and modeler feedback while adding translated enumeration labels and a self-contained MCP inspection path. TCP transaction-collection improvements are substantial but remain on a pushed, unmerged branch and should not yet be counted as delivered.

### ⚠️ Concerns

- **Origin-filtered perspective synchronization remains unresolved:** Issue #586 reports that selected-object values and updates do not reliably reach peers; visibility transitions and privacy boundaries still need end-to-end verification.

- **Stable-identity safeguards are explicitly interim:** PR #587 documents missing rename annotations and cleanup, a sidecar version race, and unverified end-to-end MyContexts/SharedWorker persistence.

- **Validation remains incomplete in user-facing paths:** PR #585 calls for manual MyContexts testing, and the TCP work is not yet merged.

### 🎯 Focus for Next Week

- Resolve #586 with fresh-process two-PDR tests covering initial visibility, gain, updates, loss, regain, and privacy boundaries.

- Complete the stable-identity editor workflow and verify compilation-to-storage behavior, including concurrent sidecar updates.

- Manually verify enumeration translations in MyContexts and review, test, and land the TCP transaction-collection branch.
