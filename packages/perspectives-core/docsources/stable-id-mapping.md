## Stable ID mapping sidecar

This document explains how stable identifiers are handled during ARC compilation using a sidecar file stored next to each DomeinFile document.

### What is it?

- Sidecar filename: `stableIdMapping.json`
- Location: stored as an attachment alongside the DomeinFile document (same place as translation tables and stored queries)
- Purpose: keep type identifiers stable across model refactors by recording alias mappings and a snapshot of previously seen keys

### When is it used?

The normal source compilation pipeline loads the previous sidecar, runs Phase Two and Phase Three, then compares the corrected DFR with the snapshot and assigns stable IDs. The resulting mapping normalizes the compiled model and is persisted alongside the DomeinFile when the model is stored. The sidecar-aware helpers also support applying aliases to a readable DFR.

**Identity decisions.** After Phase Three, `loadAndCompileArcFileWithSidecar_` calls `decideIdentities` (`Perspectives.Sidecar.IdentityDecisions`) with the current key snapshots, the baseline sidecar and the modeller's identity annotations. Only the validated decisions are passed to `planCuidAssignmentsWith`; no similarity score assigns an identity on its own. The language-level rules are documented in the reference manual chapter *Identity annotations*. In summary:

- The parser records `<previously: Name>` and `<<new>>` after context, role, property and view names (`ArcParserState.identityAnnotations`, kept when a scope is left and dropped when the parser backtracks out of it). `annotatedDeclarations` attaches each annotation to the declaration on its line with that name.
- Annotations are validated first: a previous name must have an identity in the baseline, must no longer be declared, may be claimed only once, must not belong to another current declaration, and cannot carry a role across a change of role or declaration kind. A declaration that already has the same identity in the baseline is confirmed, so annotations remain valid after storage.
- Contexts are decided parent-first, then roles, properties and views, so that each category sees its parents' renames. Without an annotation, a removed type is matched only to its single plausible counterpart, if that counterpart has no other plausible predecessor and either keeps its local name under the renamed parent, or (roles, contexts, views) has identical non-empty child names and, for roles, fillers. Properties renamed in place always need an annotation. External roles follow their context and public proxies follow their public role.
- Other removed types with plausible counterparts (same kind and the same renamed parent or local name), reused historical names, and same-name role kind changes produce positioned `IdentityDecisionRequired` errors that list the candidates.
- States and actions keep deterministic matching by condition or body hash under renamed parents. An unmatched removal next to an addition in the same parent is rejected, with advice to split the change over two saves.
- Indexed names are matched by their (renamed) parent.
- A missing baseline for `BasedOnVersion` stops compilation instead of assigning new identities. Repository upload captures the target document revision before compilation and uses it for the document write, so a concurrent update causes a conflict. This is not a multi-document transaction: the `BasedOnVersion` document is not protected by the target revision.

For manifest-driven local and Repository storage, `identityChanges.json` records the source and a comparison of the exact old and new canonical snapshots. Local storage attaches it after checking the stored source and mapping. Repository publication generates it from the same compilation as the model and mapping and writes all three in one revision-checked, readback-verified bundle. A missing baseline is reported explicitly. The report compares full stable identities, flags ambiguous assignments and retains unchanged identities for review. It does not infer a modeller's intention: exchanging definitions under unchanged names can leave the old identities assigned without appearing as a rename.

A Repository report's stored `revision` is `(containing bundle)`: a document cannot contain its own content-dependent CouchDB revision. When serving the report to the editor, the PDR checks its source against the model and substitutes the revision of the verified bundle being read. This is the current containing revision, which may have changed since compilation. Older reports retain their original revision; locally stored reports retain their previous semantics.

### Repository bundles and recovery

Repository publication writes the compiled model and all its attachments in one revision-checked operation. Reads pin the document and every attachment to one revision. They require a decodable `stableIdMapping.json`, `storedQueries.json`, `modelDependencies.json` and `translationtable.json`, and check the mapping's model and type identifiers and the dependency list against the compiled document. Existing incomplete or inconsistent Repository models are rejected; restore their missing or damaged artifacts before updating or installing them.

After a write the document and attachment bytes are read back and checked. A separate `<document>.last-known-good` document holds one verified recovery copy: `modelBundleDocument.json` contains the model document and its other attachments contain the corresponding artifacts. Its `sourceRevision` identifies the original revision. The prior verified bundle is saved before replacing an existing model, so a failed write or verification does not require CouchDB's compactable revision history for recovery. Keep independent Repository backups as well; the recovery copy is in the same database.

Within an active PDR transaction, validated bundles may be reused by database, document and exact revision. Current-revision reads still check the Repository, and every new write is read back independently before it can enter that cache. Replacing an attachment with identical bytes and content type does not create a revision; the current revision is checked again before returning. Cache entries are not reused across independent outer transactions.

Any conflict, invalid bundle, or failed readback is an error, not a successful publication. An error after the main write can leave the new revision present; inspect it and the recovery copy before retrying. Repository model-management source reports success only after bundle verification; installations must update the model-management model to pick up that change.

To recover an unpublished model, the author opens its version manifest's **Repository backup** tab and:

1. Selects **Export repository bundle**, then downloads and safely stores the resulting ZIP. Export does not require the current bundle to pass validation; all attachment reads are pinned to the same revision. The ZIP contains `document.json`, numbered files under `attachments/`, and `attachments.json`, which maps attachment names and content types to archive paths. It is also stored as an author-only manifest property until replaced.
2. Selects **Recover repository bundle**. The PDR checks that the prepared ZIP matches the current revision, validates the last-known-good document and its attachments, and restores them as a new revision using a conflict-checked atomic write. If the current revision changes, export and download it again. The PDR can verify that the ZIP was prepared, but cannot verify that it was downloaded.
3. Checks the recovered model semantically before using it. Recovery changes neither the manifest's `ArcFile` nor the locally installed model; inspect and update these separately as appropriate, taking care not to overwrite the recovered Repository model with a different source.

Published releases cannot be recovered through this action. A missing or invalid recovery copy is an error. A write or readback error can leave the new revision present; likewise, refreshing the recovery copy can fail after a successful restore. Inspect both documents before retrying. The new actions require the updated model-management model to be compiled, published and installed.

### Data model

The sidecar stores two things:

- Aliases
  - `contexts :: Object String` — maps old context FQN to current canonical FQN
  - `roles :: Object String` — maps old role FQN to current canonical FQN
  - `properties :: Object String` — maps old property FQN to current canonical FQN
  - `views :: Object String` — maps old view FQN to current canonical FQN
  - `states :: Object String` — maps old state FQN to current canonical FQN
  - `actions :: Object String` — maps old action FQN to current canonical FQN
  - We never rename canonical keys. Instead we add alias keys, so both old and new identifiers are recognized.

- Snapshots (last seen)
  - `contextKeys :: Object ContextKeySnapshot`
  - `roleKeys :: Object RoleKeySnapshot`
  - `propertyKeys :: Object PropertyKeySnapshot`
  - `viewKeys :: Object ViewKeySnapshot`
  - `stateKeys :: Object StateKeySnapshot`
  - `actionKeys :: Object ActionKeySnapshot`
  - These capture lightweight features of each type (e.g., names, parents, local properties) to enable heuristic matching.

- Stable CUIDs (compact unique identifiers, one per type)
  - `contextCuids :: Object String` — canonical FQN → CUID
  - `roleCuids :: Object String`
  - `propertyCuids :: Object String`
  - `viewCuids :: Object String`
  - `stateCuids :: Object String`
  - `actionCuids :: Object String`
  - These are permanent. Once assigned, a CUID is never changed for the same type identity.

### Heuristics at a glance

- Keys: `ContextKey`, `RoleKey`, `PropertyKey`, `ViewKey` capture identifying features.
- Scoring: weighted similarity with `rank` and `rankBest` to match previous keys to current candidates.
- Enumerated-role keys include the declared filler restriction's role leaves and declared role aspects. These sets provide similarity evidence; they do not capture the full AND/OR structure of a filler restriction or establish type equivalence.
- Role snapshots record the role kind and whether the declaration is enumerated, calculated, or public; older snapshots leave these fields unknown.
- Older snapshots contain empty binding and aspect arrays, so the extra evidence is not available until a snapshot with those fields populated is stored. The first rename against an older snapshot cannot benefit from it.
- Thresholds: contexts/roles ≥ 0.5; properties/views ≥ 0.7. Scores are weighted, not normalized; sharing a role's declaring context alone scores 50.
- Result: If a previous key best-matches a new key above the threshold, we add the previous FQN as an alias to the new FQN.
- These scores are used only by `mergeStableIdMapping` / `applyStableIdMappingWith` (alias lookups for readable DFRs) and the legacy `planCuidAssignments`. Normal source compilation uses `decideIdentities` and `planCuidAssignmentsWith` instead.

### Alias application

`applyAliases` inserts alias keys into the DFR tables for:

- Contexts: additional keys are added to the `contexts` table
- Enumerated roles: extra role keys land in `enumeratedRoles`
- Enumerated properties: extra property keys land in `enumeratedProperties`
- Views and states: similarly augmented

Canonical keys remain unchanged. The alias records ensure old FQNs continue to resolve.

### Cleanup / pruning of stale aliases

As a model evolves, aliases accumulate. A stale alias arises when:

1. Type `A` is renamed to `B` → alias `A → B` is recorded.
2. Later, a new type named `A` is introduced.

Without cleanup, the old alias `A → B` would silently redirect the new `A` to `B`'s data — the wrong type.

The function `pruneStaleAliases` (in `Perspectives.Sidecar.UniqueTypeNames`) removes alias entries whose key now appears as a canonical FQN in the current model. It also removes the corresponding CUID entry for the stale key so that the reintroduced type receives a freshly minted CUID rather than inheriting the one that belongs to the previously renamed type.

Pruning is applied **automatically** at the start of every `mergeStableIdMapping`, `planCuidAssignments` and `planCuidAssignmentsWith` call — the modeller does not need to trigger it manually. After pruning:

- The new `A` is treated as a brand-new type and receives its own fresh CUID.
- The old `B` keeps its original CUID (unchanged).
- No stale redirect from `A` to `B` remains in the alias map.

`pruneStaleAliases` is also exported for use in tooling that needs explicit cleanup outside the normal compilation pipeline.

### Design notes

- Placement: The normal storage path assigns IDs after Phase Three; alias-application helpers are also available for readable DFRs.
- Growth control: Aliases accumulate over time but are automatically pruned when a previously-aliased FQN re-appears as a canonical type in the current model (see "Cleanup / pruning" above).
- Persistence: The updated sidecar (aliases + refreshed snapshots + CUIDs) is persisted as an attachment on the DomeinFile document when the compiled model is stored.

### Operational guarantees

- Empty sidecar is a no-op.
- Heuristic alias helpers do not establish high-confidence identity; their results require independent validation.
- Canonical identifiers are never rewritten — only supplemented.
- Normal source compilation rejects an unannotated reintroduction of a historical name; `<<new>>` gives it a fresh CUID and `<previously: Name>` restores the earlier one when no current declaration owns it.
