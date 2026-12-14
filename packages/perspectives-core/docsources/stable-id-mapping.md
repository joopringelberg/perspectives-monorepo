## Stable ID mapping sidecar

This document explains how stable identifiers are handled during ARC compilation using a sidecar file stored next to each DomeinFile document.

### What is it?

- Sidecar filename: `stableIdMapping.json`
- Location: stored as an attachment alongside the DomeinFile document (same place as translation tables and stored queries)
- Purpose: keep type identifiers stable across model refactors by recording alias mappings and a snapshot of previously seen keys

### When is it used?

The normal source compilation pipeline loads the previous sidecar, runs Phase Two and Phase Three, then compares the corrected DFR with the snapshot and assigns stable IDs. The resulting mapping normalizes the compiled model and is persisted alongside the DomeinFile when the model is stored. The sidecar-aware helpers also support applying aliases to a readable DFR.

**Interim restriction:** a canonical or indexed-name deletion by itself is permitted; its historical CUID remains in the sidecar and is not reassigned to an already-identified sibling. When a deletion coincides with a same-category addition, normal sidecar-aware source compilation rejects the uncertain mapping and lists current candidates. Reused historical type names, known changes in role declaration kind, and current types against CUID-bearing sidecars with no canonical snapshots are also rejected. These diagnostics do not confirm a match. Inline identity annotations are not implemented yet, so a rename that needs continuity still cannot be resolved in the source. Repository upload now captures the target document revision before compilation and uses it for the document write, so a concurrent update to that target causes a conflict instead of replacing the compiled baseline. This is not a multi-document transaction: when a new release derives its mapping from a separate `basedOnVersion` document, that source document is not atomically protected by the target revision. Other direct mapping helpers and local storage paths also need review; do not rely on this interim check as a complete identity-safety workflow.

For manifest-driven local and repository storage, `identityChanges.json` records the source and a comparison of the exact old and new canonical snapshots. It is written only after storage and after checking that the stored source and mapping still match; a revision conflict prevents attaching a report to a concurrent update. A missing baseline is reported explicitly. The report compares full stable identities, flags ambiguous assignments and retains unchanged identities for review. It does not infer a modeller's intention: exchanging definitions under unchanged names can leave the old identities assigned without appearing as a rename.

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
- Alias candidates exclude types that already have a CUID, but the low-level heuristic helpers do not establish identity with certainty or request confirmation. Do not rely on them to decide ambiguous renames.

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

Pruning is applied **automatically** at the start of every `mergeStableIdMapping` and `planCuidAssignments` call — the modeller does not need to trigger it manually. After pruning:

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
- The low-level planner prunes stale aliases; normal sidecar-aware source compilation instead rejects their reintroduction.
