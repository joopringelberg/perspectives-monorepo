# Proof-carrying authorization environments

Status: design proposal; not implemented.

This proposal extends the property-provenance protocol described in
[delta-ordering.md](delta-ordering.md). It does not describe existing behavior.
No protocol code or universe restart is part of this document.

## 1. Problem and running example

The original `RepositoryTools$CreateBigBangsDatabase$Tester` had this perspective:

```arc
perspective on cm:MyCouchdbApp >> CouchdbServers >> binding >> context >> BespokeDatabases
  only (CreateAndFill)
  props (Endorsed, Public, EnteredDatabaseName) verbs (SetPropertyValue, Consult)
```

Its `RunTest` action created a BespokeDatabase and set `EnteredDatabaseName`.
The sender signs provenance identifying a concrete Tester, its evaluation
context, and the BespokeDatabases instance storing the property.

The observed failure has these participants:

| Resource | Identifier |
| --- | --- |
| Author | `n8d97957el` |
| Author's CreateBigBangsDatabase Tester | `def:#dlh0dr46cd` |
| Test evaluation context | `def:#yvyyei4whq` |
| CouchdbServer context | `def:#k6imhsj72y` |
| BespokeDatabases object and property storage | `def:#g0vw951sbn` |
| Receiver's indexed CouchdbManagementApp | `def:#jb5olprdvg` |

The receiver knows the correct Tester and its author-binding chain. It also
knows the claimed object and evaluation context. The failure is not confusion
with `RebootUniverse$ExecuteBigBang$Tester`, nor a missing property verb.

The receiver evaluates `cm:MyCouchdbApp` using its own index. Its selected app
has no CouchdbServers. The failing transaction would lead to the server being
registered locally, but that cannot happen until the transaction is accepted.
Waiting for that registration creates a circular dependency.

Even when the receiver has its own server registrations, they need not select
the sender's server. The problem is therefore more general than delta ordering:
an installation-relative name is being evaluated in the wrong installation's
environment.

The intended verification is:

```text
signed author
  -> author-linked Tester in the signed test context

sender's cm:MyCouchdbApp
  -> sender's CouchdbServers registration
  -> binding to the server's external role
  -> server context
  -> BespokeDatabases instance def:#g0vw951sbn
  -> EnteredDatabaseName stored on that exact instance
```

The receiver's normal `cm:MyCouchdbApp` must remain `def:#jb5olprdvg`.

### Model-level mitigation

RepositoryTools and RebootUniverse use stored references for the seven setup cases:
ManageCouchdb, both repository-creation tests, CreateBigBangsDatabase,
ManageBrokerService, Add_public_pages and CreateRepositoryRegistryPublicPage.
RunTest discovers the source resource through the local index, binds the
reference, and retains create/fill permission on that setup reference.

The two repository-creation tests delegate repository creation, NameSpace and
AdminEndorses writes to model-scope actions declared for CouchdbServer$Admin in
CouchdbServer. These writes use the target server's instance-bound authority;
Tester no longer has repository-property permissions. Their Server references
remain for local completion checks, without ReferenceReaders disclosure.

ManageCouchdb delegates server registration and configuration to
`RegisterPerspectivesServer`, declared for the calculated
`CouchdbManagementApp$Manager`. Credentials are explicit String arguments
evaluated by the caller. Tester retains only its CouchdbApp reference and test
bookkeeping, not the Manager's foreign property permissions.

CreateBigBangsDatabase separates its authorities: CouchdbServer$Admin creates the
registration and sets EnteredDatabaseName, BespokeDatabase$CBAdmin creates/fills
Owner and sets Endorsed, and BespokeDatabase$Owner sets Public. Settled stages
carry the exact created registration and Owner. A typed callback to the test's
Tester saves that Owner in the tools app; it does not rediscover a database or
owner with `first`. Finished is set only after the nested actions have settled.
Neither test discloses a private setup reference through ReferenceReaders.

AddModel keeps its Repository, Manifest and Version observation states and
NameSpace/ModelName/VersionNumber/ModelVersions/StartTest interface. Its mutations
now execute as Repository$Admin, ModelManifest$Author, and
VersionedModelManifest$Author. Missing ModelVersions is explicitly passed as an
empty String; asynchronous translation completion remains a separate observer
state. The shared aspect therefore uses native authority for existing
specialisations without rewriting their RunTest bodies.
All 27 active RebootUniverse AddModel specialisations use `StartModelTest`: one
typed call sets their inputs and binds the repository under the existing
AddModel$Tester authority before starting the shared pipeline. Each call retains
its namespace, model version and test name; AddModel_System also supplies its
dependency-version overrides explicitly. The commented-out
AddModel_TestModelDependencies case remains disabled.

RebootUniverse's remaining setup operations also use owning-role actions:

- ManageBrokerService delegates registration, GivenIdentifier and StorageLocation
  to BrokerServices$Manager. After the native creation cascade has supplied the
  BrokerService and its Administrator, a nested action configures its endpoints,
  exchange and name as that Administrator. The caller passes the selected
  storage URL and optional app-specific broker URL explicitly.
- Add_public_pages delegates collection creation to HyperTexts$Manager, Author
  binding to PublicPageCollection$Creator, and collection naming/page creation to
  PublicPageCollection$Author. After PageAvailable has bound the page Authors,
  each Page$Author writes its own title, blocks and conditions. The instructions
  text is an explicit MarkDown argument. The fixed StartPage and Instructions
  identifiers, page content and conditions are preserved. Tester marks success
  only after the nested action chain has settled; the old Boolean staging flags
  are no longer needed.
- CreateRepositoryRegistryPublicPage delegates creation to
  RepositoryOverview$Manager, naming and Manager binding to
  PublicRepositoryOverview$Initializer, and repository bindings to its Manager.
  Tester retains success and owning-app BigBangFinished bookkeeping.

These signatures reuse existing native permissions without adding grants.
Tester keeps local setup references and observations, but no foreign mutation
authority. None of these tests now has ReferenceReaders. Signed property proofs
therefore identify the owning context, rather than a RebootUniverse test context
and its private reference path. Public replay and authority-bundle publication
are unchanged; this model separation does not claim to fix the independent
publication-boundary risk or rewrite previously signed transactions.

RebootUniverse's TestApp Manager now selects a stored, author-bound
ManagerIdentity rather than `sys:Me`, preserving its calculated-role interface
for the test runners. The three calculated Owner roles are also stored bindings.
ExecuteBigBang creates its sub-tests in the app owning the test, not the current
indexed app. Indexes are still used for initial discovery, not for foreign
property-write authority.

This makes the selected resources explicit model data, not evidence that they
were the author's indexed resources. Reference construction and binding must
still pass ordinary authorization and synchronization. It does not supply a
general historical proof environment or change runtime verification. The
provenance regression fixture uses differently populated receiver indexes and
requires the local universe snapshot. A fresh reboot is still needed to exercise
actual delivery, automatic actions and publication.

The system-model write-capable paths found by the subsequent audit also use
installation-independent authority:

- CouchdbManagement's ModelManifest Author and Visitor delegate UpdateModel to
  the model-scope `cm:UpdateInstalledModel` action, declared for
  `sys:PerspectivesSystem$User` in `sys:PerspectivesSystem`. The manifest action
  discovers the local installation and passes the model name, selected version
  URI and public version reference explicitly. The target action finds
  ModelsInUse within that installation and performs the update and bookkeeping
  under its User's existing permissions. Signed property authority follows the
  concrete installation's `User -> ModelsInUse` perspective, not an indexed
  lookup or a manifest-to-installation reference. Manifests no longer register
  installations or disclose them through ReferenceReaders. Existing signed
  transactions using the removed registration paths are not rewritten.
- BrokerContract's AccountHolder writes ConnectedToAMQPBroker through the
  stored Queues binding after settlement, not through `sys:MySystem`.
- BrokerServices and Addressbook retain calculated Manager roles backed by
  stored ManagerIdentity roles. Their local Initializers fill absent identities;
  existing identities are not replaced.
- PerspectivesSystem stores GlobalUpgradeHook and creates it when absent.
  Its unfilled state discovers `sys:UpgradeHook` once; property authority
  follows the binding thereafter.
- ModelTestGroupApp keeps incoming registrations local. Bound Participants
  delegate registration to `mtg:RegisterIncomingModelTestGroup`, declared for
  the target app's Manager. It skips groups already registered as incoming or
  locally owned. App lists consult group names; names are edited inside each
  group under its Developer or Participants authority. Developer retains
  Consult/SetPropertyValue and Participants retains the full Name-property
  permissions previously available through the incoming list. Name provenance
  now follows the group's direct External perspective, without app references.
  The app no longer has a ReferenceReaders role or shares incoming registrations
  with other group members.

Indexes remain in local discovery actions and registration conditions, not in
these property-authority paths. Addressbook's remaining writable OtherPersons
query still uses the shared `sys:TheWorld` root (`def:#TheWorld`), rather than an
installation-specific root. Read-only indexed queries and role-operation-only
paths are outside this mitigation.

The regression fixture compiles the relevant model sources and checks
their native property witnesses, absent Tester mutation authority, absent/filled
bootstrap guards, and incoming/owned-group registration guards. It also
executes all three setup action chains with public storage routed to an isolated
in-memory database, checks their stored property authority and generated
resources, and requires that no RebootUniverse setup resources are published.
It rejects a manifest write through an installation reference with no
author-linked User.
The ARC compilation corpus independently compiles these model sources.
These checks do not publish models or run a universe reboot; real peer delivery
and deployed publication still require the fresh-universe integration check
described above.

## 2. Terminology and invariants

- **Author:** the identity signing a property delta.
- **Source installation:** the installation whose indexed environment was used
  to construct that delta's witness. An author may use multiple installations.
- **Indexed binding:** an indexed name's mapping to a concrete resource in one
  installation. This is distinct from an ARC role's filler binding.
- **Authorization environment:** the source installation identity and indexed
  bindings needed to reproduce a particular authorization witness.
- **Authority evidence:** independently verifiable signed records supporting
  indexed bindings, author linkage, and query traversal.

Indexed names are intended for root contexts and their indexed resources, not
as arbitrary aliases for resources anywhere in a model. Context and role
indexes must both be handled: existing models use indexed roles such as
`sys:Me`, as well as contexts such as `cm:MyCouchdbApp`.

An indexed name identifies exactly one resource within an installation. Once
established, its mapping is immutable during that installation's model
lifecycle; installation of additional models can extend the table.

There is a lifecycle exception in the current PDR: complete model removal
deletes registrations, and reinstallation can mint new resource identifiers.
Whether to eliminate this exception is explicitly debatable in section 9.

Two installations may legitimately map the same name to different resources.
Resource type alone does not establish an indexed binding or ownership.

## 3. Requirements

### Functional requirements

1. Reproduce the originating installation's indexed lookups when checking a
   received property's author provenance.
2. Cover both the subject calculation and the selected perspective's object
   query, including nested calculated roles and properties.
3. Preserve the existing checks: author linkage, applicable model permissions
   and verb, exact selected object, and exact property-bearing instance after
   property replacement and filler resolution.
4. Support an empty or differently configured receiver index. Acceptance must
   not require receiver-side automatic actions to establish the witness.
5. Carry enough evidence for the relevant query traversal, not just its start
   and end resources.
6. Preserve environments through forwarding, stored exports, retries, history
   responses, and checkpoint winners. The original signed delta is immutable.
7. Support bootstrap-era writes, including index-registration evidence, without
   recursively assuming the authority being proved.
8. Explain incomplete or invalid proofs with readable indexed names and types,
   concrete resource identifiers, and the failing verification step.

### Correctness and isolation requirements

1. A signed indexed binding is a claim, not an authorization grant. Verify its
   supporting registration and authority independently.
2. Never substitute arbitrary same-typed resources for an indexed name.
3. Never fall back to the receiver's index when a proof-required lookup is
   absent from the source environment.
4. Never modify ordinary local indexes, even temporarily, to verify a proof.
   Concurrent and nested evaluations must remain isolated.
5. Verification evidence must not trigger automatic actions, publish changes,
   become ordinary GUI-visible data, or enter startup index reconstruction.
6. Do not interpret a partial evidence bundle as a complete installation.
   In particular, omitted facts do not prove absence.
7. Reuse existing model/type normalization and comparison helpers. Signed
   type claims must agree with independently established instance types.
8. Enforce bounded proof size, dependency depth, and evaluation work; detect
   cycles. Exact limits are an implementation decision, with explicit errors.

### Scope

The initial implementation concerns property-provenance verification and its
evidence transport. It does not generically redefine indexed names in ordinary
actions, UI queries, or incoming role-operation authorization.

It does not authorize by trusting a declared subject type, disable checks for
indexed queries, or require rewriting the affected ARC models.

## 4. Proposed signed representation

Extend property provenance with a versioned authorization environment.
Conceptually:

```text
PropertyProvenance
  subject instance and type
  evaluation context and type
  object instance and type
  authorization environment
    environment version
    source installation identifier
    installation-user identifier
    required indexed bindings
      indexed-name kind: context or role
      stable indexed name
      target resource identifier and type
      registration identifier
      supporting signed-record references
    query-evidence references
```

This is a conceptual schema, not a finalized wire type. Context and role
entries should be distinct typed variants in the implementation.

The property signature must bind the environment and the referenced evidence
identities. Evidence may be transported separately and deduplicated; each
record retains its own original signature. Referencing evidence does not
confer authority on it.

Use stable indexed-name/type identifiers on the wire and readable forms in
diagnostics. Use existing resource-scheme conversion consistently, without
changing signed bytes.

In the running example, an entry binds the stable name for `cm:MyCouchdbApp`
to the sender's app. The sender's app identifier must be captured from its
actual lookup; it must not be inferred from the receiver's data or guessed
from the known server identifier.

The environment is per signed delta, not the current transport sender's
environment. Several source installations can occur in one forwarded batch.

## 5. Establishing indexed bindings

### Proposed evidence source

Reuse existing signed histories for
`System$PerspectivesSystem$IndexedContexts` and `IndexedRoles`, rather than
introducing a second registration mechanism:

- Construction and membership of the registration in its source System.
- The registration's Name property.
- Its binding to the indexed context's external role or indexed role.
- Construction/type evidence for the target.
- Independently authorized installation-user/Installer linkage and the
  source installation's identity.

For each binding, verify:

1. The source System is the installation claimed by the environment.
2. Its installation-user relationship is legitimately linked to the author;
   distinguish multiple installations of the same author.
3. The registration is of the correct kind and belongs to that System.
4. Its authenticated name and target match the signed environment entry.
5. The model declares the indexed name for the target's applicable type and
   root context. A matching string property is not sufficient.
6. Each supporting mutation had legitimate construction, binding, or property
   authority under the applicable protocol.
7. Available authenticated evidence does not establish a conflicting binding
   for that name in that installation.

Do not silently choose the first of conflicting registrations. Distributed
verification cannot establish global uniqueness merely from a sender's
selected subset; the installation identity, registration authority and
conflict policy are part of the trust boundary.

### Bootstrap constraint

An IndexedContexts Name write cannot be proved by assuming the very indexed
binding that write establishes. Its authority must bottom out in existing
authenticated bootstrap/construction rules, using explicit instance references.

Before implementation, demonstrate this dependency chain for `MySystem`,
its installation User/Installer, and the first indexed-app registration.
If current bootstrap history cannot provide an independent foundation, define
the required bootstrap protocol extension explicitly. Do not add a blanket
exception for authority-bundle records.

Registration is currently scheduled asynchronously after updating the local
index. The sender must not emit a supposedly complete proof while the signed
registration history is still unavailable. The implementation must arrange
registration readiness or retain the outgoing operation for explicit retry,
without deadlocking the transaction responsible for creating the registration.

## 6. Capturing and exporting a witness

During local witness discovery, trace indexed-name resolutions and the facts
read while evaluating the successful subject/object queries.

- Capture the environment at witness construction time, before signing.
- Keep evidence associated with the successful witness, not unrelated failed
  perspective searches.
- Include dependencies of nested calculations and supported filters.
- Include prerequisite facts needed to establish the selected membership;
  tracing only the final object is insufficient.
- Resolve each indexed binding to its authenticated registration evidence.
- Fail explicitly if required evidence cannot be exported.

The running example additionally needs the sender's app construction,
CouchdbServers membership and binding, server construction, and BespokeDatabases
membership and construction. Existing subject/filler-chain evidence remains
necessary.

The current authority bundle exports mainly subject/object filler chains and
evaluation-context construction. Merely adding an indexed-name table to that
bundle will not solve the complete problem.

Evidence collection must respect disclosure requirements. Registration names
and property reads needed by filters extend the current construction-and-binding
disclosure. Export only required facts, subject to an explicit disclosure
policy; if they cannot legitimately be disclosed, report that the perspective
cannot be remotely verified. Do not export the whole source installation.

## 7. Isolated verification

Use a typed, reader-local authorization scope with:

- The signed author.
- Validated source-installation indexed bindings.
- A read-only view of independently verified evidence.
- Explicit completeness/support information for query evaluation.

The receiver:

1. Checks the universe, format, signatures and evidence references.
2. Validates independently provable prerequisites in dependency order.
3. Builds the isolated read-only view.
4. Validates the indexed bindings against that evidence.
5. Re-evaluates subject and object queries in the source environment.
6. Checks the verb and exact property-storage resolution.
7. Allows ordinary delta execution only after authorization succeeds.

Circular dependencies are not resolved by assuming all records in a bundle
are valid. Distinguish an independently authorized prerequisite from a record
whose authority depends on the property currently being checked.

Do not mix conflicting historical versions to manufacture a successful path.
Existing local facts can supplement evidence only when compatible with the
selected authorization view; local index mappings are never supplementary
source bindings.

Query caching must not capture one installation's indexed values or reuse
environment-dependent results in another scope. Scope restoration must work on
success, failure, cancellation, nested evaluations, and parallel branches.

Foreign index registrations need a verification-only storage/read path.
Ordinary startup index reconstruction must not discover them as local
registrations. Persistence of proof evidence must not imply ordinary resource
installation.

For the example, verification can now traverse the sender's app to
`def:#g0vw951sbn` while the receiver's app remains empty. Only after accepting
the normal transaction may receiver-side actions add its own registration.

## 8. Absence, filters and evidence completeness

Initial support should cover positive structural queries and filters whose
truth can be established from authenticated positive evidence.

The absence of a role or property from a partial bundle does not establish
`not exists`, an empty indexed lookup, or a negative filter result. Similarly,
operations such as selecting the first result or computing an aggregate may
depend on results not disclosed in the bundle.

Evaluate support at the query-operation level, including nested calculations.
Do not infer safety solely from the surface syntax of a filter.

Queries requiring an unprovided completeness proof are explicitly unsupported
or incomplete; they must not authorize. The initial protocol does not attempt
to prove a complete historical installation snapshot.

## 9. Debatable decision: retain indexed mappings in installation history

**Open for debate; not a settled requirement of the protocol design.**

Proposed lifecycle rule:

> Once an installation establishes an indexed-name mapping, retain that mapping
> in its durable installation history, including after complete model removal.
> Reinstalling the model reuses the reserved resource identifier.

This would make the mapping table append-only for the installation's lifetime,
not merely for one uninterrupted installation of a model.

### Advantages

- One name has one target per installation, including across reinstalls.
- Proofs need not select among successive index-binding epochs.
- Reinstallation cannot silently redirect previously signed indexed references.
- Conflict diagnostics and immutable-binding checks become simpler.

### Costs and unresolved consequences

- Model removal no longer forgets all model-related identity metadata.
- A reservation must be separate from an active resource/index entry; retaining
  the identifier must not make an uninstalled app appear available.
- Reusing an identifier does not specify whether to restore old data or create
  fresh state. Existing deletion histories, versions, checkpoints and causal
  metadata must not be bypassed or reset accidentally.
- Indexed roles inside a recreated root need a consistent identity policy too.
- Backup/restore, installation cloning, account deletion, and an intentional
  new installation must define whether they preserve or replace the namespace.
- Startup/import paths must enforce uniqueness and reject conflicts rather
  than silently overwrite reservations.
- Retained mappings do not mean deleted resources or private data should remain
  ordinary live application data.

### Alternative

Retain immutable bindings within explicit model-installation generations.
A complete uninstall/reinstall creates a new generation and mapping; the signed
authorization environment identifies the relevant generation and evidence.

This preserves current fresh-identifier behavior but adds generation selection
to proofs and lifecycle management.

### What either choice does not solve

Even a permanently immutable name-to-ID mapping does not make CouchdbServers
memberships, role bindings, filter properties, model versions, or resource
existence immutable. A proof still needs a defined, causally consistent
authorization view for those facts.

In the running example, stable identity for the sender's CouchdbManagementApp
removes one historical ambiguity. It does not itself prove that the app
contained the server registration when the property was written.

## 10. Historical evidence and outcomes

The target semantics are to verify the authority exercised by the originating
write, not to ask whether the receiver's present local environment can reproduce
it. Exact evidence references must identify compatible signed facts and the
applicable model semantics.

Before implementation, specify how those references relate to causal/version
history, including legitimate later unbindings or deletion. A bundle containing
individually valid signatures is not necessarily a coherent historical view.
This remains a design obligation even if section 9's persistent-mapping rule
is adopted.

Distinguish:

| Outcome | Treatment |
| --- | --- |
| Required evidence not yet available | Keep pending; identify missing records. |
| Independently established contradiction | Reject/quarantine under the applicable existing outcome rules. |
| Unsupported completeness requirement | Explain the limitation; do not silently authorize or retry indefinitely without visibility. |
| Invalid signature, malformed proof, or unsupported universe | Reject through the corresponding protocol-validation path. |

Diagnostics should identify source installation, indexed name, source target,
registration evidence, and failed traversal step. The receiver's own mapping
can be shown as explanatory context, never used as a fallback.

## 11. Protocol cut-over

A universe restart is the intended deployment strategy because the observed
failures occur during the universe's earliest construction.

- Define the new universe identifier and minimum reader/format versions during
  implementation; this proposal assigns no version numbers.
- Readers must not ignore the new environment and accept using local indexes
  or a self-declared subject type.
- Define mandatory provenance and any narrowly justified bootstrap exceptions
  explicitly for the new universe.
- Do not rewrite old signed deltas to manufacture new proof fields.
- Property checkpoints and forwarded exports retain the original winner's
  environment and evidence references.
- Existing intentionally provenance-free public replay and verified-key
  bootstrap paths need explicit integration decisions, not accidental bypasses.

The restart does not replace tests for first-installation/bootstrap ordering.

## 12. Acceptance tests

1. **Original failure:** two PDRs have different CouchdbManagementApp indexes;
   the receiver's app has no CouchdbServers. The valid CreateBigBangsDatabase
   write succeeds using sender evidence, without pre-populating the local app.
2. A receiver whose own app reaches a different server cannot substitute that
   path for missing source evidence.
3. Correct author/Tester evidence but missing intermediate membership or binding
   leaves the write pending, then permits it after legitimate evidence arrives.
4. Forged registrations, wrong installation ownership, conflicting mappings,
   wrong target types and cyclic authority dependencies never authorize.
5. Indexed roles and calculated subjects are verified against the source
   environment, including separate installations belonging to the same author.
6. Only the exact claimed object/storage/property is authorized; a same-typed
   unrelated instance is rejected.
7. Nested and concurrent verification, failure and cancellation do not leak
   source bindings or cached results into normal queries.
8. Foreign evidence never changes local indexes, including after process restart,
   and does not trigger automatic actions during verification.
9. Forwarding, checkpoints, offline retries and evidence deduplication preserve
   the original signed environment.
10. Negative/absence-dependent or otherwise incomplete filters cannot exploit
    omitted facts to become true.
11. First-universe bootstrap proves index registrations without relying on the
    registration currently being proved.
12. Exercise the chosen uninstall/reinstall policy, fresh-process restoration,
    and historical writes after reinstallation. Verify active state, identity,
    deletion/version history and reservation persistence separately.
13. Old-universe/unsupported readers cannot silently use weaker semantics.
14. Unavailable or undisclosable proof data and proof-size/work limits produce
    explicit outcomes.

## 13. Implementation outline and decisions to close

Suggested implementation order:

1. Settle the lifecycle choice in section 9 and the historical-view contract.
2. Specify independently verifiable bootstrap and registration evidence.
3. Add typed authorization scopes and indexed-lookup/evidence tracing.
4. Implement bounded evidence export, isolated reads and positive-query
   verification.
5. Integrate wire format, mandatory-proof policy, checkpoints and forwarding.
6. Run two-PDR and bootstrap tests, update runtime/reference documentation,
   then perform the agreed universe cut-over separately.

Likely integration points:

- [Property provenance](../src/core/typeChecking/propertyProvenance.purs):
  witness capture, proof checking and diagnostics.
- [Delta types](../src/core/sync/typesForDelta.purs) and
  [wire representation](../src/core/sync/versionedDelta.purs): signed schema.
- [Indexed lookup](../src/core/names.purs) and
  [query execution](../src/core/queries/unsafeCompiler.purs): scoped resolution.
- [Authority export](../src/core/sync/deltas.purs): dependency evidence.
- [Indexed construction](../src/core/instances/instanceBuilders.purs),
  [startup index reconstruction](../src/core/recompileBasicModels.purs), and
  [model removal](../src/core/typePersistence/modelRemoval.purs): lifecycle and
  local-index isolation.

The protocol should not be implemented as merely a signed lookup-table override.
Its essential contract is that the receiver can independently verify both the
source environment and the authority-bearing path through that environment.
