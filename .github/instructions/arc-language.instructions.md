---
applyTo: "**/*.arc"
---

# ARC language reference for model work

Use this reference whenever creating, reviewing, explaining, or debugging a Perspectives model. Treat ARC as an executable, typed domain-specific language, not as prose or ordinary SQL/RBAC configuration. Check the parser and runtime documentation cited at the end when a question depends on implementation details or newer syntax. Do not infer a language rule from syntax coloring alone.

## 1. Model structure and names

An ARC source file declares one model context:

```arc
domain model://example.org#ModelName
  use sys for model://perspectives.domains#System
  use this for model://example.org#ModelName
  case Example
    user Manager = sys:Me
```

Indentation delimits nested declarations and blocks. Preserve the parent/child indentation when adding a declaration. `domain` identifies the model; `case`, `party`, and `activity` introduce other context types. `use prefix for model://...` imports a model, and a prefix qualifies names from that model (`sys:Me`). A fully qualified type name has the form `model://namespace#Model$Context$Role`; local names are resolved in their containing context. Do not confuse a type name with an instance.

Contexts contain role types. At runtime a context instance contains role instances; a role can be bound to a filler role instance. Bindings are navigable in both directions. Context and role types form the network that ARC queries traverse. There is no empty context.

## 2. Contexts, roles, properties, and aspects

Common role declarations:

```arc
context Meetings (relational) filledBy Meeting
user Organizer filledBy sys:TheWorld$PerspectivesUsers
thing AgendaItem (relational)
context CurrentMeeting = filter Meetings with Name == "Planning"
```

`user`, `thing`, and `context` declare role types within a context; `external` declares that context's special `External` role. `public` declares a calculated role backed by a public resource. A role without `=` is enumerated/stored. A role with `= <query>` is calculated: its instances are query results, not separately created role instances. Calculated roles are relational by default; `(functional)` constrains the result to at most one, and `(default)` marks a default user role. Enumerated roles are functional by default (at most one); `(relational)` permits multiple instances. `(mandatory)` expresses a required role.

An indexed context or role declares a name used to find/index its instances. An indexed name is not a unique identity guarantee unless the model/runtime operation enforces uniqueness. The top-level `use` declarations import models; an `aspect` composes types, while `filledBy` describes instance-level binding constraints.

Identity annotations follow a declared context, role, property or view name, before attributes or `=`: `user Groepswerker <previously: Regisseur> (relational)` continues the stable identity of the previous `Regisseur`; `thing Notitie <<new>>` declares a new identity. They only affect stable-identity decisions against the baseline mapping and can be removed after the source has been stored. The compiler rejects uncertain renames, reused historical names and same-name role kind changes until annotated; states and actions cannot be annotated. See `packages/perspectives-reference/identity_annotations.adoc`.

`filledBy` constrains which role types may fill the declared role:

```arc
thing Participant filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
thing Vehicle filledBy Car, Bicycle
```

In a filler type, `+` means both component types are required (a product/conjunction); comma-separated alternatives mean either type may fill it (a sum/disjunction). Parenthesize a product when it occurs among alternatives. This is a type constraint, not an instruction to create or bind a filler.

`filledBy public <type-expression>` additionally requires the immediate filler to be a public resource. For example, `thing Model filledBy public cm:ModelManifest$Versions` retains the public reference even when a private counterpart exists locally. The qualifier applies to the whole type expression and is inherited from role aspects. It does not publish either instance or grant permissions. Private fillers are rejected; existing private bindings are reported during model installation/update and must be explicitly removed and refilled.

Properties are declared under roles:

```arc
property Name (mandatory, String)
property Remarks (relational, String, authoronly)
property AuditTrail (String, fullhistory)
property DisplayName = Name
```

Built-in ranges include `Boolean`, `Number`, `String`, `DateTime`, and `Email` (and other ranges supported by the current parser). Properties are functional by default; `(relational)` allows multiple values. `(mandatory)` requires a value. A calculated property uses `= <query>` and is read-only as a derived value. Property facets and supported ranges are parser-defined; inspect `arcParser.purs` rather than guessing a range or facet.

`fullhistory` applies only to enumerated/stored properties, not calculated properties, roles, or perspectives. It requests retention of all legitimate local and received property history instead of the default checkpoint plus ten recent changes. Omission (including older compiled models without this metadata) means false. It does not grant read, write, or synchronization permissions and does not override `selfonly` or `authoronly`. Authenticated peers entitled to disclose the property may certify checkpoints without having write permission; this does not authorize them to create property changes.

An `aspect` composes type definitions without creating a separate filler binding. A role aspect contributes the aspect role's type constraints/properties to the role; a context aspect contributes the aspect context's roles to the context. Aspects can themselves have aspects. Use `aspect <qualified-name>` on a role and `aspect <qualified-context-name>` in a context declaration. A context can explicitly reuse an individual imported user role with `aspect user sys:Upgrader`, without inheriting that role's whole declaring context. Its perspectives must still reach their intended objects. Role aspect property mappings can explicitly map an aspect property to a replacing property; verify the parser's `where ... is replaced by ...` syntax before writing a mapping. Use `filledBy` instead when a real, independently existing filler instance and navigable binding are intended. Aspects are not inheritance of instances and do not create copies of the aspect's instances.

## 3. Queries and expressions

Queries are typed, set-valued traversals of context/role instances and property values. They are used for calculated roles and properties, state conditions, perspectives, filters, and statements. A query can yield zero, one, or many results; use `exists` where a Boolean existence test is intended.

Typical navigation:

```arc
context >> Meetings >> binding
me >> binder Participants
binding >> context
extern >> binder Members
```

`>>` composes query steps left to right. Role identifiers select roles in the current context; `context` selects the containing context, `extern` its external role, `binding` follows a role's filler, and `binder` finds roles filled by the current role. `me` denotes the local user's role in the relevant context. Parenthesize nested expressions to make the query domain and traversal direction explicit.

`allfilledroles` selects all directly filled roles from locally known inverse links, across concrete role/context types. Its result retains the input type only as a filler-contributed lower bound (`FROLE`), not as the result's own role/context identity. In this minimal version, use results in calculated thing/user roles, aggregation/existence checks, or bulk `bind_`; use `binding` to regain a concrete typed filler before property/context navigation. `context`, direct property lookup, and another `allfilledroles` on these opaque results are unsupported. Bulk `bind_` on these results keeps a functional replacement, skips targets lacking `Fill`/`CreateAndFill` permission with a warning, and validates actual filler restrictions and cycles before scheduling permitted replacements. Ordinary `bind_` remains single-target.

Common operators include:

- `filter <set-query> with <predicate>` filters the left-hand result set.
- `role-query sorted [ascending|descending] by property-query` orders roles by a functional key; `property-query sorted [ascending|descending]` orders values. Ascending is the default, missing role keys are last, and equal keys use role identifiers as a tie-breaker. Order is guaranteed at the sorted expression's result, not through later set operations or traversal.
- `exists <query>` and `not exists <query>` test non-emptiness and emptiness.
- `and`, `or`, `not`, comparisons (`==`, `!=`, `<`, `<=`, `>`, `>=`), and arithmetic operate on compatible values.
- `union`, `intersection`, `difference`, and `orElse` combine query results with distinct semantics; do not substitute one for another. `A difference B` keeps only results of `A` absent from `B`, retaining `A`'s type; use parentheses to make grouping explicit in mixed set expressions.
- `filledBy`, `fills`, `binds`, `matches`, and type-reflection operations test bindings, values, or types.
- `letE ... in ...` introduces read-only expression bindings; `letA ... in ...` binds query results for an action's staged statements.

ARC is whitespace-sensitive at the block level. Query operator precedence and accepted literal/range syntax are parser-defined; use parentheses rather than assuming precedence from another language. A condition such as `not exists X` uses absence as information (the closed-world aspect of evaluation), so its outcome can depend on when a state is evaluated during a transaction.

## 4. Perspectives are the access model

Screen table columns can use `fields` entries with `columnWeight = <positive integer>`. Widths are proportional across visible columns, with unspecified weights defaulting to 1. This also applies to master tables, not form widths. Weights support all property ranges; only `minLines`/`maxLines` require String properties. Without explicit visible weights, automatic table layout is unchanged.

Use `nocolumntitles` inside a `table` or `master` section to visually hide column titles while preserving accessible headers. Titles are shown by default; the keyword is not valid in forms or detail sections.

`sys:SortedRole` supplies a stored String Index and an Unranked initialization state; include `aspect user sys:SortedRoleInitializer` in the containing context. Tables automatically hide and sort by Index when it is loaded; moving requires the table user's Consult/SetPropertyValue permission. Utilities NextRank/RankBetween generate lexical ranks, with empty query results as open boundaries. Never use private facets to hide a shared ordering key.

A perspective relates a user role (the subject) to a role or query of roles (the object) and specifies what that user can see and do. Model every intended access path; a type declaration, binding, aspect, screen, or property does not itself grant permission. Treat perspectives as the model's authorization and visibility policy, similar to RBAC but with query-selected objects, state-dependent rules, and synchronization semantics.

Basic shape:

```arc
user Manager = sys:Me
  perspective on Meetings
    all roleverbs
    props (Name) verbs (Consult, SetPropertyValue)
```

`perspective on <query>` defines the current user role's permissions on the query's result. `perspective of <role>` expresses perspective rules from the specified role. Nested perspectives, `in state` blocks, and perspective `action` declarations refine access over traversed objects and states. Permissions may therefore vary with the current state and with the object reached by a query.

When selecting the user's role in a context, an explicit user-role preference takes precedence over the model's `default` role. The model default takes precedence over the enumerated role recorded as the context's `me`; without either preference or default, the runtime uses that enumerated role before searching for other locally filled user roles.

Role verbs govern operations on roles and bindings; property verbs govern operations on property values. `view`/`props` declarations specify property access, while `only`, `except`, and `all roleverbs` constrain role operations. Explicitly grant only the verbs needed. `Consult` is read access; `SetPropertyValue`, `AddPropertyValue`, `RemovePropertyValue`, and `DeleteProperty` concern property values. Exact role verbs and defaults are defined by the parser/runtime; do not invent verbs. A screen is presentation, not an authorization boundary.

Property permissions can extend through a selected object's actual filler chain, including disjunctive filler restrictions. If type-level authorisation cannot establish a received write's permission, the runtime requires a concrete witness linking the signed author, subject instance, perspective query result, and exact property-bearing instance after replacements. Query filters still apply, and `me` is evaluated for the original author. Historical received writes consider permissions in any declared state, not just the state active on receipt.

### `selfonly` and `authoronly`

These modifiers have different purposes and can apply to a perspective or a property:

- `selfonly` on a self-perspective restricts that perspective to the same role instance (for a multirole user, not every instance of the role type). `selfonly` on a property restricts visibility of its values in the self-perspective. It is useful only when the user role and object/property role have the intended self relationship.
- `authoronly` on a perspective keeps role instances authored by one user private from other authors for synchronization purposes. `authoronly` on a property keeps each author's values private on a shared role instance.

Example property declaration: `property PrivateRemark (String, authoronly)`. These modifiers do not replace ordinary perspective permissions, and they are not interchangeable: use `selfonly` for the user's own role/value and `authoronly` for the author's private role/value. Consider all other perspectives on the same role before claiming data is private. In particular, apply the modifier to the correct object/property and check how the role is synchronized.

Externally visible perspectives cannot use filters whose predicates depend on either private facet, including through calculated roles, properties, or used expression bindings: selection membership can reveal the value. The compiler exempts `authoronly` perspective objects and calculated subjects provably limited to `me`. Other calculated subjects remain checked, even for `authoronly` perspectives, because calculated-user detection can send context construction history. `selfonly` perspectives are not necessarily local. Ordinary private-property uses outside filter predicates are not rejected by this rule. Recompile existing models to apply the check. Opaque external functions and replacements introduced later by other models are not statically covered: an external function can read private data without detection, so avoid it in such filters unless its dependencies are independently known to be safe.

## 5. States and automatic actions

States are named, query-conditioned parts of a context or role type:

```arc
state Ready = exists Participants
  on entry
    do
      Status = "ready" for extern
  on exit
    do
      Status = "not ready" for extern
  state HasOrganizer = exists Organizer
    on entry
      do
        ...
```

A state becomes active when its condition is true and exits when it is false. Nested states are evaluated within their parent state's active scope; a nested state is not active if its parent is inactive. Contexts have an always-true root state; role declarations also have a root state. State conditions are queries, not imperative tests. `on entry` and `on exit` blocks run automatically on transitions; actions can create further changes, which can themselves change state conditions.

An evaluation that leaves a state unchanged does not prevent later reevaluation in the same transaction. After a state enters or exits, normal evaluation preserves that activation until the next transaction, preventing repeated condition-driven transitions. Active parents still revisit their substates. Forced exits caused by an enclosing state exiting or an instance being removed still apply.

`do [for <user-role>]` declares an automatic action for a state transition. Without `for`, the current subject/user role is used when the state supplies one. An action can also be declared by `action <Name>` and can be exposed through a perspective. State and perspective scope determine which role/context instances and local names are available; verify scope before reusing an expression in another block.

### Model-scope context actions

A named context action can be declared directly in the model's `domain` body with both explicit signature clauses, in this order:

```arc
action InitialisePerspectivesRepository
  for cm:CouchdbServer$Admin
  in cm:CouchdbServer
  letA
    repo <- create role Repositories
  in
    NameSpace = "perspectives.domains" for repo
```

The containing model owns the action; the signature selects an existing user role type and a target context type, which may be imported. The body runs in a supplied instance of that target context. Unqualified roles such as `Repositories` resolve against the target context; prefixes retain their meaning from the defining model's imports. The body may also be an ordinary statement sequence instead of `letA`.

The signature grants no rights: the caller must fill the specified actor role in the target context, and that role's existing perspectives govern writes. Existing nested user-role/perspective actions keep their syntax and scope; do not add mandatory signature clauses to them.

For a calculated signature actor (including `= me`), runtime validation requires the selected local role instance to occur in that actor's query results in the target context. An unrelated local role filled by the same author does not satisfy this check. Enumerated signature actors retain the role-specialisation check.

Invoke an externally owned action with `runContextAction ru:InitialisePerspectivesRepository for cm:CouchdbServer$Admin in server`, where `ru` imports the defining model and `server` yields the target context. Resolve the fully qualified action identity in the defining model, not in the model owning the target context. The supplied actor/context must match the signature and remain the same through settled stages. This is local action composition, not an RPC to another machine.

### Typed action parameters

Both context and perspective actions may declare typed parameters: `action InitialiseManifest(source: context mm:AddModel, version: String)`. Types are property ranges, `role <RoleType>`, or `context <ContextType>`. Names start with a lowercase letter followed by letters or digits, and must be unique. ARC keywords and the standard variables `origin`, `currentcontext`, `currentactor`, and `notifieduser` are reserved.

Supply positional expressions after the invoked name: `runContextAction ru:InitialiseManifest(currentcontext, VersionNumber) for cm:Repository$Admin in repository`. `runRoleAction` has the same argument syntax. Every parameter receives exactly one item: the compiler requires functional argument queries and checks count and type (including role/context specialisation); empty or multiple runtime results fail explicitly. All expressions are evaluated in the caller before entering the callee's frame, and the bound values survive `once settled` without reevaluation. Parameters confer no rights and do not expose ambient caller variables. No defaults, optional parameters, or return values are supported; argument-free declarations and calls retain their behavior.

## 6. Statements, side effects, and transaction ordering

Action bodies contain ordered statements, commonly:

```arc
create role AgendaItem in context
bind me to Organizer in context
Title = "Draft" for AgendaItem
remove filler of Organizer
remove role AgendaItem
```

Other parser-supported statements include:

- `create context <ContextType> [named <query>] [bound to <RoleType>] [in <context-query>]`
- `create role <RoleType> [named <query>] [in <context-query>]`
- `bind <filler-query> to <RoleType> [in <context-query>]` and `bind_ <role-query> to <binder-query>`
- `move <role-query> [to <context-query>]`
- `remove filler of <filled-role-query>`, `remove filler <filler-query> from <filled-role-query>`, and `remove role|context <query>`
- `remove context locally <context-role-query>`: removes the filling contexts from this installation only, and thereby leaves them (the user's own user roles in them are removed at peers). The context role instances remain. Requires `RemoveContextLocally`, `RemoveContext` or `DeleteContext`
- Property assignments such as `<Property> = <query> [for <role-query>]`, and `delete property <Property> [from <role-query>]`
- `callEffect`, `callDestructiveEffect`, `runContextAction`, and `runRoleAction` (see their dedicated sections)

These forms are a quick guide, not a substitute for the statement grammar; `create_ context` and the `remove as filler` forms have distinct signatures. Statement operands are queries and may select multiple targets; check cardinality and authorization rather than assuming a single result.

The source order is not the execution order for all operations. The runtime accumulates changes and runs constructive work/state evaluation through a transaction cascade; destructive assignments (for example unbinding/removing roles or contexts and destructive external effects) are deferred and performed in the destructive phase, after constructive processing, even when written earlier in the action. A mutation can make a state enter or exit; its automatic actions can make more mutations and trigger more states. The runtime repeats state/action processing until it reaches a stable pass. Design for convergence and avoid state/action cycles.

Important qualification: state exits and their `on exit` actions can occur during the cascade before the deferred physical removal. Do not assume an `on exit` action itself runs last. Conditions using `not exists` can also be sensitive to evaluation timing; inspect transaction behavior before relying on a transient intermediate absence.

### `once settled` (not `once delayed`)

`once settled` separates an action into stages:

```arc
letA
  item <- create role Item
in
  Name = "draft" for item

  once settled
    Status = "ready" for item
```

The first stage runs in the current transaction. A later stage is queued as a continuation and runs only after the current logical transaction, including changes and state/action cascades it triggers, has settled. Each continuation waits for the previous stage. The continuation runs as a new transaction; it is not merely a pause within the original transaction. Without `letA`, put `once settled` at the stage boundary and indent the following statements under it. In `do for <role> once settled`, the header delays that `do` stage; a further `once settled` in its body delays the next stage.

An embedded transaction/action invocation is distinct from a settled continuation. `runContextAction <action> for <role> in <context-query>` and `runRoleAction <action> for <role> on <role-query> in <context-query>` invoke another action and await its chain, including its settled stages, before the caller proceeds. They are useful for explicit, depth-first action composition; do not model them as fire-and-forget calls.

The runtime also embeds a sharing transaction for local automatic reactions while processing a non-sharing transaction received from a peer. The peer's deltas are not re-sent; changes made by this installation's own state/action reactions are distributed under the local user's identity. The embedded transaction settles before control returns to the outer transaction.

## 7. External functions and effects

Use the correct calling form:

```arc
Computed = callExternal util:SomeFunction( Input ) returns String
```

`callExternal <qualified-function>(arguments) returns <type>` is an expression query for an external function that returns values and has no Perspectives-data side effect. Its declared result type and argument types/count must match the registered function. It is appropriate in calculated values and conditions; it is not an action statement.

```arc
callEffect util:SomeEffect( Input )
callDestructiveEffect util:SomeDestructiveEffect( Input )
```

`callEffect` and `callDestructiveEffect` are action statements and return no query value. Use `callEffect` for an effectful operation and `callDestructiveEffect` when the effect is destructive; destructive effects are deferred with destructive assignments. External function/effect names are registry entries, often qualified by an imported prefix. The model language cannot declare or implement arbitrary external functions; inspect the registry for valid names and signatures.

## 8. Model-assistance procedure and implementation references

When asked to construct or diagnose a model:

1. Identify the model URI, imports, context nesting, role types, filler constraints, and whether each role/property is stored or calculated.
2. Trace the exact query from its starting context/role through every `>>`, `binding`, and `binder`; state the expected result type and cardinality.
3. Identify the acting user role and the relevant object role, then inspect every applicable perspective, state refinement, verb, and privacy modifier. Do not treat a UI screen as authorization.
4. For state-driven behavior, trace condition changes and all entry/exit actions as a cascade. Account for deferred destructive work and place dependent statements after `once settled` only when they truly require settlement.
5. Verify called external functions/effects, their registration and signatures, and whether they are pure or destructive.
6. Use parser/runtime sources and tests to settle uncertain syntax or semantics. Do not silently “correct” established model syntax based only on this summary.

Relevant in-repository sources:

- `packages/perspectives-core/src/arcParser/arcParser.purs` — model, role, property, perspective, state, and screen grammar.
- `packages/perspectives-core/src/arcParser/expressionParser.purs` and `statementParser.purs` — query and assignment grammar.
- `packages/perspectives-core/src/arcParser/arcAST.purs`, `expressionAST.purs`, and `statementAST.purs` — parsed language forms.
- `packages/perspectives-core/src/arcParser/arcParserPhaseTwo.purs` and `arcParserPhaseThree.purs` — name resolution, type checking, and query compilation.
- `packages/perspectives-core/docsources/query-subsystem.md` — query evaluation and external calls.
- `packages/perspectives-core/docsources/transaction-execution.md` — transaction cascade, destructive scheduling, embedded transactions, and `once settled`.
- `packages/perspectives-core/src/model/` and `packages/language-perspectives-arcII/arc sources/` — working model examples; examples demonstrate usage but do not override parser/runtime behavior.
