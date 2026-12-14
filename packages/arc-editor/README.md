# ARC editor (proof of concept)

A standalone Monaco editor for the ARC source of a `VersionedModelManifest`. It runs in its own browser tab and talks to the **same SharedWorker (and therefore the same PDR)** that MyContexts already runs. It never starts or reinitialises a PDR itself. 

## How it works

1. **Launch.** In MyContexts, open a `VersionedModelManifest` and choose *Edit ARC source* from the context-actions menu. MyContexts opens `<base>/arceditor/` in a new tab, with these URL parameters:
   - `manifest`: the manifest's External role instance.
   - `type`: the context type.
   - `role`: the user's role type.
   - `workerUrl` and `workerName`: the URL and name of MyContexts' own SharedWorker, taken from `getSharedWorkerConnection()` in perspectives-proxy.
2. **Connect.** The editor calls `configurePDRproxy("sharedWorkerChannel", { sharedWorkerUrl, sharedWorkerName })`. A SharedWorker is shared only when origin, script URL and name are all identical, so the editor must be served from the same origin as MyContexts. If `pdrStarted()` returns false, the editor tells the user to open MyContexts and log in.
3. **Load.** The editor subscribes to `ArcSource`, `ArcFeedback`, `ArcFile`, `VersionedModelURI`, `DomeinFileName`, `Published`, `AutoUpload`, `Store`, `ApplyInSession` and `LastUpload`. These subscriptions keep the editor up to date continuously.
4. **Save** (button or Ctrl/Cmd+S). One `proxy.saveFile` call replaces the `ArcFile` attachment. This is exactly what uploading a file on the manifest screen does. The model's own states then compile, store and apply the source according to the manifest settings. The editor reads those settings but never writes them, and it never assigns `ArcSource` directly.

The editor refuses to save if the user is not an Author, the version is `Published`, or compiler preflight fails. Preflight uses the manifest's current model and `BasedOnVersion`; if the source or manifest changes during validation, retry the save. Unsaved changes produce a warning when the tab is closed. Errors are shown as visible notices.

**Identity decisions.** Preflight compiles against the stored identity mapping. If a rename is uncertain, an annotation is invalid, or a historical name is reused, the save is refused and the errors are shown as markers at the affected declarations. Resolve them by writing `<previously: Name>` or `<<new>>` after the declared name (see the reference manual chapter *Identity annotations*). Preflight and later storage are separate operations; storage compiles and validates again.

After a stored compilation, **Identity changes** compares canonical names using their complete stable identities. It lists renamed, added, removed and ambiguous entries, with unchanged identities expandable. A matching identity records the compiler's assignment, not the modeller's intention: swapping two definitions while retaining their names may not produce a rename. A first compilation without a previous sidecar has no comparison. The report is stored with the compiled model and includes the source it describes; the editor waits for a new report matching the saved source rather than treating `ArcFeedback`'s earlier `OK` as proof of storage. When automatic compilation or storage is disabled, or storage cannot be confirmed, no changes are claimed. When the editor text equals the source of the displayed report, **Remove confirmed identity annotations** deletes all identity annotations from the text; save afterwards to store the cleaned source.

Indentation uses 2 spaces with soft tabs, and indentation detection is turned off. Syntax colouring is a Monarch port of `packages/language-perspectives-arcII/syntaxes/arc.tmLanguage.yaml`.

### Deviation from the issue

The launch entry is part of MyContexts (`src/www.tsx`, `src/arcEditorLaunch.ts`), not an action in the model. A model action cannot open a browser tab, and adding one would mean republishing CouchdbManagement.

## Build, test, demo

```bash
pnpm install
pnpm -F arc-editor test                  # unit tests (node:test, Node >= 22.6)
pnpm -F arc-editor build                 # dist/, base = <mycontexts buildPath>arceditor/
pnpm -F arc-editor build:into-mycontexts # copy into ../mycontexts/dist/arceditor
```

MyContexts' `publish:www` and `publish:root` scripts also run `build:into-mycontexts` after building MyContexts and before uploading, with `BUILD_PATH=/www/` and `BUILD_PATH=/` respectively.

`BUILD_PATH` overrides the base path; for example, use `BUILD_PATH=/` for the MyContexts dev server and copy `dist` to `mycontexts/public/arceditor`. Then:

1. Serve MyContexts with the editor under `arceditor/`.
2. Log in and open a manifest you are an Author of.
3. Choose *Edit ARC source*.
4. Edit the source and save.
5. Watch `ArcFeedback` change in both the editor and MyContexts.

## Language Server

The PDR in the SharedWorker doubles as an LSP server for ARC (`Perspectives.Lsp.Server` in perspectives-core).

**Why the PDR is the server.** The PDR already contains the only ARC parser and compiler. It also holds all installed models, which are needed to type-check against dependencies and to jump into them. A separate server would duplicate both, or would have to talk to the PDR anyway. The costs are these:
- analysis runs on the same thread as the user's PDR;
- the protocol has to be tunnelled.

The mitigations:
- the client debounces edits (600 ms);
- each request is handled in a forked fiber;
- analyses are side-effect free: the model is not normalised, cached or stored;
- stale results are dropped by document version.

**Transport.** `proxy.lsp(message)` sends one JSON-RPC message as API request `Lsp`. It resolves with the response plus any notifications (e.g. `publishDiagnostics`) emitted while handling it. There is no server push beyond that.

**Supported methods.**
- `initialize`, `initialized` and `shutdown`.
- `textDocument/didOpen`, `didChange` and `didClose`: full sync only.
- `textDocument/publishDiagnostics`:
  - The diagnostic `code` is the `PerspectivesError` data constructor name.
  - The range comes from the constructor's `ArcPosition` arguments, not from the printed message.
  - Compiler warnings appear at line 1 with severity Warning.
  - The feedback pane also lists live errors and warnings for the currently displayed source,
    with counts, in an initially expanded **Live diagnostics** section. This list updates
    on analysis and when navigating between sources, and disappears when there are no
    diagnostics. It is separate from ArcFeedback, which describes the last saved compilation.
  - Two independent, initially unchecked options control provenance visibility:
    **Show informational provenance warnings** reveals `CalculatedRoleAuthorityUnverifiable`;
    **Show Onlooker provenance warnings and readers** reveals receivers whose role
    can ultimately only be filled by Onlookers, including indirect and calculated roles.
    A role that also allows ordinary users is not Onlooker-only.
  - With Onlookers hidden, mixed warnings retain their ordinary readers and their
    receiving perspective objects. Onlooker-only warnings disappear. The diagnostic
    count reports how many warnings are hidden; the controls remain accessible when
    everything is hidden, including on the first analysis. Changes immediately update both the list and Monaco markers,
    without recompilation, and apply across sources for the lifetime of the tab.
  - These are presentation filters: full compiler warnings and saved ArcFeedback are
    unchanged. An older PDR without receiver metadata still supports the informational
    filter, but its Onlooker warnings remain visible rather than guessing from names.
- `textDocument/definition`: for contexts, roles, properties and views, and for the names of indexed contexts and roles (`indexed sys:MySystem`; it jumps to the `indexed` declaration). It works both in the edited model and in installed dependencies.
- `textDocument/references`: all places where the type under the cursor is declared or referred to, in every document open on the server (the edited model plus the installed models visited so far).
- `textDocument/completion`: inside the property list of `props (...)` (also `with props (...)`, `without props (...)`), all properties of the object: in a perspective, the object of the perspective (`perspective on X`, or the enclosing role for `perspective of U`); in a screen, the role of the `table`, the `form` or the master/detail section; including those from aspects and the filler restriction. Because a request makes the PDR recompile pending edits, suggestions are not shown while typing: invoke them with Ctrl+Space, or type `(` or `,` in the list.
- `perspectives/members {textDocument, position}`: all properties of the enumerated role, or all roles of the context, under the cursor. Members mixed in from aspects are included, recursively; each member reports the type that declares it (`origin`) and its location. The editor exposes this as the context menu actions *Show All Properties of Role* and *Show All Roles of Context*; clicking a member jumps to its definition.
- `perspectives/perspectivesOn {textDocument, position}`: `{target, kind, users}`: one entry per perspective, in every open document, of a user role on the role or property under the cursor (a perspective on a role, or a perspective whose `props`/`view` cover the property; `props` without a list covers all properties of the object). Each `location` is the start of that perspective. The editor exposes this as the context menu actions *Show User Roles With a Perspective on Role* and *... on Property*, listed in the side panel.
- `perspectives/modelSource {uri}`: returns the ARC source of an installed model for `perspectives-model:<model uri>` locations. The editor shows that source read-only.
- `perspectives/identityChanges {modelUri, store}`: returns the most recent stored identity report for a versioned model, from the repository or local model store.
- `perspectives/identityLocations {uri, source}`: returns declaration positions only when the document and its analysis match the report's source. Current names with positions can be clicked in the identity report; links refuse to navigate after the source changes.
- `perspectives/preflightSave {manifest, modelUri, source}`: compiles without storing the model using the manifest's current baseline and returns `{errors, diagnostics}`: rendered compiler errors and their positioned diagnostics. It refuses to validate if the manifest inputs change during compilation.
- `perspectives/identityAnnotations {source}`: the ranges of the identity annotations in the source, for the cleanup action.

Every jump (to a definition, a reference, a member or a positioned feedback message) is recorded in a navigation history. Use the Back/Forward buttons, Cmd+Option+Left/Right on macOS, or Alt+Left/Right on Windows/Linux to move through it.

**Limitations.**
- The whole file is re-parsed and re-compiled on every (debounced) change.
- States have no source position in the compiled model, so you cannot jump to them.
- Name resolution of unqualified names is lexical: it ranks candidates by the enclosing scope. It does not use the compiler's own resolution.
- Warnings are collected from global PDR state. Concurrent analyses (e.g. a manifest compiling at the same time) may mix warnings.

## Editor features

- **Folding** is indentation based: every indented block (type, perspective and state declarations, `on entry`/`on exit`, `screen`, `who`/`what`/`where` and their roles, `markdown`, `tab`/`table`/`form`, `master`/`detail`) can be folded.
- **Find** (Ctrl/Cmd+F) searches the exact text, with *Match Case* and *Match Whole Word* options.
- **Jump to Context of Role** (context menu) moves to the context that lexically encloses the role under the cursor; for an aspect role, that is the context the aspect is added to.
- **Property provenance:** *Show All Properties of Role* identifies inherited properties with `from <ContextType>$<RoleType>`, distinguishing same-named roles in different contexts. Origins use the declaring type's readable name, including for properties contributed by stable filler references. The tooltip retains the fully qualified origin.
- **Resizable feedback pane:** drag the divider above ArcFeedback. With the divider focused, Up/Down resize by 20 pixels; Home/End choose the smallest/largest height. Both panes retain usable space, subject to the available window height.
- **Feedback navigation:** click a message containing `line N, column N`, or focus it with Tab and press Enter/Space, to focus the main source at that one-based position. Ranges jump to their start; positions beyond the current source are clamped to valid editor positions. All feedback property values are displayed. Messages without source coordinates remain plain text; the editor does not invent a location for them. Feedback describes the last compilation, so unsaved edits may make its positions stale.
- **Navigation shortcuts:** see the [inventory of active shortcuts and unloaded Monaco navigation features](navigation-shortcuts.md), including macOS/Windows/Linux differences and navigation-history limitations.
- **Cursor undo/redo:** Cmd/Ctrl+U undoes the last cursor movement; Cmd/Ctrl+R redoes it while the editor text has focus. This is separate from Back/Forward jump history and resets when the text changes or another model is opened.
- **Command palette:** press F1 while the editor has focus to search and run available editor commands, including commands without keyboard shortcuts.
- **Line comments:** Cmd/Ctrl+/ toggles `--` comments on selected lines, or the current line if nothing is selected.
- **Indent/outdent:** Tab indents selected lines by two spaces; Shift+Tab outdents them.
- **Word movement:** Option+Left/Right on macOS (Ctrl+Left/Right on Windows/Linux) moves by word; add Shift to extend the selection. The word-operations contribution also enables standard word deletion with Option+Backspace/Delete on macOS (Ctrl+Backspace/Delete on Windows/Linux).

## Limitations

- **SharedWorker required.** In page-hosted mode (Safari/iOS/Android) MyContexts has no SharedWorker. In that case the launch parameters are missing or unusable, and the editor shows an error.
- **Same origin required.** The editor must be served from the same origin as MyContexts.
- **Verification.** Verification in the cloud environment used only unit tests and a browser smoke test against a fake SharedWorker that speaks the proxy protocol. That test covered load, edit, save and feedback, and confirmed that a second page on the same worker sees the update. No real PDR, CouchDB or model compilation was exercised.

## License

The original contents of this package are proprietary and all rights are
reserved by Joop Ringelberg. No license to use, copy, modify, or distribute
those contents is granted. Third-party dependencies and materials remain
subject to their respective licenses. See [LICENSE](./LICENSE).
