import * as monaco from "monaco-editor/esm/vs/editor/editor.api";
// editor.api contains no editor contributions; hover (incl. marker messages) must be loaded explicitly.
import "monaco-editor/esm/vs/editor/contrib/hover/browser/hoverContribution";
import "monaco-editor/esm/vs/editor/contrib/gotoSymbol/browser/goToCommands";
import "monaco-editor/esm/vs/editor/contrib/gotoSymbol/browser/link/goToDefinitionAtPosition";
import "monaco-editor/esm/vs/editor/contrib/contextmenu/browser/contextmenu";
// Registers the controller that renders the references peek widget (only edcore.main imports it).
import "monaco-editor/esm/vs/editor/standalone/browser/referenceSearch/standaloneReferenceSearch";
import "monaco-editor/esm/vs/editor/contrib/folding/browser/folding";
import "monaco-editor/esm/vs/editor/contrib/find/browser/findController";
import "monaco-editor/esm/vs/editor/contrib/suggest/browser/suggestController";
import "monaco-editor/esm/vs/editor/contrib/cursorUndo/browser/cursorUndo";
import "monaco-editor/esm/vs/editor/contrib/comment/browser/comment";
import "monaco-editor/esm/vs/editor/contrib/wordOperations/browser/wordOperations";
import "monaco-editor/esm/vs/editor/standalone/browser/quickAccess/standaloneCommandsQuickAccess";
import EditorWorker from "monaco-editor/esm/vs/editor/editor.worker?worker";
import { configurePDRproxy, PDRproxy, SharedWorkerChannelPromise } from "perspectives-proxy";
import { ARC_LANGUAGE_ID, ARC_TAB_SIZE, arcLanguageConfiguration, arcMonarchLanguage } from "./arcLanguage.ts";
import { parseLaunchParams } from "./launchParams.ts";
import { contextQualifiedRoleName, diagnosticToMarker, DocumentSync, localTypeName, LspClient, lspRangeToRange, modelUriOfSourceUri, visibleDiagnostic, type LspCompletionList, type LspDiagnostic, type LspLocation, type LspMembers, type LspPerspectivesOn, type LspRange } from "./lspClient.ts";
import { NavigationHistory } from "./navigation.ts";
import { feedbackEntries } from "./feedback.ts";
import { annotationRemovals, annotationsConfirmed, isNewReport, parseIdentityReport, preflightSourceSave, type IdentityChange, type IdentityReport } from "./identityChanges.ts";
import { setupFeedbackSplitter } from "./feedbackSplitter.ts";
import { enclosingContextOfRole } from "./structure.ts";
import { classifyFeedback, ManifestSession, type ProxyLike, type WatchedProperty } from "./manifestSession.ts";

(self as any).MonacoEnvironment = { getWorker: () => new EditorWorker() };

const $ = (id: string) => document.getElementById(id)!;
const saveButton = $("save") as HTMLButtonElement;
const removeAnnotationsButton = $("removeIdentityAnnotations") as HTMLButtonElement;

function notice(text: string | undefined, kind: "error" | "info" = "error") {
  const n = $("notice");
  n.hidden = !text;
  n.className = kind;
  n.textContent = text || "";
}

function badge(id: string, text: string, cls = "") {
  const el = $(id);
  el.textContent = text;
  el.className = "badge " + cls;
}

monaco.languages.register({ id: ARC_LANGUAGE_ID, extensions: [".arc"] });
monaco.languages.setLanguageConfiguration(ARC_LANGUAGE_ID, arcLanguageConfiguration as any);
monaco.languages.setMonarchTokensProvider(ARC_LANGUAGE_ID, arcMonarchLanguage as any);

// Created explicitly: a model the editor creates itself (via `value`) is disposed on setModel.
const mainModel = monaco.editor.createModel("", ARC_LANGUAGE_ID);
const editor = monaco.editor.create($("editor"), {
  model: mainModel,
  automaticLayout: true,
  readOnly: true,
  tabSize: ARC_TAB_SIZE,
  insertSpaces: true,
  detectIndentation: false,
  renderWhitespace: "boundary",
  guides: { indentation: true },
  minimap: { enabled: false },
  // ARC blocks are delimited by indentation, so indentation folding covers every declaration and section.
  folding: true,
  foldingStrategy: "indentation",
  showFoldingControls: "mouseover",
  find: { addExtraSpaceOnTop: false, seedSearchStringFromSelection: "selection" },
  // Every completion request makes the PDR recompile the changed source, so suggestions are not offered while typing:
  // invoke them explicitly (Ctrl+Space) or by typing `(` or `,` in a property list.
  quickSuggestions: false,
  wordBasedSuggestions: "off",
});
mainModel.updateOptions({ tabSize: ARC_TAB_SIZE, insertSpaces: true });
monaco.editor.addKeybindingRules([{
  keybinding: monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyR,
  command: "cursorRedo",
  when: "editorTextFocus",
}]);
setupFeedbackSplitter($("panes"), $("feedbackSplitter"), $("feedbackPanel"));

let savedSource: string | undefined;   // The source as last loaded from / saved to the PDR.
let saving = false;
let session: ManifestSession | undefined;

const isDirty = () => savedSource !== undefined && mainModel.getValue() !== savedSource;

function refreshControls() {
  badge("dirty", isDirty() ? "Unsaved changes" : "", "dirty");
  const reason = session?.readOnlyReason();
  saveButton.disabled = !session || !!reason || saving || !isDirty();
  const showingMain = editor.getModel() === mainModel;
  editor.updateOptions({ readOnly: !session || !!reason || !showingMain });
  ($("back") as HTMLButtonElement).disabled = !history.canGoBack() && showingMain;
  ($("forward") as HTMLButtonElement).disabled = !history.canGoForward();
  removeAnnotationsButton.hidden = !annotationsConfirmed(displayedIdentityReport, mainModel.getValue());
  removeAnnotationsButton.disabled = !session || !!reason || saving;
}

editor.onDidChangeModelContent(refreshControls);
editor.onDidChangeModel(() => {
  refreshControls();
  refreshDiagnostics();
});
monaco.editor.onDidChangeMarkers(resources => {
  const uri = editor.getModel()?.uri.toString();
  if (resources.some(resource => resource.toString() === uri)) refreshDiagnostics();
});

// ---------- Language Server (runs inside the PDR, see README) ----------
let lsp: LspClient | undefined;
let mainSync: DocumentSync | undefined;
let identityRequest = 0;
let displayedIdentityReport: IdentityReport | undefined;
let identityDisplayVersion = 0;
const lspToMonaco = new Map<string, monaco.editor.ITextModel>();   // LSP uri -> Monaco model
const monacoToLsp = new Map<string, string>();                      // Monaco uri -> LSP uri
const diagnosticsByModel = new Map<string, LspDiagnostic[]>();
const showInformationalProvenance = $("showInformationalProvenance") as HTMLInputElement;
const showOnlookerProvenance = $("showOnlookerProvenance") as HTMLInputElement;
type NavLocation = { model: monaco.editor.ITextModel; position: monaco.IPosition | null };
const history = new NavigationHistory<NavLocation>();

function registerModel(lspUri: string, model: monaco.editor.ITextModel) {
  lspToMonaco.set(lspUri, model);
  monacoToLsp.set(model.uri.toString(), lspUri);
}

function onLspNotification(method: string, params: any) {
  if (method !== "textDocument/publishDiagnostics") return;
  const model = lspToMonaco.get(params.uri);
  if (!model || model.isDisposed()) return;
  diagnosticsByModel.set(model.uri.toString(), params.diagnostics as LspDiagnostic[]);
  applyDiagnosticVisibility(model);
  refreshDiagnostics();
}

function applyDiagnosticVisibility(model: monaco.editor.ITextModel) {
  const visibility = { informational: showInformationalProvenance.checked, onlookers: showOnlookerProvenance.checked };
  const visible = (diagnosticsByModel.get(model.uri.toString()) ?? [])
    .flatMap(d => {
      const diagnostic = visibleDiagnostic(d, visibility);
      return diagnostic ? [diagnostic] : [];
    });
  monaco.editor.setModelMarkers(model, "pdr",
    visible.map(d => diagnosticToMarker(d, n => model.getLineContent(n), model.getLineCount())));
}

for (const control of [showInformationalProvenance, showOnlookerProvenance]) {
  control.addEventListener("change", () => {
    for (const model of lspToMonaco.values()) {
      if (!model.isDisposed()) applyDiagnosticVisibility(model);
    }
    refreshDiagnostics();
  });
}

function refreshDiagnostics() {
  const model = editor.getModel();
  const markers = model ? monaco.editor.getModelMarkers({ resource: model.uri, owner: "pdr" }) : [];
  const total = model ? (diagnosticsByModel.get(model.uri.toString())?.length ?? markers.length) : 0;
  $("diagnosticsPanel").hidden = total === 0;
  const errors = markers.filter(marker => marker.severity === monaco.MarkerSeverity.Error).length;
  const warnings = markers.filter(marker => marker.severity === monaco.MarkerSeverity.Warning).length;
  $("diagnosticsCount").textContent = `Errors: ${errors}, warnings: ${warnings}${total > markers.length ? `, hidden: ${total - markers.length}` : ""}`;
  $("diagnosticsList").replaceChildren(...markers.map(marker => {
    const item = document.createElement("li");
    const severity = marker.severity === monaco.MarkerSeverity.Error ? "Error"
      : marker.severity === monaco.MarkerSeverity.Warning ? "Warning" : "Info";
    item.textContent = `${severity}: ${marker.message}`;
    return item;
  }));
}

/** The Monaco model for an LSP uri; read-only sources of installed models are fetched from the PDR on first use. */
async function modelForLspUri(uri: string): Promise<monaco.editor.ITextModel | undefined> {
  const known = lspToMonaco.get(uri);
  if (known && !known.isDisposed()) return known;
  const modelUri = modelUriOfSourceUri(uri);
  if (!modelUri || !lsp) return undefined;
  const source = await lsp.request<{ text: string } | null>("perspectives/modelSource", { uri });
  if (!source) { notice(`No source available for ${modelUri}.`, "info"); return undefined; }
  const model = monaco.editor.createModel(source.text, ARC_LANGUAGE_ID,
    monaco.Uri.from({ scheme: "perspectives-model", path: "/" + encodeURIComponent(modelUri) }));
  model.updateOptions({ tabSize: ARC_TAB_SIZE });
  registerModel(uri, model);
  // Open it on the server too, so go-to-definition works inside the dependency.
  await lsp.notify("textDocument/didOpen", { textDocument: { uri, languageId: "arc", version: 1, text: source.text } });
  return model;
}

const here = (): NavLocation => ({ model: editor.getModel()!, position: editor.getPosition() });

/** Jump to a model and selection, recording where we came from in the navigation history. */
function showModel(model: monaco.editor.ITextModel, selection?: monaco.IRange) {
  const from = here();
  const samePlace = from.model === model && (!selection || (from.position?.lineNumber === selection.startLineNumber && from.position?.column === selection.startColumn));
  if (!samePlace) history.record(from);
  if (editor.getModel() !== model) editor.setModel(model);
  if (selection) { editor.setSelection(selection); editor.revealRangeInCenter(selection); }
  editor.focus();
  refreshControls();
}

function goTo(loc: NavLocation) {
  if (editor.getModel() !== loc.model) editor.setModel(loc.model);
  if (loc.position) { editor.setPosition(loc.position); editor.revealPositionInCenter(loc.position); }
  editor.focus();
  refreshControls();
}

function goBack() {
  history.prune(l => !l.model.isDisposed());
  const prev = history.back(here());
  if (prev) goTo(prev);
  else if (editor.getModel() !== mainModel) goTo({ model: mainModel, position: null });
}

function goForward() {
  history.prune(l => !l.model.isDisposed());
  const next = history.forward(here());
  if (next) goTo(next);
}

$("back").addEventListener("click", goBack);
$("forward").addEventListener("click", goForward);
const isMacintosh = navigator.userAgent.includes("Macintosh");
const historyModifiers = monaco.KeyMod.Alt | (isMacintosh ? monaco.KeyMod.CtrlCmd : 0);
editor.addCommand(historyModifiers | monaco.KeyCode.LeftArrow, goBack);
editor.addCommand(historyModifiers | monaco.KeyCode.RightArrow, goForward);
$("back").title = `Back (${isMacintosh ? "Cmd+Option" : "Alt"}+Left)`;
$("forward").title = `Forward (${isMacintosh ? "Cmd+Option" : "Alt"}+Right)`;

/** LSP locations as Monaco locations; sources of installed models are loaded on demand. */
async function toMonacoLocations(locations: LspLocation[]): Promise<monaco.languages.Location[]> {
  const out: monaco.languages.Location[] = [];
  for (const l of locations) {
    const target = await modelForLspUri(l.uri);
    if (target) out.push({ uri: target.uri, range: lspRangeToRange(l.range) });
  }
  return out;
}

/** The LSP uri and position for a request about `position` in `model`, after flushing pending edits. */
// `awaitAnalysis: false` only makes sure the server has the latest text: the PDR handles messages in the order they
// are sent, but a request would otherwise wait for the complete recompilation (including dependencies) of that text.
async function lspPosition(model: monaco.editor.ITextModel, position: monaco.IPosition, awaitAnalysis = true) {
  const uri = monacoToLsp.get(model.uri.toString());
  if (!lsp || !uri) return undefined;
  if (model === mainModel) {
    const flushed = mainSync?.flushPending();
    if (awaitAnalysis) await flushed;
    else flushed?.catch(() => undefined);
  }
  return { textDocument: { uri }, position: { line: position.lineNumber - 1, character: position.column - 1 } };
}

monaco.languages.registerDefinitionProvider(ARC_LANGUAGE_ID, {
  async provideDefinition(model, position) {
    const params = await lspPosition(model, position);
    if (!params) return null;
    const result = await lsp!.request<LspLocation | LspLocation[] | null>("textDocument/definition", params);
    return toMonacoLocations(!result ? [] : Array.isArray(result) ? result : [result]);
  },
});

// References are searched in all documents open on the server: the edited model and the installed models visited so far.
monaco.languages.registerReferenceProvider(ARC_LANGUAGE_ID, {
  async provideReferences(model, position) {
    try {
      const params = await lspPosition(model, position);
      if (!params) return null;
      const result = await lsp!.request<LspLocation[] | null>("textDocument/references", { ...params, context: { includeDeclaration: true } });
      return await toMonacoLocations(result ?? []);
    } catch (e) {
      notice(`Finding references failed: ${e instanceof Error ? e.message : String(e)}`);
      throw e;
    }
  },
});

// Properties of the object of a perspective, inside `props (...)`. Monaco's convention: Ctrl+Space, or a trigger character.
monaco.languages.registerCompletionItemProvider(ARC_LANGUAGE_ID, {
  triggerCharacters: ["(", ","],
  async provideCompletionItems(model, position) {
    // `props (` is auto-closed to `props ()`, which compiles: do not wait for that compilation.
    const params = await lspPosition(model, position, false);
    if (!params) return { suggestions: [] };
    const result = await lsp!.request<LspCompletionList | null>("textDocument/completion", params);
    const word = model.getWordUntilPosition(position);
    const range = { startLineNumber: position.lineNumber, startColumn: word.startColumn, endLineNumber: position.lineNumber, endColumn: word.endColumn };
    return {
      suggestions: (result?.items ?? []).map(i => ({
        label: i.label, kind: monaco.languages.CompletionItemKind.Property, detail: i.detail, sortText: i.sortText, insertText: i.label, range,
      })),
    };
  },
});

// ---------- Members (all properties of a role / all roles of a context, aspects included) ----------
function closeMembers() { $("membersPanel").hidden = true; }
$("membersClose").addEventListener("click", closeMembers);

async function showMembers(expected: LspMembers["kind"]) {
  const model = editor.getModel();
  const position = editor.getPosition();
  if (!model || !position) return;
  const params = await lspPosition(model, position);
  if (!params) { notice("The language server is unavailable.", "info"); return; }
  const result = await lsp!.request<LspMembers | null>("perspectives/members", params);
  const what = expected === "properties" ? "a role (enumerated)" : "a context";
  if (!result || result.kind !== expected) { notice(`Place the cursor on the name of ${what} to list its ${expected}.`, "info"); return; }
  notice(undefined);
  showPanel(
    `${expected === "properties" ? "Properties" : "Roles"} of ${localTypeName(result.owner)}`, result.owner, `No ${expected}.`,
    result.members.map(m => ({
      label: localTypeName(m.name), title: `${m.name} (${m.kind})`, location: m.location,
      note: m.origin !== result.owner ? { text: ` from ${expected === "properties" ? contextQualifiedRoleName(m.origin) : localTypeName(m.origin)}`, title: m.origin } : undefined,
    })));
}

type PanelItem = { label: string; title: string; location: LspLocation | null; note?: { text: string; title: string } };

/** Fill the side panel with items that jump to their location when clicked. */
function showPanel(title: string, fullTitle: string, empty: string, items: PanelItem[]) {
  $("membersTitle").textContent = title;
  $("membersTitle").title = fullTitle;
  const list = $("membersList");
  list.replaceChildren();
  if (items.length === 0) {
    const li = document.createElement("li");
    li.textContent = empty;
    list.append(li);
  }
  for (const item of items) {
    const li = document.createElement("li");
    const button = document.createElement("button");
    button.type = "button";
    button.textContent = item.label;
    button.title = item.title;
    button.disabled = !item.location;
    button.addEventListener("click", async () => {
      const [target] = await toMonacoLocations(item.location ? [item.location] : []);
      const targetModel = target && monaco.editor.getModel(target.uri);
      if (targetModel) showModel(targetModel, target.range);
      else notice(`No source available for ${item.title}.`, "info");
    });
    li.append(button);
    if (item.note) {
      const note = document.createElement("span");
      note.className = "origin";
      note.textContent = item.note.text;
      note.title = item.note.title;
      li.append(note);
    }
    list.append(li);
  }
  $("membersPanel").hidden = false;
}

// ---------- User roles with a perspective on a role or property ----------
async function showPerspectivesOn(expected: "role" | "property") {
  const model = editor.getModel();
  const position = editor.getPosition();
  if (!model || !position) return;
  const params = await lspPosition(model, position);
  if (!params) { notice("The language server is unavailable.", "info"); return; }
  const result = await lsp!.request<LspPerspectivesOn | null>("perspectives/perspectivesOn", params);
  const suffix = expected === "role" ? "Role" : "Property";
  if (!result || !(result.kind.endsWith(suffix) || result.kind === "unknown")) {
    notice(`Place the cursor on the name of a ${expected} to list the user roles with a perspective on it.`, "info");
    return;
  }
  notice(undefined);
  showPanel(
    `Perspectives on ${localTypeName(result.target)}`, result.target, `No user role has a perspective on this ${expected}.`,
    result.users.map(u => ({ label: localTypeName(u.user), title: u.user, location: u.location })));
}

editor.addAction({ id: "arc.showProperties", label: "Show All Properties of Role", contextMenuGroupId: "navigation", contextMenuOrder: 10, run: () => showMembers("properties") });
editor.addAction({ id: "arc.showRoles", label: "Show All Roles of Context", contextMenuGroupId: "navigation", contextMenuOrder: 11, run: () => showMembers("roles") });
editor.addAction({ id: "arc.perspectivesOnRole", label: "Show User Roles With a Perspective on Role", contextMenuGroupId: "navigation", contextMenuOrder: 13, run: () => showPerspectivesOn("role") });
editor.addAction({ id: "arc.perspectivesOnProperty", label: "Show User Roles With a Perspective on Property", contextMenuGroupId: "navigation", contextMenuOrder: 14, run: () => showPerspectivesOn("property") });

function jumpToContext() {
  const model = editor.getModel();
  const position = editor.getPosition();
  if (!model || !position) return;
  const line = enclosingContextOfRole(model.getLinesContent(), position.lineNumber - 1);
  if (line === undefined) { notice("Place the cursor inside a role declaration to jump to its context.", "info"); return; }
  notice(undefined);
  const lineNumber = line + 1;
  const column = model.getLineFirstNonWhitespaceColumn(lineNumber);
  showModel(model, { startLineNumber: lineNumber, startColumn: column, endLineNumber: lineNumber, endColumn: column });
}

editor.addAction({ id: "arc.jumpToContext", label: "Jump to Context of Role", contextMenuGroupId: "navigation", contextMenuOrder: 12, run: jumpToContext });

// The standalone editor cannot open other models by itself; switch models in place. Every jump (definition,
// reference) passes through here, so it is recorded in the navigation history.
monaco.editor.registerEditorOpener({
  openCodeEditor(_source, resource, selectionOrPosition) {
    const model = monaco.editor.getModel(resource);
    if (!model) return false;
    const sel: monaco.IRange | undefined = !selectionOrPosition ? undefined
      : "startLineNumber" in selectionOrPosition ? selectionOrPosition
      : { startLineNumber: selectionOrPosition.lineNumber, startColumn: selectionOrPosition.column,
          endLineNumber: selectionOrPosition.lineNumber, endColumn: selectionOrPosition.column };
    showModel(model, sel);
    return true;
  },
});

mainModel.onDidChangeContent(() => {
  mainSync?.changed();
  monaco.editor.setModelMarkers(mainModel, "preflight", []);
});

function showPreflightDiagnostics(diagnostics: LspDiagnostic[]) {
  monaco.editor.setModelMarkers(mainModel, "preflight",
    diagnostics.map(d => diagnosticToMarker(d, n => mainModel.getLineContent(n), mainModel.getLineCount())));
}

// After a stored compilation of exactly this source, its identity annotations are confirmed and can be removed.
async function removeConfirmedAnnotations() {
  const report = displayedIdentityReport;
  const source = mainModel.getValue();
  if (!lsp || !annotationsConfirmed(report, source)) {
    notice("Identity annotations can only be removed from the source of the latest stored compilation.", "info");
    return;
  }
  try {
    const found = await lsp.request<{ range: LspRange }[]>("perspectives/identityAnnotations", { source });
    if (mainModel.getValue() !== source) {
      notice("The source changed; no annotations were removed.", "info");
      return;
    }
    if (!found.length) {
      notice("This source has no identity annotations.", "info");
      return;
    }
    const removals = annotationRemovals(source.split("\n"), found.map(item => item.range));
    mainModel.pushEditOperations([], removals.map(range => ({ range: lspRangeToRange(range), text: "" })), () => null);
    notice(`Removed ${removals.length} confirmed identity annotation${removals.length === 1 ? "" : "s"}. Save to store the cleaned source.`, "info");
  } catch (e) {
    notice(`Could not remove identity annotations: ${e instanceof Error ? e.message : String(e)}`);
  }
  refreshControls();
}

async function startLsp(proxy: { lsp(message: object): Promise<object[]> }) {
  try {
    lsp = new LspClient(m => proxy.lsp(m), onLspNotification);
    await lsp.initialize();
    const uri = mainModel.uri.toString();
    registerModel(uri, mainModel);
    mainSync = new DocumentSync(lsp, uri, () => mainModel.getValue());
    await mainSync.open();
  } catch (e) {
    lsp = undefined;
    notice(`The language server is unavailable (no live diagnostics, go-to-definition or references): ${e instanceof Error ? e.message : String(e)}`, "info");
  }
}

window.addEventListener("beforeunload", e => {
  if (isDirty()) { e.preventDefault(); e.returnValue = ""; }
});
window.addEventListener("pagehide", () => session?.close());

function onPropertyChange(prop: WatchedProperty) {
  const s = session!.state;
  switch (prop) {
    case "ArcSource": {
      const incoming = s.ArcSource ?? "";
      if (!isDirty()) {
        savedSource = incoming;
        if (mainModel.getValue() !== incoming) mainModel.setValue(incoming);
      } else if (incoming !== savedSource) {
        notice("The source on the manifest changed elsewhere while you have unsaved edits. Saving will overwrite it.", "info");
        savedSource = incoming;
      }
      if (s.ArcSource === undefined) notice("This manifest has no ARC source yet. Write one and save it to create the ArcFile.", "info");
      if (displayedIdentityReport) showIdentityReport(displayedIdentityReport, savedSource);
      break;
    }
    case "ArcFeedback": {
      const kind = classifyFeedback(s.ArcFeedback);
      const feedback = $("feedback");
      feedback.replaceChildren();
      for (const entry of feedbackEntries(s.ArcFeedback || "No feedback yet.")) {
        const position = entry.position;
        if (!position) { feedback.append(document.createTextNode(entry.text)); continue; }
        const button = document.createElement("button");
        button.type = "button";
        button.textContent = entry.text;
        button.title = `Go to line ${position.lineNumber}, column ${position.column}`;
        button.addEventListener("click", () => {
          const target = mainModel.validatePosition(position);
          showModel(mainModel, {
            startLineNumber: target.lineNumber, startColumn: target.column,
            endLineNumber: target.lineNumber, endColumn: target.column,
          });
        });
        feedback.append(button);
      }
      badge("feedbackKind", { none: "", busy: "processing…", ok: "OK", error: "errors" }[kind], kind);
      break;
    }
    case "VersionedModelURI":
    case "DomeinFileName":
      $("model").textContent = s.VersionedModelURI || s.DomeinFileName || "…";
      document.title = `ARC editor – ${s.VersionedModelURI || s.DomeinFileName || ""}`;
      break;
    case "ArcFile":
      $("filename").textContent = session!.currentFile()?.fileName || "";
      break;
    default:
      $("settings").textContent =
        `AutoUpload: ${s.AutoUpload ?? "–"} · Store: ${s.Store ?? "–"} · ApplyInSession: ${s.ApplyInSession ?? "–"}` +
        (s.Published === "true" ? " · Published" : "") + (s.LastUpload ? ` · Last upload: ${s.LastUpload}` : "");
      if (s.AutoUpload !== "true" && prop === "AutoUpload") {
        notice("AutoUpload is off for this manifest: saving replaces the ArcFile but it will not be compiled (same as uploading a file on the manifest screen).", "info");
      }
  }
  refreshControls();
}

function showIdentityReport(report: IdentityReport, source: string | undefined) {
  const displayVersion = ++identityDisplayVersion;
  displayedIdentityReport = report;
  const status = $("identityStatus");
  status.textContent = !report.baselineAvailable
    ? `Stored model revision ${report.revision}; no previous mapping was available for comparison.`
    : report.source === source
      ? `Stored model revision ${report.revision} for the saved source. Review the identities below.`
      : `Stored model revision ${report.revision}; its source differs from the saved source.`;
  const targets: { cell: HTMLTableCellElement; name: string; kind: string }[] = [];
  const row = (cells: string[], nameIndex: number) => {
    const tr = document.createElement("tr");
    cells.forEach((text, index) => {
      const td = document.createElement("td");
      td.textContent = text || "—";
      tr.append(td);
      if (index === nameIndex && text) targets.push({ cell: td, name: text, kind: cells[0] });
    });
    return tr;
  };
  const changed = report.changes.filter(change => change.result !== "unchanged");
  const unchanged = report.changes.filter(change => change.result === "unchanged");
  const label: Record<IdentityChange["result"], string> = {
    unchanged: "Same stable identity", renamed: "Same stable identity",
    added: "New stable identity", removed: "No longer present", ambiguous: "Needs review",
  };
  $("identityRows").replaceChildren(...changed.map(change =>
    row([change.kind, change.previous, change.current, label[change.result], change.identity], 2)));
  $("identityTable").hidden = !changed.length;
  $("identityUnchangedRows").replaceChildren(...unchanged.map(change =>
    row([change.kind, change.current, change.identity], 1)));
  $("identityUnchanged").hidden = !unchanged.length;
  if (report.baselineAvailable && !changed.length) status.textContent += " No identity changes detected.";
  refreshControls();
  if (lsp && mainModel.getValue() === report.source && targets.length) {
    void addIdentityLinks(report, targets, displayVersion);
  }
}

function clearIdentityReport(message: string) {
  identityDisplayVersion++;
  displayedIdentityReport = undefined;
  $("identityStatus").textContent = message;
  $("identityTable").hidden = true;
  $("identityUnchanged").hidden = true;
  refreshControls();
}

async function addIdentityLinks(report: IdentityReport, targets: { cell: HTMLTableCellElement; name: string; kind: string }[], displayVersion: number) {
  const client = lsp;
  if (!client) return;
  try {
    await mainSync?.flushPending();
    const locations = await client.request<{ name: string; kind: string; range: LspRange }[]>("perspectives/identityLocations",
      { uri: mainModel.uri.toString(), source: report.source });
    if (displayVersion !== identityDisplayVersion || mainModel.getValue() !== report.source) return;
    const kinds: Record<string, string[]> = {
      Context: ["context"], Role: ["enumeratedRole", "calculatedRole"],
      Property: ["enumeratedProperty", "calculatedProperty"], View: ["view"],
      "Indexed context": ["indexedContext"], "Indexed role": ["indexedRole"],
    };
    for (const target of targets) {
      const location = locations.find(item => item.name === target.name && kinds[target.kind]?.includes(item.kind));
      if (!location) continue;
      const button = document.createElement("button");
      button.type = "button";
      button.textContent = target.name;
      button.title = "Go to declaration";
      button.addEventListener("click", () => {
        if (mainModel.getValue() !== report.source) {
          notice("The source changed since this identity report; save it before navigating from the report.", "info");
          return;
        }
        showModel(mainModel, lspRangeToRange(location.range));
      });
      target.cell.replaceChildren(button);
    }
  } catch (e) {
    if (displayVersion === identityDisplayVersion) {
      $("identityStatus").textContent += ` Declaration links unavailable: ${e instanceof Error ? e.message : String(e)}`;
    }
  }
}

async function readIdentityReport(modelUri: string, store: string): Promise<IdentityReport | null> {
  if (!lsp) throw new Error("Language server is unavailable");
  const result = await withTimeout(lsp.request<unknown>("perspectives/identityChanges", { modelUri, store }), 10000, "Reading identity report timed out");
  if (result === null) return null;
  if (typeof result !== "string") throw new Error("Invalid identity report response");
  return parseIdentityReport(result);
}

async function waitForIdentityReport(request: number, modelUri: string, store: string, previousId: string | null, source: string) {
  try {
    for (let attempt = 0; attempt < 90 && request === identityRequest; attempt++) {
      await new Promise(resolve => setTimeout(resolve, 1000));
      if (request !== identityRequest) return;
      const report = await readIdentityReport(modelUri, store);
      if (request !== identityRequest) return;
      if (isNewReport(report, previousId, source)) {
        showIdentityReport(report, savedSource);
        return;
      }
    }
    if (request === identityRequest) clearIdentityReport("Could not confirm a stored identity report for this source. Check ArcFeedback and the manifest storage settings.");
  } catch (e) {
    if (request === identityRequest) clearIdentityReport(`Could not read identity report: ${e instanceof Error ? e.message : String(e)}`);
  }
}

async function save() {
  if (!session || saveButton.disabled) return;
  const source = mainModel.getValue();
  const sourceBeforeSave = savedSource;
  saving = true;
  const request = ++identityRequest;
  const modelUri = session.state.VersionedModelURI;
  let trackingStarted = false;
  badge("saveStatus", "Validating…", "busy");
  refreshControls();
  try {
    if (!lsp || !modelUri) throw new Error("The language server or versioned model URI is unavailable; the source was not saved.");
    const client = lsp;
    const currentSession = session;
    const isCurrent = () => mainModel.getValue() === source && savedSource === sourceBeforeSave &&
      session === currentSession && session.state.VersionedModelURI === modelUri;
    showPreflightDiagnostics([]);
    await preflightSourceSave(
      () => withTimeout(client.request<unknown>("perspectives/preflightSave", { manifest: currentSession.manifestId, modelUri, source }),
        120000, "Save validation timed out"),
      isCurrent,
      diagnostics => { if (mainModel.getValue() === source) showPreflightDiagnostics(diagnostics); });
    const store = session.state.Store;
    const canTrack = session.state.AutoUpload === "true" && (store === "Repository" || store === "Locally");
    let previousId: string | null = null;
    let trackingError: string | undefined;
    trackingStarted = true;
    if (canTrack) {
      clearIdentityReport("Waiting for compilation and storage…");
      try {
        previousId = (await readIdentityReport(modelUri, store))?.id ?? null;
      } catch (e) {
        trackingError = e instanceof Error ? e.message : String(e);
      }
    } else {
      clearIdentityReport("No identity report will be produced: automatic compilation or model storage is disabled.");
    }
    if (!isCurrent()) {
      throw new Error("The source or manifest changed during validation; retry the save.");
    }
    badge("saveStatus", "Saving…", "busy");
    await session.save(source);
    savedSource = source;
    badge("saveStatus", `Saved ${new Date().toLocaleTimeString()}`, "ok");
    if (trackingError) clearIdentityReport(`Cannot track the stored identity report: ${trackingError}`);
    else if (canTrack) void waitForIdentityReport(request, modelUri, store, previousId, source);
  } catch (e) {
    if (trackingStarted) clearIdentityReport("The source was not saved; no identity changes were confirmed.");
    badge("saveStatus", "Save failed", "error");
    notice(`Saving failed: ${e instanceof Error ? e.message : String(e)}`);
  } finally {
    saving = false;
    refreshControls();
  }
}

saveButton.addEventListener("click", save);
removeAnnotationsButton.addEventListener("click", () => void removeConfirmedAnnotations());
editor.addCommand(monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyS, save);

function withTimeout<T>(p: Promise<T>, ms: number, message: string): Promise<T> {
  return Promise.race([p, new Promise<T>((_, reject) => setTimeout(() => reject(new Error(message)), ms))]);
}

async function start() {
  const launch = parseLaunchParams(window.location.search, window.location.origin);
  if (!launch.ok) { notice(launch.error); return; }
  if (typeof SharedWorker === "undefined") {
    notice("This browser does not support SharedWorker, so the editor cannot share the PDR with MyContexts.");
    return;
  }
  const params = launch.params;
  // Connect to the SharedWorker that MyContexts uses: same origin, same script URL, same name.
  configurePDRproxy("sharedWorkerChannel", { sharedWorkerUrl: params.worker.url, sharedWorkerName: params.worker.name });
  try {
    const handler = await withTimeout(SharedWorkerChannelPromise, 10000, "No connection with the SharedWorker.");
    // Never start or reinitialise the PDR from here: it must already run for MyContexts.
    const started = await withTimeout(handler.pdrStarted(), 10000, "The SharedWorker did not answer.");
    if (!started) {
      notice("The Perspectives runtime is not running. Open MyContexts in this browser, log in, and launch the editor again from the manifest.");
      return;
    }
    const proxy = await PDRproxy;
    session = new ManifestSession(proxy as unknown as ProxyLike, params);
    await session.subscribe(
      onPropertyChange,
      (prop, e) => notice(`Could not read ${prop}: ${e}`));
    const reason = session.readOnlyReason();
    if (reason) notice(reason, "info");
    refreshControls();
    await startLsp(proxy as any);
    const modelUri = session.state.VersionedModelURI;
    const store = session.state.Store;
    if (lsp && modelUri && (store === "Repository" || store === "Locally")) {
      const request = identityRequest;
      try {
        const report = await readIdentityReport(modelUri, store);
        if (request === identityRequest && report) showIdentityReport(report, savedSource);
      } catch (e) {
        if (request === identityRequest) clearIdentityReport(`Could not read identity report: ${e instanceof Error ? e.message : String(e)}`);
      }
    }
  } catch (e) {
    notice(`Runtime unavailable: ${e instanceof Error ? e.message : String(e)}`);
  }
}

start();
