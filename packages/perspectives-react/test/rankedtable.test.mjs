import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { runInNewContext } from "node:vm";
import React from "react";
import { renderToStaticMarkup } from "react-dom/server";
import { AccordionContext, useAccordionButton } from "react-bootstrap";
import ts from "typescript";
import * as ranks from "perspectives-core/src/core/computedValues/fractionalIndex.js";

function load(file, mocks = {}, extraSource = "") {
  const source = readFileSync(new URL(`../src/${file}`, import.meta.url), "utf8") + extraSource;
  const code = ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected dependency: ${name}`);
      return mocks[name];
    }
  });
  return exports;
}

const helpers = load("rankedTable.ts", { "perspectives-core/src/core/computedValues/fractionalIndex.js": ranks });
const utilities = load("utilities.ts");
const translate = { t: (key, options) => `${key}:${options?.name ?? ""}:${options?.position ?? ""}` };
const writes = [];
const messages = [];
let write = async (...args) => { writes.push(args); };
const PerspectivesComponent = load("perspectivesComponent.tsx", {
  react: React,
  "perspectives-proxy": {}
}).default;
let accordionMenuProps;
const { default: Table, TableItemContextMenuWithOpen } = load("perspectivetable.tsx", {
  react: React,
  "perspectives-proxy": { PDRproxy: Promise.resolve({ setProperty: (...args) => write(...args) }) },
  "./perspectivesComponent": { default: PerspectivesComponent, __esModule: true },
  "./maproleverbstobehaviours.js": { mapRoleVerbsToBehaviourNames: () => [] },
  "./tablerow.js": { default: "TableRow", __esModule: true },
  "./tablecontrols.js": {},
  "react-bootstrap": { Table: "table", Form: { Control: "control" }, AccordionContext, useAccordionButton },
  "././styles/components.css": {},
  "./adorningComponentWrapper": { CardWithFixedBehaviour: () => "RoleCard" },
  "./reactcontexts": {},
  "./tableItemContextMenu": { default: props => { accordionMenuProps = props; return null; }, __esModule: true },
  "./utilities": utilities,
  "./modelDependencies": { default: { sortedRoleIndex: "Index" }, __esModule: true },
  "./rankedTable": helpers,
  "./userMessaging.js": { UserMessagingPromise: Promise.resolve({ addMessageForEndUser: message => messages.push(message) }) },
  i18next: translate
}, "\nexport { TableItemContextMenuWithOpen };");
const Row = load("tablerow.tsx", {
  react: React,
  "./perspectivesComponent": { default: React.Component, __esModule: true },
  "./tablecell.js": { default: "TableCell", __esModule: true },
  "././styles/components.css": {},
  i18next: translate
}).default;

const instance = (roleId, rank, writable = true) => ({
  roleId, readableName: roleId,
  propertyValues: {
    Index: { values: rank === undefined ? [] : [rank], propertyVerbs: writable ? ["Consult", "SetPropertyValue"] : ["Consult"] },
    Label: { values: [roleId], propertyVerbs: ["Consult", "SetPropertyValue"] }
  }
});
function makeTable(instances = [instance("b", "k"), instance("a", "U"), instance("c", "UU")], props = {}) {
  const table = new Table({
    perspective: {
      id: "ranked", userRoleType: "Editor", roleType: "Items", identifyingProperty: "Label", verbs: [],
      properties: { Label: { id: "Label" }, Index: { id: "Index" } },
      roleInstances: Object.fromEntries(instances.map(role => [role.roleId, role]))
    },
    ...props
  });
  table.setState = update => { table.state = { ...table.state, ...update }; };
  return table;
}
function renderedRows(table) {
  return React.Children.toArray(table.constructTable().props.children)
    .find(child => child.type === "tbody").props.children;
}

test("the add menu opens a closed accordion but never toggles an open one", () => {
  const selections = [];
  const renderMenu = activeEventKey => renderToStaticMarkup(
    React.createElement(AccordionContext.Provider, {
      value: { activeEventKey, alwaysOpen: true, onSelect: key => selections.push(key) }
    }, React.createElement(TableItemContextMenuWithOpen, { eventKey: "Items", mode: "addOnly" }))
  );
  renderMenu([]);
  assert.equal(accordionMenuProps.isOpen, false);
  accordionMenuProps.onOpenAccordion({});
  assert.deepEqual(selections, [["Items"]]);
  renderMenu(["Items"]);
  assert.equal(accordionMenuProps.isOpen, true);
  assert.equal(accordionMenuProps.onOpenAccordion, undefined);
  assert.equal(selections.length, 1);
});

test("ranked tables hide Index and order lexically, with identifier ties and missing ranks last", () => {
  const table = makeTable([instance("b", "U"), instance("a", "U"), instance("c", "UU"), instance("missing")]);
  assert.deepEqual(Array.from(renderedRows(table), row => row.props.roleinstance), ["a", "b", "c", "missing"]);
  assert.deepEqual(Array.from(table.propertyNames), ["Label"]);
  assert.equal(table.state.row, "a");
});

test("read-only rank perspectives sort without exposing move controls", () => {
  const table = makeTable([instance("b", "k", false), instance("a", "U", false)]);
  assert.deepEqual(Array.from(renderedRows(table), row => row.props.roleinstance), ["a", "b"]);
  assert.ok(renderedRows(table).every(row => row.props.reordering === undefined));
  const hidden = instance("hidden", "U");
  hidden.propertyValues.Index.propertyVerbs = ["SetPropertyValue"];
  assert.equal(renderedRows(makeTable([hidden]))[0].props.reordering, undefined);
});

test("legacy hidden timestamp sorting takes precedence and is not made reorderable", () => {
  const table = makeTable([instance("a", "10"), instance("b", "2")], { sortOnHiddenProperty: "Index" });
  assert.deepEqual(Array.from(renderedRows(table), row => row.props.roleinstance), ["a", "b"]);
  assert.ok(renderedRows(table).every(row => row.props.reordering === undefined));
});

test("moving a row writes only its own rank, between its neighbours, with the perspective actor", async () => {
  writes.length = 0;
  const table = makeTable();
  await table.moveRow("b", 1);
  assert.equal(writes.length, 1);
  assert.equal(writes[0][0], "b");
  assert.equal(writes[0][1], "Index");
  assert.ok("U" < writes[0][2] && writes[0][2] < "UU");
  assert.equal(writes[0][3], "Editor");
  assert.equal(table.state.row, "a");
  assert.match(table.state.reorderAnnouncement, /table_rank_moved:b:2/);
});

test("the table stays visible during and after a rank update", async () => {
  const table = makeTable();
  let finishWrite;
  let markStarted;
  const pendingWrite = new Promise(resolve => { finishWrite = resolve; });
  const writeStarted = new Promise(resolve => { markStarted = resolve; });
  write = () => { markStarted(); return pendingWrite; };
  try {
    assert.ok(table.render());
    const moving = table.moveRow("b", 1);
    await writeStarted;
    assert.equal(table.state.reordering, true);
    assert.ok(table.render());
    finishWrite();
    await moving;
    assert.equal(table.state.reordering, false);
    assert.ok(table.render());
  } finally {
    finishWrite();
    write = async (...args) => { writes.push(args); };
  }
});

test("drop uses the insertion position after removing the dragged row", async () => {
  writes.length = 0;
  const table = makeTable();
  table.draggedRole = "a";
  table.dropRow("c", false);
  await new Promise(resolve => setImmediate(resolve));
  assert.equal(writes[0][0], "a");
  assert.ok("UU" < writes[0][2] && writes[0][2] < "k");
});

test("rank dragging isolates its events from enclosing role drag-and-drop handlers", async () => {
  writes.length = 0;
  const table = makeTable();
  const rows = renderedRows(table);
  let stopped = 0;
  let prevented = 0;
  const event = {
    stopPropagation() { stopped++; },
    preventDefault() { prevented++; },
    dataTransfer: { setData() {} },
    currentTarget: { getBoundingClientRect: () => ({ top: 0, height: 20 }) },
    clientY: 15
  };
  rows[0].props.reordering.dragStart(event);
  rows[1].props.reordering.dragOver(event);
  assert.equal(table.state.dropTarget.roleId, "c");
  assert.equal(table.state.dropTarget.before, false);
  rows[1].props.reordering.drop(event);
  await new Promise(resolve => setImmediate(resolve));
  assert.equal(stopped, 3);
  assert.equal(prevented, 2);
  assert.equal(writes.length, 1);
  assert.equal(writes[0][0], "a");
});

test("cancelling a rank drag keeps the table visible", () => {
  const table = makeTable();
  renderedRows(table)[0].props.reordering.dragEnd();
  assert.ok(table.render());
});

test("permission, duplicate-boundary and write failures notify rather than report a successful move", async () => {
  writes.length = 0;
  messages.length = 0;
  await makeTable([instance("a", "U", false), instance("b", "k")]).moveRow("a", 1);
  await makeTable([instance("a", "U"), instance("b", "U"), instance("c", "k")]).moveRow("c", 1);
  assert.equal(writes.length, 0);
  write = async () => { throw new Error("Write rejected"); };
  const table = makeTable();
  await table.moveRow("a", 2);
  write = async (...args) => { writes.push(args); };
  assert.equal(messages.length, 3);
  assert.match(messages[2].error, /Write rejected/);
  assert.match(table.state.reorderAnnouncement, /table_rank_failed/);
  assert.equal(table.state.reordering, false);
  assert.ok(table.render());
});

test("move controls are native named buttons, preserve focusability at boundaries and support Alt arrows", () => {
  const table = makeTable();
  const props = renderedRows(table)[0].props;
  const row = new Row(props).render();
  const controls = React.Children.toArray(row.props.children)[0].props.children;
  const buttons = React.Children.toArray(controls.props.children);
  assert.equal(buttons.length, 3);
  assert.ok(buttons.every(button => button.type === "button" && button.props.type === "button"));
  assert.equal(buttons[1].props["aria-disabled"], true);
  assert.match(buttons[2].props["aria-label"], /table_rank_down:a/);
  assert.equal(buttons[0].props["aria-keyshortcuts"], "Alt+ArrowUp Alt+ArrowDown");
  let direction;
  props.reordering.move = value => { direction = value; };
  controls.props.onKeyDown({ key: "ArrowDown", altKey: true, preventDefault() {}, stopPropagation() {} });
  assert.equal(direction, 1);
  controls.props.onKeyDown({ key: "ArrowUp", altKey: true, preventDefault() {}, stopPropagation() {} });
  assert.equal(direction, 1);
});
