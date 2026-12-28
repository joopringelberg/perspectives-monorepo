import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { URL } from "node:url";
import { runInNewContext } from "node:vm";
import ts from "typescript";

const source = readFileSync(new URL("../src/App.tsx", import.meta.url), "utf8")
  .replace("await initializeThemes();", "")
  .replace("await initI18next();", "");
const code = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React },
}).outputText;

test("a desktop shell without installation support cannot start the runtime or access installation state", () => {
  let storageReads = 0;
  let runtimeStarts = 0;
  const react = {
    Component: class {},
    createElement: (type, props, ...children) => ({ type, props, children }),
  };
  const mocks = {
    react,
    "./desktopHost": { isDesktop: () => true, isDesktopWithoutInstallation: () => true },
    "./keyValueStore": { get: () => { storageReads++; }, set: () => { throw new Error("Unexpected storage write"); } },
    "perspectives-react": { i18next: { t: key => key } },
    "react-bootstrap": { Container: "container" },
    "./startPDR.js": { startPDR: () => { runtimeStarts++; } },
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    window: { __MYCONTEXTS_HOST__: "standalone" },
    require: name => mocks[name] ?? {},
  });
  const app = new exports.default({});
  app.componentDidMount();
  const alert = app.render();
  assert.equal(alert.props.role, "alert");
  assert.equal(alert.children[0].children[0], "desktopUnavailable_title");
  assert.equal(storageReads, 0);
  assert.equal(runtimeStarts, 0);
});
