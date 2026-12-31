// Runs the class tree and the model list in a real browser with quoted names:
// each name is shown as text, and a click passes on exactly that name.
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";

const VIEW = new URL("../src/modules/class_names_view.js", import.meta.url);

const NAMES = [
  "Pump",
  "'a b'",
  "'-ran()-'",
  "'<img src=x onerror=ran()>'",
  "'\"><img src=x onerror=ran()>'",
  "'&lt;b&gt; %27'",
];

// Self-contained: the browser evaluates this function's text.
export async function runInPage({ source, names }) {
  const url = URL.createObjectURL(new Blob([source], { type: "text/javascript" }));
  const view = await import(url);
  const report = { ran: 0, options: [], shown: [], selected: [], toggled: [] };
  window.ran = () => { report.ran += 1; };
  const select = document.body.appendChild(document.createElement("select"));
  view.fillModelSelect(select, names);
  report.options = [...select.options].map((option) => [option.value, option.textContent]);
  const panel = document.body.appendChild(document.createElement("div"));
  const leaves = names.map((name) => ({ name, qualified_name: `Lib.${name}`, class_type: "model" }));
  const nodes = names.map((name) => ({ name, qualified_name: name, class_type: "package", children: leaves }));
  panel.replaceChildren(...view.classTreeRows(nodes, {
    isExpanded: (name) => name === names[0],
    selectedName: names[1],
    onToggle: (name) => report.toggled.push(name),
    onSelect: (name) => report.selected.push(name),
  }));
  for (const element of panel.querySelectorAll("button")) element.click();
  report.shown = [...panel.querySelectorAll(".tree-item")].map((item) => [item.textContent, item.title]);
  report.marked = [...panel.querySelectorAll(".selected .tree-item")].map((item) => item.title);
  await new Promise((resolve) => setTimeout(resolve, 100));
  select.remove();
  panel.remove();
  return report;
}

export async function classNamesInput() {
  return { source: await readFile(VIEW, "utf8"), names: NAMES };
}

export function assertClassNames(report) {
  const [first, ...rest] = NAMES;
  const rows = [first, ...NAMES.map((name) => `Lib.${name}`), ...rest];
  assert.deepEqual(report, {
    ran: 0,
    options: NAMES.map((name) => [name, name]),
    shown: rows.map((name) => [name.replace(/^Lib\./, ""), name]),
    selected: rows,
    toggled: NAMES,
    marked: [NAMES[1]],
  });
}

export async function checkClassNames(browser) {
  const page = await browser.newPage();
  try {
    assertClassNames(await page.evaluate(runInPage, await classNamesInput()));
  } finally {
    await page.close();
  }
}
