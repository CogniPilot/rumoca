// Runs the shared HTML cleaner in a real browser: ordinary markup stays as it
// is, and what lies outside the allowed set has no effect once inserted.
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";

const CLEANER = new URL("../../rumoca-web/viz/html_cleaner.js", import.meta.url);

const RUNNING_CASES = {
  "drawing link":
    '<svg><a xlink:href="javascript:ran()"><text y="20">text</text></a></svg>',
  "button address":
    '<form><button formaction="javascript:ran()">text</button></form>',
  "form address":
    '<form action="javascript:ran()"><button>text</button></form>',
  "animated address":
    '<svg><a><animate attributeName="href" values="javascript:ran()"/><text y="20">text</text></a></svg>',
  "script element": "<p>text</p><script>ran()</script>",
  "event attribute": '<img src="x" onerror="ran()">',
  "link": '<a href="javascript:ran()">text</a>',
  "link with a control character": '<a href="java\tscript:ran()">text</a>',
  "nested text elements":
    '<svg></p><style><a id="</style><img src=x onerror=ran()>">',
};

const KEPT = {
  DOCUMENTATION_POLICY: [
    ['<p align="center">H<sub>2</sub>O</p>', '<p align="center">H<sub>2</sub>O</p>'],
    ['<table border="1"><tbody><tr><td colspan="2"><tt>a</tt></td></tr></tbody></table>',
      '<table border="1"><tbody><tr><td colspan="2"><tt>a</tt></td></tr></tbody></table>'],
    ["<section><b>x</b></section>", "<b>x</b>"],
    ['<a href="https://example.org/">x</a>',
      '<a title="Link disabled in WASM editor: https://example.org/" class="doc-link-disabled">x</a>'],
  ],
  MARKDOWN_POLICY: [
    ['<a href="https://example.org/">x</a>',
      '<a href="https://example.org/" rel="noreferrer noopener">x</a>'],
    ['<pre><code class="language-modelica">x</code></pre>',
      '<pre><code class="language-modelica">x</code></pre>'],
  ],
};

// Self-contained: the browser evaluates this function's text.
export async function runInPage({ source, running, kept }) {
  const url = URL.createObjectURL(new Blob([source], { type: "text/javascript" }));
  const cleaner = await import(url);
  const settle = () => new Promise((resolve) => setTimeout(resolve, 50));
  const report = { ran: [], changed: [] };
  let current = "";
  window.ran = () => report.ran.push(current);
  const host = document.body.appendChild(document.createElement("div"));
  for (const policy of Object.keys(kept)) {
    for (const [name, html] of Object.entries(running)) {
      current = `${policy}: ${name}`;
      host.innerHTML = cleaner.cleanHtml(html, cleaner[policy]);
      await settle();
      for (const element of host.querySelectorAll("*")) {
        element.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true }));
      }
      await settle();
    }
    for (const [html, expected] of kept[policy]) {
      const actual = cleaner.cleanHtml(html, cleaner[policy]);
      if (actual !== expected) report.changed.push({ policy, expected, actual });
    }
  }
  host.remove();
  return report;
}

export async function htmlCleanerInput() {
  return { source: await readFile(CLEANER, "utf8"), running: RUNNING_CASES, kept: KEPT };
}

export async function checkHtmlCleaner(browser) {
  const page = await browser.newPage();
  try {
    const report = await page.evaluate(runInPage, await htmlCleanerInput());
    assert.deepEqual(report, { ran: [], changed: [] });
  } finally {
    await page.close();
  }
}
