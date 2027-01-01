// Chooses libraries in the rows of the real page code, with the real compiler:
// a model reads the library that is chosen now, whatever was loaded before.
import assert from "node:assert/strict";

// Self-contained: the browser evaluates this function's text.
async function runInPage({ playground, compiler }) {
  const load = (path, base = playground) => import(new URL(path, base));
  const [{ createPackageArchiveController }, { createWorkspaceFilesystem }, { JSZip }, wasm] =
    await Promise.all([
      load("src/modules/package_archive_controller.js"),
      load("src/modules/workspace_fs.js"),
      load("vendor/web_deps.js"),
      load("rumoca_bind_wasm.js", compiler),
    ]);
  await wasm.default();

  let stopNextLoad = false;
  const commands = {
    "rumoca.workspace.loadSourceRoots": ({ sourceRoots }) => {
      if (stopNextLoad) {
        stopNextLoad = false;
        throw new Error("the load stopped");
      }
      return wasm.load_source_roots(sourceRoots);
    },
    "rumoca.workspace.clearSourceRootCache": () => wasm.clear_source_root_cache(),
    "rumoca.workspace.getSourceRootStatuses": () => wasm.get_source_root_statuses(),
    "rumoca.workspace.exportParsedSourceRootsBinary": ({ urisJson }) =>
      wasm.export_parsed_source_roots_binary(urisJson),
    "rumoca.workspace.mergeParsedSourceRootsBinary": ({ bytes }) =>
      wasm.merge_parsed_source_roots_binary(bytes),
  };
  // As the page's worker does: one command after the other, each with a delay.
  let onClear = null;
  let last = Promise.resolve();
  const run = (command, payload) => {
    if (command === "rumoca.workspace.clearSourceRootCache" && onClear) {
      setTimeout(onClear, 0);
      onClear = null;
    }
    const reply = last.then(async () => {
      await new Promise((resolve) => setTimeout(resolve, 10));
      return commands[command](payload);
    });
    last = reply.catch(() => {});
    return reply;
  };

  document.body.innerHTML = '<div id="packageArchiveList"></div>';
  createPackageArchiveController({
    sendLanguageCommand: run,
    sendWorkspaceCommand: run,
    setTerminalOutput: () => {},
    isWorkerReady: () => true,
    workspaceFs: createWorkspaceFilesystem(),
  }).bindWindowApi();

  // A library is chosen in the last row, in place of the one chosen there before.
  const library = async (name, version, value) => {
    const folder = `${name} ${version}`;
    const zip = new JSZip();
    zip.file(`${folder}/package.mo`, `package ${name}\n  constant Real c = ${value};\nend ${name};\n`);
    return new File([await zip.generateAsync({ type: "blob" })], `${folder}.zip`);
  };
  const idOf = (file) => `${file.name}:${file.size}:${file.lastModified}`;
  const choose = async (...args) => window.loadPackageArchiveFile(await library(...args));
  const result = (name = "Pump") => {
    const source = `model M\n  Real z(start = 0, fixed = true);\nequation\n  der(z) = ${name}.c;\nend M;\n`;
    try {
      const { payload } = JSON.parse(wasm.simulate_model(source, "M", 1, 0.1, "auto", ""));
      return Math.round(payload.allData[payload.names.indexOf("z") + 1].at(-1));
    } catch (error) {
      return String(error?.message || error);
    }
  };

  const report = {};
  window.addPackageArchiveRow();
  const valve = await library("Valve", "1.0", 5);
  await window.loadPackageArchiveFile(valve);
  window.addPackageArchiveRow();
  await choose("Pump", "1.0", 111);
  report.first = result();
  await choose("Pump", "2.0", 222);
  report.replaced = result();
  await window.removeLoadedPackageArchive(idOf(valve));
  report.otherRemoved = result();
  await choose("Pump", "3.0", 333);
  report.replacedAfterRemoval = result();
  stopNextLoad = true;
  await choose("Pump", "4.0", 444);
  report.stoppedLoad = result();

  // A library is removed while another one is being loaded again.
  await window.loadPackageArchiveFile(valve);
  window.addPackageArchiveRow();
  const pump = await library("Pump", "5.0", 555);
  await window.loadPackageArchiveFile(pump);
  const removed = new Promise((resolve) => {
    onClear = () => resolve(window.removeLoadedPackageArchive(idOf(valve)));
  });
  await window.loadPackageArchiveFile(pump);
  await removed;
  report.keptAfterRemoval = result();
  report.removedWhileLoading = result("Valve").includes("'Valve.c'");
  return report;
}

// `smokeUrl` is the address of the served playground.
export async function checkLibrarySwap(browser, smokeUrl) {
  const playground = new URL("./", smokeUrl).href;
  const page = await browser.newPage();
  try {
    // Any file of the site gives the page its origin without starting the app.
    await page.goto(new URL("src/modules/workspace_fs.js", playground).href);
    const compiler = new URL("pkg/release-full-web/", playground).href;
    assert.deepEqual(await page.evaluate(runInPage, { playground, compiler }), {
      first: 111,
      replaced: 222,
      otherRemoved: 222,
      replacedAfterRemoval: 333,
      stoppedLoad: 333,
      keptAfterRemoval: 555,
      removedWhileLoading: true,
    });
  } finally {
    await page.close();
  }
}
