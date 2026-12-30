// Browser smoke test for the mdBook live examples (docs/user-guide/live/).
//
// Required by the PR WASM job through user_guide_browser.mjs. Vendor assets
// are staged by the actual npm package build, so this gate uses local Monaco.
// The wrapper builds the book and serves it with the canonical xtask server.
//
// Verifies: widgets mount with Monaco editors, Simulate produces a plot,
// LSP diagnostics produce markers, Show DAE inspects checked event owners, the
// editable turkey visualization renders, and hardware-admitted Wave2D/Airfoil
// executions produce finite computed state readbacks. Hardware absence is an
// explicit skip; CPU compilation and GPU preparation remain mandatory native tests.
import { launchGuideBrowser, hardwareWebGpuAdmission } from "./browser_launcher.mjs";
import { readFile } from "node:fs/promises";
import { checkAlgebraicCircuit } from "./gpu_algebraic_circuit.mjs";
import { checkSampledDrive } from "./gpu_sampled_drive.mjs";
import { checkRealPower } from "./gpu_real_power.mjs";
import { observeShippedArtifact } from "./browser_artifact_identity.mjs";
import { createBrowserFailureCollector } from "./browser_failures.mjs";

function argValue(name, fallback) {
  const index = process.argv.indexOf(name);
  return index >= 0 ? process.argv[index + 1] : fallback;
}

const base = argValue("--base-url", "http://127.0.0.1:8731");
const browser = await launchGuideBrowser(argValue("--browser-binary"));

let failures = 0;
const check = (ok, label) => {
  console.log(`${ok ? "PASS" : "FAIL"}: ${label}`);
  if (!ok) failures++;
};

try {
  const page = await browser.newPage();
  const browserFailures = createBrowserFailureCollector();
  browserFailures.watch(page);
  const verifyArtifact = await observeShippedArtifact(page, ["rumoca_gpu.js", "rumoca_runtime.js"]);
  await page.addInitScript(() => {
    window.guideGpuReceipt = { submissions: 0, computeDispatches: 0, readbacks: 0, sampledValues: 0, nonfiniteValues: 0 };
    if (!window.GPUQueue || !window.GPUBuffer || !window.GPUComputePassEncoder) return;
    const submit = GPUQueue.prototype.submit;
    GPUQueue.prototype.submit = function (...args) {
      const result = Reflect.apply(submit, this, args);
      window.guideGpuReceipt.submissions++;
      return result;
    };
    const dispatch = GPUComputePassEncoder.prototype.dispatchWorkgroups;
    GPUComputePassEncoder.prototype.dispatchWorkgroups = function (...args) {
      const result = Reflect.apply(dispatch, this, args);
      if (args[0] > 0 && (args[1] ?? 1) > 0 && (args[2] ?? 1) > 0) window.guideGpuReceipt.computeDispatches++;
      return result;
    };
    const read = GPUBuffer.prototype.getMappedRange;
    GPUBuffer.prototype.getMappedRange = function (...args) {
      const result = Reflect.apply(read, this, args);
      // The actual canonical GPU driver's only mapped-range read is its
      // Float32 state readback. Preserve the native buffer and its contents.
      const values = new Float32Array(result);
      window.guideGpuReceipt.readbacks++;
      window.guideGpuReceipt.sampledValues += values.length;
      window.guideGpuReceipt.nonfiniteValues += values.filter((value) => !Number.isFinite(value)).length;
      return result;
    };
  });

  async function completedGpuRun(widget, name, before) {
    const status = widget.locator(".rumoca-live-toolbar > .rumoca-live-status");
    await status.filter({ hasText: /solver wgsl-ode RK4 \(f32\)/ }).waitFor({ timeout: 180000 });
    const summary = await status.textContent();
    const points = Number(summary.match(/(\d+) points/)?.[1] ?? 0);
    check(points > 1, `${name} completed a sampled WebGPU solve: ${summary}`);
    const receipt = await page.evaluate(() => ({ ...window.guideGpuReceipt }));
    check(receipt.submissions > before.submissions, `${name} submitted real GPU command buffers`);
    check(receipt.computeDispatches > before.computeDispatches, `${name} encoded positive compute workgroups`);
    check(receipt.readbacks > before.readbacks && receipt.sampledValues > before.sampledValues,
      `${name} read actual computed state samples`);
    check(receipt.nonfiniteValues === before.nonfiniteValues, `${name} GPU state samples are finite`);
    await browserFailures.check();
    console.log("Hardware-admitted WebGPU API receipt (actual device type unmeasured; no performance claim)",
      name, JSON.stringify(receipt));
  }

  await page.goto(base + "/docs/user-guide/book/simulation/neural-network.html", { waitUntil: "domcontentloaded" });
  const listing = page.locator("pre.rumoca-readonly-listing").first();
  await listing.locator(".monaco-editor").waitFor();
  check(await listing.locator(".view-lines .mtk1 ~ span").count() > 0,
    "the static Modelica listing uses Monaco token highlighting");
  check(await listing.locator("textarea[readonly], [contenteditable=false]").count() > 0,
    "the static listing uses a read-only editor");

  // The ACA01 contour follows the prepared session at both load signs.
  await page.goto(`${base}/docs/user-guide/book/fea/aca01.html`, { waitUntil: "domcontentloaded" });
  const beam = page.locator(".rumoca-live").first();
  await beam.locator(".rumoca-live-run").click();
  const beamTip = (value) => beam.getByText(`Tip displacement ${value} mm`, { exact: true });
  await beamTip("1.143").waitFor({ timeout: 120000 });
  await beam.getByRole("slider", { name: "Tip load (N)" }).fill("-0.1");
  await beamTip("-1.143").waitFor();
  const beamContour = beam.getByLabel("Transverse deflection in millimeters along the beam");
  check(await beamContour.isVisible(), "ACA01 shows the displacement contour after a signed CPU load change");
  const beamAdmission = await hardwareWebGpuAdmission(page);
  if (beamAdmission.admitted) {
    await browserFailures.admitGpu(page);
    const before = await page.evaluate(() => ({ ...window.guideGpuReceipt }));
    await beam.locator(".rumoca-live-gpu input").first().check();
    await beam.locator(".rumoca-live-run").click();
    await beam.locator(".rumoca-live-status").filter({hasText: "Static WebGPU f32 session ready"}).waitFor();
    await beamTip("1.143").waitFor();
    await beam.getByRole("slider", { name: "Tip load (N)" }).fill("-0.1");
    await beamTip("-1.143").waitFor();
    const after = await page.evaluate(() => ({ ...window.guideGpuReceipt }));
    check(await beamContour.isVisible(), "ACA01 WebGPU uses the same signed contour and load control");
    check(after.computeDispatches > before.computeDispatches && after.readbacks > before.readbacks,
      "ACA01 dispatches and reads back a GPU-computed static solution");
    check(after.nonfiniteValues === before.nonfiniteValues, "ACA01 reads back finite results");
    await beam.locator(".rumoca-live-gpu input").first().uncheck();
    await beam.locator(".rumoca-live-run").click();
    await beam.locator(".rumoca-live-status").filter({hasText: "Static CPU session ready"}).waitFor();
    await beamTip("1.143").waitFor();
  }
  await browserFailures.check();

  // --- Introduction page: Monaco editor, simulate, diagnostics, DAE ---
  await page.goto(`${base}/docs/user-guide/book/introduction.html`, {
    waitUntil: "domcontentloaded",
  });
  await page.waitForSelector(".rumoca-live", { timeout: 30000 });
  const widgets = await page.locator(".rumoca-live").count();
  check(widgets >= 1, `introduction.html has ${widgets} widget(s) (>=1)`);

  const monacoLoaded = await page
    .waitForSelector(".rumoca-live .monaco-editor", { timeout: 30000 })
    .then(() => true)
    .catch(() => false);
  check(monacoLoaded, "Monaco editor mounted");
  check(await page.locator(".rumoca-live-gpu:visible, .rumoca-live-gpu input:enabled").count() === 0,
    "HotAirBalloon only offers its supported CPU simulation");

  await page.locator(".rumoca-live-run").first().click();
  const plot = await page
    .waitForSelector(".rumoca-live-plot-svg", { timeout: 120000 })
    .then(() => true)
    .catch(() => false);
  check(plot, "Simulate produced an SVG plot");
  const balloon = await page.locator(".rumoca-live").first()
    .locator(".rumoca-live-surface canvas").waitFor({ timeout: 30000 })
    .then(() => true).catch(() => false);
  check(balloon, "HotAirBalloon exact visualization rendered its Three.js canvas");

  const playBalloon = page.getByRole("button", { name: "Play animation" });
  // The scene has two audio loops: wind plays whenever the animation plays,
  // the burner only while the flame is lit.
  const sounds = page.locator(".rumoca-live-surface audio");
  check(await sounds.count() >= 2, "balloon scene has its burner and wind loops");
  check(await sounds.evaluateAll(all => all.every(audio => audio.paused)),
    "balloon is silent before playback");
  await playBalloon.click();
  await page.waitForFunction(() =>
    document.querySelector('.rumoca-live-surface audio[src$="/wind.opus"]')?.currentTime > 0);
  await page.getByRole("button", { name: "Pause animation" }).click();
  check(await sounds.evaluateAll(all => all.every(audio => audio.paused)),
    "pausing the animation silences the balloon");

  // The inspector displays the actual checked DAE, including event owners.
  await page.locator(".rumoca-live button:has-text('Show DAE')").first().click();
  const balloonDaeText = await page
    .waitForSelector(".rumoca-live-dae", { timeout: 120000 })
    .then((el) => el.textContent())
    .catch(() => null);
  const balloonDae = balloonDaeText ? JSON.parse(balloonDaeText) : null;
  check(balloonDae?.storage?.continuous_equation_operations?.length > 0
    && balloonDae.storage.conditions.length > 0 && balloonDae.storage.roots.length > 0,
  "HotAirBalloon Show DAE includes checked equations, conditions and event roots");
  const exporterRefusal = await page.evaluate(async () => {
    const wasm = await import('/packages/rumoca/dist/release-full-web/rumoca_bind_wasm.js');
    await wasm.default();
    const source = window.monaco.editor.getModels()[0].getValue();
    try { wasm.render_target_for_source(source, 'HotAirBalloon', 'dae-modelica', '', '{}'); }
    catch (error) { return String(error); }
    return '';
  });
  check(exporterRefusal.includes('unsupported-feature:events'),
    'HotAirBalloon Modelica export retains its independent typed events refusal');

  if (monacoLoaded) {
    // LSP diagnostics: inject a syntax error into the first editor and
    // wait for rumoca-owned markers.
    await page.locator(".rumoca-live .monaco-editor").first().click();
    const markerCount = await page.evaluate(async () => {
      const model = window.monaco.editor.getModels()[0];
      model.setValue("model Broken\n  Real x = ;\nequation\nend Broken;");
      for (let i = 0; i < 50; i++) {
        await new Promise((resolve) => setTimeout(resolve, 200));
        const markers = window.monaco.editor.getModelMarkers({ owner: "rumoca" });
        if (markers.length > 0) return markers.length;
      }
      return 0;
    });
    check(markerCount > 0, `LSP diagnostics produced ${markerCount} markers`);
  }

  // The analytic velocity sensitivity stays at one to within roundoff.
  await page.goto(`${base}/docs/user-guide/book/simulation/bouncing-ball.html`, {
    waitUntil: "domcontentloaded",
  });
  await page.locator(".rumoca-live-run").first().click();
  const traces = page.locator(".rumoca-live-plot-svg polyline");
  // A horizontal line has a box without height, which counts as hidden.
  await traces.nth(5).waitFor({ state: "attached", timeout: 120000 });
  check(await traces.count() === 6, "BouncingBall plots both states and all four sensitivities");
  const flat = await traces.nth(5).evaluate((trace) => {
    const points = Array.from(trace.points);
    return points.length > 700 && points.every((point) => point.y === points[0].y);
  });
  check(flat, "roundoff in the constant velocity sensitivity occupies less than a pixel");

  // The authored event-free SympyDecay scenario exercises the positive path.
  await page.goto(`${base}/docs/user-guide/book/simulation/running.html`, {
    waitUntil: "domcontentloaded",
  });
  await page.locator(".rumoca-live button:has-text('Show DAE')").first().click();
  const daeText = await page.waitForSelector(".rumoca-live-dae", { timeout: 120000 })
    .then((el) => el.textContent()).catch(() => null);
  const dae = daeText ? JSON.parse(daeText) : null;
  check(dae?.storage?.continuous_equation_operations?.length > 0,
    "authored SympyDecay Show DAE includes its checked continuous equation");

  // --- Libraries page: an unedited MSL example runs from its scenario's
  // closure (only the library files its model reads); the reader's first
  // edit switches it, for good, to the whole-roots cache. Nothing is retried
  // on an error, so a real error is reported once. ---
  {
    const manifestUrl = base + "/docs/user-guide/book/repo-examples/source-roots/manifest.json";
    const manifest = await (await fetch(manifestUrl)).json();
    const closure = manifest.scenarios?.["simulation/rumoca-scenario.pidmsl.toml"];
    check(Boolean(closure), "the guide serves a closure for the PIDMSL scenario");
    const fetched = [];
    const record = (request) => {
      const name = /\/source-roots\/([^/?#]+\.bin\.gz)/.exec(request.url())?.[1];
      if (name) fetched.push(name);
    };
    page.context().on("request", record);
    await page.goto(base + "/docs/user-guide/book/language/libraries.html", { waitUntil: "domcontentloaded" });
    const pid = page.locator(".rumoca-live").filter({ hasText: "PIDMSL" }).first();
    await pid.locator(".monaco-editor").waitFor({ timeout: 30000 });
    const freshPlot = async () => {
      await pid.evaluate((widget) => widget.querySelector(".rumoca-live-plot-svg")?.remove());
      await pid.locator(".rumoca-live-run").click();
      return pid.locator(".rumoca-live-plot-svg").waitFor({ timeout: 180000 }).then(() => true).catch(() => false);
    };
    check(await freshPlot(), "the unedited PIDMSL example runs");
    check(fetched.includes(closure), "the unedited example loads its closure");
    // The page also warms the whole-roots archive into the HTTP cache at low
    // priority (a download, not a parse), so the session's choice is read from
    // the widget, not from the network.
    check(await pid.getAttribute("data-source-roots") === "closure", "the unedited example's session loads its closure, not the whole roots");

    // The first edit adds a block outside the closure: it runs, from the whole roots.
    await page.evaluate(() => {
      const model = window.monaco.editor.getModels().find((candidate) => /^model PIDMSL/m.test(candidate.getValue()));
      model.setValue(model.getValue().replace(/^equation$/m, "  Modelica.Blocks.Sources.Sine sine(f = 1);\nequation"));
    });
    check(await freshPlot(), "the edited PIDMSL example, with a block outside its closure, runs");
    check(await pid.getAttribute("data-source-roots") === "whole", "the first edit switches the example to the whole-roots cache");

    // Completion in the edited example offers MSL classes outside the closure.
    const offered = await page.evaluate(async () => {
      const editor = window.monaco.editor.getEditors()
        .find((candidate) => /^model PIDMSL/m.test(candidate.getModel()?.getValue() ?? ""));
      const model = editor.getModel();
      const line = model.getValue().split("\n").findIndex((text) => /^equation$/.test(text)) + 1;
      editor.setPosition({ lineNumber: line, column: 1 });
      // The suggest list is alphabetical and renders its first rows, so narrow it.
      editor.trigger("guide-smoke", "type", { text: "  Modelica.Electrical.Analog.Basic.Res" });
      // Right after the switch the editor worker is still parsing the whole
      // roots, so an early request can come back empty and close the widget:
      // ask again until the list arrives.
      for (let i = 0; i < 600; i++) {
        if (i % 15 === 0) editor.trigger("guide-smoke", "editor.action.triggerSuggest", {});
        await new Promise((resolve) => setTimeout(resolve, 200));
        const rows = [...document.querySelectorAll(".suggest-widget .monaco-list-row")].map((row) => row.textContent);
        if (rows.some((text) => text.includes("Resistor"))) return true;
      }
      return false;
    });
    check(offered, "completion in the edited example offers Modelica.Electrical.Analog.Basic.Resistor");
    await page.keyboard.press("Escape");

    // A real error in the edited example is reported once, as the compiler
    // states it, and nothing is refetched or retried. (The editor's live
    // diagnostics don't type-check, so the run reports it.)
    const before = fetched.length;
    await page.evaluate(() => {
      const model = window.monaco.editor.getModels().find((candidate) => /^model PIDMSL/m.test(candidate.getValue()));
      model.setValue("model PIDMSL\n  Real x(start = 0);\n  Boolean b = time > 1;\nequation\n  der(x) = b;\nend PIDMSL;");
    });
    await pid.locator(".rumoca-live-run").click();
    const error = await pid.locator(".rumoca-live-error").filter({ hasText: "type mismatch" })
      .textContent({ timeout: 180000 }).catch(() => "");
    check((error.match(/type mismatch/g) ?? []).length === 1 && /expected `Real`, found `Boolean`/.test(error),
      `a type error in the edited example is reported once, unchanged: ${JSON.stringify(error)}`);
    const during = fetched.slice(before);
    check(during.every((name) => name === manifest.cache), `a compile error loads no cache but the whole roots it already uses: ${JSON.stringify(during)}`);
    page.context().off("request", record);
  }

  // --- Turkey page: editable visualization scripts ---
  await page.goto(`${base}/docs/user-guide/book/language/arrays-pde.html`, {
    waitUntil: "domcontentloaded",
  });
  await page.waitForSelector(".rumoca-live", { timeout: 30000 });
  const arrayWidgets = await page.locator(".rumoca-live").count();
  check(arrayWidgets >= 4, `arrays-pde.html has ${arrayWidgets} widgets (>=4)`);
  const vizEditors = await page.locator(".rumoca-live-viz").count();
  check(vizEditors >= 2, `arrays-pde.html has ${vizEditors} editable viz scripts (>=2)`);

  await page.locator(".rumoca-live-run").first().click();
  const canvas = await page
    .waitForSelector(".rumoca-live-radial canvas", { timeout: 180000 })
    .then(() => true)
    .catch(() => false);
  check(canvas, "Turkey custom viz rendered a canvas");

  const colorbar = await page.locator(".rumoca-live-radial-colorbar").count();
  check(colorbar >= 1, "colorbar present");

  if (canvas) {
    const label = await page.evaluate(() => {
      const slider = document.querySelector(".rumoca-live-radial-slider");
      slider.value = slider.max;
      slider.dispatchEvent(new Event("input"));
      return document.querySelector(
        ".rumoca-live-radial-controls .rumoca-live-status"
      ).textContent;
    });
    check(/t = /.test(label), `scrubbed to end: "${label}"`);
  }

  // Each widget has separate GPU and Interactive checkboxes. A checkbox's
  // position is not a widget identity; use the exact four authored models.
  check(arrayWidgets === 4, "exact Turkey, Wave2D, AirfoilFlow and NacaCruiseDesign widget roster");
  const models = await page.evaluate(() => window.monaco.editor.getModels()
    .map((model) => model.getValue()).filter((source) => source.includes("model ")));
  check(models.some((source) => source.includes("model Wave2D")), "authored Wave2D source present");
  check(models.some((source) => source.includes("model Turkey")), "authored Turkey source present");
  check(models.some((source) => source.includes("model AirfoilFlow")), "authored AirfoilFlow source present");
  check(models.some((source) => source.includes("model NacaCruiseDesign")), "included NacaCruiseDesign source present");
  const admission = await hardwareWebGpuAdmission(page);
  if (admission.admitted) {
    await browserFailures.admitGpu(page);
    const circuit = await readFile(new URL("../../../examples/models/Circuit.mo", import.meta.url), "utf8");
    check(await page.evaluate(checkAlgebraicCircuit, circuit), "RC capacitor voltage and resistor current follow the analytical response");
    check(await page.evaluate(checkSampledDrive), "periodic model tick and RK4 readback match the analytical trajectory");
    check(await page.evaluate(checkRealPower), "runtime powers of signed bases agree with the scalar evaluator");
  }
  if (!admission.admitted) {
    // Live widgets load this helper lazily when GPU execution starts. Hardware
    // absence skips compute, while the published helper's byte identity stays
    // required by the artifact observer; importing it performs no GPU solve.
    await page.evaluate(async () => {
      await import("/packages/rumoca/dist/release-full-web/rumoca_gpu.js");
    });
  }
  for (const [index, name, canvasSelector] of [[1, "Wave2D", ".rumoca-live-surface canvas"],
    [2, "AirfoilFlow", "canvas"]]) {
    const widget = page.locator(".rumoca-live").nth(index);
    if (!admission.admitted) {
      console.log(`SKIP: ${name} hardware-admitted WebGPU execution: ${admission.reason}; mandatory CPU compilation/preparation is a separate native gate`);
      continue;
    }
    check(await widget.locator(".rumoca-live-gpu input").first().isChecked(), `${name} authored GPU default selected`);
    const before = await page.evaluate(() => ({ ...window.guideGpuReceipt }));
    await widget.locator(".rumoca-live-run").click();
    await widget.locator(canvasSelector).waitFor({ timeout: 180000 });
    check(true, `${name} rendered its exact authored visualization`);
    await completedGpuRun(widget, name, before);
    if (name === "AirfoilFlow") {
      const fields = widget.locator(".rumoca-live-tuner select");
      check(await fields.count() >= 1, "AirfoilFlow field selector is available");
      if (await fields.count()) {
        for (const field of ["q", "speed"]) {
          await fields.first().selectOption(field);
          check(await fields.first().inputValue() === field, `AirfoilFlow switches to ${field} field`);
        }
      }
    }
  }

  await verifyArtifact();
  await browserFailures.check();
} finally {
  await browser.close();
}

if (failures > 0) {
  console.error(`${failures} checks failed`);
  process.exit(1);
}
console.log("All mandatory book checks passed; hardware GPU execution scope is recorded above");
