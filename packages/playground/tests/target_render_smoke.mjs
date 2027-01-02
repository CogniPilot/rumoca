import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { ensureNodeSelfForWasmBindgenRayon } from "./node_rayon_shim.mjs";
import { compiledDaeJson } from "../src/modules/compiled_dae_output.js";

const subdirIndex = process.argv.indexOf("--pkg-subdir");
const pkgSubdir = subdirIndex < 0 ? "release-full-web" : process.argv[subdirIndex + 1];
assert(pkgSubdir, "--pkg-subdir requires the actual WASM package directory");

function assertFiles(rendered, label) {
  assert.equal(rendered.ok, true, label);
  assert(Array.isArray(rendered.files) && rendered.files.length > 0, `${label}: no files`);
  for (const file of rendered.files) {
    assert.equal(typeof file.path, "string", `${label}: missing path`);
    assert.equal(typeof file.content, "string", `${label}: missing content`);
    assert(file.path.trim() && file.content.trim(), `${label}: empty output`);
  }
  return rendered.files;
}

function assertDecayJax([source, receipt]) {
  // SympyDecay has no linear solve. Its ordinary RHS must retain the array ABI.
  assert.deepEqual(JSON.parse(receipt.content), {
    schema_version: 1,
    target: "jax-ode",
    rhs_abi: "array-v1",
    checked_entry: "rhs_checked",
    requires_error_consumption: false,
  }, "SympyDecay JAX ABI receipt");
  assert.match(source.content, /^RHS_ABI\s*=\s*["']array-v1["']\s*$/m);
  assert.match(source.content, /^rhs_checked\s*=\s*checkify\.checkify\(rhs_unchecked_math\)/m);
  assert.match(source.content, /^STATE_NAMES\s*=\s*\[\s*["']x["']\s*,?\s*\]/m);
  assert.match(source.content, /^PARAM_NAMES\s*=\s*\[\s*["']k["']\s*,?\s*\]/m);
}

function assertRefusal(render, expected, label) {
  let failure;
  try {
    render();
  } catch (error) {
    failure = String(error);
  }
  assert(failure !== undefined, `${label}: rendering unexpectedly succeeded`);
  assert.match(failure, expected, label);
}

async function assertFlatModelicaRoundtrip(wasm, flatDescriptor, flatFiles, compiled) {
  const flatManifest = await readFile(new URL(
    "../../../crates/rumoca-phase-codegen/src/templates/flat-modelica/target.toml", import.meta.url,
  ), "utf8");
  assert.equal(flatDescriptor.manifest, flatManifest, "actual Flat target metadata must match its tracked manifest");
  assert.deepEqual(flatFiles.map((file) => file.path), ["SympyDecay_flat.mo"]);
  const flatSource = flatFiles[0].content;
  const roundtrip = JSON.parse(wasm.compile(flatSource, "SympyDecay"));
  assert.deepEqual(roundtrip.balance, compiled.balance, "Flat export must recompile with the original balance");
  assert(Number.isInteger(compiled.dae.schema_version) && compiled.dae.schema_version > 0, "actual DAE schema metadata is required");
  assert.equal(roundtrip.dae.schema_version, compiled.dae.schema_version, "roundtrip must use the current checked DAE wire");
  const simulation = JSON.parse(wasm.simulate_model(flatSource, "SympyDecay", 0.2, 0.05, "rk-like", "{}"));
  const payload = simulation.payload ?? simulation;
  const times = payload.allData[0];
  const xIndex = payload.names.indexOf("x");
  assert(xIndex >= 0, "Flat roundtrip must retain the physical state x");
  assert.equal(times.length, 5, "Flat roundtrip must produce the complete five-point grid");
  assert.equal(payload.allData.length, payload.names.length + 1);
  const values = payload.allData[xIndex + 1];
  assert.equal(values.length, times.length);
  assert.equal(times[0], 0);
  assert.equal(times.at(-1), 0.2);
  assert.equal(values[0], 1, "Flat export must retain the authored start value");
  for (let sample = 0; sample < times.length; sample += 1) {
    assert(Math.abs(times[sample] - sample * 0.05) <= Number.EPSILON, "actual sample time must match the grid");
    const expected = Math.exp(-0.5 * times[sample]);
    // This frontdoor uses the documented default atol=rtol=1e-6.
    const bound = 20 * (1e-6 + 1e-6 * Math.abs(expected));
    assert(Number.isFinite(values[sample]) && Math.abs(values[sample] - expected) <= bound,
      `Flat roundtrip x(${times[sample]})=${values[sample]}, expected=${expected}, bound=${bound}`);
  }
}

function assertFixedRustCalls(wasm) {
  const source = `model Relay
    Real x(start=1, fixed=true);
    discrete Real u(start=-1, fixed=true);
  equation
    der(x) = u;
    when x <= 0 then u = 1; elsewhen x > 0 then u = -1; end when;
  end Relay;`;
  const target = "rust-fixed-ode";
  const direct = wasm.render_target_for_source(source, "Relay", target, "", "{}");
  const owned = wasm.compile_with_options(source, "Relay", JSON.stringify({ representations: ["dae", "solve"] }));
  try {
    const retained = JSON.parse(owned.render_target(target, "", "{}"));
    for (const result of [direct, retained]) {
      const files = assertFiles(result, "fixed Rust typed event calls");
      assert.deepEqual(files.map((file) => file.path), ["Relay_fixed_ode.rs"]);
      assert.match(files[0].content, /pub fn derivative_rhs_into\(/);
    }
  } finally {
    owned.free();
  }
}

function algorithmManifest(path, events = true) {
  return `version = 1
name = "browser-source-preview"
ir = "algorithm-code"
reads = ["solve"]
[[files]]
path = "${path}"
template = "source.jinja"
[capabilities]
continuous_states = false
events = ${events}
clocks = true
`;
}

async function run() {
  ensureNodeSelfForWasmBindgenRayon();
  const wasm = await import(`../../rumoca/dist/${pkgSubdir}/rumoca_bind_wasm.js`);
  const bytes = await readFile(
    new URL(`../../rumoca/dist/${pkgSubdir}/rumoca_bind_wasm_bg.wasm`, import.meta.url),
  );
  await wasm.default({ module_or_path: bytes });
  const targets = wasm.get_builtin_targets();
  assert(Array.isArray(targets), "the exported target list must be a JavaScript array");
  const ids = targets.map((target) => target.id);
  for (const id of ["base-modelica", "flat-modelica", "dae-modelica", "c-ode", "jax-ode", "casadi-ode", "galec"]) {
    assert(ids.includes(id), `full-web is missing ${id}`);
  }
  assert(!ids.includes("fmi2") && !ids.includes("fmi3"), "packaging targets need the CLI");

  const decay = await readFile(new URL("../../../examples/models/SympyDecay.mo", import.meta.url), "utf8");
  let flatFiles, daeFiles;
  const expectedPaths = new Map([
    ["base-modelica", ["SympyDecay_base.mo"]],
    ["flat-modelica", ["SympyDecay_flat.mo"]],
    ["dae-modelica", ["SympyDecay_dae.mo"]],
    ["c-ode", ["SympyDecay_ode.h", "SympyDecay_ode.c"]],
    ["jax-ode", ["SympyDecay_jax_ode.py", "SympyDecay_jax_abi.json"]],
    ["casadi-ode", ["SympyDecay_casadi_ode.py"]],
  ]);
  for (const [target, paths] of expectedPaths) {
    const files = assertFiles(
      wasm.render_target_for_source(decay, "SympyDecay", target, "", "{}"),
      `actual SympyDecay/${target}`,
    );
    assert.deepEqual(files.map((file) => file.path), paths, `${target}: model artifact identity lost`);
    const manifest = await readFile(new URL(
      `../../../crates/rumoca-phase-codegen/src/templates/${target}/target.toml`, import.meta.url,
    ), "utf8");
    assert.equal(targets.find((entry) => entry.id === target).manifest, manifest,
      `${target}: exported metadata must match the tracked manifest`);
    if (target === "dae-modelica") daeFiles = files;
    if (target === "jax-ode") assertDecayJax(files);
    if (target === "flat-modelica") flatFiles = files;
  }
  assertFixedRustCalls(wasm);
  const compiled = JSON.parse(wasm.compile(decay, "SympyDecay"));
  assert.equal(compiled.balance.is_balanced, true, "the actual workshop model must compile");
  await assertFlatModelicaRoundtrip(wasm, targets.find((target) => target.id === "flat-modelica"), flatFiles, compiled);
  const daeJson = compiledDaeJson(compiled);
  assert.equal(typeof daeJson, "string", "checked DAE replay needs the compiler's exact wire text");
  const owned = wasm.compile_with_options(decay, "SympyDecay", "{}");
  try {
    const retained = JSON.parse(owned.render_target("dae-modelica", "", "{}"));
    assert.deepEqual(assertFiles(retained, "retained DAE target"), daeFiles);
  } finally {
    owned.free();
  }
  // Only experimental DAE targets accept the checked wire without its source.
  const wireManifest = `version = 1
name = "wire-dae"
ir = "dae"
reads = ["dae"]
readiness_level = 0
[capabilities]
continuous_states = true
residual_equations = true
[[files]]
path = "{{ model_name }}.txt"
template = "wire.jinja"
`;
  const wireTemplates = JSON.stringify({ "wire.jinja": "{{ model_name }}:{% for v in dae.variables %}{{ v.name }},{% endfor %}" });
  const replay = (json) => wasm.render_target(json, "SympyDecay", "wire-dae", wireManifest, wireTemplates);
  assert.deepEqual(assertFiles(replay(daeJson), "checked DAE API"), [
    { path: "SympyDecay.txt", content: "SympyDecay:x,k," },
  ]);
  assertRefusal(() => replay("{}"), /Invalid DAE JSON/, "invalid checked DAE");
  for (const target of ["dae-modelica", "flat-modelica"]) {
    assertRefusal(
      () => wasm.render_target(daeJson, "SympyDecay", target, "", "{}"),
      /^SOURCE_EVIDENCE_REQUIRED:/,
      `${target} requires source-linked evidence`,
    );
  }
  assertRefusal(
    () => wasm.render_target(daeJson, "SympyDecay", "base-modelica", "", "{}"),
    /renders from model source/,
    "a checked DAE alone cannot supply a Flat source view",
  );
  assertRefusal(() => wasm.render_target_for_source(decay, "SympyDecay", "fmi3", "", "{}"), /browser.*cannot|not available in the browser/, "packaging requires the CLI");

  const workspace = JSON.stringify({
    "Shared/package.mo": "within ; package Shared model Cell parameter Real k=3; Real x(start=2); equation der(x)=-k*x; end Cell; end Shared;",
  });
  const source = "model BrowserWorkspace Shared.Cell cell; end BrowserWorkspace;";
  const manifest = `version = 1
name = "workspace-flat"
ir = "flat"
reads = ["flat"]
[[files]]
path = "{{ model_name }}.txt"
template = "source.jinja"
`;
  const templates = JSON.stringify({ "source.jinja": "{{ model_name }}" });
  const files = assertFiles(
    wasm.render_target_with_workspace_sources(source, "BrowserWorkspace", workspace, "workspace-flat", manifest, templates),
    "workspace source namespace and custom target",
  );
  assert.deepEqual(files, [{ path: "BrowserWorkspace.txt", content: "BrowserWorkspace" }]);

  const counter = await readFile(new URL("../../../examples/models/GalecCounter.mo", import.meta.url), "utf8");
  const algorithmFiles = assertFiles(wasm.render_target_for_source(counter, "GalecCounter", "galec", "", "{}"), "actual GalecCounter source preview");
  assert(algorithmFiles.every((file) => file.path.endsWith(".alg")), "source previews must not fabricate packaging metadata");
  assert(algorithmFiles.some((file) => file.content.includes("DoStep")), "actual counter step body is absent");
  const customAlgorithm = (path, template, events = true) => wasm.render_target_for_source(
    counter, "GalecCounter", "browser-source-preview", algorithmManifest(path, events), JSON.stringify({ "source.jinja": template }),
  );
  assertRefusal(() => customAlgorithm("Counter.alg", "{{ model_name }}", false), /unsupported-feature:events/, "custom target capability admission");
  assertRefusal(() => customAlgorithm("manifest.xml", "{{ model_name }}"), /source files/, "metadata-only source preview");
  for (const fact of ["generated_at", "generation_tool", "identities", "checksums"]) {
    assertRefusal(() => customAlgorithm("Counter.alg", `{{ artifact.${fact} }}`), /template render error: undefined value/, `unavailable artifact fact ${fact}`);
  }
  console.log("[wasm-smoke] actual targets, workshop sources, workspace ownership, and source preview refusals passed");
}

run().catch((error) => {
  console.error("[wasm-smoke] target rendering failed:");
  console.error(error);
  process.exitCode = 1;
});
