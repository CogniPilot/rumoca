import assert from "node:assert/strict";
import fs from "node:fs";
import test from "node:test";

import {
  GALEC_TARGETS,
  galecResultToFiles,
  isGalecTarget,
  renderGalec,
} from "../runtime/rumoca_galec.js";

test("isGalecTarget recognizes exactly the three GALEC targets", () => {
  assert.deepEqual([...GALEC_TARGETS], [
    "galec",
    "galec-production",
    "embedded-c-galec",
  ]);
  for (const target of GALEC_TARGETS) {
    assert.equal(isGalecTarget(target), true, target);
  }
  for (const other of ["sympy", "jax", "fmi3", "", null, undefined]) {
    assert.equal(isGalecTarget(other), false, String(other));
  }
});

function preview(target, paths) {
  return {
    ok: true, target, model_identifier: "pkg_Model",
    files: paths.map(path => ({ path, content: "source " + path })),
  };
}

test("GALEC opens the model and preserves all flat source names and bytes", () => {
  const alg = ["pkg_Model.alg"];
  const c = ["pkg_Model.c", "kernels.h", "kernels.c", "pkg_Model.h"];
  for (const [target, paths] of [
    ["galec", alg], ["galec-production", [...alg, ...c]], ["embedded-c-galec", c],
  ]) {
    const payload = preview(target, paths);
    const expected = structuredClone(payload.files);
    const files = galecResultToFiles(target, { ...payload, alg: "", c_header: "", c_source: "" });
    assert.deepEqual(files, expected);
  }
});

test("GALEC refuses missing, empty, duplicate, misidentified or synthetic products", () => {
  const target = "embedded-c-galec";
  const valid = preview(target, ["pkg_Model.c", "pkg_Model.h"]);
  for (const payload of [
    {}, { ...valid, files: [] }, { ...valid, model_identifier: "" },
    { ...valid, target: "galec" }, { ...valid, ok: false },
    preview(target, ["pkg_Model.c"]),
    preview(target, ["pkg_Model.h", "pkg_Model.c"]),
    ...["pkg_Model.alg", "pkg_Model.h", "../other.h", "other.xml"].map(path =>
      preview(target, ["pkg_Model.c", "pkg_Model.h", path])),
    ...[undefined, null, 1, "", "  "].map(content =>
      ({ ...valid, files: [...valid.files, { path: "kernels.c", content }] })),
  ]) {
    assert.throws(() => galecResultToFiles(target, payload), /GALEC/);
  }
  assert.throws(() => galecResultToFiles("galec-production",
    preview("galec-production", ["pkg_Model.c", "pkg_Model.h"])), /GALEC/);
});

test("renderGalec rejects a non-GALEC target before touching the addon wasm", async () => {
  const workspaceSources = JSON.stringify({ "M.mo": "model M end M;" });
  await assert.rejects(
    () => renderGalec("./", workspaceSources, "M", "sympy"),
    /not a GALEC codegen target/,
  );
});

test("runtime re-exports the GALEC helper", () => {
  const runtimeSource = fs.readFileSync(
    new URL("../runtime/rumoca_runtime.js", import.meta.url),
    "utf8",
  );
  assert.match(
    runtimeSource,
    /import \{[^}]*\brenderGalecTargetFiles\b[^}]*\} from '\.\/rumoca_galec\.js'/s,
  );
  assert.match(runtimeSource, /export async function renderGalecFilesWithRuntime/);
});

test("GALEC C previews require complete model and shared source pairs", () => {
  for (const target of ["galec-production", "embedded-c-galec"]) {
    const alg = target === "galec-production" ? ["pkg_Model.alg"] : [];
    const model = ["pkg_Model.c", "pkg_Model.h"];
    const shared = ["rumoca_galec_kernels.h", "rumoca_galec_kernels.c"];
    const complete = [...alg, ...model, ...shared];
    assert.deepEqual(galecResultToFiles(target, preview(target, complete)).map(f => f.path), complete);
    for (const extra of [[], [shared[0]], [shared[1]], [shared[0], "other.c"],
      [...shared, "orphan.h"], [...shared, "orphan.c"], [...shared, "other.alg"]]) {
      const partial = preview(target, [...alg, ...model, ...extra]);
      assert.throws(() => galecResultToFiles(target, partial), /GALEC/);
    }
  }
});
