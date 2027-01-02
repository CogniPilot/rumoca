import test from "node:test";
import assert from "node:assert/strict";

import {
  assertMslCompletionCacheProof,
  collectDefinitionUris,
  collectDocumentCompletionTimings,
  collectHoverText,
  findMslCompletionProbe,
  findMslNavigationProbe,
} from "./msl_extension_smoke_support.mjs";

test("collectDocumentCompletionTimings extracts source-root-load, cold, and warm entries", () => {
  const documentPath = "/tmp/Resistor.mo";
  const raw = [
    JSON.stringify({ uri: "/tmp/Other.mo", totalMs: 10 }),
    JSON.stringify({
      uri: documentPath,
      classNameCountAfterEnsure: 4,
      sessionCacheDelta: { namespace_completion_cache_misses: 1 },
    }),
    JSON.stringify({
      uri: documentPath,
      classNameCountAfterEnsure: 4,
      sessionCacheDelta: { namespace_completion_cache_hits: 1 },
    }),
    JSON.stringify({
      uri: documentPath,
      classNameCountAfterEnsure: 4,
      sessionCacheDelta: { namespace_completion_cache_hits: 1 },
    }),
  ].join("\n");

  const summary = collectDocumentCompletionTimings(raw, documentPath);
  assert.equal(summary.sourceRootStageTimings.uri, documentPath);
  assert.equal(summary.coldStageTimings.uri, documentPath);
  assert.equal(summary.warmStageTimings.uri, documentPath);
  assert.equal(summary.latestStageTimings.uri, documentPath);
  assert.equal(summary.sourceRootStageTimings.sessionCacheDelta.namespace_completion_cache_misses, 1);
  assert.equal(summary.coldStageTimings.sessionCacheDelta.namespace_completion_cache_hits, 1);
  assert.equal(summary.warmStageTimings.sessionCacheDelta.namespace_completion_cache_hits, 1);
});

test("collectDocumentCompletionTimings falls back to cold and warm for two entries", () => {
  const documentPath = "/tmp/Resistor.mo";
  const raw = [
    JSON.stringify({
      uri: documentPath,
      classNameCountAfterEnsure: 4,
      sessionCacheDelta: { namespace_completion_cache_misses: 1 },
    }),
    JSON.stringify({
      uri: documentPath,
      classNameCountAfterEnsure: 4,
      sessionCacheDelta: { namespace_completion_cache_hits: 1 },
    }),
  ].join("\n");

  const summary = collectDocumentCompletionTimings(raw, documentPath);
  assert.equal(summary.sourceRootStageTimings, undefined);
  assert.equal(summary.coldStageTimings.uri, documentPath);
  assert.equal(summary.warmStageTimings.uri, documentPath);
  assert.equal(summary.coldStageTimings.sessionCacheDelta.namespace_completion_cache_misses, 1);
  assert.equal(summary.warmStageTimings.sessionCacheDelta.namespace_completion_cache_hits, 1);
});

test("findMslCompletionProbe prefers the grounded MSL namespace probe", () => {
  const source = "model R\n  Modelica.Electrical.Analog.Basic.Ground g;\nend R;\n";
  const probe = findMslCompletionProbe(source);
  assert.equal(probe.probeText, "Modelica.");
  assert.equal(source.slice(probe.probeOffset, probe.probeOffset + probe.probeText.length), "Modelica.");
});

test("findMslNavigationProbe targets the terminal MSL symbol", () => {
  const source = "model R\n  Modelica.Electrical.Analog.Basic.Ground g;\nend R;\n";
  const probe = findMslNavigationProbe(source);
  assert.equal(probe.expectedLabel, "Ground");
  assert.equal(source.slice(probe.probeOffset, probe.probeOffset + probe.expectedLabel.length), "Ground");
});

test("collectHoverText normalizes hover provider payloads", () => {
  const hovers = [
    { contents: { value: "**Ground**" } },
    { contents: [{ language: "modelica", value: "model Ground" }] },
  ];
  assert.equal(collectHoverText(hovers), "**Ground**\nmodel Ground");
});

test("collectDefinitionUris reads both uri and targetUri shapes", () => {
  const definitions = [
    { uri: "file:///tmp/A.mo" },
    { targetUri: "file:///tmp/B.mo" },
    { targetUri: { toString: () => "file:///tmp/C.mo" } },
    { foo: "bar" },
  ];
  assert.deepEqual(collectDefinitionUris(definitions), [
    "file:///tmp/A.mo",
    "file:///tmp/B.mo",
    "file:///tmp/C.mo",
  ]);
});

function cacheHit() {
  return {
    uri: "/tmp/Resistor.mo",
    requestWasStale: false,
    builtResolvedTree: false,
    classNameCountAfterEnsure: 42,
    sessionCacheDelta: {
      namespace_completion_cache_hits: 1,
      namespace_completion_cache_misses: 0,
      source_root_files_parsed: 0,
      standard_resolved_builds: 0,
      semantic_navigation_builds: 0,
    },
  };
}

function checkLog(...entries) {
  const documentPath = "/tmp/Resistor.mo";
  const raw = entries.map((entry) => JSON.stringify(entry)).join("\n");
  assertMslCompletionCacheProof(collectDocumentCompletionTimings(raw, documentPath), documentPath);
}

test("assertMslCompletionCacheProof accepts a valid warm cache proof", () => {
  const load = cacheHit();
  load.sessionCacheDelta.source_root_files_parsed = 3;
  const other = { ...cacheHit(), uri: "/tmp/Other.mo" };
  assert.doesNotThrow(() => checkLog(load, other, cacheHit(), cacheHit()));
});

test("assertMslCompletionCacheProof rejects warm cache regressions", () => {
  const warm = cacheHit();
  warm.sessionCacheDelta.namespace_completion_cache_hits = 0;
  warm.sessionCacheDelta.namespace_completion_cache_misses = 1;
  warm.sessionCacheDelta.source_root_files_parsed = 3;
  assert.throws(
    () => checkLog(cacheHit(), cacheHit(), warm),
    /warm completion should hit the namespace completion cache/,
  );
});

test("three completion requests require three unambiguous timings for the document", () => {
  const other = { ...cacheHit(), uri: "/tmp/Other.mo" };
  assert.throws(() => checkLog(cacheHit(), other, cacheHit()), /expected source-root load/);
  assert.throws(() => checkLog(cacheHit(), cacheHit()), /expected source-root load/);
  assert.throws(() => checkLog(cacheHit(), cacheHit(), cacheHit(), cacheHit()), /ambiguous/);
});

test("each cache stage requires fresh evidence and explicit counters", () => {
  for (const index of [0, 1, 2]) {
    const rows = [cacheHit(), cacheHit(), cacheHit()];
    const row = rows[index];
    row.requestWasStale = true;
    assert.throws(() => checkLog(...rows), /fresh completion/);
    delete row.requestWasStale;
    assert.throws(() => checkLog(...rows), /fresh completion/);
    row.requestWasStale = false;
    row.sessionCacheDelta.namespace_completion_cache_hits = "1";
    assert.throws(() => checkLog(...rows), /should hit/);
    row.sessionCacheDelta.namespace_completion_cache_hits = 1;
    delete row.sessionCacheDelta.namespace_completion_cache_misses;
    assert.throws(() => checkLog(...rows), /should not miss/);
  }
});
