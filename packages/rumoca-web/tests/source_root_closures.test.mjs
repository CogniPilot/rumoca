// The guide's per-scenario closures (rumoca_runtime.js closureUrlFor): a staged
// scenario with a closure resolves to it beside the manifest, and any other
// scenario resolves to '' so the page uses the whole-roots cache.
import assert from "node:assert/strict";
import test from "node:test";
import { createSourceRootCacheResolver } from "../runtime/rumoca_runtime.js";

const manifestUrl = "https://example.test/book/repo-examples/source-roots/manifest.json";
function resolverFor(payload) {
  let fetches = 0;
  const fetchImpl = async (url) => {
    fetches += 1;
    assert.equal(url, manifestUrl);
    return { ok: true, json: async () => payload };
  };
  return { resolver: createSourceRootCacheResolver({ manifestUrl, fetchImpl }), fetches: () => fetches };
}

test("a scenario with a closure resolves to it, beside the manifest", async () => {
  const { resolver } = resolverFor({
    version: 1,
    cache: "cache-aa.bin.gz",
    roots: [],
    scenarios: { "simulation/rumoca-scenario.pidmsl.toml": "cache-bb.bin.gz" },
  });
  assert.equal(
    await resolver.closureUrlFor("simulation/rumoca-scenario.pidmsl.toml"),
    "https://example.test/book/repo-examples/source-roots/cache-bb.bin.gz",
  );
});

test("a scenario without a closure, or no scenario, resolves to nothing", async () => {
  const { resolver, fetches } = resolverFor({
    version: 1,
    cache: "cache-aa.bin.gz",
    roots: [],
    scenarios: { "simulation/rumoca-scenario.pidmsl.toml": "cache-bb.bin.gz" },
  });
  assert.equal(await resolver.closureUrlFor("simulation/rumoca-scenario.ball.toml"), "");
  assert.equal(await resolver.closureUrlFor(""), "");
  assert.equal(await resolver.closureUrlFor(undefined), "");
  assert.equal(fetches(), 1, "the manifest is fetched once, and not at all for no scenario");
});

test("a manifest that lists no closures resolves every scenario to nothing", async () => {
  const { resolver } = resolverFor({ version: 1, cache: "cache-aa.bin.gz", roots: [] });
  assert.equal(await resolver.closureUrlFor("simulation/rumoca-scenario.pidmsl.toml"), "");
});
