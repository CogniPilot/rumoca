import { bdfAvailable as bdfAddonAvailable, simulateWithBdf } from './rumoca_bdf.js';
import {
  galecDefinition,
  galecDiagnostics,
  galecHover,
  renderGalecCFromAlg,
  renderGalecTargetFiles,
} from './rumoca_galec.js';

const loadedSourceRootCaches = new WeakMap();

function trimMaybeString(value) {
  return typeof value === 'string' ? value.trim() : '';
}

function encodeUrlPath(path) {
  return path.split('/').map(encodeURIComponent).join('/');
}

function normalizeStringArray(values) {
  return Array.isArray(values)
    ? values.map(trimMaybeString).filter(Boolean)
    : [];
}

function sourceRootMatchesEntry(entry, sourceRoot) {
  return Array.isArray(entry?.matches)
    && entry.matches.some((needle) => sourceRoot.includes(needle));
}

export function normalizeSimulationSolver(solver = 'auto', wasm) {
  if (typeof solver !== 'string' || !solver.trim()) throw new Error('Expected a nonempty solver name');
  // Rust owns the complete vocabulary. A legacy runtime can still receive
  // the actual request, never an invented default for an unrecognized name.
  return wasm?.canonical_simulation_solver?.(solver) ?? solver.trim().toLowerCase();
}

export function createSourceRootCacheResolver({ manifestUrl, fetchImpl = fetch }) {
  let manifestPromise = null;

  async function loadManifest() {
    if (!manifestPromise) {
      manifestPromise = (async () => {
        const response = await fetchImpl(manifestUrl);
        if (!response.ok) {
          throw new Error(`Source-root manifest is unavailable (${response.status})`);
        }
        return { url: manifestUrl, payload: await response.json() };
      })().catch((error) => {
        manifestPromise = null;
        throw error;
      });
    }
    return manifestPromise;
  }

  return {
    // The cache of only the library files a staged scenario's model reads
    // (with their parsed trees), or '' when the scenario has none.
    async closureUrlFor(scenario) {
      const name = trimMaybeString(scenario);
      if (!name) {
        return '';
      }
      const { url, payload } = await loadManifest();
      const closure = trimMaybeString(payload?.scenarios?.[name]);
      return closure ? new URL(encodeUrlPath(closure), url).href : '';
    },
    async cacheUrlFor(sourceRoots) {
      const roots = normalizeStringArray(sourceRoots);
      if (roots.length === 0) {
        return '';
      }
      const { url, payload } = await loadManifest();
      const entries = Array.isArray(payload?.roots) ? payload.roots : [];
      const dedicated = entries.find((entry) => entry.cache
        && roots.every((root) => sourceRootMatchesEntry(entry, root)));
      for (const sourceRoot of roots) {
        if (!entries.some((entry) => sourceRootMatchesEntry(entry, sourceRoot))) {
          throw new Error(`Source root is not staged for this runtime: ${sourceRoot}`);
        }
      }
      const cache = trimMaybeString(dedicated?.cache || payload?.cache);
      if (!cache) {
        throw new Error('Parsed source-root cache is missing from the runtime manifest.');
      }
      return new URL(encodeUrlPath(cache), url).href;
    },
  };
}

export async function fetchGzipBytes(url, fetchImpl = fetch) {
  const immutable = /\/cache-[0-9a-f]{64}\.bin\.gz$/.test(url);
  const response = await fetchImpl(url, { cache: immutable ? "force-cache" : "default" });
  if (!response.ok) {
    throw new Error(`Parsed source-root cache is unavailable (${response.status})`);
  }
  if (!url.endsWith('.gz')) {
    throw new Error('Parsed source-root cache must be gzip-compressed.');
  }
  if (typeof DecompressionStream !== 'function') {
    throw new Error('This browser cannot decompress the parsed source-root cache.');
  }
  const stream = response.body || new Blob([await response.arrayBuffer()]).stream();
  const decompressed = stream.pipeThrough(new DecompressionStream('gzip'));
  return new Uint8Array(await new Response(decompressed).arrayBuffer());
}

export function clearParsedSourceRootCache(wasm) {
  loadedSourceRootCaches.delete(wasm);
  wasm.clear_source_root_cache();
}

export async function ensureParsedSourceRootCache(wasm, cacheUrl) {
  if (!cacheUrl) {
    return false;
  }
  if (!wasm || typeof wasm.merge_parsed_source_roots_binary !== 'function') {
    throw new Error('merge_parsed_source_roots_binary missing in this WASM build');
  }
  const cached = loadedSourceRootCaches.get(wasm);
  if (cached?.url === cacheUrl) {
    await cached.promise;
    return true;
  }
  const promise = (async () => {
    const bytes = await fetchGzipBytes(cacheUrl);
    if (loadedSourceRootCaches.get(wasm)?.promise !== promise) {
      throw new Error('Source-root selection changed during cache load');
    }
    wasm.merge_parsed_source_roots_binary(bytes);
    if (typeof wasm.prime_source_root_completion_cache === 'function') {
      wasm.prime_source_root_completion_cache();
    }
  })();
  loadedSourceRootCaches.set(wasm, { url: cacheUrl, promise });
  try {
    await promise;
  } catch (error) {
    if (loadedSourceRootCaches.get(wasm)?.promise === promise) {
      loadedSourceRootCaches.delete(wasm);
    }
    throw error;
  }
  return true;
}

export async function prepareGpuSimulationWithRuntime({ wasm, source, modelName, sourceRootCacheUrl = '' }) {
  await ensureParsedSourceRootCache(wasm, sourceRootCacheUrl);
  if (typeof wasm.prepare_gpu_simulation !== 'function') {
    throw new Error('prepare_gpu_simulation missing in this WASM build');
  }
  return wasm.prepare_gpu_simulation(source, modelName);
}

// The authored `atol`/`rtol` of a scenario, without the unset ones. Unset
// (`undefined`/`null`) leaves the experiment annotation's tolerance, else the
// default, to the compiler.
export function simulationTolerances({ atol, rtol } = {}) {
  const tolerances = {};
  for (const [name, value] of [['atol', atol], ['rtol', rtol]]) {
    if (value !== undefined && value !== null) {
      if (!Number.isFinite(value) || value <= 0) throw new Error(`Invalid simulation ${name}`);
      tolerances[name] = value;
    }
  }
  return tolerances;
}

export async function simulateModelWithRuntime({
  wasm,
  pkgBase,
  source,
  modelName,
  tEnd = 0,
  dt = 0,
  solver = 'auto',
  sourceRootCacheUrl = '',
  parameterOverrides = {},
  atol,
  rtol,
}) {
  await ensureParsedSourceRootCache(wasm, sourceRootCacheUrl);
  const normalizedSolver = normalizeSimulationSolver(solver, wasm);
  const parameterOverridesJson = typeof parameterOverrides === 'string'
    ? parameterOverrides
    : JSON.stringify(parameterOverrides ?? {});
  const tolerances = simulationTolerances({ atol, rtol });
  const authoredTolerances = Object.keys(tolerances).length > 0;
  if (normalizedSolver === 'bdf') {
    if (authoredTolerances) {
      throw new Error('The BDF addon takes no atol/rtol; this scenario sets them, so it cannot run with solver = "bdf" in the browser');
    }
    return simulateWithBdf(wasm, pkgBase, source, modelName, tEnd, dt, parameterOverridesJson);
  }
  if (authoredTolerances) {
    if (typeof wasm.simulate_model_with_options !== 'function') {
      throw new Error('simulate_model_with_options missing in this WASM build; the scenario sets atol/rtol');
    }
    const options = JSON.stringify({ t_end: tEnd, dt, solver: normalizedSolver, ...tolerances });
    return JSON.parse(wasm.simulate_model_with_options(source, modelName, options, parameterOverridesJson));
  }
  if (typeof wasm.simulate_model !== 'function') {
    throw new Error('simulate_model missing in this WASM build');
  }
  return JSON.parse(wasm.simulate_model(source, modelName, tEnd, dt, normalizedSolver, parameterOverridesJson));
}

export async function renderDaeTextWithRuntime({
  wasm,
  source,
  modelName,
  sourceRootCacheUrl = '',
}) {
  await ensureParsedSourceRootCache(wasm, sourceRootCacheUrl);
  // Inspection shows the complete checked DAE, including event owners that
  // a particular source exporter may be unable to reconstruct faithfully.
  const compiled = JSON.parse(wasm.compile_to_json(source, modelName));
  if (!compiled.dae_native || typeof compiled.pretty !== 'string' || !compiled.pretty.trim()) {
    throw new Error('The compiler did not return its checked DAE inspection');
  }
  return compiled.pretty;
}

export async function bdfAvailable(pkgBase) {
  return bdfAddonAvailable(pkgBase);
}

// Render a GALEC codegen target (`galec` / `galec-production` /
// `embedded-c-galec`) via the separate GALEC addon and return the
// presentation-ready `{ path, content }[]` file list. Mirrors
// `renderDaeTextWithRuntime`, but the GALEC projection needs the flat model —
// so it drives the addon's in-memory compile (which owns the projection)
// instead of the core module's DAE-JSON `render_target` path.
export async function renderGalecFilesWithRuntime({
  pkgBase = './',
  workspaceSources,
  modelName,
  target,
  sourceRootCacheUrl = '',
}) {
  const sourceRootBytes = sourceRootCacheUrl ? await fetchGzipBytes(sourceRootCacheUrl) : null;
  return renderGalecTargetFiles(pkgBase, workspaceSources, modelName, target, sourceRootBytes);
}

export async function renderGalecCFromAlgWithRuntime({
  pkgBase = './',
  algSource,
  fileName = 'generated.alg',
  modelName = 'model',
  target = 'embedded-c-galec',
}) {
  return renderGalecCFromAlg(pkgBase, algSource, fileName, modelName, target);
}

export async function galecDiagnosticsWithRuntime({
  pkgBase = './',
  source,
  fileName = 'generated.alg',
}) {
  return galecDiagnostics(pkgBase, source, fileName);
}

export async function galecHoverWithRuntime({
  pkgBase = './',
  source,
  fileName = 'generated.alg',
  line = 0,
  character = 0,
}) {
  return galecHover(pkgBase, source, fileName, line, character);
}

export async function galecDefinitionWithRuntime({
  pkgBase = './',
  source,
  fileName = 'generated.alg',
  uri = 'file:///generated.alg',
  line = 0,
  character = 0,
}) {
  return galecDefinition(pkgBase, source, fileName, uri, line, character);
}
