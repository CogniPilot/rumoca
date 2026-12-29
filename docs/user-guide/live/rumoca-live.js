// Rumoca live example runner for the mdBook guides.
//
// Upgrades fenced code blocks marked `modelica,interactive` into mini Monaco
// editor windows backed by the Rumoca WASM package: syntax highlighting,
// LSP completion/hover/diagnostics, one-click simulation with an inline plot,
// and a "Show DAE" view of the flattened system. Blocks marked
// `modelica,codegen` use the same scenario controls for code generation.
//
// Use the gpu fence flag for a GPU example enabled by default, gpu-optional
// to offer it unchecked, and live-inputs for examples with a live input path.
// Static listings use read-only Monaco without starting the compiler.
// Runnable chapters prepare the compiler while the reader opens the editor.
//
// Page layout assumptions (see dev-guide "Docs and Pages"):
//   GitHub Pages:  /user-guide/...  with the package at /pkg/<subdir>/ and
//                  the playground modules at /src/modules/
//   local serve:   serve the repository root; books live at docs/<book>/book/
// A page can override package discovery with `window.RUMOCA_LIVE_PKG_BASE`.
(function () {
    'use strict';

    const PKG_SUBDIRS = ['release-full-web', 'release-full-web-rayon'];
    const LOCAL_PKG_SUBDIRS = ['dev-full-web'];
    const LANGUAGE_MODULE_CANDIDATES = [
        // GitHub Pages: staged runtime package next to the deployed book.
        '../pkg/release-full-web/modelica_language.js',
        '../pkg/release-full-web-rayon/modelica_language.js',
        // Local: repository root served directly, book at docs/<book>/book/.
        '../../../packages/rumoca/dist/release-full-web/modelica_language.js',
        '../../../packages/rumoca/dist/release-full-web-rayon/modelica_language.js',
        '../../../packages/rumoca-web/runtime/modelica_language.js',
    ];
    const SERIES_COLORS = [
        '#2470c2', '#d94f30', '#2c9462', '#9356c8', '#c8842c', '#3aa0ab',
    ];
    const GALEC_CODEGEN_TARGETS = new Set(['galec', 'galec-production', 'embedded-c-galec']);
    const MAX_PLOT_SERIES = 6;
    const MAX_EDITOR_LINES = 28;
    const DIAGNOSTIC_DEBOUNCE_MS = 400;

    let monacoPromise = null;
    let wasmModulePromise = null;
    let wasmRequested = false;
    let languageServicesRegistered = false;
    let galecLanguageRegistered = false;
    let galecLanguageServicesRegistered = false;
    // Resolved pkg base URL (where rumoca_bind_wasm.js loaded from); the bdf
    // driver + addon sit next to it. Cached the first time the WASM is loaded.
    let resolvedPkgBase = null;
    // Cached promise for the bdf driver module (rumoca_bdf.js).
    let bdfDriverPromise = null;
    // Cached promise for the shared browser runtime module from rumoca-web.
    let runtimeDriverPromise = null;
    // Cached promise for the shared browser interactive runtime module.
    let interactiveRuntimePromise = null;
    // Cached promise for the WebGPU RK4 driver module (rumoca_gpu.js).
    let gpuDriverPromise = null;
    // Cached promise for the local Three.js bundle used by custom guide viz.
    let threeModulePromise = null;
    // Cached promise for shared browser UI helpers from rumoca-web.
    let visualizationSharedPromise = null;
    // Cached resolver for docs-staged parsed Modelica source-root caches.
    let sourceRootCacheResolverPromise = null;
    let monacoThemeObserver = null;
    const monacoEditors = new Set();
    const monacoModelWidgets = new WeakMap();
    const galecModelFileNames = new WeakMap();
    const galecDiagnosticsState = new WeakMap();
    const widgets = [];
    const scenarioConfigHostHandlers = new Map();

    window.RumocaScenarioConfigHost = {
        async request(method, payload = {}) {
            const path = trimMaybeString(payload?.path) || 'rumoca-scenario.toml';
            const handler = scenarioConfigHostHandlers.get(path);
            if (!handler) {
                throw new Error(`No scenario config host is registered for ${path}`);
            }
            return await handler(method, payload);
        },
    };

    function bookRoot() {
        // mdBook defines `path_to_root` as a top-level const in every page.
        /* global path_to_root */
        return typeof path_to_root !== 'undefined' ? path_to_root : './';
    }

    function pageUrl(relative) {
        return new URL(relative, window.location.href).href;
    }

    function isLocalPreviewHost() {
        return /^(localhost|127\.0\.0\.1|\[::1\])$/.test(window.location.hostname);
    }

    function trimMaybeString(value) {
        return typeof value === 'string' ? value.trim() : '';
    }

    function normalizeStringArray(values) {
        return Array.isArray(values)
            ? values.map(trimMaybeString).filter(Boolean)
            : [];
    }

    function uniqueStrings(values) {
        const seen = new Set();
        const result = [];
        for (const value of normalizeStringArray(values)) {
            if (!seen.has(value)) {
                seen.add(value);
                result.push(value);
            }
        }
        return result;
    }

    function encodeUrlPath(path) {
        return String(path || '').split('/').map(encodeURIComponent).join('/');
    }

    // ---------------------------------------------------------------------
    // WASM package loading
    // ---------------------------------------------------------------------

    function pkgBaseCandidates() {
        if (window.RUMOCA_LIVE_PKG_BASE) {
            return [window.RUMOCA_LIVE_PKG_BASE];
        }
        const root = bookRoot();
        const layouts = [root + '../pkg/', root + '../../../packages/rumoca/dist/'];
        const subdirs = isLocalPreviewHost() ? [...LOCAL_PKG_SUBDIRS, ...PKG_SUBDIRS] : PKG_SUBDIRS;
        const candidates = [];
        for (const layout of layouts) {
            for (const subdir of subdirs) {
                candidates.push(layout + subdir + '/');
            }
        }
        return candidates;
    }

    let pkgBasePromise;
    function locatePkgBase() {
        pkgBasePromise ??= probePkgBase().catch(error => {
            pkgBasePromise = null;
            throw error;
        });
        return pkgBasePromise;
    }

    async function probePkgBase() {
        for (const base of pkgBaseCandidates()) {
            const probe = pageUrl(base + 'rumoca_bind_wasm.js');
            try {
                const response = await fetch(probe, { method: 'HEAD' });
                if (response.ok) {
                    return probe.replace(/rumoca_bind_wasm\.js$/, '');
                }
            } catch (_error) {
                // Try the next layout.
            }
        }
        throw new Error(
            'Rumoca WASM package not found next to this book. ' +
            'Live examples work on the published site ' +
            '(https://cognipilot.github.io/rumoca/user-guide/) or through ' +
            'the local preview command `cargo xtask docs serve`.'
        );
    }

    function monacoBaseCandidates() {
        if (window.RUMOCA_LIVE_MONACO_BASE) {
            return [window.RUMOCA_LIVE_MONACO_BASE];
        }
        const root = bookRoot();
        return [
            root + '../vendor/monaco/',
            root + '../../../vendor/monaco/',
            root + '../../../packages/rumoca-web/vendor/monaco/',
            root + '../../../packages/playground/vendor/monaco/',
        ];
    }

    async function locateMonacoBase() {
        for (const base of monacoBaseCandidates()) {
            const probe = pageUrl(base + 'vs/loader.js');
            try {
                const response = await fetch(probe, { method: 'HEAD' });
                if (response.ok) {
                    return probe.replace(/vs\/loader\.js$/, '');
                }
            } catch (_error) {
                // Try the next layout.
            }
        }
        throw new Error('Monaco vendor assets not found');
    }

    function threeModuleCandidates() {
        if (window.RUMOCA_LIVE_THREE_MODULE) {
            return [window.RUMOCA_LIVE_THREE_MODULE];
        }
        const root = bookRoot();
        return [
            root + '../vendor/three_viewer.js',
            root + '../../../vendor/three_viewer.js',
            root + '../../../packages/rumoca-web/vendor/three_viewer.js',
        ];
    }

    async function locateThreeModule() {
        for (const candidate of threeModuleCandidates()) {
            const probe = pageUrl(candidate);
            try {
                const response = await fetch(probe, { method: 'HEAD' });
                if (response.ok) {
                    return probe;
                }
            } catch (_error) {
                // Try the next layout.
            }
        }
        throw new Error('Three.js vendor module not found');
    }

    function loadThreeModule() {
        if (!threeModulePromise) {
            threeModulePromise = locateThreeModule()
                .then((url) => import(url))
                .catch((error) => {
                    threeModulePromise = null;
                    throw error;
                });
        }
        return threeModulePromise;
    }

    function visualizationSharedCandidates() {
        const root = bookRoot();
        return [
            root + '../vendor/visualization_shared.js',
            root + '../../../vendor/visualization_shared.js',
            root + '../../../packages/rumoca-web/viz/visualization_shared.js',
            root + '../../../packages/rumoca-web/vendor/visualization_shared.js',
            root + '../../../packages/playground/vendor/visualization_shared.js',
        ];
    }

    async function locateVisualizationShared() {
        for (const candidate of visualizationSharedCandidates()) {
            const probe = pageUrl(candidate);
            try {
                const response = await fetch(probe, { method: 'HEAD' });
                if (response.ok) {
                    return probe;
                }
            } catch (_error) {
                // Try the next layout.
            }
        }
        throw new Error('Rumoca shared scenario GUI module not found');
    }

    function loadVisualizationShared() {
        if (!visualizationSharedPromise) {
            visualizationSharedPromise = locateVisualizationShared()
                .then((url) => import(url))
                .catch((error) => {
                    visualizationSharedPromise = null;
                    throw error;
                });
        }
        return visualizationSharedPromise;
    }

    let compiledCompilerPromise;
    function compiledCompiler(base) {
        if (!compiledCompilerPromise) {
            compiledCompilerPromise = (async () => {
                const response = await fetch(new URL('rumoca_bind_wasm_bg.wasm', base));
                if (!response.ok) throw new Error('Could not download the compiler: ' + response.status);
                if (WebAssembly.compileStreaming && response.headers.get('content-type')?.split(';')[0] === 'application/wasm') {
                    return WebAssembly.compileStreaming(response);
                }
                return WebAssembly.compile(await response.arrayBuffer());
            })().catch(error => { compiledCompilerPromise = null; throw error; });
        }
        return compiledCompilerPromise;
    }

    function loadWasm() {
        if (!wasmModulePromise) {
            wasmRequested = true;
            broadcastStatus('Downloading Rumoca WASM (first use on this page)…');
            wasmModulePromise = (async () => {
                const base = await locatePkgBase();
                resolvedPkgBase = base;
                const [module, compiler] = await Promise.all([
                    import(base + 'rumoca_bind_wasm.js'), compiledCompiler(base),
                ]);
                await module.default({ module_or_path: compiler });
                return module;
            })();
            wasmModulePromise.then(
                (wasm) => {
                    broadcastStatus('');
                    registerLanguageServices(wasm);
                    for (const widget of widgets) {
                        widget.onWasmReady(wasm);
                    }
                },
                () => {
                    // Allow a retry after a failed load.
                    wasmModulePromise = null;
                    wasmRequested = false;
                    broadcastStatus('Rumoca WASM failed to load — click Simulate to retry.');
                }
            );
        }
        return wasmModulePromise;
    }

    function loadRuntimeDriver() {
        if (!runtimeDriverPromise) {
            runtimeDriverPromise = (async () => {
                const base = resolvedPkgBase || await locatePkgBase();
                const packageRuntime = base + 'rumoca_runtime.js';
                const sourceRuntime = pageUrl(bookRoot() + '../../../packages/rumoca-web/runtime/rumoca_runtime.js');
                const candidates = [packageRuntime, sourceRuntime];
                let lastError = null;
                for (const candidate of candidates) {
                    try {
                        return await import(new URL(candidate, window.location.href).href);
                    } catch (error) {
                        lastError = error;
                    }
                }
                throw lastError || new Error('Rumoca runtime module not found');
            })().catch((error) => {
                runtimeDriverPromise = null;
                throw error;
            });
        }
        return runtimeDriverPromise;
    }

    function loadInteractiveRuntime() {
        if (!interactiveRuntimePromise) {
            interactiveRuntimePromise = (async () => {
                const base = resolvedPkgBase || await locatePkgBase();
                const packageRuntime = base + 'rumoca_interactive.js';
                const sourceRuntime = pageUrl(bookRoot() + '../../../packages/rumoca-web/runtime/rumoca_interactive.js');
                const candidates = [packageRuntime, sourceRuntime];
                let lastError = null;
                for (const candidate of candidates) {
                    try {
                        return await import(new URL(candidate, window.location.href).href);
                    } catch (error) {
                        lastError = error;
                    }
                }
                throw lastError || new Error('Rumoca interactive runtime module not found');
            })().catch((error) => {
                interactiveRuntimePromise = null;
                throw error;
            });
        }
        return interactiveRuntimePromise;
    }

    function sourceRootManifestUrl() {
        return pageUrl(bookRoot() + 'repo-examples/source-roots/manifest.json');
    }

    async function loadSourceRootCacheResolver() {
        if (!sourceRootCacheResolverPromise) {
            sourceRootCacheResolverPromise = loadRuntimeDriver()
                .then((runtime) =>
                    runtime.createSourceRootCacheResolver({
                        manifestUrl: sourceRootManifestUrl(),
                    })
                )
                .catch((error) => {
                    sourceRootCacheResolverPromise = null;
                    throw error;
                });
        }
        return sourceRootCacheResolverPromise;
    }

    async function loadScenarioClosureUrl(scenario) {
        const resolver = await loadSourceRootCacheResolver();
        return resolver.closureUrlFor(scenario);
    }

    async function loadSourceRootCacheUrlForRoots(sourceRoots) {
        if (sourceRoots.length === 0) {
            return '';
        }
        const resolver = await loadSourceRootCacheResolver();
        return resolver.cacheUrlFor(sourceRoots);
    }

    function repoExamplesRootUrl() {
        return pageUrl(bookRoot() + 'repo-examples/');
    }

    function repoExamplesRelativePath(urlOrPath) {
        const root = new URL(repoExamplesRootUrl());
        const absolute = new URL(urlOrPath, window.location.href);
        if (absolute.origin !== root.origin || !absolute.pathname.startsWith(root.pathname)) {
            return '';
        }
        return decodeURIComponent(absolute.pathname.slice(root.pathname.length));
    }

    function workspaceConfigPathsForFocus(focusPath) {
        const parts = trimMaybeString(focusPath).split('/').filter(Boolean);
        if (parts.length === 0) {
            return [];
        }
        parts.pop();
        const paths = ['rumoca-workspace.toml'];
        let prefix = '';
        for (const part of parts) {
            prefix = prefix ? `${prefix}/${part}` : part;
            paths.push(`${prefix}/rumoca-workspace.toml`);
        }
        return paths;
    }

    async function fetchWorkspaceConfig(path) {
        const response = await fetch(new URL(encodeUrlPath(path), repoExamplesRootUrl()).href);
        if (response.status === 404) {
            return null;
        }
        if (!response.ok) {
            throw new Error(`Workspace config is unavailable (${response.status}): ${path}`);
        }
        return response.text();
    }

    async function loadWorkspaceSourcesForFocus(focusPath) {
        const sources = {};
        const paths = workspaceConfigPathsForFocus(focusPath);
        const texts = await Promise.all(paths.map(fetchWorkspaceConfig));
        for (const [index, path] of paths.entries()) {
            const text = texts[index];
            if (text !== null) {
                sources[path] = text;
            }
        }
        return sources;
    }

    // Lazily import the bdf driver (rumoca_bdf.js), which sits next to
    // the main WASM and loads the separate addon. Returns null if unavailable.
    function loadBdfDriver() {
        if (!bdfDriverPromise) {
            bdfDriverPromise = loadRuntimeDriver()
                .catch(() => {
                    bdfDriverPromise = null;
                    return null;
                });
        }
        return bdfDriverPromise || Promise.resolve(null);
    }

    // Lazily import the WebGPU RK4 driver (rumoca_gpu.js), the canonical
    // packaged GPU helper that sits next to the main WASM and is also published
    // as `@cognipilot/rumoca/gpu`. Exposes probeGpu/buildGpuProgram/
    // runGpuSimulation. Returns null if unavailable (older package without it).
    function loadGpuDriver() {
        if (!gpuDriverPromise) {
            gpuDriverPromise = locatePkgBase()
                .then(base => import(new URL('rumoca_gpu.js', base).href))
                .catch(() => { gpuDriverPromise = null; return null; });
        }
        return gpuDriverPromise;
    }

    let gpuAvailablePromise;
    function guideGpuAvailable() {
        gpuAvailablePromise ??= loadGpuDriver()
            .then(driver => driver.probeGpu())
            .then(() => true, () => false);
        return gpuAvailablePromise;
    }

    // -----------------------------------------------------------------
    // Simulation worker
    //
    // simulate_model and DAE rendering are synchronous WASM calls that can
    // take tens of seconds on large discretized models (the NACA airfoil
    // page). Running them in a module worker keeps the page responsive so
    // the progress bar can animate. Falls back to main-thread calls when
    // workers are unavailable.
    // -----------------------------------------------------------------

    let simWorkerPromise = null;

    function buildSimWorkerSource(pkgBase) {
        return `
import { editorQuery } from '${pageUrl(bookRoot() + 'assets/guide-editor-worker.js')}';
import init, * as rumoca from '${pkgBase}rumoca_bind_wasm.js';
import {
    ensureParsedSourceRootCache,
    prepareGpuSimulationWithRuntime,
    renderDaeTextWithRuntime,
    renderGalecFilesWithRuntime,
    simulateModelWithRuntime,
} from '${pkgBase}rumoca_runtime.js';
const GALEC_CODEGEN_TARGETS = new Set(['galec', 'galec-production', 'embedded-c-galec']);
let ready;
self.onmessage = async (event) => {
    if (event.data.initialize) {
        ready = event.data.compiler ? init({ module_or_path: event.data.compiler }) : init();
        ready.catch(() => {}); // The first operation reports initialization failures.
        return;
    }
    const { id, action, args } = event.data;
    try {
        await ready;
        let result;
        if (action === 'simulate') {
            result = JSON.stringify(await simulateModelWithRuntime({
                wasm: rumoca,
                pkgBase: '${pkgBase}',
                source: args.source,
                modelName: args.model,
                tEnd: args.tEnd || 0,
                dt: args.dt || 0,
                solver: args.solver || 'auto',
                sourceRootCacheUrl: args.sourceRootCacheUrl || '',
                parameterOverrides: args.parameterOverrides || {},
                atol: args.atol,
                rtol: args.rtol,
            }));
        } else if (action === 'prepare_gpu') {
            result = await prepareGpuSimulationWithRuntime({
                wasm: rumoca,
                source: args.source,
                modelName: args.model,
                sourceRootCacheUrl: args.sourceRootCacheUrl || '',
            });
        } else if (action === 'update_gpu') {
            if (typeof rumoca.update_gpu_parameters !== 'function') {
                throw new Error('update_gpu_parameters missing in this WASM build');
            }
            result = rumoca.update_gpu_parameters(args.source, args.model, args.overrides);
        } else if (action === 'dae') {
            result = await renderDaeTextWithRuntime({
                wasm: rumoca,
                source: args.source,
                modelName: args.model,
                sourceRootCacheUrl: args.sourceRootCacheUrl || '',
            });
        } else if (action === 'codegen') {
            const target = args.target || '';
            if (GALEC_CODEGEN_TARGETS.has(target)) {
                result = JSON.stringify(await renderGalecFilesWithRuntime({
                    pkgBase: '${pkgBase}',
                    workspaceSources: args.workspaceSources || '{}',
                    modelName: args.model,
                    target,
                    sourceRootCacheUrl: args.sourceRootCacheUrl || '',
                }));
            } else {
                if (!/^[A-Za-z0-9_.-]+$/.test(target)) {
                    throw new Error('The book widget supports built-in codegen targets only.');
                }
                await ensureParsedSourceRootCache(rumoca, args.sourceRootCacheUrl || '');
                if (typeof rumoca.render_target_for_source !== 'function') {
                    throw new Error('code generation APIs are missing in this WASM build');
                }
                const rendered = rumoca.render_target_for_source(
                    args.source || '',
                    args.model || 'Model',
                    target,
                    '',
                    '{}',
                );
                result = JSON.stringify(Array.isArray(rendered?.files) ? rendered.files : []);
            }
        } else {
            await ensureParsedSourceRootCache(rumoca, args.sourceRootCacheUrl || '');
            result = editorQuery(rumoca, action, args);
        }
        self.postMessage({ id, ok: true, result });
    } catch (error) {
        self.postMessage({ id, ok: false, error: String((error && error.message) || error) });
    }
};
`;
    }

    function makeAbortError(message = 'Stopped') {
        if (typeof DOMException === 'function') {
            return new DOMException(message, 'AbortError');
        }
        const error = new Error(message);
        error.name = 'AbortError';
        return error;
    }

    function isAbortError(error) {
        return error && (error.name === 'AbortError' || error.message === 'Stopped');
    }

    function throwIfAborted(signal) {
        if (signal?.aborted) {
            throw makeAbortError();
        }
    }

    const editorWorkers = new Map();

    function sharedEditorRequest(base, action, args) {
        const library = args.sourceRootCacheUrl;
        let client = editorWorkers.get(library);
        if (!client) {
            const url = new URL(pageUrl(bookRoot() + 'assets/guide-editor-worker.js'));
            url.searchParams.set('pkg', base);
            url.searchParams.set('library', library);
            const worker = new SharedWorker(url, { type: 'module', extendedLifetime: true });
            client = { worker, pending: new Map(), nextId: 0 };
            editorWorkers.set(library, client);
            worker.port.onmessage = ({ data }) => {
                const pending = client.pending.get(data.id);
                if (!pending) return;
                client.pending.delete(data.id);
                if (data.ok) pending.resolve(data.result);
                else pending.reject(new Error(data.error));
            };
            worker.onerror = event => {
                editorWorkers.delete(library);
                for (const pending of client.pending.values()) {
                    pending.reject(new Error(event.message || 'Editor worker failed'));
                }
                client.pending.clear();
                worker.port.close();
            };
        }
        return new Promise((resolve, reject) => {
            const id = client.nextId++;
            client.pending.set(id, { resolve, reject });
            client.worker.port.postMessage({ id, action, args });
        });
    }

    function loadSimWorker() {
        if (!simWorkerPromise) {
            simWorkerPromise = (async () => {
                const base = await locatePkgBase();
                const compiler = await compiledCompiler(base);
                const pending = new Map();
                const url = URL.createObjectURL(new Blob([buildSimWorkerSource(base)], { type: 'text/javascript' }));
                const worker = new Worker(url, { type: 'module' });
                URL.revokeObjectURL(url);
                try {
                    worker.postMessage({ initialize: true, compiler });
                } catch (error) {
                    if (error.name !== 'DataCloneError') throw error;
                    worker.postMessage({ initialize: true });
                }
                let nextId = 1;
                const failAll = (failure) => {
                    for (const entry of pending.values()) {
                        if (entry.onAbort && entry.signal) {
                            entry.signal.removeEventListener('abort', entry.onAbort);
                        }
                        entry.reject(failure);
                    }
                    pending.clear();
                };
                worker.onmessage = (event) => {
                    const { id, ok, result, error } = event.data;
                    const entry = pending.get(id);
                    if (!entry) {
                        return;
                    }
                    pending.delete(id);
                    if (entry.onAbort && entry.signal) {
                        entry.signal.removeEventListener('abort', entry.onAbort);
                    }
                    if (ok) {
                        entry.resolve(result);
                    } else {
                        entry.reject(new Error(error));
                    }
                };
                worker.onerror = (event) => {
                    const failure = new Error(event.message || 'simulation worker failed');
                    worker.terminate();
                    simWorkerPromise = null;
                    failAll(failure);
                };
                return {
                    async request(action, args, signal) {
                        throwIfAborted(signal);
                        if (!signal && args.sourceRootCacheUrl && typeof SharedWorker === 'function'
                            && ['diagnostics', 'hover', 'completion', 'rumoca.model.parameterMetadata'].includes(action)) {
                            try { return await sharedEditorRequest(base, action, args); }
                            catch { /* Module shared workers are optional. */ }
                        }
                        return new Promise((resolve, reject) => {
                            const id = nextId++;
                            const onAbort = () => {
                                pending.delete(id);
                                worker.terminate();
                                simWorkerPromise = null;
                                reject(makeAbortError());
                                failAll(makeAbortError());
                            };
                            if (signal) {
                                signal.addEventListener('abort', onAbort, { once: true });
                            }
                            pending.set(id, { resolve, reject, signal, onAbort });
                            worker.postMessage({ id, action, args });
                        });
                    },
                    terminate() {
                        worker.terminate();
                        simWorkerPromise = null;
                        failAll(makeAbortError());
                    },
                };
            })();
            simWorkerPromise.catch(() => {
                simWorkerPromise = null;
            });
        }
        return simWorkerPromise;
    }

    // Run a heavy action in the worker, falling back to the main thread.
    async function runHeavy(action, args, mainThreadFallback, signal) {
        throwIfAborted(signal);
        try {
            const worker = await loadSimWorker();
            const result = await worker.request(action, args, signal);
            throwIfAborted(signal);
            return result;
        } catch (error) {
            if (isAbortError(error)) {
                throw error;
            }
            throwIfAborted(signal);
            console.warn(`rumoca-live: worker path failed for ${action}, using main thread:`, error);
            const result = await mainThreadFallback();
            throwIfAborted(signal);
            return result;
        }
    }

    function broadcastStatus(text) {
        for (const widget of widgets) {
            if (!widget.busy) {
                widget.setStatus(text);
            }
        }
    }

    // ---------------------------------------------------------------------
    // Monaco loading
    // ---------------------------------------------------------------------

    function injectScript(src) {
        return new Promise((resolve, reject) => {
            const script = document.createElement('script');
            script.src = src;
            script.onload = resolve;
            script.onerror = () => reject(new Error(`Failed to load ${src}`));
            document.head.appendChild(script);
        });
    }

    async function loadModelicaLanguage(monaco) {
        const root = bookRoot();
        for (const candidate of LANGUAGE_MODULE_CANDIDATES) {
            try {
                const module = await import(pageUrl(root + candidate));
                module.registerModelicaLanguage(monaco);
                return;
            } catch (_error) {
                // Try the next layout.
            }
        }
        // Minimal fallback so editors still open with comment support.
        if (!monaco.languages.getLanguages().some((lang) => lang.id === 'modelica')) {
            monaco.languages.register({ id: 'modelica' });
            monaco.languages.setLanguageConfiguration('modelica', {
                comments: { lineComment: '//', blockComment: ['/*', '*/'] },
            });
        }
    }

    function registerGalecLanguage(monaco) {
        if (galecLanguageRegistered || !monaco) {
            return;
        }
        galecLanguageRegistered = true;
        if (!monaco.languages.getLanguages().some((lang) => lang.id === 'galec')) {
            monaco.languages.register({ id: 'galec' });
        }
        monaco.languages.setLanguageConfiguration('galec', {
            comments: { blockComment: ['/*', '*/'] },
            brackets: [
                ['{', '}'],
                ['[', ']'],
                ['(', ')'],
            ],
            autoClosingPairs: [
                { open: '{', close: '}' },
                { open: '[', close: ']' },
                { open: '(', close: ')' },
                { open: "'", close: "'", notIn: ['string', 'comment'] },
            ],
        });
        monaco.languages.setMonarchTokensProvider('galec', {
            keywords: [
                'algorithm', 'and', 'block', 'constant', 'else', 'end', 'false',
                'for', 'if', 'input', 'limit', 'loop', 'method', 'not', 'or',
                'output', 'parameter', 'protected', 'public', 'self', 'signals',
                'then', 'true',
            ],
            types: ['Boolean', 'Integer', 'Real'],
            builtins: [
                'absolute', 'arccos', 'arcsin', 'arctan', 'atan2', 'cos', 'cosh',
                'exp', 'integer', 'ln', 'lg', 'max', 'min', 'real', 'sign', 'sin',
                'sinh', 'sqrt', 'tan', 'tanh',
            ],
            tokenizer: {
                root: [
                    [/\/\*/, 'comment', '@comment'],
                    [/'[^']*'/, 'string'],
                    [/[A-Za-z_][A-Za-z0-9_]*/, {
                        cases: {
                            '@keywords': 'keyword',
                            '@types': 'type',
                            '@builtins': 'predefined',
                            '@default': 'identifier',
                        },
                    }],
                    [/[{}()[\]]/, 'delimiter.bracket'],
                    [/[;,.]/, 'delimiter'],
                    [/:=|<=|>=|<>|[=<>+\-*/^:]/, 'operator'],
                    [/\d+\.\d+(?:[eE][+-]\d+)?/, 'number.float'],
                    [/\d+/, 'number'],
                ],
                comment: [
                    [/[^/*]+/, 'comment'],
                    [/\*\//, 'comment', '@pop'],
                    [/[/*]/, 'comment'],
                ],
            },
        });
    }

    function loadMonaco() {
        if (!monacoPromise) {
            monacoPromise = (async () => {
                const monacoBase = await locateMonacoBase();
                if (!window.require) {
                    await injectScript(`${monacoBase}vs/loader.js`);
                }
                window.require.config({ paths: { vs: `${monacoBase}vs` } });
                await new Promise((resolve, reject) => {
                    window.require(['vs/editor/editor.main'], resolve, reject);
                });
                const monaco = window.monaco;
                await loadModelicaLanguage(monaco);
                registerGalecLanguage(monaco);
                registerMonacoThemeSync(monaco);
                return monaco;
            })();
        }
        return monacoPromise;
    }

    function mdbookSavedTheme() {
        try {
            return trimMaybeString(localStorage.getItem('mdbook-theme'));
        } catch (_error) {
            return '';
        }
    }

    function mdbookCurrentTheme() {
        const saved = mdbookSavedTheme();
        if (saved) {
            return saved;
        }
        const classes = [
            ...document.documentElement.classList,
            ...(document.body ? [...document.body.classList] : []),
        ];
        return classes.find((name) => ['light', 'rust', 'coal', 'navy', 'ayu'].includes(name)) || '';
    }

    function monacoTheme() {
        const theme = mdbookCurrentTheme();
        const dark = ['coal', 'navy', 'ayu'].includes(theme)
            || (!theme && window.matchMedia?.('(prefers-color-scheme: dark)')?.matches);
        return dark ? 'vs-dark' : 'vs';
    }

    function registerMonacoThemeSync(monaco) {
        const apply = () => {
            monaco?.editor?.setTheme?.(monacoTheme());
            for (const editor of monacoEditors) {
                editor.layout?.();
                editor.render?.(true);
            }
        };
        apply();
        if (monacoThemeObserver) {
            return;
        }
        monacoThemeObserver = new MutationObserver(apply);
        monacoThemeObserver.observe(document.documentElement, {
            attributes: true,
            attributeFilter: ['class'],
        });
        if (document.body) {
            monacoThemeObserver.observe(document.body, {
                attributes: true,
                attributeFilter: ['class'],
            });
        }
        window.addEventListener('storage', (event) => {
            if (event.key === 'mdbook-theme') {
                apply();
            }
        });
        window.matchMedia?.('(prefers-color-scheme: dark)')?.addEventListener?.('change', apply);
    }

    // ---------------------------------------------------------------------
    // Language services (completion / hover / diagnostics) over the WASM LSP
    // ---------------------------------------------------------------------

    function lspRangeToMonaco(range) {
        const start = (range && range.start) || {};
        const end = (range && range.end) || {};
        return {
            startLineNumber: Math.max(1, Number(start.line ?? 0) + 1),
            startColumn: Math.max(1, Number(start.character ?? 0) + 1),
            endLineNumber: Math.max(1, Number(end.line ?? start.line ?? 0) + 1),
            endColumn: Math.max(1, Number(end.character ?? start.character ?? 0) + 1),
        };
    }

    function lspSeverityToMonaco(monaco, severity) {
        const severities = [
            monaco.MarkerSeverity.Error,
            monaco.MarkerSeverity.Error,
            monaco.MarkerSeverity.Warning,
            monaco.MarkerSeverity.Info,
            monaco.MarkerSeverity.Hint,
        ];
        return severities[severity] || monaco.MarkerSeverity.Error;
    }

    function lspHoverContentsToMarkdown(contents) {
        if (!contents) {
            return '';
        }
        if (typeof contents === 'string') {
            return contents;
        }
        if (Array.isArray(contents)) {
            return contents.map(lspHoverContentsToMarkdown).filter(Boolean).join('\n\n');
        }
        if (typeof contents.value === 'string') {
            if (typeof contents.language === 'string') {
                return `\`\`\`${contents.language}\n${contents.value}\n\`\`\``;
            }
            return contents.value;
        }
        return '';
    }

    function lspDefinitionLocations(monaco, model, response) {
        const locations = [];
        const addLocation = (location) => {
            const range = location?.range || location?.targetRange || location?.targetSelectionRange;
            if (!range) {
                return;
            }
            locations.push({
                uri: model.uri,
                range: lspRangeToMonaco(range),
            });
        };
        if (Array.isArray(response)) {
            response.forEach(addLocation);
        } else if (response) {
            addLocation(response);
        }
        return locations.length > 0 ? locations : null;
    }

    async function galecRuntimeRequest(method, payload) {
        const runtime = await loadRuntimeDriver();
        if (typeof runtime[method] !== 'function') {
            throw new Error(`${method} missing in this runtime build`);
        }
        return runtime[method]({
            pkgBase: resolvedPkgBase || await locatePkgBase(),
            ...payload,
        });
    }

    function registerGalecLanguageServices(monaco) {
        if (galecLanguageServicesRegistered || !monaco) {
            return;
        }
        galecLanguageServicesRegistered = true;
        registerGalecLanguage(monaco);
        monaco.languages.registerHoverProvider('galec', {
            async provideHover(model, position) {
                try {
                    const hover = await galecRuntimeRequest('galecHoverWithRuntime', {
                        source: model.getValue(),
                        fileName: galecModelFileNames.get(model) || 'generated.alg',
                        line: position.lineNumber - 1,
                        character: position.column - 1,
                    });
                    const value = lspHoverContentsToMarkdown(hover?.contents);
                    if (!value) {
                        return null;
                    }
                    return {
                        contents: [{ value }],
                        range: hover.range ? lspRangeToMonaco(hover.range) : undefined,
                    };
                } catch (error) {
                    console.warn('rumoca-live GALEC hover error:', error);
                    return null;
                }
            },
        });
        monaco.languages.registerDefinitionProvider('galec', {
            async provideDefinition(model, position) {
                try {
                    const response = await galecRuntimeRequest('galecDefinitionWithRuntime', {
                        source: model.getValue(),
                        fileName: galecModelFileNames.get(model) || 'generated.alg',
                        uri: model.uri?.toString?.() || 'file:///generated.alg',
                        line: position.lineNumber - 1,
                        character: position.column - 1,
                    });
                    return lspDefinitionLocations(monaco, model, response);
                } catch (error) {
                    console.warn('rumoca-live GALEC definition error:', error);
                    return null;
                }
            },
        });
    }

    async function updateGalecDiagnostics(monaco, model) {
        const state = galecDiagnosticsState.get(model) || { requestId: 0 };
        const requestId = state.requestId + 1;
        state.requestId = requestId;
        galecDiagnosticsState.set(model, state);
        const source = model.getValue();
        const versionId = model.getVersionId?.();
        try {
            const diagnostics = await galecRuntimeRequest('galecDiagnosticsWithRuntime', {
                source,
                fileName: galecModelFileNames.get(model) || 'generated.alg',
            });
            const current = galecDiagnosticsState.get(model);
            if (
                !current
                || current.requestId !== requestId
                || (versionId !== undefined && model.getVersionId?.() !== versionId)
            ) {
                return;
            }
            const markers = (Array.isArray(diagnostics) ? diagnostics : []).map((diagnostic) => ({
                ...lspRangeToMonaco(diagnostic.range),
                severity: lspSeverityToMonaco(monaco, diagnostic.severity),
                message: String(diagnostic.message || ''),
                source: String(diagnostic.source || 'rumoca-galec'),
                code: diagnostic.code,
            }));
            monaco.editor.setModelMarkers(model, 'rumoca-galec', markers);
        } catch (error) {
            console.warn('rumoca-live GALEC diagnostics error:', error);
        }
    }

    function activateGalecEditorLanguageServices(monaco, editor, fileName) {
        if (!monaco || !editor?.model) {
            return;
        }
        registerGalecLanguageServices(monaco);
        galecModelFileNames.set(editor.model, fileName || 'generated.alg');
        updateGalecDiagnostics(monaco, editor.model);
        let timer = null;
        editor.onChange(() => {
            clearTimeout(timer);
            timer = setTimeout(
                () => updateGalecDiagnostics(monaco, editor.model),
                DIAGNOSTIC_DEBOUNCE_MS
            );
        });
    }

    function registerLanguageServices(wasm) {
        if (languageServicesRegistered || !window.monaco) {
            return;
        }
        languageServicesRegistered = true;
        const monaco = window.monaco;

        async function sourceRootCacheUrlForModel(model) {
            const widget = monacoModelWidgets.get(model);
            return widget ? await widget.sourceRootCacheUrl(wasm) : '';
        }

        monaco.languages.registerCompletionItemProvider('modelica', {
            triggerCharacters: ['.', '(', ','],
            async provideCompletionItems(model, position) {
                try {
                    const worker = await loadSimWorker();
                    const json = await worker.request('completion', {
                        source: model.getValue(),
                        line: position.lineNumber - 1,
                        character: position.column - 1,
                        sourceRootCacheUrl: await sourceRootCacheUrlForModel(model),
                    });
                    const completions = JSON.parse(json);
                    const items = (completions && completions.items) || completions || [];
                    const kinds = monaco.languages.CompletionItemKind;
                    const kindMap = {
                        1: kinds.Text, 2: kinds.Method, 3: kinds.Function,
                        4: kinds.Constructor, 5: kinds.Field, 6: kinds.Variable,
                        7: kinds.Class, 8: kinds.Interface, 9: kinds.Module,
                        10: kinds.Property, 14: kinds.Keyword, 21: kinds.Constant,
                    };
                    return {
                        suggestions: items.map((item) => {
                            const suggestion = {
                                label: item.label,
                                kind: kindMap[item.kind] || kinds.Text,
                                insertText: item.insertText || item.label,
                                detail: item.detail,
                                documentation: item.documentation,
                            };
                            if (item.insertTextFormat === 2) {
                                suggestion.insertTextRules = monaco.languages
                                    .CompletionItemInsertTextRule.InsertAsSnippet;
                            }
                            return suggestion;
                        }),
                    };
                } catch (error) {
                    console.warn('rumoca-live completion error:', error);
                    return { suggestions: [] };
                }
            },
        });

        monaco.languages.registerHoverProvider('modelica', {
            async provideHover(model, position) {
                try {
                    const worker = await loadSimWorker();
                    const json = await worker.request('hover', {
                        source: model.getValue(),
                        line: position.lineNumber - 1,
                        character: position.column - 1,
                        sourceRootCacheUrl: await sourceRootCacheUrlForModel(model),
                    });
                    const hover = JSON.parse(json);
                    if (hover && hover.contents) {
                        const content = typeof hover.contents === 'string'
                            ? hover.contents
                            : (hover.contents.value || JSON.stringify(hover.contents));
                        return { contents: [{ value: content }] };
                    }
                } catch (error) {
                    console.warn('rumoca-live hover error:', error);
                }
                return null;
            },
        });
    }

    async function ensureWasmSourceRootsLoaded(wasm, widget) {
        const sourceRoots = await (widget?.sourceRootPaths?.(wasm) || []);
        if (sourceRoots.length === 0) {
            return;
        }
        const cacheUrl = await widget.sourceRootCacheUrl(wasm);
        const cacheKey = `cache:${cacheUrl}`;
        if (widget.sourceRootsSessionKey === cacheKey) {
            return;
        }
        const runtime = await loadRuntimeDriver();
        await runtime.ensureParsedSourceRootCache(wasm, cacheUrl);
        widget.sourceRootsSessionKey = cacheKey;
    }

    async function updateDiagnostics(wasm, monaco, model, widget) {
        const source = model.getValue();
        const versionId = model.getVersionId?.();
        const requestId = (widget.diagnosticsRequestId || 0) + 1;
        widget.diagnosticsRequestId = requestId;
        let diagnostics = [];
        try {
            const sourceRootCacheUrl = await widget.sourceRootCacheUrl(wasm);
            const worker = await loadSimWorker();
            const diagnosticsJson = await worker.request('diagnostics', {
                source,
                sourceRootCacheUrl,
            });
            if (
                widget.diagnosticsRequestId !== requestId
                || (versionId !== undefined && model.getVersionId?.() !== versionId)
            ) {
                return;
            }
            diagnostics = JSON.parse(diagnosticsJson) || [];
        } catch (error) {
            console.warn('rumoca-live diagnostics error:', error);
            return;
        }
        const markers = diagnostics.map((diagnostic) => ({
            ...lspRangeToMonaco(diagnostic.range),
            severity: lspSeverityToMonaco(monaco, diagnostic.severity),
            message: String(diagnostic.message || ''),
            source: 'rumoca',
        }));
        monaco.editor.setModelMarkers(model, 'rumoca', markers);
    }

    // ---------------------------------------------------------------------
    // Model name + plotting helpers
    // ---------------------------------------------------------------------

    function inferModelName(wasm, source) {
        try {
            const state = JSON.parse(wasm.get_simulation_models(source, ''));
            if (state && state.selected_model) {
                return state.selected_model;
            }
        } catch (_error) {
            // Fall through to the regex below on parse errors.
        }
        const match = /\b(?:model|block|class)\s+([A-Za-z_][A-Za-z0-9_]*)/.exec(source);
        return match ? match[1] : null;
    }

    function niceTicks(min, max, count) {
        if (!isFinite(min) || !isFinite(max) || min === max) {
            const value = isFinite(min) ? min : 0;
            return [value];
        }
        const span = max - min;
        const step = Math.pow(10, Math.floor(Math.log10(span / count)));
        const scaled = span / count / step;
        const niceStep = step * (scaled >= 5 ? 10 : scaled >= 2 ? 5 : scaled >= 1 ? 2 : 1);
        const start = Math.ceil(min / niceStep) * niceStep;
        const ticks = [];
        for (let v = start; v <= max + niceStep * 1e-9; v += niceStep) {
            ticks.push(v);
            if (v + niceStep === v) break;
        }
        return ticks;
    }

    function formatTick(value) {
        if (value === 0) return '0';
        const abs = Math.abs(value);
        if (abs >= 1e4 || abs < 1e-3) return value.toExponential(1);
        return String(parseFloat(value.toPrecision(4)));
    }

    function svgEl(tag, attrs) {
        const el = document.createElementNS('http://www.w3.org/2000/svg', tag);
        for (const [key, value] of Object.entries(attrs)) {
            el.setAttribute(key, value);
        }
        return el;
    }

    // Render a time-series plot of the selected series as an inline SVG.
    function renderPlot(container, times, series, xLabel = 'time [s]') {
        const width = 640;
        const height = 320;
        const margin = { left: 56, right: 12, top: 12, bottom: 56 };
        const plotW = width - margin.left - margin.right;
        const plotH = height - margin.top - margin.bottom;

        let yMin = Infinity;
        let yMax = -Infinity;
        for (const s of series) {
            for (const v of s.values) {
                if (isFinite(v)) {
                    yMin = Math.min(yMin, v);
                    yMax = Math.max(yMax, v);
                }
            }
        }
        if (!isFinite(yMin)) { yMin = 0; yMax = 1; }
        // Do not stretch a few rounding steps into a full-height signal.
        // Scale relative to the series so tiny signals around zero remain visible.
        const scale = Math.max(Math.abs(yMin), Math.abs(yMax));
        if (yMax - yMin <= 32 * Number.EPSILON * scale) {
            const radius = scale || 1;
            yMin -= radius;
            yMax += radius;
        }
        const pad = (yMax - yMin) * 0.05;
        yMin -= pad;
        yMax += pad;
        const xMin = times[0];
        const xMax = times[times.length - 1];

        const sx = (t) => margin.left + ((t - xMin) / (xMax - xMin || 1)) * plotW;
        const sy = (v) => margin.top + (1 - (v - yMin) / (yMax - yMin)) * plotH;

        const svg = svgEl('svg', {
            viewBox: `0 0 ${width} ${height}`,
            class: 'rumoca-live-plot-svg',
            role: 'img',
        });
        svg.appendChild(svgEl('rect', {
            x: margin.left, y: margin.top, width: plotW, height: plotH,
            class: 'rumoca-live-plot-frame',
        }));

        for (const t of niceTicks(xMin, xMax, 6)) {
            const x = sx(t);
            svg.appendChild(svgEl('line', {
                x1: x, y1: margin.top, x2: x, y2: margin.top + plotH,
                class: 'rumoca-live-plot-grid',
            }));
            const label = svgEl('text', {
                x, y: margin.top + plotH + 18, 'text-anchor': 'middle',
                class: 'rumoca-live-plot-tick',
            });
            label.textContent = formatTick(t);
            svg.appendChild(label);
        }
        for (const v of niceTicks(yMin, yMax, 5)) {
            const y = sy(v);
            svg.appendChild(svgEl('line', {
                x1: margin.left, y1: y, x2: margin.left + plotW, y2: y,
                class: 'rumoca-live-plot-grid',
            }));
            const label = svgEl('text', {
                x: margin.left - 6, y: y + 4, 'text-anchor': 'end',
                class: 'rumoca-live-plot-tick',
            });
            label.textContent = formatTick(v);
            svg.appendChild(label);
        }
        const xAxis = svgEl('text', {
            x: margin.left + plotW / 2, y: margin.top + plotH + 36,
            'text-anchor': 'middle', class: 'rumoca-live-plot-axis',
        });
        xAxis.textContent = xLabel;
        svg.appendChild(xAxis);

        series.forEach((s, index) => {
            const color = SERIES_COLORS[index % SERIES_COLORS.length];
            const points = times
                .map((t, i) => `${sx(t).toFixed(1)},${sy(s.values[i]).toFixed(1)}`)
                .join(' ');
            svg.appendChild(svgEl('polyline', {
                points, fill: 'none', stroke: color, 'stroke-width': 1.8,
            }));
        });

        const legend = document.createElement('div');
        legend.className = 'rumoca-live-legend';
        series.forEach((s, index) => {
            const item = document.createElement('span');
            item.className = 'rumoca-live-legend-item';
            const swatch = document.createElement('span');
            swatch.className = 'rumoca-live-legend-swatch';
            swatch.style.background = SERIES_COLORS[index % SERIES_COLORS.length];
            item.appendChild(swatch);
            item.appendChild(document.createTextNode(s.name));
            legend.appendChild(item);
        });

        container.replaceChildren(svg, legend);
    }

    function pickPlotSeries(payload, requestedNames) {
        const names = payload.names || [];
        const allData = payload.allData || [];
        const data = allData.slice(1);
        const requested = Array.isArray(requestedNames) ? requestedNames : [];
        const pickedByName = requested
            .map((name) => names.indexOf(name))
            .filter((index) => index >= 0 && Array.isArray(data[index]));
        if (pickedByName.length > 0) {
            return pickedByName.map((index) => ({ name: names[index], values: data[index] }));
        }
        const nStates = payload.nStates || names.length;
        // Rank states by dynamic range so flat series (e.g. clamped boundary
        // cells of a discretized field) do not crowd out the real dynamics.
        const candidates = [];
        for (let i = 0; i < Math.min(nStates, names.length); i++) {
            if (!Array.isArray(data[i])) {
                continue;
            }
            let lo = Infinity;
            let hi = -Infinity;
            for (const v of data[i]) {
                if (isFinite(v)) {
                    lo = Math.min(lo, v);
                    hi = Math.max(hi, v);
                }
            }
            candidates.push({ index: i, range: isFinite(hi - lo) ? hi - lo : 0 });
        }
        candidates.sort((a, b) => (b.range - a.range) || (a.index - b.index));
        const picked = candidates.slice(0, MAX_PLOT_SERIES);
        if (picked.length === 0 && names.length > 0 && Array.isArray(data[0])) {
            picked.push({ index: 0 });
        }
        picked.sort((a, b) => a.index - b.index);
        return picked.map(({ index }) => ({ name: names[index], values: data[index] }));
    }

    // ---------------------------------------------------------------------
    // Radial field visualization (`viz-radial` blocks)
    //
    // Interprets an array state such as T[1..N] as concentric shells of a
    // sphere and animates a colored cross-section over the simulation time.
    // ---------------------------------------------------------------------

    function findRadialField(payload) {
        const names = payload.names || [];
        const data = (payload.allData || []).slice(1);
        const nStates = payload.nStates || names.length;
        const groups = new Map();
        for (let i = 0; i < Math.min(nStates, names.length); i++) {
            const match = /^(.+)\[(\d+)\]$/.exec(names[i]);
            if (!match || !Array.isArray(data[i])) {
                continue;
            }
            const base = match[1];
            if (!groups.has(base)) {
                groups.set(base, []);
            }
            groups.get(base).push({ index: Number(match[2]), values: data[i] });
        }
        let best = null;
        for (const [base, members] of groups) {
            if (!best || members.length > best.members.length) {
                best = { base, members };
            }
        }
        if (!best || best.members.length < 2) {
            return null;
        }
        best.members.sort((a, b) => a.index - b.index);
        return best;
    }

    // Group 2-D array states such as u[i,j] into a matrix field.
    function findMatrixField(payload) {
        const names = payload.names || [];
        const data = (payload.allData || []).slice(1);
        const nStates = payload.nStates || names.length;
        const groups = new Map();
        for (let i = 0; i < Math.min(nStates, names.length); i++) {
            const match = /^(.+)\[(\d+)\s*,\s*(\d+)\]$/.exec(names[i]);
            if (!match || !Array.isArray(data[i])) {
                continue;
            }
            const base = match[1];
            if (!groups.has(base)) {
                groups.set(base, []);
            }
            groups.get(base).push({
                row: Number(match[2]),
                col: Number(match[3]),
                values: data[i],
            });
        }
        let best = null;
        for (const [base, members] of groups) {
            if (!best || members.length > best.members.length) {
                best = { base, members };
            }
        }
        if (!best || best.members.length < 4) {
            return null;
        }
        let rows = 0;
        let cols = 0;
        const byCell = new Map();
        for (const member of best.members) {
            rows = Math.max(rows, member.row);
            cols = Math.max(cols, member.col);
            byCell.set(`${member.row},${member.col}`, member.values);
        }
        return {
            base: best.base,
            rows,
            cols,
            members: best.members,
            at: (row, col) => byCell.get(`${row},${col}`) || null,
        };
    }

    function heatColor(fraction) {
        const f = Math.max(0, Math.min(1, fraction));
        // Blue (cold) through yellow to red (hot).
        const hue = 240 * (1 - f);
        return `hsl(${hue.toFixed(0)}, 85%, ${(35 + 20 * f).toFixed(0)}%)`;
    }

    function formatClock(seconds) {
        if (seconds >= 3600) {
            const h = Math.floor(seconds / 3600);
            const m = Math.floor((seconds % 3600) / 60);
            return `${h} h ${String(m).padStart(2, '0')} min`;
        }
        if (seconds >= 60) {
            const m = Math.floor(seconds / 60);
            const s = Math.floor(seconds % 60);
            return `${m} min ${String(s).padStart(2, '0')} s`;
        }
        return `${formatTick(seconds)} s`;
    }

    function makeCanvas(container, width, height) {
        const canvas = document.createElement('canvas');
        canvas.width = width;
        canvas.height = height;
        canvas.className = 'rumoca-live-radial-canvas';
        container.appendChild(canvas);
        return { canvas, ctx2d: canvas.getContext('2d') };
    }

    // Play button + scrubber + time label driving `drawFrame(frameIndex)`.
    // The string returned by drawFrame becomes the label text.
    function addAnimation(container, times, drawFrame, playDurationMs = 10000, options = {}) {
        if (options.live) {
            const clock = document.createElement('div');
            clock.className = 'rumoca-live-status';
            container.appendChild(clock);
            const draw = (frame) => {
                const clamped = Math.max(0, Math.min(times.length - 1, Math.round(frame)));
                clock.textContent = drawFrame(clamped) || '';
            };
            draw(times.length - 1);
            const anim = { redraw: draw };
            if (Array.isArray(options.liveAnimations)) {
                options.liveAnimations.push(anim);
            }
            return anim;
        }

        const controls = document.createElement('div');
        controls.className = 'rumoca-live-radial-controls';
        const playBtn = document.createElement('button');
        playBtn.type = 'button';
        playBtn.className = 'rumoca-live-button';
        playBtn.textContent = '▶';
        playBtn.setAttribute('aria-label', 'Play animation');
        const slider = document.createElement('input');
        slider.type = 'range';
        slider.min = '0';
        slider.max = String(times.length - 1);
        slider.value = '0';
        slider.className = 'rumoca-live-radial-slider';
        const clock = document.createElement('span');
        clock.className = 'rumoca-live-status';
        controls.append(playBtn, slider, clock);
        container.appendChild(controls);

        let playing = false;
        let rafId = null;
        const stop = () => {
            playing = false;
            playBtn.textContent = '▶';
            playBtn.setAttribute('aria-label', 'Play animation');
            if (rafId !== null) {
                cancelAnimationFrame(rafId);
                rafId = null;
            }
        };
        const clampFrame = (frame) =>
            Math.max(0, Math.min(times.length - 1, Math.round(frame)));
        // A drawFrame exception must stop playback visibly, not freeze the
        // loop while the button still reads "playing".
        const draw = (frame) => {
            try {
                clock.textContent = drawFrame(clampFrame(frame), playing) || '';
            } catch (error) {
                stop();
                clock.textContent = `draw error: ${error.message || error}`;
                console.error('rumoca-live animation draw error:', error);
            }
            // Ratchet the label width up so the flexed slider next to it
            // does not resize (oscillate) as digit counts change.
            const width = clock.scrollWidth;
            if (width > (parseFloat(clock.style.minWidth) || 0)) {
                clock.style.minWidth = `${width}px`;
            }
        };

        playBtn.addEventListener('click', () => {
            if (playing) {
                stop();
                draw(Number(slider.value));
                return;
            }
            playing = true;
            playBtn.textContent = '⏸';
            playBtn.setAttribute('aria-label', 'Pause animation');
            // Delta-time accumulation: robust to rAF timestamp skew and to
            // pauses, and resumes from the current slider position.
            let framePos = Number(slider.value) >= times.length - 1
                ? 0 : Number(slider.value);
            draw(framePos);
            let lastTick = null;
            const framesPerMs = (times.length - 1) / playDurationMs;
            const step = (now) => {
                if (!playing || !container.isConnected) {
                    stop();
                    return;
                }
                if (lastTick !== null) {
                    const dt = Math.max(0, now - lastTick);
                    framePos += dt * framesPerMs;
                }
                lastTick = now;
                const frame = clampFrame(framePos);
                slider.value = String(frame);
                if (frame >= times.length - 1) stop();
                draw(frame);
                if (!playing) return;
                rafId = requestAnimationFrame(step);
            };
            rafId = requestAnimationFrame(step);
        });
        slider.addEventListener('input', () => {
            stop();
            draw(Number(slider.value));
        });
        draw(0);
        return { redraw: draw };
    }

    function addColorbar(container, lo, hi, colorFn) {
        const colorbar = document.createElement('div');
        colorbar.className = 'rumoca-live-radial-colorbar';
        const gradient = document.createElement('span');
        gradient.className = 'rumoca-live-radial-gradient';
        const stops = [];
        for (let i = 0; i <= 10; i++) {
            stops.push(colorFn(i / 10));
        }
        gradient.style.background = `linear-gradient(to right, ${stops.join(', ')})`;
        const loLabel = document.createElement('span');
        loLabel.textContent = formatTick(lo);
        const hiLabel = document.createElement('span');
        hiLabel.textContent = formatTick(hi);
        colorbar.append(loLabel, gradient, hiLabel);
        container.appendChild(colorbar);
    }

    function valueRange(members) {
        let vMin = Infinity;
        let vMax = -Infinity;
        for (const member of members) {
            for (const v of member.values) {
                if (isFinite(v)) {
                    vMin = Math.min(vMin, v);
                    vMax = Math.max(vMax, v);
                }
            }
        }
        if (!isFinite(vMin)) { vMin = 0; vMax = 1; }
        if (vMin === vMax) { vMax = vMin + 1; }
        return { vMin, vMax };
    }

    function enableLiveInputModelSource(source) {
        return source.replace(
            /(\bparameter\s+Boolean\s+interactive\s*=\s*)false\b/,
            '$1true',
        );
    }

    // The API handed to editable `js,rumoca-viz` blocks (and used by the
    // built-in `viz-radial` mode). Documented in the user guide.
    function makeVizApi(payload, container, widget, options = {}) {
        const names = payload.names || [];
        const data = (payload.allData || []).slice(1);
        const initialOverrides = widget
            ? { ...widget.structuralParams, ...widget.paramOverrides }
            : {};
        const sourceText = widget?.getSource?.() || '';
        const sourceNumericParameter = (name, fallback) => {
            const escaped = String(name).replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
            const re = new RegExp(
                '\\bparameter\\s+(?:Real|Integer)\\s+' + escaped
                + '\\s*=\\s*(-?\\d*\\.?\\d+(?:[eE][-+]?\\d+)?)\\b',
            );
            const match = re.exec(sourceText);
            const value = match ? Number(match[1]) : NaN;
            return Number.isFinite(value) ? value : fallback;
        };
        return {
            overrides: initialOverrides,
            staticInput: widget?.staticInputSession?.input,
            parameter(name, fallback = NaN) {
                const liveOverrides = widget
                    ? { ...widget.structuralParams, ...widget.paramOverrides }
                    : initialOverrides;
                const override = Number(liveOverrides[name]);
                if (Number.isFinite(override)) {
                    return override;
                }
                return sourceNumericParameter(name, fallback);
            },
            // Slider bound to a scalar parameter. Two modes:
            //  - default: a tunable parameter; changing it re-settles the
            //    prepared vectors and re-runs (fast GPU path) without recompiling.
            //  - { recompile: true }: a STRUCTURAL parameter (e.g. one marked
            //    annotation(Evaluate=true)). A runtime override of such a
            //    parameter is rejected by the compiler, so the slider rewrites
            //    the source literal `<name> = <value>` in the editor and forces a
            //    full recompile + re-run.
            //  - { interactiveInput: "u" }: when the widget's Interactive toggle
            //    is on, slider movement writes the named model input before
            //    each interactive interval; when it is off, the slider behaves
            //    like a normal parameter tuner.
            // Locked while a simulation is in flight.
            addTuner(name, opts = {}) {
                if (!widget) {
                    return;
                }
                const structural = !!opts.recompile;
                const interactiveInput = typeof opts.interactiveInput === 'string'
                    && opts.interactiveInput
                    ? opts.interactiveInput
                    : null;
                const store = structural ? widget.structuralParams : widget.paramOverrides;
                const row = document.createElement('div');
                row.className = 'rumoca-live-tuner';
                const label = document.createElement('span');
                label.textContent = opts.label || name;
                const slider = document.createElement('input');
                slider.type = 'range';
                slider.min = String(opts.min ?? 0);
                slider.max = String(opts.max ?? 1);
                slider.step = String(opts.step ?? 0.1);
                slider.value = String(store[name] ?? opts.value ?? opts.min ?? 0);
                const readout = document.createElement('span');
                readout.className = 'rumoca-live-status';
                readout.textContent = slider.value;
                if (interactiveInput) {
                    slider.dataset.rumocaLiveInput = interactiveInput;
                    widget.liveInputs[interactiveInput] = Number(slider.value);
                }
                slider.addEventListener('input', () => {
                    readout.textContent = slider.value;
                    const value = Number(slider.value);
                    if (Number.isFinite(value)) {
                        if (!structural) {
                            widget.paramOverrides[name] = value;
                        }
                        if (interactiveInput) {
                            widget.liveInputs[interactiveInput] = value;
                        }
                    }
                });
                // Input events keep parameter overrides current immediately.
                // The release event only decides whether to rerun now.
                slider.addEventListener('change', () => {
                    const value = Number(slider.value);
                    if (Number.isFinite(value)) {
                        if (!structural) {
                            widget.paramOverrides[name] = value;
                        }
                        if (interactiveInput) {
                            widget.liveInputs[interactiveInput] = value;
                        }
                    }
                    if (widget.liveInputsEnabled() && !structural) {
                        return;
                    }
                    if (widget.busy) {
                        widget.restartRun();
                        return;
                    }
                    if (structural) {
                        // Structural parameter: rewrite the source literal and
                        // force a full recompile (a runtime override is rejected).
                        widget.structuralParams[name] = value;
                        const src = widget.getSource();
                        const re = new RegExp(
                            '(parameter\\s+\\w+\\s+' + name + '\\s*=\\s*)'
                            + '-?\\d*\\.?\\d+(?:[eE][-+]?\\d+)?');
                        const next = src.replace(re, '$1' + value);
                        if (next !== src) {
                            widget.gpuPrep = null;   // invalidate the compiled cache
                            widget.setSource(next);  // surface the new value in source
                        }
                    } else {
                        widget.paramOverrides[name] = value;
                    }
                    widget.requestRun();
                });
                widget.tunerInputs.push(slider);
                row.append(label, slider, readout);
                container.appendChild(row);
            },
            arrayField: () => findRadialField(payload),
            matrixField: () => findMatrixField(payload),
            series: (name) => {
                const index = names.indexOf(name);
                return index >= 0 ? data[index] : null;
            },
            valueRange,
            heatColor,
            formatTick,
            formatClock,
            loadThree: loadThreeModule,
            hideDefaultPlot: () => {
                if (widget) {
                    widget.hideDefaultPlot = true;
                }
            },
            plotSeries: (seriesNames, xLabel) => {
                if (widget) {
                    widget.plotSeries = Array.isArray(seriesNames) ? seriesNames.slice() : [];
                    widget.plotXLabel = xLabel;
                }
            },
            makeCanvas: (width, height) => makeCanvas(container, width, height),
            addAnimation: (times, drawFrame, durationMs) =>
                addAnimation(container, times, drawFrame, durationMs, options),
            addColorbar: (lo, hi, colorFn) =>
                addColorbar(container, lo, hi, colorFn || heatColor),
        };
    }

    // Built-in cross-section animation for `viz-radial` blocks without an
    // attached editable script.
    function renderRadialViz(container, times, payload) {
        const field = findRadialField(payload);
        if (!field) {
            return false;
        }
        const api = makeVizApi(payload, container, null);
        const { vMin, vMax } = valueRange(field.members);
        const size = 280;
        const { ctx2d } = api.makeCanvas(size, size);
        const n = field.members.length;
        api.addAnimation(times, (frame) => {
            ctx2d.clearRect(0, 0, size, size);
            const maxR = size / 2 - 6;
            // Draw shells outermost-first so inner shells paint on top.
            for (let i = n - 1; i >= 0; i--) {
                const fraction = (field.members[i].values[frame] - vMin) / (vMax - vMin);
                ctx2d.beginPath();
                ctx2d.arc(size / 2, size / 2, maxR * ((i + 1) / n), 0, 2 * Math.PI);
                ctx2d.fillStyle = heatColor(fraction);
                ctx2d.fill();
            }
            ctx2d.beginPath();
            ctx2d.arc(size / 2, size / 2, maxR, 0, 2 * Math.PI);
            ctx2d.strokeStyle = '#555';
            ctx2d.lineWidth = 1.5;
            ctx2d.stroke();
            return `t = ${formatClock(times[frame])} · `
                + `${field.base}[1] = ${formatTick(field.members[0].values[frame])} · `
                + `${field.base}[${n}] = ${formatTick(field.members[n - 1].values[frame])}`;
        });
        api.addColorbar(vMin, vMax, heatColor);
        return true;
    }

    async function runCustomViz(container, payload, times, code, widget, options = {}) {
        const api = makeVizApi(payload, container, widget, options);
        const render = new Function(
            '{ payload, times, names, data, container, api }',
            `return (async () => {\n${code}\n})();`
        );
        await render({
            payload,
            times,
            names: payload.names || [],
            data: (payload.allData || []).slice(1),
            container,
            api,
        });
    }

    function describeRun(result) {
        const payload = result.payload || {};
        const details = payload.simDetails || {};
        const actual = details.actual || {};
        const requested = details.requested || {};
        const metrics = result.metrics || {};
        const parts = [];
        if (requested.solver) parts.push(`solver ${requested.solver}`);
        if (actual.points) parts.push(`${actual.points} points`);
        if (typeof actual.t_end === 'number') {
            parts.push(`t = ${formatTick(actual.t_start || 0)}…${formatTick(actual.t_end)} s`);
        }
        if (typeof metrics.simulateSeconds === 'number') {
            parts.push(`${(metrics.simulateSeconds * 1000).toFixed(1)} ms`);
        }
        return parts.join(' · ');
    }

    // ---------------------------------------------------------------------
    // Editor backends: Monaco (preferred) and a plain textarea fallback
    // ---------------------------------------------------------------------

    function createMonacoEditor(monaco, host, source, language = 'modelica', options = {}) {
        const lineHeight = 19;
        const verticalPadding = 12;
        const heightFor = (text) => {
            const maxLines = Number.isFinite(options.maxLines) ? options.maxLines : MAX_EDITOR_LINES;
            const lines = Math.min(text.split('\n').length + 1, maxLines);
            return Math.max(lines, 4) * lineHeight + verticalPadding;
        };
        host.style.height = `${heightFor(source)}px`;
        const editor = monaco.editor.create(host, {
            value: source,
            language,
            theme: monacoTheme(),
            minimap: { enabled: false },
            fontSize: 13,
            lineNumbers: 'on',
            lineNumbersMinChars: 3,
            automaticLayout: true,
            readOnly: Boolean(options.readOnly),
            domReadOnly: Boolean(options.readOnly),
            quickSuggestions: false,
            suggestOnTriggerCharacters: true,
            glyphMargin: false,
            folding: false,
            scrollBeyondLastLine: false,
            overviewRulerLanes: 0,
            renderLineHighlight: 'none',
            scrollbar: { alwaysConsumeMouseWheel: false },
        });
        const model = editor.getModel();
        editor.onDidChangeModelContent(() => {
            host.style.height = `${heightFor(editor.getValue())}px`;
        });
        monacoEditors.add(editor);
        return {
            getValue: () => editor.getValue(),
            setValue: (text) => editor.setValue(text),
            onChange: (cb) => editor.onDidChangeModelContent(cb),
            onFocus: (cb) => editor.onDidFocusEditorText(cb),
            layout: () => editor.layout(),
            model,
            dispose: () => {
                monacoEditors.delete(editor);
                editor.dispose();
                model?.dispose?.();
            },
        };
    }

    function createTextareaEditor(host, source) {
        const editor = document.createElement('textarea');
        editor.className = 'rumoca-live-editor';
        editor.spellcheck = false;
        editor.value = source;
        editor.setAttribute('aria-label', 'Editable Modelica example');
        const resize = () => {
            editor.rows = Math.max(editor.value.split('\n').length + 1, 4);
        };
        resize();
        editor.addEventListener('input', resize);
        editor.addEventListener('keydown', (event) => {
            if (event.key === 'Tab') {
                event.preventDefault();
                const { selectionStart, selectionEnd, value } = editor;
                editor.value = value.slice(0, selectionStart) + '  ' + value.slice(selectionEnd);
                editor.selectionStart = editor.selectionEnd = selectionStart + 2;
            }
        });
        host.appendChild(editor);
        return {
            getValue: () => editor.value,
            setValue: (text) => { editor.value = text; resize(); },
            onChange: (cb) => editor.addEventListener('input', cb),
            onFocus: (cb) => editor.addEventListener('focus', cb),
            model: null,
        };
    }

    function parseLiveDirectives(source) {
        const directives = {};
        const pattern = /^\s*\/\/\s*rumoca-live-([a-z-]+):\s*(.*?)\s*$/gm;
        for (const match of source.matchAll(pattern)) {
            directives[match[1]] = match[2];
        }
        return directives;
    }

    function modelFileNameForInlineScenario(model) {
        const safe = String(model || 'Model')
            .trim()
            .replace(/[^A-Za-z0-9_.-]+/g, '_')
            .replace(/^_+|_+$/g, '');
        return `${safe || 'Model'}.mo`;
    }

    function experimentNumber(source, key) {
        const pattern = new RegExp(`\\b${key}\\s*=\\s*([-+]?\\d+(?:\\.\\d+)?(?:[eE][-+]?\\d+)?)`);
        const match = pattern.exec(source || '');
        const value = match ? Number(match[1]) : NaN;
        return Number.isFinite(value) && value > 0 ? value : undefined;
    }

    function experimentSolver(source) {
        const match = /\bSolver\s*=\s*"([^"]+)"/.exec(source || '');
        const solver = trimMaybeString(match?.[1]).toLowerCase();
        return solver === 'bdf' || solver === 'rk-like' ? solver : 'auto';
    }

    // ---------------------------------------------------------------------
    // Widget
    // ---------------------------------------------------------------------

    // Turn a `js,rumoca-viz` block into an editable visualization script
    // attached to the preceding interactive widget.
    function buildVizEditor(codeEl, monaco) {
        const pre = codeEl.parentElement;
        const originalSource = codeEl.textContent.replace(/\n$/, '');

        const details = document.createElement('details');
        details.className = 'rumoca-live-viz';
        const summary = document.createElement('summary');
        summary.textContent = 'Visualization script (JavaScript — editable)';
        const host = document.createElement('div');
        host.className = 'rumoca-live-editor-host';
        details.append(summary, host);
        pre.replaceWith(details);

        const editor = monaco
            ? createMonacoEditor(monaco, host, originalSource, 'javascript')
            : createTextareaEditor(host, originalSource);
        return {
            getValue: () => editor.getValue(),
            reset: () => editor.setValue(originalSource),
        };
    }

    function buildWidget(codeEl, monaco) {
        const pre = codeEl.parentElement;
        let originalSource = codeEl.textContent.replace(/\n$/, '');
        const liveDirectives = parseLiveDirectives(originalSource);
        let sourceUrl = liveDirectives.source || '';
        const scenarioUrl = liveDirectives.scenario || '';
        const staticInputName = liveDirectives['static-input'];
        let sourceLoading = Boolean(sourceUrl || scenarioUrl);
        let modelOverride = liveDirectives.model || '';
        const directiveSourceOnly = liveDirectives.mode === 'source';
        let sourceOnly = directiveSourceOnly;
        let scenarioText = '';
        let scenarioConfig = null;
        let initialScenarioConfig;
        let scenarioDescriptor = null;
        const wantsRadialViz = /\bviz-radial\b/.test(codeEl.className || '');
        const flags = new Set((codeEl.className || '').split(/\s+/));
        const gpuDefault = flags.has('gpu');
        const gpuAllowed = gpuDefault || flags.has('gpu-optional');
        const liveAllowed = flags.has('live-inputs');
        let gpuAvailable = false;
        const workspaceFocusPath = () =>
            repoExamplesRelativePath(scenarioUrl || sourceUrl);
        const inlinePath = 'rumoca-scenario.example-' + (widgets.length + 1) + '.toml';
        const scenarioWorkspacePath = () => repoExamplesRelativePath(scenarioUrl) || inlinePath;

        function scenarioWorkspaceSources(text = scenarioText) {
            return JSON.stringify({ [scenarioWorkspacePath()]: text });
        }

        async function parseScenarioTextWithWasm(text) {
            const wasm = await loadWasm();
            if (typeof wasm.scenario_get_scenario_config_full !== 'function') {
                throw new Error('scenario_get_scenario_config_full missing in this WASM build');
            }
            const parsed = JSON.parse(wasm.scenario_get_scenario_config_full(
                scenarioWorkspaceSources(text),
                scenarioWorkspacePath()
            ));
            if (!parsed?.ok) {
                throw new Error(parsed?.error || 'failed to parse scenario config');
            }
            return parsed;
        }

        async function renderScenarioConfigWithWasm(config) {
            const wasm = await loadWasm();
            if (typeof wasm.scenario_set_scenario_config !== 'function') {
                throw new Error('scenario_set_scenario_config missing in this WASM build');
            }
            const response = JSON.parse(wasm.scenario_set_scenario_config(
                scenarioWorkspacePath(),
                JSON.stringify(config)
            ));
            const write = Array.isArray(response?.writes) ? response.writes[0] : null;
            if (!write || typeof write.content !== 'string') {
                throw new Error('scenario config render did not return TOML content');
            }
            return write.content.replace(/\n$/, '');
        }

        function inlineScenarioConfig(source, model) {
            const script = widget?.vizEditor?.getValue?.() || '';
            const views = [];
            if (script) {
                widget.viewerScriptsByPath.set('viewer.js', script);
                views.push({
                    id: 'viewer',
                    title: 'Viewer',
                    type: '3d',
                    scriptPath: 'viewer.js',
                });
            }
            views.push({
                id: 'states_time',
                title: 'States vs Time',
                type: 'timeseries',
                x: 'time',
                y: ['*states'],
            });
            const dt = experimentNumber(source, 'Interval');
            return {
                rumoca: { version: '1', task: 'simulate' },
                model: {
                    file: sourceUrl ? repoExamplesRelativePath(sourceUrl) || sourceUrl : modelFileNameForInlineScenario(model),
                    name: model,
                },
                sim: {
                    solver: experimentSolver(source),
                    t_end: experimentNumber(source, 'StopTime') || 10,
                    ...(dt ? { dt } : {}),
                },
                viewer: { mode: 'results_panel' },
                plot: { views },
            };
        }

        async function ensureScenarioConfigForSettings() {
            if (scenarioConfig) {
                return;
            }
            const wasm = await loadWasm();
            const source = editor.getValue();
            const model = modelOverride || inferModelName(wasm, source);
            if (!model) {
                throw new Error('No model/block/class found in this example.');
            }
            await applyScenarioText(
                await renderScenarioConfigWithWasm(inlineScenarioConfig(source, model)),
                { rerenderSettings: false }
            );
        }

        const container = document.createElement('div');
        container.className = 'rumoca-live';
        const editorHost = document.createElement('div');
        editorHost.className = 'rumoca-live-editor-host';

        const toolbar = document.createElement('div');
        toolbar.className = 'rumoca-live-toolbar';
        const runBtn = document.createElement('button');
        runBtn.type = 'button';
        runBtn.className = 'rumoca-live-button rumoca-live-run';
        runBtn.textContent = '▶ Simulate';
        const stopBtn = document.createElement('button');
        stopBtn.type = 'button';
        stopBtn.className = 'rumoca-live-button';
        stopBtn.textContent = 'Stop';
        stopBtn.disabled = true;
        const daeBtn = document.createElement('button');
        daeBtn.type = 'button';
        daeBtn.className = 'rumoca-live-button';
        daeBtn.textContent = 'Show DAE';
        const resetBtn = document.createElement('button');
        resetBtn.type = 'button';
        resetBtn.className = 'rumoca-live-button';
        resetBtn.textContent = 'Reset';
        const settingsBtn = document.createElement('button');
        settingsBtn.type = 'button';
        settingsBtn.className = 'rumoca-live-button';
        settingsBtn.textContent = 'Settings';
        const solverLabel = document.createElement('label');
        solverLabel.className = 'rumoca-live-solver';
        const solverSelect = document.createElement('select');
        solverSelect.className = 'rumoca-live-solver-select';
        let bdfOption = null;
        for (const { value, label } of [
            { value: 'auto', label: 'Auto' },
            { value: 'rk-like', label: 'RK45 (explicit)' },
            { value: 'bdf', label: 'BDF (stiff)' },
        ]) {
            const opt = document.createElement('option');
            opt.value = value;
            opt.textContent = label;
            if (value === 'bdf') {
                // Enabled later iff the browser supports the bdf addon.
                opt.disabled = true;
                opt.title = 'Checking browser support…';
                bdfOption = opt;
            }
            solverSelect.appendChild(opt);
        }
        solverLabel.append(document.createTextNode('Solver '), solverSelect);
        const gpuLabel = document.createElement('label');
        gpuLabel.className = 'rumoca-live-gpu';
        const gpuCheck = document.createElement('input');
        gpuCheck.type = 'checkbox';
        gpuCheck.disabled = true;
        gpuLabel.append(gpuCheck, document.createTextNode(' GPU'));
        gpuLabel.title = staticInputName ? 'Run the static model on WebGPU (f32)'
            : 'Run on WebGPU (wgsl-ode backend; experimental)';
        const liveLabel = document.createElement('label');
        liveLabel.className = 'rumoca-live-gpu';
        const liveCheck = document.createElement('input');
        liveCheck.type = 'checkbox';
        liveCheck.disabled = true;
        liveLabel.append(liveCheck, document.createTextNode(' Interactive'));
        liveLabel.title = 'Keep registered input sliders live during WasmSimulationSession runs';
        const scenarioControlsPending = Boolean(scenarioUrl);
        solverLabel.hidden = scenarioControlsPending;
        gpuLabel.hidden = liveLabel.hidden = true;
        daeBtn.hidden = scenarioControlsPending;
        const status = document.createElement('span');
        status.className = 'rumoca-live-status';
        toolbar.append(runBtn, stopBtn, daeBtn, resetBtn, settingsBtn, solverLabel, gpuLabel, liveLabel, status);
        // Enable BDF once the browser has loaded the addon.
        async function refreshBdfAvailability() {
            if (!bdfOption) {
                return;
            }
            const driver = await loadBdfDriver();
            const ok = driver && typeof driver.bdfAvailable === 'function'
                ? await driver.bdfAvailable(resolvedPkgBase)
                : false;
            if (ok) {
                bdfOption.disabled = false;
                bdfOption.title = 'Stiff/implicit solver (bdf)';
            } else {
                bdfOption.disabled = true;
                bdfOption.title = 'The BDF solver addon could not be loaded.';
                if (solverSelect.value === 'bdf') {
                    solverSelect.value = 'auto';
                }
            }
        }

        const progress = document.createElement('div');
        progress.className = 'rumoca-live-progress';
        progress.hidden = true;
        const progressFill = document.createElement('div');
        progress.setAttribute('role', 'progressbar');
        progress.setAttribute('aria-label', 'Example loading progress');
        progressFill.className = 'rumoca-live-progress-fill';
        progress.appendChild(progressFill);

        const output = document.createElement('div');
        output.className = 'rumoca-live-output';
        output.hidden = true;
        const settingsPanel = document.createElement('div');
        settingsPanel.className = 'rumoca-live-settings';
        settingsPanel.hidden = true;

        container.append(editorHost, toolbar, settingsPanel, progress, output);
        pre.replaceWith(container);

        const editor = monaco
            ? createMonacoEditor(monaco, editorHost, originalSource)
            : createTextareaEditor(editorHost, originalSource);
        if (editor.model) {
            monacoModelWidgets.set(editor.model, null);
        }
        if (sourceUrl || scenarioUrl) {
            runBtn.disabled = true;
            daeBtn.disabled = true;
            resetBtn.disabled = true;
            settingsBtn.disabled = true;
            status.textContent = `Loading ${scenarioUrl || sourceUrl}…`;
        }

        solverSelect.addEventListener('focus', refreshBdfAvailability);
        const lastRunMs = {};
        let progressTimer = null;
        // When a run reports its own phases (the GPU path), `phase`
        // overrides the elapsed-time estimate: a fraction renders a real
        // progress fill, null renders the indeterminate stripe.
        let phase = null;
        const setPhase = (label, fraction) => {
            phase = { label, fraction, since: performance.now() };
            renderProgressNow();
        };
        let renderProgressNow = () => {};
        const beginProgress = (key, label) => {
            const started = performance.now();
            const expected = lastRunMs[key];
            phase = null;
            progress.hidden = false;
            const tick = () => {
                const elapsed = performance.now() - started;
                if (phase) {
                    const determinate = phase.fraction !== null
                        && phase.fraction !== undefined;
                    progressFill.classList.toggle(
                        'rumoca-live-progress-indeterminate', !determinate);
                    if (determinate) {
                        progressFill.style.width =
                            `${(Math.min(1, phase.fraction) * 100).toFixed(1)}%`;
                    } else {
                        progressFill.style.width = '100%';
                    }
                    const pct = determinate
                        ? ` ${(phase.fraction * 100).toFixed(0)}% ·` : '';
                    status.textContent =
                        `${phase.label} ·${pct} ${(elapsed / 1000).toFixed(0)} s`;
                    return;
                }
                progressFill.classList.toggle(
                    'rumoca-live-progress-indeterminate', !expected);
                if (expected) {
                    const pct = Math.min(97, (elapsed / expected) * 100);
                    progressFill.style.width = `${pct.toFixed(1)}%`;
                } else {
                    progressFill.style.width = '100%';
                }
                const suffix = expected
                    ? ` ${(elapsed / 1000).toFixed(0)} / ~${(expected / 1000).toFixed(0)} s`
                    : ` ${(elapsed / 1000).toFixed(0)} s (first run — no estimate yet)`;
                status.textContent = label + suffix;
            };
            renderProgressNow = tick;
            tick();
            progressTimer = setInterval(tick, 250);
            return started;
        };
        const endProgress = (key, started, succeeded) => {
            clearInterval(progressTimer);
            progressTimer = null;
            progress.hidden = true;
            phase = null;
            renderProgressNow = () => {};
            if (succeeded) {
                lastRunMs[key] = performance.now() - started;
            }
        };

        const widget = {
            busy: false,
            vizEditor: null,
            viewerScriptsByPath: new Map(),
            gpuPrep: null,
            interactiveRunner: null,
            generatedEditors: [],
            activeRun: null,
            rerunAfterStop: false,
            paramOverrides: {},
            structuralParams: {},
            liveInputs: {},
            plotSeries: null,
            tunerInputs: [],
            staticInputSession: null,
            languageServicesActive: false,
            diagnosticsTimer: null,
            diagnosticsSubscription: null,
            diagnosticsRequestId: 0,
            sourceRootCacheUrlPromise: null,
            sourceRootsSessionKey: null,
            workspaceSourceRootsPromise: null,
            liveInputsEnabled() { return !liveCheck.disabled && liveCheck.checked; },
            scenarioSourceRootPaths() {
                return normalizeStringArray(scenarioConfig?.source_roots);
            },
            scenarioParameterOverrides() {
                const parameters = scenarioConfig?.parameters;
                if (!parameters || typeof parameters !== 'object' || Array.isArray(parameters)) {
                    return {};
                }
                const overrides = {};
                for (const [name, value] of Object.entries(parameters)) {
                    const number = Number(value);
                    if (name && Number.isFinite(number)) {
                        overrides[name] = number;
                    }
                }
                return overrides;
            },
            async workspaceSourceRootPaths(wasm) {
                const focusPath = workspaceFocusPath();
                if (!focusPath) {
                    return [];
                }
                if (!widget.workspaceSourceRootsPromise) {
                    widget.workspaceSourceRootsPromise = (async () => {
                        const workspaceSources = await loadWorkspaceSourcesForFocus(focusPath);
                        if (Object.keys(workspaceSources).length === 0) {
                            return [];
                        }
                        if (!wasm || typeof wasm.workspace_effective_source_roots !== 'function') {
                            throw new Error('workspace_effective_source_roots missing in this WASM build');
                        }
                        return normalizeStringArray(JSON.parse(wasm.workspace_effective_source_roots(
                            JSON.stringify(workspaceSources),
                            focusPath
                        )));
                    })().catch((error) => {
                        widget.workspaceSourceRootsPromise = null;
                        throw error;
                    });
                }
                return widget.workspaceSourceRootsPromise;
            },
            async sourceRootPaths(wasm) {
                const sourceRoots = uniqueStrings([
                    ...(await widget.workspaceSourceRootPaths(wasm)),
                    ...widget.scenarioSourceRootPaths(),
                ]);
                if (widget.scenarioSourceRootPaths().length > 0 && sourceRoots.length === 0) {
                    throw new Error(
                        `No effective Modelica source roots were resolved for ${workspaceFocusPath()}. ` +
                        'Check the scenario source_roots and the staged source-root cache.'
                    );
                }
                return sourceRoots;
            },
            // An unedited example compiles from its scenario's closure: only
            // the library files its model reads, already parsed. The reader's
            // first edit switches the widget, for good, to the whole-roots
            // cache, so anything they add resolves and completes. Nothing is
            // retried on an error, so no error is hidden or reported twice.
            sourceRootCacheUrl(wasm) {
                const unedited = !widget.wholeSourceRoots
                    && (sourceLoading || editor.getValue() === originalSource);
                if (!unedited) {
                    widget.wholeSourceRoots = true;
                }
                const mode = unedited ? 'closure' : 'whole';
                if (widget.sourceRootCacheMode !== mode) {
                    widget.sourceRootCacheMode = mode;
                    widget.sourceRootCacheUrlPromise = null;
                }
                if (!widget.sourceRootCacheUrlPromise) {
                    widget.sourceRootCacheUrlPromise = (async () => {
                        const closure = mode === 'closure'
                            ? await loadScenarioClosureUrl(scenarioWorkspacePath())
                            : '';
                        // Which library the widget's session loads: the example's
                        // closure, or the whole roots.
                        container.dataset.sourceRoots = closure ? 'closure' : 'whole';
                        return closure || loadSourceRootCacheUrlForRoots(await widget.sourceRootPaths(wasm));
                    })().catch((error) => {
                        widget.sourceRootCacheUrlPromise = null;
                        throw error;
                    });
                }
                return widget.sourceRootCacheUrlPromise;
            },
            async refreshSourceRootStatus(wasm) {
                if (!workspaceFocusPath() || widget.busy) {
                    return;
                }
                try {
                    const roots = await widget.sourceRootPaths(wasm);
                    if (roots.length > 0 && !widget.busy) {
                        widget.setStatus(`${roots.length} Modelica source roots loaded from rumoca-workspace.toml.`);
                    } else if (!widget.busy) {
                        widget.setStatus('');
                    }
                } catch (error) {
                    if (!widget.busy) {
                        widget.setStatus(error instanceof Error ? error.message : String(error));
                    }
                    throw error;
                }
            },
            requestRun() {
                if (!widget.busy) {
                    runBtn.click();
                }
            },
            restartRun() {
                if (widget.busy) {
                    widget.rerunAfterStop = true;
                    stopCurrentRun();
                } else {
                    runBtn.click();
                }
            },
            getSource() { return editor.getValue(); },
            setSource(text) { editor.setValue(text); },
            setStatus(text) { status.textContent = text; },
            onWasmReady(wasm) {
                if (widget.languageServicesActive) {
                    activateEditorLanguageServices(wasm);
                }
            },
        };
        widgets.push(widget);
        if (editor.model) {
            monacoModelWidgets.set(editor.model, widget);
        }

        function scheduleDiagnostics(wasm) {
            if (!monaco || !editor.model) {
                return;
            }
            clearTimeout(widget.diagnosticsTimer);
            widget.diagnosticsTimer = setTimeout(
                () => updateDiagnostics(wasm, monaco, editor.model, widget),
                DIAGNOSTIC_DEBOUNCE_MS
            );
        }

        function activateEditorLanguageServices(wasm) {
            refreshBdfAvailability();
            widget.languageServicesActive = true;
            if (!monaco || !editor.model) {
                widget.refreshSourceRootStatus(wasm).catch(() => { /* shown in status */ });
                return;
            }
            updateDiagnostics(wasm, monaco, editor.model, widget);
            widget.refreshSourceRootStatus(wasm).catch(() => { /* shown in status */ });
            if (!widget.diagnosticsSubscription) {
                widget.diagnosticsSubscription = editor.onChange(() => scheduleDiagnostics(wasm));
            }
        }

        function hasSourceRoots() {
            return widget.scenarioSourceRootPaths().length > 0;
        }

        function stopInteractiveRunner() {
            if (widget.interactiveRunner) {
                widget.interactiveRunner.dispose();
                widget.interactiveRunner = null;
            }
            if (!widget.busy) {
                stopBtn.disabled = true;
            }
        }

        function disposeStaticInputSession() {
            const active = widget.staticInputSession;
            if (active) {
                widget.staticInputSession = null;
                if (active.slider) active.slider.disabled = true;
                active.session.free();
            }
        }

        if (staticInputName) {
            const invalidateStaticInput = () => {
                disposeStaticInputSession();
                widget.activeRun?.abort();
            };
            editor.onChange(invalidateStaticInput);
            solverSelect.addEventListener('change', invalidateStaticInput);
            gpuCheck.addEventListener('change', invalidateStaticInput);
        }

        function makeStaticCpuSession(wasm, source, model, options) {
            const session = wasm.WasmSimulationSession.withInteractiveConfiguration(
                source, model, JSON.stringify(options),
            );
            if (!JSON.parse(session.input_names()).includes(staticInputName)) {
                session.free();
                throw new Error(`The model has no input named ${staticInputName}.`);
            }
            return {
                session,
                get: () => session.get(staticInputName),
                update: (value, names) => {
                    session.set_input(staticInputName, value);
                    return session.read_values(JSON.stringify(names));
                },
                snapshot: () => JSON.parse(session.state_json()),
            };
        }

        function gpuValueSlots(layout) {
            const slots = new Map();
            for (const [name, binding] of Object.entries(layout.bindings)) {
                if (!binding.Y) continue;
                const shape = layout.shapes[name];
                if (!shape?.length) slots.set(name, binding.Y.index);
                else if (shape.length === 1) {
                    for (let i = 0; i < shape[0]; i++) slots.set(`${name}[${i+1}]`, binding.Y.index+i);
                }
            }
            return slots;
        }

        async function makeStaticGpuSession(wasm, source, model, options, signal) {
            const gpu = await loadGpuDriver();
            const adapter = await gpu.probeGpu();
            throwIfAborted(signal);
            if (adapter.info?.isFallbackAdapter) {
                throw new Error('Hardware WebGPU is unavailable. Uncheck GPU to run the static model on CPU.');
            }
            const prep = JSON.parse(wasm.prepare_gpu_value_function(source, model));
            const inputSlot = gpu.gpuPIndexForName(prep, staticInputName);
            if (inputSlot === null) throw new Error(`The GPU model has no Real input named ${staticInputName}.`);
            const parameters = [...prep.parameters];
            for (const [name, value] of Object.entries(options.parameters || {})) {
                const slot = gpu.gpuPIndexForName(prep, name);
                if (slot === null) throw new Error(`The GPU model has no Real parameter named ${name}.`);
                parameters[slot] = value;
            }
            const slots = gpuValueSlots(prep.var_layout);
            const session = await gpu.buildGpuValueProgram(adapter, prep);
            try {
                throwIfAborted(signal);
                const initial = await session.evaluate(parameters);
                throwIfAborted(signal);
                return {
                    session,
                    get: () => parameters[inputSlot],
                    update: async (value, names) => {
                        parameters[inputSlot] = value;
                        const results = await session.evaluate(parameters);
                        return names.map(name => results[slots.get(name)]);
                    },
                    snapshot: () => ({
                        time: 0,
                        values: Object.fromEntries([...slots].map(([name, index]) => [name, initial[index]])),
                    }),
                };
            } catch (error) {
                session.free();
                throw error;
            }
        }

        async function renderStaticInput(wasm, source, model, solver, dt, signal) {
            const started = performance.now();
            const useGpu = !gpuCheck.disabled && gpuCheck.checked;
            const backend = useGpu ? 'WebGPU f32' : 'CPU';
            const sourceRootCacheUrl = await widget.sourceRootCacheUrl(wasm);
            const options = {
                dt, solver, atol: scenarioConfig?.sim?.atol ?? 0,
                rtol: scenarioConfig?.sim?.rtol ?? 0,
                parameters: widget.scenarioParameterOverrides(),
            };
            const key = JSON.stringify([source, model, sourceRootCacheUrl, options, backend]);
            if (widget.staticInputSession?.key !== key) {
                disposeStaticInputSession();
                const runtime = await loadRuntimeDriver();
                await runtime.ensureParsedSourceRootCache(wasm, sourceRootCacheUrl);
                throwIfAborted(signal);
                const prepared = useGpu
                    ? await makeStaticGpuSession(wasm, source, model, options, signal)
                    : makeStaticCpuSession(wasm, source, model, options);
                const active = {key, session: prepared.session, slider: null, snapshot: prepared.snapshot};
                active.input = {
                    get: prepared.get,
                    update: prepared.update,
                    register: (slider) => { active.slider = slider; },
                };
                widget.staticInputSession = active;
            }
            const snapshot = widget.staticInputSession.snapshot();
            const names = Object.keys(snapshot.values);
            const preparationMs = performance.now() - started;
            await renderRunResult({
                payload: {
                    names,
                    allData: [[snapshot.time], ...names.map(name => [snapshot.values[name]])],
                },
            });
            throwIfAborted(signal);
            widget.setStatus(`Static ${backend} session ready · Preparation ${preparationMs.toFixed(1)} ms`);
        }

        function stopCurrentRun() {
            stopInteractiveRunner();
            if (widget.activeRun && !widget.activeRun.signal.aborted) {
                widget.activeRun.abort();
            }
        }

        function scenarioWantsInputRuntime(runtime) {
            if (!scenarioConfig) {
                return false;
            }
            if (runtime?.scenarioUsesInputRuntime) {
                return runtime.scenarioUsesInputRuntime(scenarioConfig);
            }
            return Boolean(scenarioConfig.input);
        }

        function scenarioTask() {
            return trimMaybeString(scenarioConfig?.rumoca?.task).toLowerCase();
        }

        function isCodegenScenario() {
            return scenarioTask() === 'codegen';
        }

        function codegenTarget() {
            return trimMaybeString(scenarioConfig?.codegen?.target);
        }

        function modelWorkspacePath(model) {
            return repoExamplesRelativePath(sourceUrl) || modelFileNameForInlineScenario(model);
        }

        function workspaceSourcesJson(source, model) {
            return JSON.stringify({ [modelWorkspacePath(model)]: source });
        }

        function scenarioRelativeUrl(path) {
            const base = scenarioUrl || sourceUrl || window.location.href;
            return new URL(path, pageUrl(base)).href;
        }

        function scenarioAssetBaseUrl() {
            const assetDir = trimMaybeString(scenarioConfig?.transport?.http?.asset_dir);
            if (!assetDir) {
                return '';
            }
            const url = scenarioRelativeUrl(assetDir.endsWith('/') ? assetDir : `${assetDir}/`);
            return url.endsWith('/') ? url : `${url}/`;
        }

        async function scenarioInteractiveScript() {
            const scriptPath = trimMaybeString(scenarioConfig?.transport?.http?.scene);
            if (scriptPath) {
                const response = await fetch(scenarioRelativeUrl(scriptPath));
                if (!response.ok) {
                    throw new Error(`${scriptPath}: ${response.status} ${response.statusText}`);
                }
                return response.text();
            }
            return '';
        }

        function syncExecutionModes() {
            const canSelect = gpuAvailable && !sourceLoading && !sourceOnly
                && !isCodegenScenario() && !scenarioWantsInputRuntime(null);
            const gpuEnabled = canSelect && gpuAllowed;
            const liveEnabled = canSelect && liveAllowed;
            gpuCheck.checked = gpuEnabled && (gpuCheck.disabled ? gpuDefault : gpuCheck.checked);
            if (!liveEnabled) liveCheck.checked = false;
            gpuLabel.hidden = gpuCheck.disabled = !gpuEnabled;
            liveLabel.hidden = liveCheck.disabled = !liveEnabled;
        }

        function refreshExecutionAvailability(loading = false) {
            loading = loading || sourceLoading;
            const codegen = isCodegenScenario();
            const galecCodegen = codegen && GALEC_CODEGEN_TARGETS.has(codegenTarget());
            runBtn.textContent = galecCodegen ? 'Generate .alg' : codegen ? 'Generate Code' : '▶ Simulate';
            runBtn.title = codegen
                ? 'Render the code generation target configured by this scenario'
                : '';
            syncExecutionModes();
            solverLabel.hidden = codegen;
            daeBtn.hidden = codegen;
            const unavailable = sourceOnly;
            runBtn.disabled = loading || unavailable;
            daeBtn.disabled = codegen || loading || unavailable;
            if (loading) {
                return;
            }
            if (unavailable) {
                status.textContent = 'Source only; run the scenario command below.';
            } else if (hasSourceRoots()) {
                status.textContent = 'Source roots configured; dependencies load when editing.';
            } else {
                status.textContent = '';
            }
        }

        function syncScenarioControls() {
            if (!scenarioConfig) return;
            const sim = scenarioConfig.sim || {};
            const solver = trimMaybeString(sim.solver).toLowerCase();
            if (solver === 'rk-like' || solver === 'bdf') {
                solverSelect.value = solver;
            } else {
                solverSelect.value = 'auto';
            }
            const views = Array.isArray(scenarioConfig.plot?.views)
                ? scenarioConfig.plot.views
                : [];
            const firstSeries = views.find((view) => Array.isArray(view.y) && view.y.length > 0);
            if (firstSeries) {
                widget.plotSeries = firstSeries.y.filter((name) => name !== '*states');
            }
        }

        async function renderScenarioSettingsFrame() {
            await ensureScenarioConfigForSettings();
            if (!scenarioConfig) {
                settingsPanel.replaceChildren();
                return;
            }
            try {
                const shared = await loadVisualizationShared();
                const wasm = await loadWasm();
                const effectiveSourceRootPaths = await widget.sourceRootPaths(wasm);
                const frame = document.createElement('iframe');
                frame.className = 'rumoca-live-settings-frame';
                frame.title = 'Rumoca Scenario Config';
                frame.srcdoc = shared.buildScenarioConfigDocument({
                    path: scenarioWorkspacePath(),
                    config: scenarioConfig,
                    descriptor: scenarioDescriptor,
                    effectiveSourceRootPaths,
                });
                settingsPanel.replaceChildren(frame);
            } catch (error) {
                settingsPanel.replaceChildren();
                throw error;
            }
        }

        async function loadScenarioParameterMetadata(wasm, effectiveSourceRootPaths, selection = {}) {
            const source = editor.getValue();
            const modelName = trimMaybeString(selection.modelName)
                || trimMaybeString(scenarioConfig?.model?.name)
                || modelOverride
                || inferModelName(wasm, source);
            if (!source || !modelName) {
                return [];
            }
            const sourceRootCacheUrl = await widget.sourceRootCacheUrl(wasm);
            const payload = {
                path: scenarioWorkspacePath(),
                source,
                modelName,
                fallback: { sourceRootPaths: effectiveSourceRootPaths },
                sourceRootCacheUrl,
                timeoutMs: 8000,
            };
            try {
                const raw = await runHeavy('rumoca.model.parameterMetadata', payload, async () => {
                    await ensureWasmSourceRootsLoaded(wasm, widget);
                    if (typeof wasm.model_parameter_metadata !== 'function') {
                        throw new Error('model_parameter_metadata missing in this WASM build');
                    }
                    return wasm.model_parameter_metadata(source, modelName);
                });
                const parsed = JSON.parse(raw);
                return Array.isArray(parsed) ? parsed : [];
            } catch {
                return [];
            }
        }

        function renderScenarioRawSettings() {
            settingsPanel.innerHTML = `
                <label class="rumoca-live-settings-raw">rumoca-scenario.toml
                  <textarea data-setting="raw" rows="16"></textarea>
                </label>
                <div class="rumoca-live-settings-actions">
                  <button type="button" class="rumoca-live-button" data-action="apply-toml">Apply TOML</button>
                  <button type="button" class="rumoca-live-button" data-action="show-gui">GUI</button>
                </div>`;
            settingsPanel.querySelector('[data-setting="raw"]').value = scenarioText;
        }

        async function saveScenarioConfigEdits(edits) {
            const shared = await loadVisualizationShared();
            const config = shared.applyScenarioConfigEdits(scenarioConfig || {}, edits || []);
            await applyScenarioText(await renderScenarioConfigWithWasm(config));
            widget.setStatus('Scenario settings saved');
            return { ok: true };
        }

        async function handleScenarioConfigRequest(method, payload = {}) {
            if (method === 'parameterMetadata') {
                const wasm = await loadWasm();
                const effectiveSourceRootPaths = await widget.sourceRootPaths(wasm);
                return await loadScenarioParameterMetadata(wasm, effectiveSourceRootPaths, payload);
            }
            if (method === 'save') {
                return await saveScenarioConfigEdits(payload?.edits);
            }
            if (method === 'run') {
                await saveScenarioConfigEdits(payload?.edits);
                runBtn.click();
                return { ok: true, message: 'Scenario run requested' };
            }
            if (method === 'toggleRaw') {
                renderScenarioRawSettings();
                return { ok: true };
            }
            throw new Error(`Unknown scenario config request: ${method}`);
        }

        async function applyScenarioText(nextText, options = {}) {
            const rerenderSettings = options?.rerenderSettings !== false;
            const parsed = await parseScenarioTextWithWasm(nextText);
            disposeStaticInputSession();
            scenarioText = nextText;
            scenarioConfig = parsed.config || {};
            scenarioDescriptor = parsed.descriptor || {};
            widget.sourceRootCacheUrlPromise = null;
            widget.sourceRootsSessionKey = null;
            modelOverride = trimMaybeString(scenarioDescriptor.model)
                || trimMaybeString(scenarioConfig.model?.name)
                || modelOverride;
            syncScenarioControls();
            if (rerenderSettings && !settingsPanel.hidden) {
                await renderScenarioSettingsFrame();
            }
            refreshExecutionAvailability();
        }

        scenarioConfigHostHandlers.set(scenarioWorkspacePath(), handleScenarioConfigRequest);

        async function loadScenarioSource() {
            const response = await fetch(pageUrl(scenarioUrl));
            if (!response.ok) {
                throw new Error(`${response.status} ${response.statusText}`);
            }
            await applyScenarioText((await response.text()).replace(/\n$/, ''));
            initialScenarioConfig = scenarioConfig;
            sourceOnly = directiveSourceOnly;
            sourceUrl = new URL(trimMaybeString(scenarioConfig.model?.file), pageUrl(scenarioUrl)).href;
        }

        async function loadExternalSource() {
            if (!sourceUrl && !scenarioUrl) {
                return;
            }
            try {
                if (scenarioUrl) {
                    await loadScenarioSource();
                }
                const response = await fetch(sourceUrl.startsWith('http') ? sourceUrl : pageUrl(sourceUrl));
                if (!response.ok) {
                    throw new Error(`${response.status} ${response.statusText}`);
                }
                originalSource = (await response.text()).replace(/\n$/, '');
                editor.setValue(originalSource);
                sourceLoading = false;
                resetBtn.disabled = false;
                settingsBtn.disabled = false;
                refreshExecutionAvailability();
                if (widget.languageServicesActive && wasmModulePromise && monaco && editor.model) {
                    wasmModulePromise.then((wasm) => {
                        updateDiagnostics(wasm, monaco, editor.model, widget);
                        widget.refreshSourceRootStatus(wasm).catch(() => { /* shown in status */ });
                    });
                }
            } catch (error) {
                const message = error instanceof Error ? error.message : String(error);
                status.textContent = `Failed to load ${scenarioUrl || sourceUrl}: ${message}`;
                resetBtn.disabled = false;
                settingsBtn.disabled = false;
            }
        }
        if ((gpuAllowed || liveAllowed) && navigator.gpu) {
            void guideGpuAvailable().then(available => {
                gpuAvailable = available;
                syncExecutionModes();
            });
        }
        if (sourceLoading) {
            progress.hidden = false;
            progressFill.classList.toggle('rumoca-live-progress-indeterminate', true);
            void loadExternalSource().finally(() => { progress.hidden = true; });
        }

        // Editing intent: start the WASM download so diagnostics and
        // completion are ready by the time they are wanted.
        editor.onFocus(() => {
            if (!wasmRequested) {
                loadWasm()
                    .then(activateEditorLanguageServices)
                    .catch(() => { /* surfaced via status */ });
            } else if (wasmModulePromise) {
                wasmModulePromise
                    .then(activateEditorLanguageServices)
                    .catch(() => { /* surfaced via status */ });
            }
        });

        const showError = (error) => {
            clearGeneratedEditors();
            const message = error instanceof Error ? error.message : String(error);
            const errBox = document.createElement('pre');
            errBox.className = 'rumoca-live-error';
            errBox.textContent = message;
            output.replaceChildren(errBox);
            output.hidden = false;
            widget.setStatus('Failed');
        };

        const withWasm = async (key, busyLabel, action) => {
            if (widget.busy || sourceLoading) {
                return;
            }
            const run = new AbortController();
            widget.activeRun = run;
            runBtn.disabled = true;
            stopBtn.disabled = false;
            daeBtn.disabled = true;
            widget.busy = true;
            clearGeneratedEditors();
            // Parameters are frozen during a simulation: lock ordinary tuners.
            // Registered input tuners stay enabled in Interactive mode because
            // the WasmSimulationSession path reads their current values before each advance.
            for (const input of widget.tunerInputs) {
                input.disabled = !(widget.liveInputsEnabled() && input.dataset.rumocaLiveInput);
            }
            const started = beginProgress(key, busyLabel);
            let succeeded = false;
            try {
                const wasm = await loadWasm();
                throwIfAborted(run.signal);
                const source = editor.getValue();
                const model = modelOverride || inferModelName(wasm, source);
                if (!model) {
                    throw new Error('No model/block/class found in this example.');
                }
                await action(wasm, source, model, run.signal);
                throwIfAborted(run.signal);
                succeeded = true;
            } catch (error) {
                if (isAbortError(error)) {
                    widget.setStatus('Stopped');
                } else {
                    showError(error);
                }
            } finally {
                endProgress(key, started, succeeded);
                if (widget.activeRun === run) {
                    widget.activeRun = null;
                    widget.busy = false;
                    runBtn.disabled = false;
                    stopBtn.disabled = !widget.interactiveRunner;
                    daeBtn.disabled = isCodegenScenario();
                    for (const input of widget.tunerInputs) {
                        input.disabled = false;
                    }
                    if (widget.rerunAfterStop) {
                        widget.rerunAfterStop = false;
                        setTimeout(() => runBtn.click(), 0);
                    }
                }
            }
        };

        async function renderCodegenFiles(wasm, source, model, target, sourceRootCacheUrl, signal) {
            const workspaceSources = workspaceSourcesJson(source, model);
            const filesJson = await runHeavy('codegen', {
                source,
                model,
                target,
                workspaceSources,
                sourceRootCacheUrl,
            }, async () => {
                const runtime = await loadRuntimeDriver();
                if (GALEC_CODEGEN_TARGETS.has(target)) {
                    return JSON.stringify(await runtime.renderGalecFilesWithRuntime({
                        pkgBase: resolvedPkgBase || await locatePkgBase(),
                        workspaceSources,
                        modelName: model,
                        target,
                        sourceRootCacheUrl,
                    }));
                }
                if (!/^[A-Za-z0-9_.-]+$/.test(target)) {
                    throw new Error('The book widget supports built-in codegen targets only.');
                }
                await runtime.ensureParsedSourceRootCache(wasm, sourceRootCacheUrl);
                const rendered = wasm.render_target_for_source(source, model, target, '', '{}');
                return JSON.stringify(Array.isArray(rendered?.files) ? rendered.files : []);
            }, signal);
            throwIfAborted(signal);
            const files = JSON.parse(filesJson);
            if (!Array.isArray(files) || files.length === 0) {
                throw new Error(`Target '${target}' did not render any files.`);
            }
            return files;
        }

        async function runCodegenScenario(wasm, source, model, signal) {
            const target = codegenTarget();
            if (!target) {
                throw new Error('Codegen scenario is missing [codegen].target.');
            }
            const renderTarget = GALEC_CODEGEN_TARGETS.has(target) ? 'galec' : target;
            const sourceRootCacheUrl = await widget.sourceRootCacheUrl(wasm);
            setPhase(`Rendering ${renderTarget}`, null);
            const files = await renderCodegenFiles(
                wasm,
                source,
                model,
                renderTarget,
                sourceRootCacheUrl,
                signal,
            );
            throwIfAborted(signal);
            renderCodegenResult(files, target);
        }

        function clearGeneratedEditors() {
            for (const generatedEditor of widget.generatedEditors) {
                generatedEditor.dispose?.();
            }
            widget.generatedEditors = [];
        }

        function codegenLanguageForPath(path) {
            const lower = String(path || '').toLowerCase();
            if (lower.endsWith('.alg')) return 'galec';
            if (lower.endsWith('.c') || lower.endsWith('.h')) return 'c';
            if (lower.endsWith('.json')) return 'json';
            if (lower.endsWith('.xml')) return 'xml';
            if (lower.endsWith('.toml')) return 'toml';
            return 'plaintext';
        }

        function codegenStageLabel(path) {
            const lower = String(path || '').toLowerCase();
            if (lower.endsWith('.alg')) return 'GALEC Algorithm Code';
            if (lower.endsWith('.h')) return 'C header';
            if (lower.endsWith('.c')) return 'C source';
            return 'Generated file';
        }

        function modelIdentifierFromAlgPath(path) {
            const leaf = String(path || 'model.alg').split('/').pop() || 'model.alg';
            const stem = leaf.replace(/\.alg$/i, '') || 'model';
            return stem.replace(/[^A-Za-z0-9_.-]+/g, '_').replace(/^_+|_+$/g, '') || 'model';
        }

        function galecCGenerationTarget(target) {
            return target === 'galec-production' || target === 'embedded-c-galec'
                ? target
                : 'embedded-c-galec';
        }

        async function generateCFromAlg(generatedEditor, algPath, configuredTarget, button) {
            const target = galecCGenerationTarget(configuredTarget);
            const algSource = generatedEditor.getValue();
            const modelName = modelIdentifierFromAlgPath(algPath);
            button.disabled = true;
            widget.setStatus(`Generating C/H from ${algPath}…`);
            try {
                const runtime = await loadRuntimeDriver();
                const cFiles = await runtime.renderGalecCFromAlgWithRuntime({
                    pkgBase: resolvedPkgBase || await locatePkgBase(),
                    algSource,
                    fileName: algPath,
                    modelName,
                    target,
                });
                renderCodegenResult(
                    [{ path: algPath, content: algSource }, ...cFiles],
                    target,
                );
                widget.setStatus(`Generated C/H from ${algPath}`);
            } catch (error) {
                showError(error);
            } finally {
                button.disabled = false;
            }
        }

        function appendCodegenPipeline(shell, files) {
            const hasAlg = files.some((file) => String(file.path || '').toLowerCase().endsWith('.alg'));
            const hasC = files.some((file) => /\.(?:c|h)$/i.test(String(file.path || '')));
            const stages = ['Modelica source'];
            if (hasAlg) stages.push('GALEC .alg');
            if (hasC) stages.push('C .h/.c');
            const pipeline = document.createElement('div');
            pipeline.className = 'rumoca-live-codegen-pipeline';
            for (const [index, label] of stages.entries()) {
                const stage = document.createElement('span');
                stage.className = 'rumoca-live-codegen-stage';
                stage.textContent = label;
                pipeline.appendChild(stage);
                if (index + 1 < stages.length) {
                    const arrow = document.createElement('span');
                    arrow.className = 'rumoca-live-codegen-arrow';
                    arrow.textContent = '→';
                    pipeline.appendChild(arrow);
                }
            }
            shell.appendChild(pipeline);
        }

        function appendCodegenFile(shell, file, index, target) {
            const path = trimMaybeString(file.path) || `file-${index + 1}`;
            const content = String(file.content ?? '');
            const language = codegenLanguageForPath(path);
            const details = document.createElement('details');
            details.open = index === 0;
            const summary = document.createElement('summary');
            const summaryMain = document.createElement('span');
            summaryMain.className = 'rumoca-live-codegen-summary-main';
            const stage = document.createElement('span');
            stage.className = 'rumoca-live-codegen-kind';
            stage.textContent = codegenStageLabel(path);
            const name = document.createElement('span');
            name.className = 'rumoca-live-codegen-name';
            name.textContent = path;
            summaryMain.append(stage, name);
            summary.appendChild(summaryMain);
            details.appendChild(summary);
            shell.appendChild(details);
            if (monaco) {
                const host = document.createElement('div');
                host.className = 'rumoca-live-codegen-editor';
                details.appendChild(host);
                const generatedEditor = createMonacoEditor(
                    monaco,
                    host,
                    content,
                    language,
                    {
                        maxLines: language === 'galec' ? 34 : MAX_EDITOR_LINES,
                        readOnly: language !== 'galec',
                    },
                );
                widget.generatedEditors.push(generatedEditor);
                details.addEventListener('toggle', () => {
                    if (details.open) {
                        generatedEditor.layout?.();
                    }
                });
                if (language === 'galec') {
                    activateGalecEditorLanguageServices(monaco, generatedEditor, path);
                    const actions = document.createElement('span');
                    actions.className = 'rumoca-live-codegen-actions';
                    const generateCButton = document.createElement('button');
                    generateCButton.type = 'button';
                    generateCButton.className = 'rumoca-live-button rumoca-live-codegen-action';
                    generateCButton.textContent = 'Generate C/H';
                    generateCButton.title = 'Generate C header/source from the current GALEC .alg editor text';
                    generateCButton.addEventListener('click', (event) => {
                        event.preventDefault();
                        event.stopPropagation();
                        void generateCFromAlg(generatedEditor, path, target, generateCButton);
                    });
                    actions.appendChild(generateCButton);
                    summary.appendChild(actions);
                }
            } else {
                const pre = document.createElement('pre');
                pre.className = 'rumoca-live-dae rumoca-live-codegen-pre';
                pre.textContent = content;
                details.appendChild(pre);
            }
        }

        function renderCodegenResult(files, target) {
            clearGeneratedEditors();
            const shell = document.createElement('div');
            shell.className = 'rumoca-live-codegen';
            output.replaceChildren(shell);
            output.hidden = false;
            appendCodegenPipeline(shell, files);
            files.forEach((file, index) => appendCodegenFile(shell, file, index, target));
            const hasOnlyAlg = files.length === 1
                && String(files[0]?.path || '').toLowerCase().endsWith('.alg');
            widget.setStatus(hasOnlyAlg
                ? 'Generated GALEC .alg; use Generate C/H in the .alg panel for the next step'
                : `Generated ${files.length} ${target} file(s)`);
        }

        runBtn.addEventListener('click', () => {
            if (isCodegenScenario()) {
                return withWasm('codegen', 'Generating code…', runCodegenScenario);
            }
            if (widget.busy) {
                return;
            }
            stopInteractiveRunner();
            return withWasm('simulate', 'Compiling & simulating…', async (wasm, source, model, signal) => {
            const sim = scenarioConfig?.sim || {};
            const solver = trimMaybeString(sim.solver).toLowerCase() || solverSelect.value || 'auto';
            const tEnd = Number.isFinite(sim.t_end) ? sim.t_end : 0;
            const dt = Number.isFinite(sim.dt) ? sim.dt : 0;
            if (staticInputName) {
                return renderStaticInput(wasm, source, model, solver, dt, signal);
            }
            if (scenarioWantsInputRuntime(null)) {
                setPhase('Loading 3D viewer and model libraries', null);
                const [interactiveRuntime, THREE, scriptText, sourceRootCacheUrl] = await Promise.all([
                    loadInteractiveRuntime(), loadThreeModule(), scenarioInteractiveScript(),
                    widget.sourceRootCacheUrl(wasm),
                ]);
                throwIfAborted(signal);
                const shell = document.createElement('div');
                shell.className = 'rumoca-live-interactive';
                const host = document.createElement('div');
                host.className = 'rumoca-live-interactive-host';
                const help = document.createElement('div');
                help.className = 'rumoca-live-interactive-help';
                const keyboardHelp = Array.isArray(scenarioConfig?.viewer?.controls?.keyboard)
                    ? scenarioConfig.viewer.controls.keyboard
                        .map((control) => {
                            const keys = trimMaybeString(control?.keys);
                            const action = trimMaybeString(control?.action);
                            return keys && action ? `${keys}: ${action}` : '';
                        })
                        .filter(Boolean)
                        .join(', ')
                    : '';
                help.textContent = window.matchMedia?.('(pointer: coarse)').matches
                    ? 'Use the on-screen thumb sticks and buttons; they follow the gamepad bindings of this scenario.'
                    : `Click the scene to use its mouse and keyboard controls${keyboardHelp ? ` (${keyboardHelp})` : ''}. Move to orbit/tilt, middle or right drag to pan, wheel to zoom, and click outside or press Esc to release.`;
                shell.append(host, help);
                output.replaceChildren(shell);
                output.hidden = false;
                setPhase('Loading model libraries', null);
                const paintPhase = async (label) => {
                    setPhase(label, null);
                    await new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));
                    throwIfAborted(signal);
                };
                const runner = await interactiveRuntime.createInteractiveSimulation({
                    wasm,
                    THREE,
                    source,
                    modelName: model,
                    config: scenarioConfig,
                    sourceRootCacheUrl,
                    container: host,
                    scriptText,
                    assetBaseUrl: scenarioAssetBaseUrl(),
                    prebuiltUrl: liveDirectives.prebuilt && source === originalSource
                        && JSON.stringify(scenarioConfig) === JSON.stringify(initialScenarioConfig) ? scenarioRelativeUrl(liveDirectives.prebuilt) : '',
                    onPreparePhase: paintPhase,
                    onStatus: (text) => widget.busy ? setPhase(text, null) : widget.setStatus(text),
                });
                if (signal.aborted) {
                    runner?.dispose?.();
                    throw makeAbortError();
                }
                widget.interactiveRunner = runner;
                widget.interactiveRunner.start();
                widget.setStatus('Interactive simulation running');
                return;
            }
            const sourceRootCacheUrl = await widget.sourceRootCacheUrl(wasm);
            setPhase('Preparing solver and compiling model', null);
            throwIfAborted(signal);
            if (widget.liveInputsEnabled()) {
                const liveSource = enableLiveInputModelSource(source);
                if (typeof wasm.prepare_gpu_simulation !== 'function') {
                    throw new Error('Interactive timing metadata needs prepare_gpu_simulation in this WASM build.');
                }
                const gpu = await loadGpuDriver();
                if (!gpu || typeof gpu.probeGpu !== 'function') {
                    throw new Error(
                        'Interactive airfoil stepping needs the WebGPU driver; '
                        + 'rebuild the package or use the non-interactive path.'
                    );
                }
                const adapter = await gpu.probeGpu();
                setPhase('Preparing interactive GPU session', null);
                const prep = JSON.parse(await runHeavy(
                    'prepare_gpu',
                    { source: liveSource, model, sourceRootCacheUrl },
                    async () => {
                        const runtime = await loadRuntimeDriver();
                        return runtime.prepareGpuSimulationWithRuntime({
                            wasm,
                            source: liveSource,
                            modelName: model,
                            sourceRootCacheUrl,
                        });
                    },
                    signal
                ));
                const variableNames = Array.isArray(prep.state_names)
                    ? prep.state_names.slice()
                    : [];
                if (variableNames.length === 0) {
                    throw new Error('Interactive GPU prep did not expose state names.');
                }
                const t0 = Number(prep.t_start) || 0;
                const outputDt = Number(prep.dt) || 0.05;
                const stepDt = Number(prep.internal_dt) || outputDt;
                const times = [];
                const rows = variableNames.map(() => []);

                let currentY = Array.isArray(prep.y0) ? prep.y0.slice() : [];
                let currentP = Array.isArray(prep.p0) ? prep.p0.slice() : [];
                let overrideKey = null;
                let t = t0;
                let completedSteps = 0;
                const bindings = prep.var_layout?.bindings || {};
                const pIndex = (name) => {
                    const index = bindings[name]?.P?.index;
                    return Number.isSafeInteger(index) ? index : null;
                };
                const pValue = (name, fallback = 0) => {
                    const index = pIndex(name);
                    const value = index === null ? NaN : Number(currentP[index]);
                    return Number.isFinite(value) ? value : fallback;
                };
                const setP = (name, value) => {
                    const index = pIndex(name);
                    if (index !== null && Number.isFinite(value)) {
                        currentP[index] = value;
                    }
                };
                const commandInput = (inputName, overrideName = inputName, fallback = 0) => {
                    const live = Number(widget.liveInputs[inputName]);
                    if (Number.isFinite(live)) {
                        return live;
                    }
                    const override = Number(widget.paramOverrides[overrideName]);
                    if (Number.isFinite(override)) {
                        return override;
                    }
                    return pValue(inputName, fallback);
                };
                const syncLiveInputs = () => {
                    setP('aoa_cmd', commandInput('aoa_cmd', 'aoa', pValue('aoa', 0)));
                    setP('mc', commandInput('mc', 'mc', pValue('mc', pValue('mc0', 0.02))));
                    setP('pc', commandInput('pc', 'pc', pValue('pc', pValue('pc0', 0.4))));
                    setP('tk', commandInput('tk', 'tk', pValue('tk', pValue('tk0', 0.12))));
                };
                const refreshStaticParametersIfNeeded = async () => {
                    const liveInputs = new Set(['aoa', 'aoa_cmd', 'mc', 'pc', 'tk']);
                    const nextKey = JSON.stringify(
                        Object.fromEntries(Object.entries(widget.paramOverrides)
                            .filter(([name]) => !liveInputs.has(name)))
                    );
                    if (nextKey === overrideKey) {
                        return;
                    }
                    overrideKey = nextKey;
                    const updated = JSON.parse(await runHeavy(
                        'update_gpu',
                        { source: liveSource, model, overrides: nextKey },
                        () => wasm.update_gpu_parameters(liveSource, model, nextKey),
                        signal
                    ));
                    currentP = Array.isArray(updated.p0) ? updated.p0.slice() : currentP;
                    if (completedSteps === 0 && Array.isArray(updated.y0)) {
                        currentY = updated.y0.slice();
                    }
                    syncLiveInputs();
                };
                const pushSample = () => {
                    times.push(t);
                    for (let i = 0; i < variableNames.length; i++) {
                        rows[i].push(Number(currentY[i]) || 0);
                    }
                };
                syncLiveInputs();
                await refreshStaticParametersIfNeeded();
                pushSample();
                const liveHost = document.createElement('div');
                liveHost.className = 'rumoca-live-radial';
                output.replaceChildren(liveHost);
                output.hidden = false;
                const livePayload = {
                    names: variableNames,
                    allData: [times, ...rows],
                    nStates: Number(prep.n_states) || 0,
                    simDetails: {
                        actual: {
                            t_start: t0,
                            t_end: t0,
                            points: 1,
                            variables: variableNames.length,
                        },
                        requested: {
                            solver: 'wgsl-ode interactive',
                            t_start: t0,
                            dt: outputDt,
                            internal_dt: stepDt,
                        },
                    },
                };
                const liveAnimations = [];
                if (widget.vizEditor) {
                    await runCustomViz(
                        liveHost,
                        livePayload,
                        times,
                        widget.vizEditor.getValue(),
                        widget,
                        { live: true, liveAnimations },
                    );
                } else if (wantsRadialViz) {
                    renderRadialViz(liveHost, times, livePayload);
                }
                let disposed = false;
                let timer = null;
                const runner = {
                    dispose() {
                        disposed = true;
                        if (timer !== null) {
                            clearTimeout(timer);
                            timer = null;
                        }
                    },
                };
                widget.interactiveRunner = runner;
                let nextTickWall = performance.now();
                const redrawLive = () => {
                    const frame = times.length - 1;
                    for (const anim of liveAnimations) {
                        anim.redraw(frame);
                    }
                    livePayload.simDetails.actual.t_end = times[frame];
                    livePayload.simDetails.actual.points = times.length;
                    widget.setStatus(
                        `Interactive t = ${times[frame].toFixed(2)} s`
                        + ` · ${completedSteps} steps`
                    );
                };
                const scheduleTick = () => {
                    const delay = Math.max(0, nextTickWall - performance.now());
                    timer = setTimeout(tick, delay);
                };
                const tick = async () => {
                    if (disposed) {
                        return;
                    }
                    try {
                        if (signal.aborted) {
                            throw makeAbortError();
                        }
                        await refreshStaticParametersIfNeeded();
                        syncLiveInputs();
                        const intervalPrep = {
                            ...prep,
                            y0: currentY,
                            p0: currentP,
                            t_start: t,
                            t_end: t + outputDt,
                            dt: outputDt,
                            internal_dt: stepDt,
                        };
                        const result = await gpu.runGpuSimulation(
                            adapter,
                            intervalPrep,
                            () => {},
                            widget.gpu || (widget.gpu = {}),
                            { signal },
                        );
                        const allData = result.payload?.allData || [];
                        const frameCount = Array.isArray(allData[0]) ? allData[0].length : 0;
                        if (frameCount < 2) {
                            throw new Error('Interactive GPU interval produced no output sample.');
                        }
                        const last = frameCount - 1;
                        t = Number(allData[0][last]) || (t + outputDt);
                        currentY = variableNames.map((_, index) => Number(allData[index + 1]?.[last]) || 0);
                        completedSteps += Math.max(1, Math.round(outputDt / stepDt));
                        pushSample();
                        redrawLive();
                        if (!disposed) {
                            nextTickWall = Math.max(
                                nextTickWall + outputDt * 1000,
                                performance.now(),
                            );
                            scheduleTick();
                        }
                    } catch (error) {
                        runner.dispose();
                        if (isAbortError(error)) {
                            widget.setStatus('Stopped');
                        } else {
                            showError(error);
                        }
                    }
                };
                redrawLive();
                scheduleTick();
                widget.setStatus('Interactive simulation running');
                return;
            }
            // The scenario's authored atol/rtol; unset ones stay unset, so the
            // experiment annotation's tolerance, else the default, applies.
            const tolerances = {};
            for (const name of ['atol', 'rtol']) {
                const value = scenarioConfig?.sim?.[name];
                if (value !== undefined && value !== null) tolerances[name] = value;
            }
            if (!gpuCheck.disabled && gpuCheck.checked) {
                if (Object.keys(tolerances).length > 0) {
                    throw new Error(
                        'The GPU path takes no atol/rtol, and this scenario sets them; '
                        + 'uncheck GPU to simulate on the CPU (WASM) path.'
                    );
                }
                const gpu = await loadGpuDriver();
                if (!gpu || typeof gpu.probeGpu !== 'function') {
                    throw new Error(
                        'GPU driver (rumoca_gpu.js) not found in this package; '
                        + 'rebuild it (cargo xtask playground build) or uncheck GPU to '
                        + 'simulate on the CPU (WASM) path.'
                    );
                }
                const adapter = await gpu.probeGpu();
                if (typeof wasm.prepare_gpu_simulation !== 'function') {
                    throw new Error(
                        'This WASM build predates the wgsl-ode backend; '
                        + 'rebuild the package (cargo xtask playground build) or '
                        + 'uncheck GPU to simulate on the CPU (WASM) path.'
                    );
                }
                let prep;
                if (widget.gpuPrep && widget.gpuPrep.source === source) {
                    prep = widget.gpuPrep.prep;
                } else {
                    setPhase('Compiling model (Modelica → Solve IR → WGSL)', null);
                    prep = JSON.parse(await runHeavy(
                        'prepare_gpu',
                        { source, model, sourceRootCacheUrl },
                        async () => {
                            const runtime = await loadRuntimeDriver();
                            return runtime.prepareGpuSimulationWithRuntime({
                                wasm,
                                source,
                                modelName: model,
                                sourceRootCacheUrl,
                            });
                        },
                        signal
                    ));
                    widget.gpuPrep = { source, prep };
                }
                if (Object.keys(widget.paramOverrides).length > 0) {
                    // Parameter-only change: re-settle the prepared vectors
                    // in milliseconds instead of re-lowering the model. The
                    // worker keeps the lowered model from the prepare call.
                    setPhase('Updating parameters', null);
                    const overrides = JSON.stringify(widget.paramOverrides);
                    const updated = JSON.parse(await runHeavy(
                        'update_gpu',
                        { source, model, overrides },
                        () => wasm.update_gpu_parameters(source, model, overrides),
                        signal
                    ));
                    prep = { ...prep, y0: updated.y0, p0: updated.p0 };
                }
                // Per-widget GPU program cache: a parameter-only re-run reuses
                // the compiled shader + pipelines and just re-uploads y0/p0.
                widget.gpu = widget.gpu || {};
                const result = await gpu.runGpuSimulation(adapter, prep, setPhase, widget.gpu, { signal });
                throwIfAborted(signal);
                await renderRunResult(result);
                return;
            }
            if (Object.keys(widget.paramOverrides).length > 0) {
                throw new Error(
                    'Parameter sliders drive the GPU fast path; enable the '
                    + 'GPU checkbox, or edit the parameter in the source and '
                    + 're-run on the CPU.'
                );
            }
            if (solver === 'bdf') {
                // The BDF addon runs on the main thread. The main module
                // lowers the model and the addon simulates it. t_end/dt = 0
                // defer to the model's experiment annotation.
                const runtime = await loadRuntimeDriver();
                setPhase('Compiling & simulating (stiff · bdf)', null);
                throwIfAborted(signal);
                const result = await runtime.simulateModelWithRuntime({
                    wasm,
                    pkgBase: resolvedPkgBase,
                    source,
                    modelName: model,
                    tEnd,
                    dt,
                    solver,
                    sourceRootCacheUrl,
                    parameterOverrides: widget.scenarioParameterOverrides(),
                    ...tolerances,
                });
                throwIfAborted(signal);
                await renderRunResult(result);
                return;
            }
            // t_end = 0 / dt = 0 defer to the model's experiment annotation,
            // falling back to runtime defaults. `solver` is "" (auto/annotation)
            // or "rk-like". Runs in a worker so the page stays live.
            const args = { source, model, tEnd, dt, solver, sourceRootCacheUrl,
                parameterOverrides: widget.scenarioParameterOverrides(), ...tolerances };
            const raw = await runHeavy('simulate', args, async () => {
                setPhase('Compiling & simulating', null);
                const runtime = await loadRuntimeDriver();
                return JSON.stringify(await runtime.simulateModelWithRuntime({
                    wasm,
                    pkgBase: resolvedPkgBase,
                    source,
                    modelName: model,
                    tEnd,
                    dt,
                    solver,
                    sourceRootCacheUrl,
                    parameterOverrides: widget.scenarioParameterOverrides(),
                    ...tolerances,
                }));
            }, signal);
            throwIfAborted(signal);
            await renderRunResult(JSON.parse(raw));
            });
        });

        stopBtn.addEventListener('click', () => {
            widget.rerunAfterStop = false;
            const hadActiveRun = !!widget.activeRun;
            stopCurrentRun();
            stopBtn.disabled = true;
            widget.setStatus(hadActiveRun ? 'Stopping…' : 'Stopped');
        });

        async function renderRunResult(result) {
            const payload = result.payload || {};
            const allData = payload.allData || [];
            if (allData.length < 2) {
                throw new Error('Simulation produced no plottable variables.');
            }
            const views = [];
            widget.hideDefaultPlot = false;
            const configuredViews = Array.isArray(scenarioConfig?.plot?.views)
                ? scenarioConfig.plot.views
                : [];
            if (configuredViews.length > 0) {
                widget.hideDefaultPlot = true;
                for (const view of configuredViews) {
                    const type = trimMaybeString(view?.type).toLowerCase() || 'timeseries';
                    if (type === '3d') {
                        const custom = document.createElement('div');
                        custom.className = 'rumoca-live-radial';
                        try {
                            const script = await configuredViewScript(view);
                            if (!script) {
                                throw new Error('3D viewer panel has no script_path.');
                            }
                            await runCustomViz(custom, payload, allData[0], script, widget);
                            views.push(custom);
                        } catch (error) {
                            views.push(visualizationErrorBox(error));
                        }
                        continue;
                    }
                    const plot = document.createElement('div');
                    plot.className = 'rumoca-live-plot';
                    renderPlot(plot, allData[0], pickPlotSeries(payload, Array.isArray(view?.y) ? view.y : []));
                    views.push(plot);
                }
            } else if (widget.vizEditor) {
                const custom = document.createElement('div');
                custom.className = 'rumoca-live-radial';
                try {
                    await runCustomViz(custom, payload, allData[0], widget.vizEditor.getValue(), widget);
                    views.push(custom);
                } catch (error) {
                    views.push(visualizationErrorBox(error));
                }
            } else if (wantsRadialViz) {
                const radial = document.createElement('div');
                radial.className = 'rumoca-live-radial';
                if (renderRadialViz(radial, allData[0], payload)) {
                    views.push(radial);
                }
            }
            if (!widget.hideDefaultPlot) {
                const plot = document.createElement('div');
                plot.className = 'rumoca-live-plot';
                renderPlot(plot, allData[0], pickPlotSeries(payload, widget.plotSeries), widget.plotXLabel);
                views.push(plot);
            }
            output.replaceChildren(...views);
            output.hidden = false;
            widget.setStatus(describeRun(result));
        }

        function visualizationErrorBox(error) {
            const errBox = document.createElement('pre');
            errBox.className = 'rumoca-live-error';
            errBox.textContent = `Visualization script error: ${error.message || error}`;
            return errBox;
        }

        async function configuredViewScript(view) {
            const scriptPath = trimMaybeString(view?.script_path) || trimMaybeString(view?.scriptPath);
            if (!scriptPath) {
                return '';
            }
            const embedded = widget.viewerScriptsByPath.get(scriptPath);
            if (embedded) {
                return embedded;
            }
            const base = scenarioUrl || sourceUrl || window.location.href;
            const response = await fetch(new URL(scriptPath, pageUrl(base)).href);
            if (!response.ok) {
                throw new Error(`${scriptPath}: ${response.status} ${response.statusText}`);
            }
            return response.text();
        }

        daeBtn.addEventListener('click', () => withWasm('dae', 'Compiling to DAE…', async (wasm, source, model, signal) => {
            const sourceRootCacheUrl = await widget.sourceRootCacheUrl(wasm);
            if (sourceRootCacheUrl) {
                setPhase('Loading source-root cache', null);
            }
            const text = await runHeavy('dae', { source, model, sourceRootCacheUrl }, async () => {
                const runtime = await loadRuntimeDriver();
                return runtime.renderDaeTextWithRuntime({
                    wasm,
                    source,
                    modelName: model,
                    sourceRootCacheUrl,
                });
            }, signal);
            throwIfAborted(signal);
            const daeBox = document.createElement('pre');
            daeBox.className = 'rumoca-live-dae';
            daeBox.textContent = text || '(empty render)';
            output.replaceChildren(daeBox);
            output.hidden = false;
            widget.setStatus('Flattened DAE (the form the solver integrates)');
        }));

        resetBtn.addEventListener('click', () => {
            clearGeneratedEditors();
            widget.rerunAfterStop = false;
            if (widget.interactiveRunner && typeof widget.interactiveRunner.reset === 'function') {
                widget.interactiveRunner.reset();
                widget.setStatus('Interactive simulation reset');
                return;
            }
            stopCurrentRun();
            disposeStaticInputSession();
            editor.setValue(originalSource);
            if (widget.vizEditor) {
                widget.vizEditor.reset();
            }
            if (!settingsPanel.hidden) {
                void renderScenarioSettingsFrame().catch(showError);
            }
            output.hidden = true;
            output.replaceChildren();
            widget.setStatus('');
        });

        settingsBtn.addEventListener('click', () => {
            settingsPanel.hidden = !settingsPanel.hidden;
            settingsBtn.setAttribute('aria-expanded', String(!settingsPanel.hidden));
            if (!settingsPanel.hidden && !settingsPanel.firstElementChild) {
                settingsPanel.textContent = 'Loading scenario settings…';
                void renderScenarioSettingsFrame().catch(showError);
            }
        });

        settingsPanel.addEventListener('click', async (event) => {
            const action = event.target?.dataset?.action;
            if (!action || !scenarioConfig) return;
            if (action === 'apply-toml') {
                try {
                    await applyScenarioText(settingsPanel.querySelector('[data-setting="raw"]').value);
                    widget.setStatus('Settings applied from TOML');
                } catch (error) {
                    showError(error);
                    widget.setStatus('Scenario TOML has errors');
                }
                return;
            }
            if (action === 'show-gui') {
                try {
                    await renderScenarioSettingsFrame();
                } catch (error) {
                    showError(error);
                }
            }
        });

        return widget;
    }

    function mountReadOnlyListings(listings) {
        const mount = async (code) => {
            const pre = code.parentElement;
            try {
                const monaco = await loadMonaco();
                const host = document.createElement('div');
                host.className = 'rumoca-live-editor-host rumoca-listing-editor';
                pre.append(host);
                createMonacoEditor(monaco, host, code.textContent.replace(/\n$/, ''), 'modelica', {
                    readOnly: true,
                });
                pre.classList.add('rumoca-readonly-listing');
            } catch (error) {
                pre.querySelector('.rumoca-listing-editor')?.remove();
                console.warn('Could not highlight Modelica listing:', error);
            }
        };
        if (!('IntersectionObserver' in window)) {
            listings.forEach(mount);
            return;
        }
        const observer = new IntersectionObserver((entries) => {
            for (const entry of entries) {
                if (entry.isIntersecting) {
                    observer.unobserve(entry.target);
                    void mount(entry.target);
                }
            }
        }, { rootMargin: '240px' });
        listings.forEach(code => observer.observe(code));
    }

    async function init() {
        const liveBlocks = [...document.querySelectorAll('pre > code')].filter((code) => {
            const cls = code.className || '';
            const isInteractive = cls.includes('language-modelica') && /\binteractive\b/.test(cls);
            const isCodegen = cls.includes('language-modelica') && /\b(?:codegen|galec-codegen)\b/.test(cls);
            const isViz = cls.includes('language-js') && /\brumoca-viz\b/.test(cls);
            return isInteractive || isCodegen || isViz;
        });
        const live = new Set(liveBlocks);
        const listings = [...document.querySelectorAll('pre > code.language-modelica')]
            .filter(code => !live.has(code));
        if (listings.length && !location.pathname.endsWith('/print.html')) {
            mountReadOnlyListings(listings);
        }
        if (liveBlocks.length === 0) {
            return;
        }
        // Start the compiler alongside the editor so a reader's first run can
        // use the same initialized modules as subsequent button presses.
        void loadWasm().catch(() => {});
        void loadSimWorker().catch(() => {});
        let monaco = null;
        try {
            monaco = await loadMonaco();
            void loadWasm().then(registerLanguageServices).catch(() => {});
        } catch (error) {
            console.warn('rumoca-live: Monaco unavailable, using plain editors:', error);
        }
        // Document order pairs each `js,rumoca-viz` script with the
        // interactive widget that precedes it.
        let lastWidget = null;
        for (const code of liveBlocks) {
            const cls = code.className || '';
            if (/\brumoca-viz\b/.test(cls)) {
                if (lastWidget) {
                    lastWidget.vizEditor = buildVizEditor(code, monaco);
                } else {
                    console.warn('rumoca-live: viz script with no preceding interactive block');
                }
            } else {
                lastWidget = buildWidget(code, monaco);
            }
        }
    }

    // Debug/test surface (used by the book smoke tests). runGpuSimulation is a
    // thin wrapper over the lazily-imported packaged GPU driver (rumoca_gpu.js).
    window.rumocaLive = {
        loadWasm,
        runGpuSimulation: async (adapter, prep, onPhase, cache) => {
            const gpu = await loadGpuDriver();
            if (!gpu || typeof gpu.runGpuSimulation !== 'function') {
                throw new Error('GPU driver (rumoca_gpu.js) unavailable in this package.');
            }
            return gpu.runGpuSimulation(adapter, prep, onPhase, cache);
        },
    };

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', init);
    } else {
        init();
    }
})();
