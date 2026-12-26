let library;
let compiler;

async function loadLanguageService() {
    const response = await fetch(new URL("runtime.json", import.meta.url));
    if (!response.ok) throw new Error("Rumoca language-service configuration is unavailable");
    const { module } = await response.json();
    const url = new URL(module, import.meta.url);
    const rumoca = await import(url);
    const wasm = new URL("rumoca_bind_wasm_bg.wasm", url);
    const packed = await fetch(wasm.href + ".gz");
    if (packed.ok) {
        const data = packed.body.pipeThrough(new DecompressionStream("gzip"));
        await rumoca.default({ module_or_path: new Response(data, {
            headers: { "Content-Type": "application/wasm" },
        }) });
    } else {
        await rumoca.default({ module_or_path: wasm });
    }
    await rumoca.wasm_init(0);
    return rumoca;
}

async function complete(rumoca, source, line, column) {
    library ??= fetch(new URL("../jupyterlite/files/F16Lab.mo", import.meta.url))
        .then((response) => response.ok ? response.text() : "");
    const base = await library;
    return rumoca.lsp_completion(base + "\n" + source, line + base.split("\n").length, column);
}

self.onmessage = async ({ data: { id, task, source, line, column } }) => {
    try {
        compiler ??= loadLanguageService();
        const rumoca = await compiler;
        const json = task === "diagnostics"
            ? rumoca.lsp_diagnostics(source)
            : await complete(rumoca, source, line, column);
        self.postMessage({ id, result: JSON.parse(json) });
    } catch (error) {
        self.postMessage({ id, error: String(error) });
    }
};
