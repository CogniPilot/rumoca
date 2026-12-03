// The guide's read-only language queries can keep a parsed library across
// chapters. Each library URL gets its own WASM instance and symbol table.
export function editorQuery(rumoca, action, args) {
    let result;
    if (action === 'rumoca.model.parameterMetadata') {
        if (typeof rumoca.model_parameter_metadata !== 'function') {
            throw new Error('model_parameter_metadata missing in this WASM build');
        }
        result = rumoca.model_parameter_metadata(args.source || '', args.modelName || '');
    } else if (action === 'diagnostics') {
        if (typeof rumoca.lsp_diagnostics !== 'function') {
            throw new Error('lsp_diagnostics missing in this WASM build');
        }
        result = rumoca.lsp_diagnostics(args.source || '');
    } else if (action === 'completion') {
        if (typeof rumoca.lsp_completion !== 'function') {
            throw new Error('lsp_completion missing in this WASM build');
        }
        result = rumoca.lsp_completion(
            args.source || '',
            args.line || 0,
            args.character || 0
        );
    } else if (action === 'hover') {
        if (typeof rumoca.lsp_hover !== 'function') {
            throw new Error('lsp_hover missing in this WASM build');
        }
        result = rumoca.lsp_hover(
            args.source || '',
            args.line || 0,
            args.character || 0
        );
    } else {
        throw new Error('unknown action ' + action);
    }
    return result;
}

if (typeof SharedWorkerGlobalScope !== 'undefined' && self instanceof SharedWorkerGlobalScope) {
    const params = new URL(self.location.href).searchParams;
    const base = params.get('pkg');
    const ready = (async () => {
        const wasm = await import(new URL('rumoca_bind_wasm.js', base));
        const runtime = await import(new URL('rumoca_runtime.js', base));
        await wasm.default();
        await runtime.ensureParsedSourceRootCache(wasm, params.get('library'));
        return wasm;
    })();
    self.onconnect = ({ ports: [port] }) => {
        port.onmessage = async ({ data: { id, action, args } }) => {
            try {
                const result = editorQuery(await ready, action, args);
                port.postMessage({ id, result, ok: true });
            } catch (error) {
                port.postMessage({ id, error: String(error), ok: false });
            }
        };
    };
}
