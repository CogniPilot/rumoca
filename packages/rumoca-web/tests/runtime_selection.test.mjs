import test from 'node:test';
import assert from 'node:assert/strict';
import {clearParsedSourceRootCache,ensureParsedSourceRootCache,simulateModelWithRuntime} from '../runtime/rumoca_runtime.js';
import {gzipSync} from 'node:zlib';

test('clearing cache retires an in-flight request and allows reloading the same URL', async () => {
    const oldFetch = globalThis.fetch;
    const calls = [];
    const wasm = {
        clear_source_root_cache(){calls.push('clear');},
        merge_parsed_source_roots_binary(data){calls.push(data[0]);},
    };
    try {
        let release;
        globalThis.fetch = () => new Promise(resolve => {release = resolve;});
        const stale = ensureParsedSourceRootCache(wasm,'a.gz');
        clearParsedSourceRootCache(wasm);
        release(new Response(gzipSync(Buffer.from([1]))));
        await assert.rejects(stale,/selection changed/);
        globalThis.fetch = async () => new Response(gzipSync(Buffer.from([2])));
        await ensureParsedSourceRootCache(wasm,'a.gz');
        await ensureParsedSourceRootCache(wasm,'a.gz');
        assert.deepEqual(calls,['clear',2]);
    } finally { globalThis.fetch = oldFetch; }
});

test('route the validated solver and reject unknown requests before dispatch', async () => {
    const wasm = {
        canonical_simulation_solver(name) {
            if (name === 'garbage') throw new Error('unknown solver');
            return name === 'RK_Like' ? 'rk-like' : name;
        },
        simulate_model_with_options(_src,_model,options){return options;},
    };
    for (const [solver,expected] of [['fixed-step','fixed-step'],['velimplicit','velimplicit'],['RK_Like','rk-like']]) {
        const got = await simulateModelWithRuntime({wasm,solver,atol:1e-8,rtol:1e-7});
        assert.deepEqual(got,{solver:expected,atol:1e-8,rtol:1e-7,dt:0,t_end:0});
    }
    await assert.rejects(simulateModelWithRuntime({wasm,solver:'garbage'}), /unknown solver/);
    await assert.rejects(simulateModelWithRuntime({wasm,atol:NaN}),/Invalid simulation/);
});

test('the Rust override decoder receives serialized and malformed requests intact', async () => {
    const received = [];
    const wasm = {
        simulate_model(_source, _model, _t, _dt, _solver, overrides) {
            received.push(overrides);
            return '{}';
        },
    };
    for (const parameterOverrides of [{p:3}, '{"p":3}', 'invalid', false, 0]) {
        await simulateModelWithRuntime({wasm,source:'model M end M;',modelName:'M',parameterOverrides});
    }
    assert.deepEqual(received, ['{"p":3}', '{"p":3}', 'invalid', 'false', '0']);
});
