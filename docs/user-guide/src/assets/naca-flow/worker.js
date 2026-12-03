// SPDX-License-Identifier: Apache-2.0
// Integrate each fixed geometry until the maximum absolute PDE residual settles.
const kernel = fetch(new URL('flow.wasm', import.meta.url)).then(async response => {
    if (!response.ok) throw Error('Unable to load the airfoil solver');
    return (await WebAssembly.instantiate(await response.arrayBuffer())).instance.exports;
});
self.onmessage = async ({data: shapes}) => {
    try {
        const f = await kernel;
        for (let i = 0; i < shapes.length; ++i) {
            f.configure(...shapes[i], i === 0);
            let residual, steps = 0, settled = 0;
            do {
                residual = f.advance(200);
                steps += 200;
                settled = residual < 0.001 ? settled + 1 : 0;
            } while (settled < 3 && steps < 24000 && Number.isFinite(residual));
            if (settled < 3) throw Error('Flow did not settle for design ' + (i+1));
            const nx = f.width(), ny = f.height();
            const values = Float32Array.from(new Float64Array(f.memory.buffer, f.values(), nx*ny*3));
            self.postMessage({i, nx, ny, values, residual}, [values.buffer]);
        }
    } catch (e) { self.postMessage({error:e.message}); }
};
