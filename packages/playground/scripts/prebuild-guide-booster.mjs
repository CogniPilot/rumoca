// Stage the guide's authored example with the same WASM compiler shipped beside it.
import { readFile, writeFile, readdir } from 'node:fs/promises';
import { resolve, join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { gzipSync } from 'node:zlib';

const [pkg, book] = process.argv.slice(2);
if (!pkg || !book) throw new Error('Expected a FullWeb WASM package directory and a built user guide');
const wasm = await import(pathToFileURL(resolve(pkg, 'rumoca_bind_wasm.js')));
wasm.initSync({ module: await readFile(join(pkg, 'rumoca_bind_wasm_bg.wasm')) });

const library = 'modelica/Rumoca';
const sources = {};
for (const directory of ['LieGroups', 'LinearAlgebra', 'Optimization', 'MultiBodyLie', 'Collision']) {
    const files = await readdir(join(library, directory), { recursive: true });
    for (const file of files.filter(file => file.endsWith('.mo')).sort()) {
        const path = join(library, directory, file);
        sources[path] = await readFile(path, 'utf8');
    }
}
sources[library + '/package.mo'] = await readFile(library + '/package.mo', 'utf8');
const scenario = join(book, 'repo-examples/interactive/reusable_booster');
const source = (await readFile(join(scenario, 'ReusableBoosterLanding.mo'), 'utf8')).replace(/\n$/, '');
const workspace = JSON.stringify(sources);
const artifact = wasm.export_prebuilt_artifact(source, 'ReusableBoosterLanding', workspace);
// Preserve both Rust JSON strings byte-for-byte, including integer identifiers.
await writeFile(join(scenario, 'landing.dae.json.gz'), gzipSync(JSON.stringify({ workspace, artifact })));
