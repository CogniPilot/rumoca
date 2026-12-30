// SPDX-License-Identifier: Apache-2.0
import {execFileSync} from 'node:child_process';
import {mkdtempSync, rmSync} from 'node:fs';
import {mkdir, mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {dirname, join, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));

// Run the same Modelica compiler as the native build. In CI the Rust tool is
// built once and found on PATH by the Node-only site steps. A caller that built
// it itself names the program.
export function generateViews(directory, {packAssets = false, meshesOnly = false, codegen} = {}) {
  const args = [];
  if (directory) args.push('--output', resolve(directory));
  if (packAssets) args.push('--pack-assets');
  if (meshesOnly) args.push('--meshes-only');
  runCodegen(args, undefined, codegen);
}

export function runCodegen(args, options = {stdio: 'inherit'}, codegen) {
  const config = {cwd: root, ...options};
  try {
    return execFileSync(codegen??'rumoca-lab-codegen', args, config);
  } catch (error) {
    if (error.code !== 'ENOENT'||codegen) throw error;
    return execFileSync('cargo', ['run', '--locked', '-p', 'rumoca-lab-codegen', '--', ...args], config);
  }
}

// The small scene projection is loaded on the main thread. It needs neither
// the numerical player nor a second copy of the solver's WebAssembly module.
export function buildScene(prebuilt) {
  if (prebuilt) return resolve(prebuilt);
  const target = resolve(process.env.CARGO_TARGET_DIR || join(root, 'target/lab-scene'));
  // Cargo shares its build cache. Each caller needs its own wasm-opt output
  // until it has finished importing or staging both generated files.
  const output = mkdtempSync(join(tmpdir(), 'lab-scene-web-'));
  process.once('exit', () => rmSync(output, {recursive: true, force: true}));
  // The docs shell supplies wasm-pack and the wasm32 target. wasm-pack resolves
  // the matching wasm-bindgen CLI from the Lab crate's lockfile.
  execFileSync('wasm-pack', ['build', '--target', 'web', '--release', '--no-typescript',
    '--no-pack', '--out-name', 'rumoca_scene', '--out-dir', output, '--', '--locked',
    '--no-default-features', '--features', 'scene'], {
    cwd: join(root, 'crates/rumoca-lab'), stdio: 'inherit',
    env: {...process.env, CARGO_TARGET_DIR: target},
  });
  return output;
}

async function buildWeather(rustc, destination, projections) {
  if (!destination) throw new Error('Usage: node packages/lab/build-weather-runtime.mjs RUSTC OUTPUT_WASM [PROJECTIONS]');
  const work = projections ? resolve(projections) : await mkdtemp(join(tmpdir(), 'rumoca-weather-runtime-'));
  try {
    generateViews(work);
    await mkdir(dirname(destination), {recursive: true});
    for (const [module, output] of [['weather', destination], ['deck', join(dirname(destination), 'deck.wasm')]]) {
      const wrapper = fileURLToPath(new URL('./' + module + '-evaluator.rs', import.meta.url));
      execFileSync(rustc, ['--edition', '2024', '-O', '--target', 'wasm32-unknown-unknown', '--crate-type', 'cdylib',
        '-C', 'panic=abort', '-C', 'strip=symbols', wrapper, '-o', output],
      {stdio: 'inherit', env: {...process.env, OUT_DIR: work}});
    }
  } finally {
    if (!projections) await rm(work, {recursive: true, force: true});
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  await buildWeather(...process.argv.slice(2));
}
