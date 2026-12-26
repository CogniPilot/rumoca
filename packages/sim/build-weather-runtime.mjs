import {execFileSync} from 'node:child_process';
import {mkdir, mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {dirname, join, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const [compiler, library, clang, destination] = process.argv.slice(2);
if (!destination) throw new Error('Usage: node packages/sim/build-weather-runtime.mjs COMPILER LIBRARY_ROOT WASI_CLANG OUTPUT_WASM');
const work = await mkdtemp(join(tmpdir(), 'rumoca-weather-runtime-'));
try {
  execFileSync(compiler, ['compile', join(library, 'Rumoca/package.mo'), '--source-root', resolve(library),
    '-m', 'Rumoca.Weather.Sample', '--target', 'c-ode', '-o', work], {stdio: 'inherit'});
  await mkdir(dirname(destination), {recursive: true});
  const wrapper = fileURLToPath(new URL('./weather-evaluator.c', import.meta.url));
  execFileSync(clang, ['-O3', '-nostartfiles', '-Wl,--no-entry', '-Wl,--export-memory',
    '-I', work, wrapper, join(work, 'Rumoca_Weather_Sample_ode.c'), '-lm', '-o', destination], {stdio: 'inherit'});
} finally {
  await rm(work, {recursive: true, force: true});
}
