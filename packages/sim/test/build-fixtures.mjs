import {execFileSync, spawn} from 'node:child_process';
import {copyFile, mkdir, mkdtemp, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {createInterface} from 'node:readline';
import {fileURLToPath} from 'node:url';

// Builds what the runtime tests run on, from StandIn.mo beside this file: the
// model as a WebAssembly component archive, and the native simulator's values
// for the same model over the trace the tests repeat.
const [cli, outPath] = process.argv.slice(2);
if (!cli || !outPath) throw new Error('Usage: node packages/sim/test/build-fixtures.mjs RUMOCA_CLI OUT_DIR');
const source = fileURLToPath(new URL('./StandIn.mo', import.meta.url));
const out = resolve(outPath);
await mkdir(out, {recursive: true});

const work = await mkdtemp(join(tmpdir(), 'rumoca-sim-fixture-'));
try {
  execFileSync(cli, ['compile', source, '-m', 'StandIn', '--target', 'fmi-ls-wasm-kernel', '-o', work], {stdio: ['ignore', 'ignore', 'inherit']});
  await copyFile(join(work, 'StandIn.fmu'), join(out, 'StandIn.fmu'));
} finally {
  await rm(work, {recursive: true, force: true});
}

// Five steps of 0.1 s from the initial state, a row of these names at each point. The native
// simulator integrates with a variable step, so it is run at a tight tolerance to serve as a reference.
const names = ['x', 'xs[1]', 'xs[8]'], step = 0.1, steps = 5;
const native = spawn(cli, ['sim', source, '-m', 'StandIn', '--serve-stdio', '--t-end', '1', '--rtol', '1e-12', '--atol', '1e-12'], {stdio: ['pipe', 'pipe', 'inherit']});
const replies = createInterface({input: native.stdout})[Symbol.asyncIterator]();
async function ask(command) {
  native.stdin.write(JSON.stringify(command) + '\n');
  for (;;) {
    const {value, done} = await replies.next();
    if (done) throw new Error('The native simulator ended before answering ' + command.command + '.');
    const reply = JSON.parse(value);
    if (reply.event === 'error' || reply.event === 'fault') throw new Error('Native simulator: ' + value);
    if (reply.event !== 'ready' && reply.event !== 'hello') return reply;
  }
}
const rows = [];
const row = async () => { const {time, values} = await ask({command: 'values', names}); rows.push({time, values}); };
await row();
for (let count = 0; count < steps; count++) {
  await ask({command: 'step', dt: step});
  await row();
}
native.stdin.end(JSON.stringify({command: 'close'}) + '\n');
await writeFile(join(out, 'standin-native-trace.json'), JSON.stringify({model: 'StandIn', step, names, rows}, null, 1) + '\n');
console.log('Fixtures written to ' + out + ': StandIn.fmu and the native trace of ' + rows.length + ' rows.');
