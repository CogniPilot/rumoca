// Bake the immutable heightfield that the Ocean renderer, chart and collision
// diagnostics consume. Its heights come from the same Modelica terrain as contact.
import {spawn} from 'node:child_process';
import {readFile, writeFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {createInterface} from 'node:readline';
import {withBuiltinLibrary} from '../../modelica/packs/assemble-library.mjs';

const [cli, msl] = process.argv.slice(2);
if (!cli || !msl) throw new Error('Usage: node packages/sim/export-island-surface.mjs RUMOCA_CLI MSL_ROOT');
await withBuiltinLibrary(async source => {
  const model = 'RumPakStd.Worlds.Ocean.IslandSurface';
  const child = spawn(resolve(cli), ['sim', resolve(source, 'RumPakStd/Worlds/Ocean/IslandSurface.mo'), '--model', model,
    '--source-root', source, '--source-root', resolve(msl), '--serve-stdio', '--t-end', '100'],
  {stdio: ['pipe', 'pipe', 'inherit']});
  const replies = createInterface({input: child.stdout})[Symbol.asyncIterator]();

  async function ask(command) {
    child.stdin.write(JSON.stringify(command) + '\n');
    for (;;) {
      const {value, done} = await replies.next();
      if (done) throw new Error('The island surface session closed early.');
      const reply = JSON.parse(value);
      if (reply.event === 'hello' || reply.event === 'ready') continue;
      if (reply.event === 'error' || reply.event === 'fault') throw new Error(value);
      return reply;
    }
  }

  try {
    const {values: [east, north, width, height, dx, dy, boulderCount]} = await ask({command: 'values',
      names: ['centerEast', 'centerNorth', 'width', 'height', 'stepEast', 'stepNorth', 'boulderCount']});
    const columns = width / dx, rows = height / dy;
    if (!Number.isInteger(columns) || !Number.isInteger(rows) || columns <= 0 || rows <= 0)
      throw new Error('Island surface dimensions must match the Modelica grid.');
    if (!Number.isInteger(boulderCount) || boulderCount <= 0) throw new Error('Missing Modelica boulder placements.');
    const boulderNames = Array.from({length: boulderCount}, (_, row) =>
      Array.from({length: 13}, (_, column) => `boulders[${row + 1},${column + 1}]`)).flat();
    const {values: boulderValues} = await ask({command: 'values', names: boulderNames});
    if (boulderValues.length !== boulderNames.length || !boulderValues.every(Number.isFinite))
      throw new Error('Incomplete Modelica boulder placements.');
    const boulders = Array.from({length: boulderCount}, (_, row) => boulderValues.slice(row * 13, (row + 1) * 13));
    const samples = [];
    for (let row = 0; row <= rows; row++) {
      const y = row * dy - height / 2;
      const heights = [];
      for (let column = 0; column <= columns; column++) {
        const x = column * dx - width / 2;
        await ask({command: 'set_inputs', inputs: [['east', x], ['north', y]]});
        await ask({command: 'step', dt: 0.001});
        const {values: [value]} = await ask({command: 'values', names: ['elevation']});
        if (!Number.isFinite(value)) throw new Error(`Nonfinite island elevation at ${x}, ${y}`);
        heights.push(Number(value.toFixed(9)));
      }
      samples.push(heights);
    }
    const path = new URL('./viewer/bathymetry.js', import.meta.url);
    const begin = '// BEGIN MODELICA ISLAND SURVEY', end = '// END MODELICA ISLAND SURVEY';
    const text = await readFile(path, 'utf8');
    const start = text.indexOf(begin), finish = text.indexOf(end);
    if (start < 0 || finish <= start) throw new Error('Missing island survey markers.');
    const header = `center:[${east},${north}],width:${width},height:${height},columns:${columns},rows:${rows}`;
    const data = samples.map(row => '  ' + JSON.stringify(row)).join(',\n');
    const rocks = boulders.map(row => '  ' + JSON.stringify(row)).join(',\n');
    await writeFile(path, text.slice(0, start) + `${begin}\nconst islandSurvey={${header},samples:[\n${data}\n]};\n`
      + `const islandBoulders=[\n${rocks}\n];\n` + text.slice(finish));
    console.log(`Baked ${(columns + 1) * (rows + 1)} Modelica island samples.`);
  } finally {
    child.stdin.end(JSON.stringify({command: 'close'}) + '\n');
  }
});
