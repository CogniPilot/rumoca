import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {readFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join, resolve} from 'node:path';
import {createInterface} from 'node:readline';
import {fileURLToPath, pathToFileURL} from 'node:url';

// Drives the City Defender through one scripted drive twice, at the same step:
// once in the built WebAssembly component through the session host a page
// uses, and once in the native simulator. Every output is compared at every
// step. With a SIM_URL the component runs in headless Chromium from the served
// files; without one it runs here from the build directory.
const [cli, librarySource, runtimePath, trial] = process.argv.slice(2);
if (!cli || !librarySource || !runtimePath) {
  throw new Error('Usage: node packages/lab/check-runtime.mjs RUMOCA_CLI MODELICA_SOURCE_ROOT RUNTIME_BUILD [SIM_URL]');
}
const model = 'RumPakStd.Worlds.City.DefenderDrive';
const plan = {
  step: 0.02,
  inputs: ['sceneWindEast', 'sceneWindNorth', 'sceneSeaState', 'drive', 'brake', 'steering', 'boost', 'reverseRequest'],
  // Duration and driver inputs. Both hosts run in the same wind and sea state.
  drive: [
    [3, [0.8, 0, 0, 0, 0]],
    [2, [0.5, 0, 0.6, 0, 0]],
    [1.5, [1, 0, -0.4, 1, 0]],
    [3, [0, 1, 0, 0, 0]],
    [3, [0.5, 0, 0.3, 0, 1]],
  ].map(([seconds, controls]) => [seconds, [3, -1, 0.45, ...controls]]),
  // The drive's own outputs, and everything its Render System gives the page
  // (rendered.mjs), wherever the world puts it.
  outputs: '^(chassisENU|wheelsENU|attitude|wheelSteer|wheelSpin|tireSlipRatio|tireSlipAngle)\\[|^(speed|engineRPM|gear|braking|tireSlipSpeed|tireSqueal|engineStarts|suspensionBottomOuts|northSouthSignal|eastWestSignal)$'
    + '|(^|\\.)render\\.(id|meshId|pose|nLinks|linkPose)\\[',
};
// How far the two runs may differ, per output family, with the unit. The
// Defender advances in sampled steps of its own and has no continuous state,
// so neither run integrates anything and they agree to rounding: the largest
// difference measured over this drive is 7e-15 m. A model with continuous
// states would agree only to the integrators' error.
const tolerance = [
  [/^chassisENU\[/, 1e-9, 'm'],
  [/^wheelsENU\[/, 1e-9, 'm'],
  [/^attitude\[/, 1e-9, 'rad'],
  [/^wheelSteer\[/, 1e-9, 'rad'],
  [/^wheelSpin\[/, 1e-9, 'rad'],
  [/^tireSqueal$/, 1e-9, ''],
  [/^tireSlipRatio\[/, 1e-9, ''],
  [/^tireSlipAngle\[/, 1e-9, 'rad'],
  [/^(speed|tireSlipSpeed)$/, 1e-9, 'm/s'],
  [/^engineRPM$/, 1e-6, 'rev/min'],
  [/^(gear|braking|engineStarts|suspensionBottomOuts|northSouthSignal|eastWestSignal)$/, 0, ''],
  // The Render System's rows: positions in metres, quaternions unitless, ids and counts exact.
  [/render\.pose\[\d+,[123]\]$/, 1e-9, 'm'],
  [/render\.pose\[\d+,[4567]\]$/, 1e-9, ''],
  [/render\.linkPose\[\d+,\d+,[123]\]$/, 1e-9, 'm'],
  [/render\.linkPose\[\d+,\d+,[4567]\]$/, 1e-9, ''],
  [/render\.(id|meshId|nLinks)\[/, 0, ''],
];

// Runs the drive in the component and returns the output names with their
// values after every step. It runs unchanged in a page and here: it is given
// the address of the session host and of the runtime, and how to fetch.
async function componentRun(hostAddress, runtimeBase, {step, inputs, drive, outputs}, fetchFile = fetch) {
  const {loadFmuIndex, openFmuSession} = await import(hostAddress);
  const entry = await (await fetchFile(new URL('manifest.json', runtimeBase))).json();
  const index = await loadFmuIndex(new URL(entry.index, runtimeBase).href, entry.sha256, {fetch: fetchFile});
  const quiet = {log() {}, warn() {}, error() {}};
  const session = await openFmuSession({index, base: runtimeBase, fetch: fetchFile, instanceName: 'check', console: quiet});
  try {
    const names = JSON.parse(session.variable_names()).filter(name => new RegExp(outputs).test(name));
    const written = session.bind_inputs(JSON.stringify(inputs)), read = session.bind_outputs(JSON.stringify(names));
    const frames = [];
    for (const [seconds, values] of drive) {
      for (let count = Math.round(seconds / step); count > 0; count--) {
        session.write_bound(written, Float64Array.from(values));
        session.step(step);
        frames.push([session.time(), ...session.read_bound(read)]);
      }
    }
    return {model: index.modelName, inputNames: JSON.parse(session.input_names()), names, frames};
  } finally {
    session.free();
  }
}

let component, where;
if (trial) {
  const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
  const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
  try {
    const page = await (await browser.newContext({ignoreHTTPSErrors: true})).newPage();
    // The address and the served modules are all this check needs, not the page's own content.
    await page.route(url => /\/$/.test(url.pathname), route => route.fulfill({contentType: 'text/html', body: '<title>Runtime check</title>'}));
    await page.goto(trial);
    component = await page.evaluate('(' + componentRun + ')("./fmu-session.mjs", new URL("./runtime/", location.href).href, ' + JSON.stringify(plan) + ')');
    where = 'in Chromium';
  } finally {
    await browser.close();
  }
} else {
  const fileFetch = async url => {
    const bytes = await readFile(fileURLToPath(url));
    return new Response(bytes, {headers: {'content-length': String(bytes.length)}});
  };
  component = await componentRun(new URL('./viewer/fmu-session.mjs', import.meta.url).href, pathToFileURL(resolve(runtimePath) + '/').href, plan, fileFetch);
  where = 'under node';
}
const {names, frames} = component;
assert.equal(component.model, model.replaceAll('.', '_'));
assert.deepEqual(component.inputNames.filter(name=>!name.startsWith('placedObstacles[')), plan.inputs,
  'the runtime takes the three world weather inputs and five driver inputs');
assert.ok(component.inputNames.includes('placedObstacles[1,7]'), 'the runtime accepts world-space placement boxes');
const renderNames = names.filter(name => /render\./.test(name));
assert.equal(names.length - renderNames.length, 3 + 3 + 12 + 4 + 2 + 4 + 4 + 8 + 2, 'the runtime has the drive outputs and the two signal aspects');
// The Defender is one entity with four wheels and two gauges: id, meshId, pose[7], nLinks and linkPose[6,7].
assert.equal(renderNames.length, 1 + 1 + 7 + 1 + 6 * 7, 'the runtime renders the Defender, its wheels and dash needles: ' + renderNames.length);
assert.ok(names.every(name => tolerance.some(([pattern]) => pattern.test(name))), 'every output has a tolerance');

function gaugeAngle(root, needle) {
  const [w, x, y, z] = root;
  const [rw, rx, ry, rz] = needle;
  return 2 * Math.atan2(w * rx - x * rw - y * rz + z * ry, w * rw + x * rx + y * ry + z * rz);
}

const coordinates = [4, 5, 6, 7];
const bodyQuat = coordinates.map(k => names.indexOf(`render.pose[1,${k}]`));
const gaugeQuat = [5, 6].map(link => coordinates.map(k => names.indexOf(`render.linkPose[1,${link},${k}]`)));
const gaugeInputs = [names.indexOf('speed'), names.indexOf('engineRPM')];
const gaugeMaximum = [150 * .44704, 7000];
for (const [, ...values] of frames) {
  const body = bodyQuat.map(index => values[index]);
  gaugeQuat.forEach((indices, gauge) => {
    const reading = Math.abs(values[gaugeInputs[gauge]]);
    const expected = .75 * Math.PI * (2 * Math.min(1, reading / gaugeMaximum[gauge]) - 1);
    const actual = gaugeAngle(body, indices.map(index => values[index]));
    assert.ok(Math.abs(actual - expected) < 1e-9, 'the published dash needle follows its drive output');
  });
}

// The native simulator, one session over standard input and output.
const native = spawn(cli, ['sim', join(librarySource, 'Rumoca/package.mo'), '--source-root', librarySource, '-m', model,
  '--serve-stdio', '--t-end', '20'], {stdio: ['pipe', 'pipe', 'inherit']});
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

const worst = new Map(names.map(name => [name, 0]));
const speedAt = names.indexOf('speed'), headingAt = names.indexOf('attitude[1]');
let at = 0, travelled = 0, reversed = false, turned = 0;
try {
  for (const [seconds, values] of plan.drive) {
    for (let count = Math.round(seconds / plan.step); count > 0; count--) {
      await ask({command: 'set_inputs', inputs: plan.inputs.map((name, input) => [name, values[input]])});
      await ask({command: 'step', dt: plan.step});
      const there = await ask({command: 'values', names});
      const [time, ...here] = frames[at++];
      assert.ok(Math.abs(there.time - time) < 1e-9, 'both runs are at the same time');
      names.forEach((name, output) => {
        assert.ok(Number.isFinite(here[output]) && Number.isFinite(there.values[output]), name + ' is finite in both runs');
        worst.set(name, Math.max(worst.get(name), Math.abs(here[output] - there.values[output])));
      });
      travelled += Math.abs(here[speedAt]) * plan.step;
      reversed ||= here[speedAt] < -0.5;
      turned = Math.max(turned, Math.abs(here[headingAt]));
    }
  }
} finally {
  native.stdin.end(JSON.stringify({command: 'close'}) + '\n');
}
assert.equal(at, frames.length, 'both runs took the same number of steps');

// The drive did something worth comparing.
assert.ok(travelled > 30, 'the vehicle travelled, ' + travelled.toFixed(1) + ' m');
assert.ok(reversed, 'the vehicle reversed after stopping');
assert.ok(turned > 0.3, 'the vehicle turned, ' + turned.toFixed(2) + ' rad');
const families = tolerance.map(([pattern, limit, unit]) => {
  const members = names.filter(name => pattern.test(name));
  assert.ok(members.length, 'the runtime has outputs matching ' + pattern);
  const found = Math.max(...members.map(name => worst.get(name)));
  return {limit, unit, found, name: members.find(name => worst.get(name) === found)};
});
for (const {limit, unit, found, name} of families) {
  assert.ok(found <= limit, name + ' differs by ' + found + ' ' + unit + ', more than ' + limit);
}
console.log('Runtime passed ' + where + ': ' + at + ' steps of ' + plan.step + ' s, ' + travelled.toFixed(1) + ' m driven; ' + names.length
  + ' outputs agree with the native simulator. Largest differences: '
  + families.map(({found, unit, name}) => name + ' ' + found.toPrecision(2) + (unit ? ' ' + unit : '')).join(', ') + '.');
