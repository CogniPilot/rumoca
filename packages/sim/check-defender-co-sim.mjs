// Drive two independently packaged Defender components in the browser's FMI
// session host. This fixture owns only the communication clock and membership.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readdir, readFile} from 'node:fs/promises';
import {createServer} from 'node:http';
import {createRequire} from 'node:module';
import {extname, join} from 'node:path';
import {readZip} from './build-runtime.mjs';

const args = process.argv.slice(2);
if (args.length !== 4) {
  throw Error('Usage: node packages/sim/check-defender-co-sim.mjs A.fmu A_RUNTIME B.fmu B_RUNTIME');
}

const hash = bytes => createHash('sha256').update(bytes).digest('hex');
const files = new Map([
  ['/', Buffer.from('<!doctype html><title>Defender co-simulation</title>')],
]);
for (const file of ['fmu-session.mjs', 'vendor/sha256.mjs']) {
  files.set('/' + file, await readFile(new URL('./viewer/' + file, import.meta.url)));
}

const artifacts = [];
for (const [slot, fmu, runtime] of [['a', ...args.slice(0, 2)], ['b', ...args.slice(2)]]) {
  const archive = await readFile(fmu);
  const zipped = readZip(archive);
  for (const name of ['modelDescription.xml', 'terminalsAndIcons/terminalsAndIcons.xml']) {
    const bytes = zipped.get(name);
    assert.ok(bytes, `${fmu} contains ${name}`);
    files.set(`/${slot}/${name}`, bytes);
  }
  for (const entry of await readdir(runtime, {withFileTypes: true})) {
    if (entry.isFile()) files.set(`/${slot}/${entry.name}`, await readFile(join(runtime, entry.name)));
  }
  artifacts.push({slot, sha256: hash(archive)});
}
assert.notEqual(artifacts[0].sha256, artifacts[1].sha256, 'two independent FMU archives');

const mime = {'.mjs': 'text/javascript', '.js': 'text/javascript', '.wasm': 'application/wasm',
  '.json': 'application/json', '.xml': 'application/xml'};
const server = createServer((request, response) => {
  const path = new URL(request.url, 'http://localhost').pathname;
  if (path === '/favicon.ico') return response.writeHead(204).end();
  const file = files.get(path);
  if (!file) return response.writeHead(404).end();
  response.writeHead(200, {'content-type': path === '/' ? 'text/html' :
    (mime[extname(path)] ?? 'application/octet-stream')});
  response.end(file);
});
await new Promise((resolve, reject) => {
  server.once('error', reject);
  server.listen(0, '127.0.0.1', resolve);
});

async function exercise(artifacts) {
  const {openFmuSession, loadFmuIndex, scalarTable} = await import('/fmu-session.mjs');
  const check = (condition, message) => { if (!condition) throw Error(message); };
  const xml = async url => {
    const response = await fetch(url);
    check(response.ok, `Cannot load ${url}: ${response.status}`);
    const document = new DOMParser().parseFromString(await response.text(), 'application/xml');
    check(!document.querySelector('parsererror'), `Invalid XML at ${url}`);
    return document;
  };
  const definitions = await Promise.all(artifacts.map(async ({slot, sha256}) => {
    const base = new URL(`/${slot}/`, location.href);
    const entry = await (await fetch(new URL('manifest.json', base))).json();
    const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256);
    check(index.fmu.sha256 === sha256, `Runtime ${slot} came from the wrong FMU`);
    const document = await xml(new URL('terminalsAndIcons/terminalsAndIcons.xml', base));
    const table = scalarTable(index.variables);
    const terminal = (name, kind, causality) => {
      const node = [...document.querySelectorAll('Terminals > Terminal')]
        .find(node => node.getAttribute('name') === name);
      check(node?.getAttribute('terminalKind') === `org.cognipilot.rumoca.simulation.${kind}`,
        `Missing ${kind} terminal on ${slot}`);
      check(node.getAttribute('matchingRule') === 'plug', `Wrong matching rule for ${kind}`);
      return [...node.children].map(member => {
        const name = member.getAttribute('variableName');
        const scalars = [...table].filter(([, {variable}]) => variable.name === name);
        check(scalars.length && scalars[0][1].variable.causality === causality, `Unbound ${name}`);
        return {member: member.getAttribute('memberName'), type: scalars[0][1].variable.type,
          names: scalars.map(([name]) => name)};
      });
    };
    const commands = terminal('commanded', 'Commanded.v1', 'input').flatMap(member => member.names);
    const rendered = terminal('rendered', 'Rendered.v2', 'output');
    check(commands.length === 3, 'Expected three command values');
    for (const member of ['id', 'meshId', 'nLinks']) {
      check(rendered.find(row => row.member === member)?.type === 'Int64', `Expected Int64 ${member}`);
    }
    const pose = rendered.find(row => row.member === 'pose.r');
    check(pose?.type === 'Float64' && pose.names.length === 3, 'Expected a three-coordinate pose');
    const outputs = rendered.flatMap(member => member.names);
    check(outputs.length === 38, 'Expected all 38 Rendered.v2 scalar values');
    const description = await xml(new URL('modelDescription.xml', base));
    const coSimulation = description.querySelector('CoSimulation');
    check(coSimulation, 'Expected FMI 3 Co-Simulation');
    return {base, index, commands, outputs,
      position: pose.names.map(name => outputs.indexOf(name)),
      nLinks: outputs.indexOf(rendered.find(row => row.member === 'nLinks').names[0]),
      state: {getSet: coSimulation.getAttribute('canGetAndSetFMUState') === 'true',
        serialize: coSimulation.getAttribute('canSerializeFMUState') === 'true'}};
  }));
  check(definitions[0].index.instantiationToken !== definitions[1].index.instantiationToken,
    'Expected independently generated component identities');

  const joined = new Map();
  const requested = [[0.5, 0, 0], [0.3, 0, 0.2]];
  const distance = (a, b) => Math.hypot(...a.map((value, index) => value - b[index]));
  let tick = 0;
  const joinEntity = async id => {
    const entity = definitions[id - 1], base = entity.base.href;
    const startTime = tick * 0.01;
    const session = await openFmuSession({index: entity.index, base, startTime, instanceName: `defender-${id}`});
    joined.set(id, {session, entity, read: session.bind_outputs(JSON.stringify(entity.outputs))});
    check(session.time() === startTime, `Entity ${id} did not initialize at ${startTime}`);
    const write = session.bind_inputs(JSON.stringify(entity.commands));
    session.write_bound(write, Float64Array.from(requested[id - 1]));
  };
  const advance = steps => {
    for (let i = 0; i < steps; i++) {
      tick++;
      for (const id of [...joined.keys()].sort()) joined.get(id).session.advance_to(tick * 0.01);
    }
  };
  const position = id => {
    const {session, entity, read} = joined.get(id);
    const values = session.read_bound(read);
    check(values.every(Number.isFinite), `Nonfinite Rendered value from ${id}`);
    check(values[entity.nLinks] === 4, `Entity ${id} did not report four links through Int64`);
    return entity.position.map(index => values[index]);
  };
  try {
    await joinEntity(2);
    await joinEntity(1);
    const initial = position(2);
    advance(1000);
    const survivor = position(1), departed = position(2);
    check(distance(initial, departed) > 1 && distance(survivor, departed) > 0.1, 'Defenders did not drive independently');
    joined.get(2).session.free();
    joined.delete(2);
    advance(100);
    const beforeRejoin = position(1);
    check(distance(survivor, beforeRejoin) > 0.1, 'The survivor stopped advancing');
    await joinEntity(2);
    const rejoined = position(2);
    check(distance(rejoined, departed) > 1, 'The rejoin did not start a fresh instance');
    advance(1000);
    check(distance(beforeRejoin, position(1)) > 1 && distance(rejoined, position(2)) > 1,
      'Both Defenders must advance after rejoining');
    return {steps: tick, finalTime: tick * 0.01,
      receipts: [...joined.values()].map(({session}) => JSON.parse(session.execution_receipt_json())),
      stateCapabilities: definitions.map(({state}) => state)};
  } finally {
    for (const {session} of joined.values()) session.free();
  }
}

try {
  const playwright = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
  for (const engine of (process.env.SIM_SMOKE_BROWSERS ?? 'chromium,firefox').split(',')) {
    const browser = await playwright[engine].launch();
    try {
      const page = await browser.newPage();
      const errors = [];
      page.on('pageerror', error => errors.push(error.message));
      page.on('console', message => {
        if (message.type() === 'error') errors.push(message.text());
      });
      await page.goto(`http://127.0.0.1:${server.address().port}/`);
      const proof = await page.evaluate(exercise, artifacts);
      assert.deepEqual(errors, []);
      console.log(JSON.stringify({engine, version: browser.version(), ...proof}));
    } finally {
      await browser.close();
    }
  }
} finally {
  server.close();
}
