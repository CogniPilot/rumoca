// Compile the same Scenario files a viewer exports. Run from the repository
// root with MODELICAPATH set to the MSL and ModelicaServices sources.
import assert from 'node:assert/strict';
import {execFile} from 'node:child_process';
import {mkdtempSync, readdirSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {delimiter, join, sep} from 'node:path';
import {promisify} from 'node:util';
import {writeScenario} from './viewer/scenario.mjs';
import {worlds} from './viewer/worlds.mjs';
import {assembleLibrary, builtinSourcePacks} from '../../modelica/packs/assemble-library.mjs';

const [compiler, mode] = process.argv.slice(2);
if (!compiler || (mode && mode !== '--matrix')) {
  throw Error('Usage: node packages/sim/check-ecs-scenarios.mjs RUMOCA [--matrix]');
}
const compile = promisify(execFile);
const missingField = /"String": "this world provides no (air field|water field|water surface|terrain)"/g;
const scratch = mkdtempSync(join(tmpdir(), 'rumoca-ecs-'));
try {
  const library = join(scratch, 'library');
  await assembleLibrary(library, builtinSourcePacks);
  const root = join(library, 'RumPakStd');
  const roots = [library, ...(process.env.MODELICAPATH || '').split(delimiter).filter(Boolean)];
  const placements = Object.values(worlds).flatMap(world =>
    Object.entries(world.entities ?? {}).filter(([id]) => !world.previewOnly?.includes(id))
      .map(([, system]) => [world.model, system]));
  // Include worlds without a picker. The basin's held vessel remains in place.
  placements.push(
    ['RumPakStd.Worlds.AucklandTwistedWindTunnel.World', 'Cubs2'],
    ['RumPakStd.Worlds.McAllisterPark.World', 'Cubs2'],
    ['RumPakStd.Worlds.Farm.World', 'Defender110'],
    [worlds.basin.model, 'Piccard']
  );

  const witnessSystems = new Set(placements.map(([, system]) => system));
  const environments = new Set(placements.map(([model]) => model));
  const variants = new Map();
  for (const path of readdirSync(root, {recursive: true})) {
    const parts = path.split(sep);
    if (parts[0] === 'Entities' && parts.length === 3 && parts.at(-1).endsWith('.mo')) {
      const body = readFileSync(join(root,path),'utf8');
      if (/\bpartial\s+model\b/.test(body) || !/\bextends\s+Rumoca\.Simulation\.Robotics\.PartialSystem\b/.test(body)) continue;
      const name = parts[1];
      if (parts.at(-1) === 'System.mo') assert.ok(witnessSystems.has(name), 'Missing ECS placement for '+name);
      variants.set('RumPakStd.'+parts.join('.').slice(0,-3),name);
    }
    if (parts[0] === 'Worlds' && parts.at(-1) === 'World.mo') {
      assert.ok(environments.has('RumPakStd.' + parts.join('.').slice(0, -3)), 'Missing ECS placement for ' + path);
    }
  }
  const cases = mode === '--matrix'
    ? [...environments].flatMap(model => [...variants].map(([variant,system]) => ({model,variant,system})))
    : placements.map(([model,system]) => ({model,system,variant:'RumPakStd.Entities.'+system+'.System'}));
  async function check({model,system,variant}, directory) {
    const source = join(directory, 'RumocaSimScenario.mo');
    const output = join(directory, 'scenario.flat.json');
    const bindings = new Map([[system, variant]]);
    writeFileSync(source, writeScenario({model, bindings}, system, false, ''));
    await compile(compiler, ['compile', source, ...roots.flatMap(path => ['--source-root', path]),
      '-m', 'RumocaSimScenario', '--emit', 'flat-json', '-o', output], {encoding: 'utf8'});
    const flat = readFileSync(output, 'utf8');
    assert.ok(flat.includes('system.worldData'), 'Scenario does not bind world data');
    const rendered = flat.includes('system.rendered.pose.r') && flat.includes('system.rendered.pose.q');
    if (!mode) assert.ok(rendered, 'Scenario does not export a rendered pose');
    return {rendered,missing: [...new Set([...flat.matchAll(missingField)].map(match => match[1]))]};
  }
  const results = new Array(cases.length);
  let next = 0;
  const workers = mode === '--matrix' ? 6 : 1;
  await Promise.all(Array.from({length:workers},async () => {
    const directory = mkdtempSync(join(scratch,'case-'));
    while (next < cases.length) {
      const i = next++;
      const test = cases[i];
      const label = test.variant + ' in ' + test.model;
      try {
        const {rendered,missing} = await check(test,directory);
        results[i] = {missing};
        console.log(label, missing.length ? 'requires '+missing.join(', ') : rendered ? 'compiled' : 'compiled without a render pose');
      } catch (error) {
        results[i] = {error};
        console.error(label, error.stderr ?? error.message);
      }
    }
  }));
  const failures = results.filter(result => result.error || (!mode && result.missing.length));
  const missing = results.filter(result => result.missing?.length).length;
  console.log(cases.length + ' placements, ' + failures.length + ' failed, '+missing+' with missing world fields');
  if (failures.length) {
    throw Error('Scenario validation failed');
  }
} finally {
  rmSync(scratch, {recursive: true, force: true});
}
