// Compile the same Scenario files a viewer exports. Run from the repository
// root with MODELICAPATH set to the MSL and ModelicaServices sources.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {mkdtempSync, readdirSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {delimiter, join, sep} from 'node:path';
import {writeScenario} from './viewer/scenario.mjs';
import {worlds} from './viewer/worlds.mjs';
import {assembleLibrary, builtinSourcePacks} from '../../content/assemble-library.mjs';

const compiler = process.argv[2];
if (!compiler) throw Error('Usage: node packages/sim/check-ecs-scenarios.mjs RUMOCA');
const scratch = mkdtempSync(join(tmpdir(), 'rumoca-ecs-'));
try {
  await assembleLibrary(join(scratch, 'library'), [...builtinSourcePacks, 'content/worlds/Outdoor/coastal-drive/source-pack.json']);
  const root = join(scratch, 'library', 'Rumoca');
  const roots = [root, ...(process.env.MODELICAPATH || '').split(delimiter).filter(Boolean)];
  const placements = Object.values(worlds).flatMap(world =>
    Object.values(world.entities ?? {}).map(system => [world.model, system]));
  // Include worlds without a picker. The basin's held vessel remains in place.
  placements.push(
    ['Rumoca.Worlds.AucklandTwistedWindTunnel.World', 'FixedWing.Cubs2'],
    ['Rumoca.Worlds.McAllisterPark.World', 'FixedWing.Cubs2'],
    ['Rumoca.Worlds.Farm.World', 'GroundVehicle.Defender110'],
    [worlds.basin.model, 'Submarine.Piccard']
  );

  const systems = new Set(placements.map(([, system]) => system));
  const environments = new Set(placements.map(([model]) => model));
  for (const path of readdirSync(root, {recursive: true})) {
    const parts = path.split(sep);
    if (parts[0] === 'Entities' && parts.at(-1) === 'System.mo') {
      const name = parts.slice(1, -1).join('.');
      if (/\bpartial\s+model\s+System\b/.test(readFileSync(join(root, path), 'utf8'))) continue;
      assert.ok(systems.has(name), 'Missing ECS placement for ' + name);
    }
    if (parts[0] === 'Worlds' && parts.at(-1) === 'World.mo') {
      assert.ok(environments.has('Rumoca.' + parts.join('.').slice(0, -3)), 'Missing ECS placement for ' + path);
    }
  }
  const source = join(scratch, 'RumocaSimScenario.mo');
  for (const [model, system] of placements) {
    console.log('Checking', system, 'in', model);
    const bindings = new Map([[system, 'Rumoca.Entities.' + system + '.System']]);
    writeFileSync(source, writeScenario({model, bindings}, system, false, ''));
    const flat = execFileSync(compiler, ['compile', source, ...roots.flatMap(path => ['--source-root', path]),
      '-m', 'RumocaSimScenario', '--emit', 'flat-mo'], {encoding: 'utf8', maxBuffer: 16 * 1024 * 1024});
    assert.match(flat, /system\.worldData/);
    assert.match(flat, /system\.rendered\.pose\.r/);
    assert.match(flat, /system\.rendered\.pose\.q/);
    assert.doesNotMatch(flat, /Fields\.No(Air|Water|Surface|Terrain)\b/);
  }
} finally {
  rmSync(scratch, {recursive: true, force: true});
}
