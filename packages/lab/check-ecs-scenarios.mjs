// Compile the same Scenario files a viewer exports. Run from the repository
// root with MODELICAPATH set to the MSL and ModelicaServices sources.
import assert from 'node:assert/strict';
import {execFile} from 'node:child_process';
import {copyFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {delimiter, join} from 'node:path';
import {parseArgs, promisify} from 'node:util';
import {fileURLToPath} from 'node:url';
import {modelPackages, modelMetadata, placementModel, placementPoints, scenarioAdapters, sceneIndex} from '../../infra/modelica_models/model-metadata.mjs';
import {writeScenario} from './viewer/scenario.mjs';
import worlds from './viewer/world-hosts.json' with {type:'json'};
import {assembleLibrary, builtinSourcePacks, citiesSourcePack} from '../../infra/modelica_models/assemble-library.mjs';

const {positionals:[compiler,report,indexPath,...extra], values} = parseArgs({
  allowPositionals:true,
  options: {matrix:{type:'boolean'}, world:{type:'string'}, jobs:{type:'string'}, batch:{type:'string'}, 'check-index':{type:'boolean'}}
});
if (!compiler || extra.length || (values.world && (indexPath || values['check-index'] || !values.matrix)) || (!values.matrix && (report || values['check-index']))) {
  throw Error('Usage: node packages/lab/check-ecs-scenarios.mjs RUMOCA [--matrix [REPORT [INDEX]] [--check-index]] [--world REGEX] [--jobs N] [--batch N]');
}
const compile = promisify(execFile);
const scratch = mkdtempSync(join(tmpdir(), 'rumoca-ecs-'));
try {
  const contract = join(scratch, 'scene-contract.json');
  copyFileSync(fileURLToPath(new URL('../../modelica/packs/scene-contract.json', import.meta.url)), contract);
  const library = join(scratch, 'library');
  await assembleLibrary(library, [...builtinSourcePacks, citiesSourcePack]);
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

  const models = new Map(), points = new Map();
  for (const pack of ['RumPakStd','RumPakCities']) {
    for (const {name,folder} of modelPackages(join(library,pack,'Worlds'))) {
      const world = pack + '.Worlds.' + name + '.World';
      const model = placementModel(world, modelMetadata(folder));
      models.set(world,model);
      points.set(model,placementPoints(folder) ?? []);
    }
  }
  const environments = [...points.keys()];
  const variants = new Map();
  const defaults = new Map();
  const previews = [];
  for (const {name,folder} of modelPackages(join(root,'Entities'))) {
    const adapters = scenarioAdapters(folder);
    if (!adapters.length) previews.push({system: name, variant: 'Rumoca.Simulation.Robotics.Stationary', preview: true});
    if (adapters.length) defaults.set(name, 'RumPakStd.Entities.'+name+'.'+adapters[0]);
    for (const adapter of adapters) variants.set('RumPakStd.Entities.'+name+'.'+adapter,name);
  }
  const advertised = placements.map(([model,system]) => ({model:models.get(model),system,variant:defaults.get(system)}));
  const pack = JSON.parse(readFileSync(join(root,'spawn-pack.json'),'utf8'));
  for (const {model:variant,drives} of pack.entities) {
    for (const {world} of drives) {
      const model = models.get(worlds[world].model);
      if (!advertised.some(c => c.model === model && c.variant === variant))
        advertised.push({model,variant,system:variants.get(variant)});
    }
  }
  advertised.push(...previews.map(entry => ({...entry,model:worlds.city.model})));
  advertised.push({model: 'RumPakStd.Worlds.MovingCompany.World', system: 'AgibotA3Ultra',
    variant: 'Rumoca.Simulation.Robotics.Stationary', preview: true});
  for (const test of advertised) {
    assert(environments.includes(test.model), 'Unknown world ' + test.model);
    assert(test.preview || variants.has(test.variant), 'Unknown adapter ' + test.variant);
  }
  for (const [variant,system] of variants) {
    if (!advertised.some(test => test.variant === variant)) {
      advertised.push({model: worlds.empty.model, variant, system});
    }
  }
  for (const model of environments) assert(advertised.some(c => c.model === model), 'Missing world ' + model);
  const adapters = [...variants].map(([variant,system]) => ({variant,system})).concat(previews);
  const cases = values.matrix
    ? environments.filter(model => !values.world || new RegExp(values.world).test(model))
      .flatMap(model => adapters.map(adapter => ({model,...adapter})))
    : advertised;
  assert(cases.length, 'No scenarios selected');
  async function check(batch, directory) {
    const source = join(directory, 'Scenes.mo');
    const output = join(directory, 'scenes.json');
    const names = batch.map((_, i) => 'Scenario' + i);
    writeFileSync(source, batch.map(({model,system,variant}, i) => {
      const bindings = new Map([[system, variant]]);
      const sites = points.get(model);
      return writeScenario({model,bindings,points:sites}, system, false, sites[0]?.id ?? '')
        .replaceAll('RumocaLabScenario', names[i]);
    }).join('\n'));
    await compile(compiler, ['sim','compose',source,...roots.flatMap(path => ['--source-root', path]),
      '-m', names[0], ...names.slice(1).flatMap(name => ['--also', name]),
      '--contract', contract, '-o', output], {encoding: 'utf8', maxBuffer: 32*1024*1024});
    const result = JSON.parse(readFileSync(output,'utf8'));
    const scenes = batch.length === 1 ? [result] : result;
    assert.equal(scenes.length, batch.length);
    return scenes.map((scene,i) => {
      const {model,variant} = batch[i];
      assert.equal(scene.model, names[i]);
      assert.equal(scene.schema, 1);
      const roles = new Map(scene.participants.map(item => [item.path, item]));
      for (const [path,role] of Object.entries({world: 'world', system: 'entitySystem',
          'system.rendered': 'rendered', 'world.collision': 'collision'}))
        assert.ok(roles.get(path)?.roles.includes(role), path + ' must provide ' + role);
      assert.equal(roles.get('system').model, variant);
      assert.equal(roles.get('world').model, model);
      return {missing:scene.missing};
    });
  }
  const results = new Array(cases.length);
  let next = 0;
  const workers = Number(values.jobs ?? (values.matrix ? 4 : 1));
  const size = Number(values.batch ?? 8);
  assert(Number.isSafeInteger(workers) && workers > 0);
  assert(Number.isSafeInteger(size) && size > 0);
  await Promise.all(Array.from({length:workers},async () => {
    const directory = mkdtempSync(join(scratch,'case-'));
    while (next < cases.length) {
      const start = next;
      next += size;
      const batch = cases.slice(start, next);
      try {
        const rows = await check(batch,directory);
        for (const [i,{model,system,variant,preview}] of batch.entries()) {
          const {missing} = rows[i];
          results[start+i] = rows[i];
          console.log(preview ? system + ' (placement)' : variant, 'in', model,
            missing.length ? 'requires '+missing.join(', ') : 'compiled');
        }
      } catch (error) {
        console.error(batch.map(t => t.model + ' + ' + t.variant), error.stderr ?? error.message);
        for (let i = 0; i < batch.length; i++) results[start+i] = {error};
      }
    }
  }));
  const promised = new Set(advertised.map(c => c.model + '/' + c.variant));
  const failures = results.filter((result,i) => result.error ||
    (result.missing.length && promised.has(cases[i].model + '/' + cases[i].variant)));
  const missing = results.filter(result => result.missing?.length).length;
  console.log(cases.length + ' placements, ' + failures.length + ' failed, '+missing+' with missing world fields');
  if (failures.length) {
    throw Error('Scenario validation failed');
  }
  if (report || values['check-index']) {
    const entries = cases.map(({model, system, variant, preview}, i) =>
      ({world:model, entity:system, variant, preview:!!preview, missing:results[i].missing}));
    if (values['check-index']) {
      const index = new URL('../../modelica/packs/scene-index.json', import.meta.url);
      assert.deepEqual(sceneIndex(entries), JSON.parse(readFileSync(index)), 'Outdated scene index');
    }
    if (report) writeFileSync(report, JSON.stringify({schema:1, entries}, null, 2)+'\n');
    if (indexPath) writeFileSync(indexPath, JSON.stringify(sceneIndex(entries), null, 2)+'\n');
  }
} finally {
  rmSync(scratch, {recursive: true, force: true});
}
