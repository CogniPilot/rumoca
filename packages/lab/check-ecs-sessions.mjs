// Exercise the viewer's exported placements with the same session API used by Bevy.
import {checkSessions} from './session-matrix.mjs';
import {probe} from './session-probe.mjs';
import {mkdtempSync, rmSync, readFileSync, writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {delimiter, join} from 'node:path';
import {parseArgs} from 'node:util';
import {assembleLibrary, builtinSourcePacks, citiesSourcePack} from '../../infra/modelica_models/assemble-library.mjs';
import {checkedSystems, placementPoints} from '../../infra/modelica_models/model-metadata.mjs';
import {writeScenario} from './viewer/scenario.mjs';

async function step(compiler, roots, directory, {model, system, variant, point}) {
  const source = join(directory,'RumocaLabScenario.mo');
  const bindings = new Map([[system,variant]]);
  writeFileSync(source, writeScenario({model, bindings, points:[point]}, system, false, point.id));
  return probe(compiler, ['sim', source, ...roots.flatMap(path => ['--source-root',path]),
    '-m','RumocaLabScenario','--solver','rk-like','--t-end','1','--serve-stdio'],
    directory, point.positionENU);
}

const {positionals:[compiler,report,...extra], values} = parseArgs({
  allowPositionals:true,
  options:{jobs:{type:'string'}, match:{type:'string'}, 'all-spawns':{type:'boolean'}}
});
if (!compiler || extra.length)
  throw Error('Usage: node packages/lab/check-ecs-sessions.mjs RUMOCA [REPORT] [--match REGEX] [--all-spawns] [--jobs N]');
const match = new RegExp(values.match ?? '.');
const scratch = mkdtempSync(join(tmpdir(),'rumoca-session-test-'));
try {
  const library = join(scratch,'library');
  await assembleLibrary(library, [...builtinSourcePacks, citiesSourcePack]);
  const roots = [library, ...(process.env.MODELICAPATH || '').split(delimiter).filter(Boolean)];
  const index = JSON.parse(readFileSync(new URL('../../modelica/packs/scene-index.json',import.meta.url)));
  const sites = [];
  for (const model of Object.keys(index.worlds)) {
    const points = placementPoints(join(library,...model.split('.').slice(0,-1)));
    for (const [variant, missing] of Object.entries(checkedSystems(index,model))) {
      if (missing.length) continue;
      const system = variant.split('.').at(-2);
      for (const point of (values['all-spawns'] ? points : points.slice(0,1))) {
        if (match.test([model,variant,point.id].join('/'))) {
          sites.push({name:[model,point.id,variant].join(' '), world:model, variant, spawn:point.id,
            test:{model,system,variant,point}});
        }
      }
    }
  }
  await checkSessions(sites, {jobs:values.jobs,report},
    (test,directory) => step(compiler,roots,directory,test));
} finally {
  rmSync(scratch,{recursive:true,force:true});
}
