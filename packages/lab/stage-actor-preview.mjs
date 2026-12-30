// Stage the library example with its compiled City pedestrian runtime.
import {cp, mkdir, readFile, writeFile} from 'node:fs/promises';
import {dirname,join,resolve} from 'node:path';
import {generateViews} from './build-weather-runtime.mjs';
import {stageMomentum} from './authoring/Entities/Actor/stage-momentum.mjs';
import {fileURLToPath} from 'node:url';

const root=fileURLToPath(new URL('../../',import.meta.url));
const content=join(root,'modelica/packs/RumPakStd');
const actors=join(content,'Entities/Actor/Resources');
const viewer=join(root,'packages/lab/viewer');
const preview=join(root,'packages/lab/authoring/Entities/Actor/Preview');

// The pedestrian and coastal previews share the same downtown scene and materials.
export async function stageCityViewer(out,{pedestrian=false}={}){
  await mkdir(join(out,'generated'),{recursive:true});
  await mkdir(join(out,'vendor'),{recursive:true});
  if(pedestrian)await cp(preview,out,{recursive:true});
  else for(const name of ['city-interiors.mjs','city-tree-wind.mjs']){
    await cp(join(preview,name),join(out,name));
  }
  for(const name of ['rendered.mjs','render-system.mjs','frames.mjs','renderer-choice.mjs','gui-launcher.mjs',
    'generated/city-materials.mjs','generated/scene-projections.mjs','fmu-session.mjs','vendor/three.module.mjs',
    'street-lighting.mjs','vendor/gltf-loader.mjs','vendor/sha256.mjs','vendor/THREE-LICENSE']){
    await cp(join(viewer,name),join(out,name));
  }
}

async function stageActor(runtime,destination,surfaceRuntime){
  if(!runtime || !destination)throw Error('Usage: node stage-actor-preview.mjs PEDESTRIAN_RUNTIME OUTPUT_DIRECTORY [SURFACE_RUNTIME]');
  const out=resolve(destination);
  generateViews();
  await stageCityViewer(out,{pedestrian:true});
  await mkdir(join(out,'Momentum'),{recursive:true});
  await stageMomentum(actors,join(out,'Momentum','Person.glb'));
  for (const name of ['LICENSE.txt', 'NOTICE.md']) await cp(join(actors, 'Momentum', name), join(out, 'Momentum', name));
  await cp(surfaceRuntime??join(dirname(runtime),'actor-surface'),join(out,'actor-surface'),{recursive:true});
  await cp(join(content,'Worlds/City/Resources/Visualization/City.glb'),join(out,'City.glb'));
  const appearance = await readFile(join(actors,'../Appearance.mo'),'utf8');
  const fields = [...appearance.matchAll(/Integer\s+(\w+)[^;]*?annotation\(choices\(([^;]+?)\)\);/g)];
  const choices = Object.fromEntries(fields.map(([,field,options]) => [field,
    [...options.matchAll(/choice\s*=\s*(\d+)\s+"([^"]+)"/g)].map(([,value,label])=>[Number(value),label])
  ]));
  if (!fields.length) throw Error('No choices found on Actors.Appearance');
  await writeFile(join(out,'actor-choices.json'),JSON.stringify(choices));
  await cp(runtime,join(out,'pedestrian'),{recursive:true});
}

if(process.argv[1] && resolve(process.argv[1])===fileURLToPath(import.meta.url)){
  await stageActor(...process.argv.slice(2));
}
