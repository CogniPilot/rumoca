// Stage the library example with its compiled City pedestrian runtime.
import {cp, mkdir, readFile, writeFile} from 'node:fs/promises';
import {dirname,join,resolve} from 'node:path';
import {stageMomentum} from '../../modelica/packs/RumPakStd/Entities/Actor/Resources/Source/stage-momentum.mjs';
import {fileURLToPath} from 'node:url';

const [runtime,destination,surfaceRuntime]=process.argv.slice(2);
if(!runtime || !destination)throw Error('Usage: node stage-actor-preview.mjs PEDESTRIAN_RUNTIME OUTPUT_DIRECTORY [SURFACE_RUNTIME]');
const root=fileURLToPath(new URL('../../',import.meta.url));
const content=join(root,'modelica/packs/RumPakStd');
const actors=join(content,'Entities/Actor/Resources');
const viewer=join(root,'packages/sim/viewer');
const out=resolve(destination);
await mkdir(out,{recursive:true});
await cp(actors+'/Preview',out,{recursive:true});
await mkdir(join(out,'Momentum'),{recursive:true});
await stageMomentum(actors,join(out,'Momentum','Person.glb'));
for (const name of ['LICENSE.txt', 'NOTICE.md']) await cp(join(actors, 'Momentum', name), join(out, 'Momentum', name));
await cp(surfaceRuntime??join(dirname(runtime),'actor-surface'),join(out,'actor-surface'),{recursive:true});
await cp(join(content,'Worlds/City/Resources/Visualization/City.glb'),join(out,'City.glb'));
for(const name of ['rendered.mjs','render-system.mjs','frames.mjs','fmu-session.mjs','vendor/three.module.mjs',
  'street-lighting.mjs','vendor/gltf-loader.mjs','vendor/sha256.mjs','vendor/THREE-LICENSE']){
  await cp(join(viewer,name),join(out,name));
}
const appearance = await readFile(join(actors,'../Appearance.mo'),'utf8');
const fields = [...appearance.matchAll(/Integer\s+(\w+)[^;]*?annotation\(choices\(([^;]+?)\)\);/g)];
const choices = Object.fromEntries(fields.map(([,field,options]) => [field,
  [...options.matchAll(/choice\s*=\s*(\d+)\s+"([^"]+)"/g)].map(([,value,label])=>[Number(value),label])
]));
if (!fields.length) throw Error('No choices found on Actors.Appearance');
await writeFile(join(out,'actor-choices.json'),JSON.stringify(choices));
await cp(runtime,join(out,'pedestrian'),{recursive:true});
