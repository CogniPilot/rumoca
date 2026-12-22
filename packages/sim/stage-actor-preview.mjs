// Stage the library example with its compiled City pedestrian runtime.
import {cp, mkdir} from 'node:fs/promises';
import {join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const [runtime,destination]=process.argv.slice(2);
if(!runtime || !destination)throw Error('Usage: node stage-actor-preview.mjs PEDESTRIAN_RUNTIME EMPTY_OUTPUT_DIRECTORY');
const root=fileURLToPath(new URL('../../',import.meta.url));
const library=join(root,'modelica/Rumoca');
const actors=join(library,'Systems/Actors/Resources');
const viewer=join(root,'packages/sim/viewer');
const out=resolve(destination);
await mkdir(out,{recursive:true});
await cp(actors+'/Preview',out,{recursive:true});
for (const person of ['PersonMale.glb','PersonFemale.glb']) {
  await cp(join(actors,'Visualization',person), join(out,person));
}
await cp(join(library,'Worlds/City/Resources/Visualization/City.glb'),join(out,'City.glb'));
for(const name of ['rendered.mjs','frames.mjs','fmu-session.mjs','vendor/three.module.mjs',
  'vendor/gltf-loader.mjs','vendor/sha256.mjs','vendor/THREE-LICENSE']){
  await cp(join(viewer,name),join(out,name));
}
await cp(runtime,join(out,'pedestrian'),{recursive:true});
