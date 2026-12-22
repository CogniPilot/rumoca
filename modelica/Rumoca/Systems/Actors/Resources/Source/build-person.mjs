// Build the two bodies and their interchangeable outfits from extracted Quaternius Standard packs.
import {readdirSync} from 'node:fs';
import {join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {Quaternion,Vector3} from '../../../../../../packages/sim/viewer/vendor/three.module.mjs';
import {Asset} from './gltf-source.mjs';
import {dress} from './modern-clothes.mjs';
import {animate} from './person-animation.mjs';

function attachHair(actor,hair) {
  const part=hair.doc.meshes[0].primitives[0],head=actor.byName.get('Head');
  const attributes=Object.fromEntries(['POSITION','NORMAL','TEXCOORD_0'].map(k=>[k,actor.copyAttribute(hair,part.attributes[k])]));
  const material=actor.doc.materials.findIndex(m=>m.name.startsWith('MI_Hair'));
  const node={...hair.nodes[0],mesh:actor.doc.meshes.length};
  const inverse=actor.rotation(head).invert();
  node.translation=new Vector3(...node.translation??[]).sub(actor.origin(head)).applyQuaternion(inverse).toArray();
  node.rotation=inverse.multiply(new Quaternion(...node.rotation??[])).toArray();
  actor.doc.meshes.push({name:node.name,primitives:[{attributes,indices:actor.copyAttribute(hair,part.indices),material}]});
  (actor.nodes[head].children??=[]).push(actor.nodes.push(node)-1);
}
const root=process.argv[2];
if (!root) throw Error('Usage: node build-person.mjs EXTRACTED_STANDARD_PACKS');
const files=readdirSync(root,{recursive:true}).filter(p=>!p.split('/').includes('Legacy'));
function asset(name,folder='') {
  const path=files.find(p=>p.endsWith('/'+name) && p.includes(folder));
  if (!path) throw Error('Missing '+name);
  return new Asset(resolve(root,path));
}
const idles=asset('UAL2_Standard.glb'),walks=asset('UAL1_Standard.glb');
const destination=fileURLToPath(new URL('../Visualization/',import.meta.url));
for (const variant of ['Male','Female']) for (const crewneck of [false,true]) {
  const actor=asset('Superhero_'+variant+'_FullBody.gltf');
  actor.embedTextures();
  dress(actor,crewneck);
  animate(actor,idles,walks);
  attachHair(actor,asset(variant==='Male'?'Hair_SimpleParted.gltf':'Hair_Buns.gltf','Origin at 0'));
  actor.save(join(destination,'Person'+variant+(crewneck?'Crewneck':'')+'.glb'));
}
