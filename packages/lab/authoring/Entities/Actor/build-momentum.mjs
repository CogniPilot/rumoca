// Convert release data only. See the actor's Resources/Momentum/NOTICE.md for input revisions and hashes.
import {mkdirSync} from 'node:fs';
import {join} from 'node:path';
import {fileURLToPath} from 'node:url';
import {Asset} from './gltf-source.mjs';
import {array,attachRig,readRig} from './momentum-data.mjs';
import {registerGarment,copyMaterial} from './momentum-garments.mjs';

const [mhr,wardrobe]=process.argv.slice(2);
if(!wardrobe)throw Error('Usage: node build-momentum.mjs EXTRACTED_MHR_NPZ_DIR CC0_GLB_DIR');
const dest=fileURLToPath(new URL('../../../../../modelica/packs/RumPakStd/Entities/Actor/Resources/Visualization/Momentum/',import.meta.url));
mkdirSync(dest,{recursive:true});
const out=Asset.empty(),rig=readRig(join(mhr,'rig.npz')),lod=join(mhr,'lod4.npz');
attachRig(out,rig);
const points=array(lod,'base_shape',Float32Array,3).map(row=>row.map(x=>x*.01));
const weights=array(lod,'skin_weights',Float32Array,8),indices=array(lod,'skin_indices',Int32Array,8);
const sourceBody=new Asset(join(wardrobe,'base_body_anim.glb'));

function nearest(p,cloud) {
  let best=Infinity,result=0;
  for(let i=0;i<cloud.length;i++){
    const q=cloud[i],d=(q[0]-p[0])**2+(q[1]-p[1])**2+(q[2]-p[2])**2;
    if(d<best){best=d;result=i;}
  }
  return result;
}

function addSurface(name,positions,faces,joints,weights,material,anchors,uv) {
  const attrib={POSITION:out.add(positions,'VEC3',5126,true),JOINTS_0:out.add(joints,'VEC4',5121),
    WEIGHTS_0:out.add(weights,'VEC4'),_ANCHOR:out.add(anchors,'SCALAR',5123)};
  if(uv)attrib.TEXCOORD_0=out.add(uv,'VEC2');
  const primitive={attributes:attrib,indices:out.add(faces,'SCALAR',5123),material};
  const mesh=out.doc.meshes.push({name,primitives:[primitive]})-1;
  out.doc.scenes[0].nodes.push(out.nodes.push({mesh,skin:0,name})-1);
}

const donor=sourceBody.doc.meshes[0].primitives[0];
const skinUV=sourceBody.array(donor.attributes.TEXCOORD_0);
const donorSkin=registerGarment(sourceBody,donor,0,rig).positions;
const selected=weights.map(row=>row.map((w,i)=>[w,i]).sort((a,b)=>b[0]-a[0]).slice(0,4));
const skin=copyMaterial(out,sourceBody,donor.material,'Skin');
addSurface('Body',points,array(lod,'faces',Int32Array,3).flat(),
  selected.map((pairs,i)=>pairs.map(([,j])=>indices[i][j])),
  selected.map(pairs=>{const total=pairs.reduce((sum,[w])=>sum+w,0);return pairs.map(([w])=>w/total);}),
  skin,points.map((_,i)=>i),points.map(p=>skinUV[nearest(p,donorSkin)]));

function accessory(source,node,name){
  for(const prim of source.doc.meshes[node.mesh].primitives){
    const fit=registerGarment(source,prim,node.skin,rig);
    const mat=copyMaterial(out,source,prim.material,name==='Eyes'?source.doc.materials[prim.material].name:name);
    addSurface(name,fit.positions,source.array(prim.indices).flat(),fit.joints,fit.weights,mat,
      fit.positions.map(p=>nearest(p,points)),source.array(prim.attributes.TEXCOORD_0));
  }
}
for(const name of ['Eyebrows','Eyelashes','Eyes']){
  const node=sourceBody.nodes[sourceBody.byName.get(name)];
  accessory(sourceBody,node,name);
}
for(const name of ['clothing_tshirt','clothing_hoodie','clothing_jeans','clothing_shoes',
  'hair_short02','hair_short04','hair_long01','hair_ponytail01','hair_bob01','hair_afro01']){
  const source=new Asset(join(wardrobe,name+'.glb'));
  accessory(source,source.nodes.find(n=>n.mesh!==undefined),name);
}
const angles=['root','c_spine2',...['l','r'].flatMap(side=>
  ['upleg','lowleg','foot','uparm','lowarm','wrist'].map(part=>side+'_'+part))];
rig.positions.forEach((p,i)=>{
  const anchor=nearest(p.toArray(),points),channel=angles.indexOf(rig.names[i])+1;
  out.nodes[i].extras={anchor,channel};
});
out.save(join(dest,'Person.glb'));
