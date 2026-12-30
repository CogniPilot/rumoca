// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {MeshoptSimplifier} from './meshopt.mjs';

const levels=[{pixels:118,band:24},{pixels:59,band:12},{pixels:26,band:8}];
const budgets=[1,.24,.065,.024];

// A small housing can cover more pixels than a finely tessellated screw.
// Budget each part at the closest distance where its tier can appear.
function reduce(geom,level,height) {
  const {position,normal}=geom.attributes;
  const {pixels,band}=levels[level-1];
  const span=MeshoptSimplifier.getScale(position.array,3)*(pixels+band/2)/height;
  const far=level===levels.length;
  const density=far ? .22 : .8;
  const target=3*Math.max(12,Math.floor(geom.index.count*budgets[level]/3),Math.ceil(density*span*span));
  if(target>=geom.index.count)return;

  // compactMesh remaps 32-bit indices in place. Keep the CAD crease normals
  // and split vertices for the tiers where separate panels are still visible.
  const original=Uint32Array.from(geom.index.array);
  let [indices]=far?MeshoptSimplifier.simplify(original,position.array,3,target,1,['Permissive']):
    MeshoptSimplifier.simplifyWithAttributes(original,position.array,3,
      normal.array,3,[.005,.005,.005],null,target,level===1 ? .055 : .13,['Permissive']);
  if(far&&(indices.length>target*1.35||indices.length<12)) {
    const [small]=MeshoptSimplifier.simplifySloppy(original,position.array,3,null,target,1);
    if(small.length>=12)indices=small;
  }
  if(indices.length<12)return;
  const [map,count]=MeshoptSimplifier.compactMesh(indices);
  for(const name of ['position','normal']){
    const src=geom.attributes[name].array,out=new Float32Array(3*count);
    map.forEach((dest,i)=>{if(dest<count)out.set(src.subarray(3*i,3*i+3),dest*3);});
    geom.setAttribute(name,new T.BufferAttribute(out,3));
  }
  geom.setIndex(new T.BufferAttribute(indices,1));
}

function surface(source,level,height) {
  const geom=source.geometry.clone();
  source.updateMatrix();
  geom.applyMatrix4(source.matrix);
  if(!geom.attributes.normal)geom.computeVertexNormals();
  if(level)reduce(geom,level,height);
  const positions=geom.attributes.position;
  const rgb=new Float32Array(positions.count*3);
  for(let i=0;i<positions.count;i++)source.material.color.toArray(rgb,i*3);
  geom.setAttribute('color',new T.BufferAttribute(rgb,3));
  return geom;
}

// Use the same articulated, dithered Modelica LOD stack as other Lab worlds.
// The saved transforms are world-space. Only each visual's local offset belongs here.
export async function buildAsset(template,links,visorName,height=1.4) {
  await MeshoptSimplifier.ready;
  const asset=new T.Group();
  asset.userData.levels=levels;
  for(const [link,name] of links.entries()) {
    const body=template.getObjectByName(name);
    if(!body)throw Error('Missing link '+name);
    for(const source of body.children.filter(n=>n.isMesh)){
      for(const level of budgets.keys()){
        const node=new T.Mesh(surface(source,level,height));
        node.userData={link,level};
        if(visorName&&source.name===visorName){
          asset.visor??=new T.Group();
          asset.visor.userData.levels=levels;
          asset.visor.add(node);
        }else asset.add(node);
      }
    }
  }
  return asset;
}
