// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {MeshoptSimplifier} from './meshopt.mjs';
import {display} from './visor.mjs';
import {board} from './worlds/moving-company/carton.mjs';
import {shell} from './worlds/moving-company/shell.mjs';
import {paper} from './worlds/moving-company/printing.mjs';
import {renderInstances} from './render-instances.mjs';

const levels=[{pixels:210,band:50},{pixels:74,band:24},{pixels:32,band:12}];
const budgets=[1,.24,.065,.024];

function surface(source,level) {
  const geom=source.geometry.clone();
  source.updateMatrix();
  geom.applyMatrix4(source.matrix);
  const index=geom.index.array;
  if (level && index.length>90) {
    const target=3*Math.max(12,Math.floor(index.length*budgets[level]/3));
    // CAD triangles split for crease normals. Weld by position before reducing
    // topology, then compact so a far draw never uploads the full vertex set.
    const {array:raw}=geom.attributes.position;
    const unique=new Map(),coordinates=[];
    const welded=Uint32Array.from(index,i=>{
      const key=raw[i*3]+','+raw[i*3+1]+','+raw[i*3+2];
      if(!unique.has(key)){
        unique.set(key,coordinates.length/3);
        coordinates.push(raw[i*3],raw[i*3+1],raw[i*3+2]);
      }
      return unique.get(key);
    });
    const xyz=new Float32Array(coordinates);
    let [indices]=MeshoptSimplifier.simplify(welded,xyz,3,target,1,[]);
    if(indices.length>target*1.35||indices.length<12) {
      const [small]=MeshoptSimplifier.simplifySloppy(welded,xyz,3,null,target,1);
      if(small.length>=12)indices=small;
    }
    if(indices.length<12)indices=welded;
    const [map,count]=MeshoptSimplifier.compactMesh(indices);
    const out=new Float32Array(3*count);
    map.forEach((dest,i)=>{if(dest<count)out.set(xyz.subarray(3*i,3*i+3),dest*3);});
    geom.deleteAttribute('normal');
    geom.setAttribute('position',new T.BufferAttribute(out,3));
    geom.setIndex(new T.BufferAttribute(indices,1));
    geom.computeVertexNormals();
  }
  const positions=geom.attributes.position;
  const rgb=new Float32Array(positions.count*3);
  for(let i=0;i<positions.count;i++)source.material.color.toArray(rgb,i*3);
  geom.setAttribute('color',new T.BufferAttribute(rgb,3));
  return geom;
}

// Use the same articulated, dithered Modelica LOD stack as other Lab worlds.
// The saved transforms are world-space. Only each visual's local offset belongs here.
export async function buildAsset(template,links) {
  await MeshoptSimplifier.ready;
  const asset=new T.Group();
  asset.userData.levels=levels;
  for(const [link,name] of links.entries()) {
    const body=template.getObjectByName(name);
    if(!body)throw Error('Missing link '+name);
    for(const source of body.children.filter(n=>n.isMesh)){
      for(const level of budgets.keys()){
        const node=new T.Mesh(surface(source,level));
        node.userData={link,level};
        if(source.name==='ultra_head_pitch_Link'){
          asset.visor??=new T.Group();
          asset.visor.userData.levels=levels;
          asset.visor.add(node);
        }else asset.add(node);
      }
    }
  }
  return asset;
}

// CarryPayload is a sealed cuboid. Keep the artwork and tape from the
// moving world, without adding openings the contact solver cannot see.
const cartonSize=[.33774,.32456,.36338];
export function cartonStock(){
  return paper([cartonSize],false,{tags:[['Small','S','#297356']],cartonsOnly:true});
}
function parcels(scene,stock,capacity){
  const [width,depth,h]=cartonSize;
  const material=board(stock);
  const groups=[false,true].map(detail=>{
    const geometry=shell(cartonSize,null,detail);
    const spec=new T.InstancedBufferAttribute(new Float32Array(capacity*4),4);
    for(let i=0;i<capacity;i++)spec.setXYZW(i,width,h,depth,0);
    geometry.setAttribute('cartonSpec',spec);
    const mesh=new T.InstancedMesh(geometry,material,capacity);
    mesh.frustumCulled=false;
    mesh.castShadow=mesh.receiveShadow=true;
    mesh.instanceMatrix.setUsage(T.DynamicDrawUsage);
    scene.add(mesh);
    return mesh;
  });
  // The contact frame is Z up. The package artwork has a Y-up lid.
  const lid=new T.Matrix4().makeRotationX(Math.PI/2).scale(new T.Vector3(width,h,depth));
  const transform=new T.Matrix4();
  return {
    begin(){for(const mesh of groups)mesh.count=0;},
    write(pixels,pose){
      const mesh=groups[Number(pixels>230)];
      mesh.setMatrixAt(mesh.count++,transform.multiplyMatrices(pose,lid));
    },
    end(){
      for(const mesh of groups){
        mesh.visible=mesh.count>0;
        if(!mesh.visible)continue;
        mesh.instanceMatrix.clearUpdateRanges();
        mesh.instanceMatrix.addUpdateRange(0,mesh.count*16);
        mesh.instanceMatrix.needsUpdate=true;
      }
    },
    dispose(){
      for(const mesh of groups){mesh.removeFromParent();mesh.dispose();mesh.geometry.dispose();}
      material.dispose();
    }
  };
}

export function fleet(scene,asset,stock,capacity) {
  const actors=renderInstances(asset,capacity,scene);
  const visor=display(scene,asset.visor,capacity);
  const cartons=parcels(scene,stock,capacity);
  const box=new T.Matrix4().makeRotationFromQuaternion(
    new T.Quaternion(.51766,.85052,-.02134,.09049).normalize());
  box.setPosition(.00055,-.00205,.0086);
  const links=Array.from({length:31},()=>new T.Matrix4());
  const point=new T.Vector3(),q=new T.Quaternion(),q1=new T.Quaternion();
  const unit=new T.Vector3(1,1,1);
  const offset=new T.Vector3();
  function pose(matrix,data,a,b,mix){
    point.set(data[a]+mix*(data[b]-data[a]),data[a+1]+mix*(data[b+1]-data[a+1]),
      data[a+2]+mix*(data[b+2]-data[a+2])).add(offset);
    q.set(data[a+4],data[a+5],data[a+6],data[a+3]).normalize();
    if(mix)q.slerp(q1.set(data[b+4],data[b+5],data[b+6],data[b+3]).normalize(),mix);
    matrix.compose(point,q,unit);
  }
  return {
    capacity,
    draw(playback,frame,camera,height,start,count,sound,time,follow,followBox) {
      const cols=Math.ceil(Math.sqrt(count));
      const projection=height*camera.projectionMatrix.elements[5]*.7;
      sound?.begin(start,count);
      actors.begin();cartons.begin();visor?.begin();
      for(let j=0;j<count;j++){
        const i=j+start;
        const {data,a,b,mix,x:ox,y:oy,region,seconds}=playback.sample(i,frame);
        const x=(j%cols-(cols-1)/2)*3.2;
        const y=(Math.floor(j/cols)-(Math.ceil(count/cols)-1)/2)*3.2;
        offset.set(x-ox,y-oy,0);
        for(let k=0;k<31;k++)pose(links[k],data,a+k*7,b+k*7,mix);
        if(follow)follow(links[asset.visor.children[0].userData.link]);
        links[30].multiply(box);
        if(followBox)followBox(links[30]);
        point.setFromMatrixPosition(links[0]);
        const pixels=projection/Math.max(.1,camera.position.distanceTo(point));
        actors.write(count===1?Infinity:pixels,links[0],links);
        cartons.write(pixels,links[30]);
        visor?.write(count===1?Infinity:pixels,links,i,playback.single?seconds:time);
        sound?.write(j,links,region,seconds,Math.max(6,cols*5.15));
      }
      sound?.update(camera);
      actors.end();visor?.end();
      cartons.end();
    },
    dispose(){actors.dispose();visor?.dispose();cartons.dispose();},
  };
}
