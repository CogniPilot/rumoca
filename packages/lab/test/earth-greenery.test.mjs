// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {sceneKit as T} from '../viewer/frames.mjs';
import {stand,lawnSurface,treeContacts} from '../viewer/earth-greenery.mjs';
import {cell,departureFrame} from '../viewer/earth-grid.mjs';

const origin={departures:[{east:20,north:5,heading:90,length:1000}],elevation:10,
  blockSpan:1024,groundSpan:4096};
const frame=departureFrame(origin);

test('the same local tree roots own the collision sections, independent of visible LOD',()=>{
  const tile=cell(0,0,1024), envelope=[[.2,.1,.22],[.7,.7,.12]];
  const trees=[[4000,1600,5800,150,700],[95000,1600,10,150,700]];
  const pages=new Map([[tile.id,{tile,trees,envelope}]]);
  const boxes=treeContacts(frame,pages,cell(55,30,128));
  const [x,north]=frame.local(40,58);
  assert.equal(boxes.length,14);
  assert.deepEqual(boxes.slice(0,2),[x,north]);
  assert.deepEqual(boxes.slice(7,9),[x,north]);
  assert.ok(Math.abs(boxes[2]-7.4)<1e-8);
  assert.ok(Math.abs(boxes[3]-.15)<1e-8);
  assert.equal(treeContacts(frame,pages,cell(510,480,128)).length,0);
});

test('both levels of tree detail occupy the same transformed scene coordinates',()=>{
  const root=new T.Group(),material=new T.MeshStandardMaterial(),geometry=new T.BoxGeometry();
  for(const name of ['Bark','Canopy','Branches','Leaves']){
    const mesh=new T.InstancedMesh(geometry,material,1);
    mesh.name=name+'-0-0-2';
    if(name==='Canopy'||name==='Leaves')mesh.setColorAt(0,new T.Color());
    root.add(mesh);
  }
  const group=stand(root,[[4000,1600,5800,150,700,2,43,190]],frame);
  assert.equal(group.children.length,4);
  const [x,north]=frame.local(40,58);
  for(const mesh of group.children){
    assert.equal(mesh.count,1);
    assert.equal(mesh.geometry,geometry);
    assert.equal(mesh.material,material);
    const [a,b,c]=mesh.instanceMatrix.array.slice(12,15);
    assert.ok(Math.hypot(a-x,b-6,c+north)<1e-5);
    assert.equal(!!mesh.instanceColor,/Canopy|Leaves/.test(mesh.name));
    assert.deepEqual(mesh.instanceMatrix.array,group.children[0].instanceMatrix.array);
    mesh.dispose();
  }
});

test('lawn runs clip to the eye and follow the NW to SE contact triangulation',()=>{
  const grid={west:0,south:0,side:2,step:64,heights:[10,18,34,74]};
  const grids=new Map([['0,0',grid]]);
  const tile=cell(2,3,1024);
  const pages=new Map([[tile.id,{tile,side:128,rows:[[[0,1],[3,4]]]}]]);
  const state={frame,origin};
  assert.equal(lawnSurface(state,grids,pages,16,4,3),undefined);
  const patch=lawnSurface(state,grids,pages,4,4,4);
  assert.equal(patch.material.name,'Lawn');
  assert.deepEqual([...patch.geometry.index.array],[0,2,1,0,3,2]);
  const points=patch.geometry.attributes.position;
  assert.deepEqual(Array.from({length:points.count},(_,i)=>points.getY(i)),[0,1,8,3]);
  patch.geometry.dispose();
  patch.material.dispose();
});
