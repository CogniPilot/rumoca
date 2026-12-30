// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {entityViews,swimmerHulls} from '../viewer/generated/scene-projections.mjs';
import {collisionOverlay,drawAnimalCollision} from '../viewer/collision-view.mjs';
import {inertiaOverlay} from '../viewer/inertia-view.mjs';
import {physicsView} from '../viewer/physics-view.mjs';
import {swimmerObservation,wildlifeObservations} from '../viewer/manta.mjs';
import {sampleLoads,validLoads} from '../viewer/wildlife-loads.mjs';

const {settings,inspection}=entityViews.whale;
const {mb,mt,ib,it,bx,tx}=inspection.settings;

test('the two swimmers in a shared observation packet keep separate positions and velocities',()=>{
  const row=new Float64Array(323);
  row.set([10,20,30,Math.PI/2,.1],17);
  row.set([2,3],27);
  row[38]=4;
  row[35]=.3;
  row.set([-5,0,1,0],9);
  row.set([-1,2,.2],65);
  row[74]=-3;
  const a=swimmerObservation({id:'whale',kind:'whale'},row);
  const b=swimmerObservation({id:'shark',kind:'shark'},row);
  assert.deepEqual([a.x,a.y,a.z,a.pitch,a.heel,a.vz],[10,20,30,-.1,.3,3]);
  assert.ok(Math.abs(a.ve+4)<1e-10&&Math.abs(a.vn-2)<1e-10);
  assert.deepEqual([b.x,b.y,b.z,b.pitch,b.ve,b.vn,b.vz],[-5,0,1,-.2,-1,-3,2]);
  assert.equal(swimmerObservation({id:'whale-2',kind:'whale'},row),undefined);
  const {craft}=wildlifeObservations([a,b],new Set());
  assert.equal(craft[1],4);
  assert.equal(craft[9],4);
});

test('a legacy common fin angle is used only for missing paired channels',()=>{
  const row=new Float64Array(323);
  row[201]=.1;
  row.set([.4,-.2,.7],319);
  const pose=frame=>swimmerObservation({id:'shark',kind:'shark',frame}).joints;
  assert.deepEqual(pose(row),[0,0,0,.4,-.2,.7]);
  assert.deepEqual(pose(row.slice(0,319)),[0,0,0,.1,.1,0]);
});

test('inspection accepts only finite scalar diagnostics for the selected swimmer',()=>{
  const model={has:()=>true,getMany:names=>names.map((_,i)=>i+1)};
  const loads=sampleLoads(model,settings.kind);
  assert.deepEqual(loads,{'swimmer.torque':1,'swimmer.tailThrust':2});
  assert.equal(validLoads(loads,settings.kind),true);
  assert.equal(validLoads(loads,'shark'),false);
  assert.equal(validLoads(sampleLoads(model,'shark'),settings.kind),false);
  assert.equal(validLoads({'swimmer.torque':Infinity},settings.kind),false);
  assert.equal(validLoads({'swimmer.torque':[1]},settings.kind),false);
});

test('the two displayed centers of mass meet at the moving hinge',()=>{
  for(const [heading,bodyPitch,tailPitch,bank] of [[0,0,0,0],[.6,.4,-.2,.7],[-1.2,-.7,.9,-.3]]){
    const {east,north,up,roll,pitch,yaw}=inspection.tailFrame({
      heading,bodyPitch,tailPitch,bank,bodyArm:bx,tailArm:tx,
    });
    const bodyHinge=new T.Vector3(bx,0,0).applyEuler(new T.Euler(bank,-bodyPitch,heading,'ZYX'));
    const tailHinge=new T.Vector3(tx,0,0).applyEuler(new T.Euler(roll,pitch,yaw,'ZYX'));
    tailHinge.add(new T.Vector3(east,north,up));
    assert.ok(tailHinge.distanceTo(bodyHinge)<1e-10);
    assert.equal(roll,bank);
  }
});

test('inertia rings use the shared plant masses and moments on the first frame',()=>{
  const painter=inertiaOverlay(T),group=new T.Group(),parent=new T.Group();
  parent.add(group);
  parent.rotation.z=Math.PI/2;
  parent.position.set(5,6,7);
  group.position.set(1,2,3);
  const pose=group.userData.contactPose=new Float64Array(50);
  pose[settings.tailColumn]=Math.PI/2;
  painter.begin();
  painter.drawWildlife(group,settings.kind);
  let segments,centers;
  painter.render({render(scene){
    for(const mesh of scene.children){
      if(!mesh.geometry.drawRange.count)continue;
      if(mesh.isPoints)centers=mesh.geometry;
      if(mesh.isLineSegments)segments=mesh.geometry;
    }
  }});
  assert.equal(centers.drawRange.count,2);
  const at=(geometry,index)=>new T.Vector3().fromBufferAttribute(geometry.attributes.position,index);
  const torso=at(centers,0),tail=at(centers,1);
  assert.ok(torso.distanceTo(new T.Vector3(3,7,10))<1e-5);
  assert.ok(tail.distanceTo(new T.Vector3(3,7+bx,10-tx))<1e-5);
  const half=segments.drawRange.count/2;
  for(let i=0;i<half;i++){
    assert.ok(Math.abs(at(segments,i).distanceTo(torso)-Math.sqrt(ib/mb))<1e-5);
    assert.ok(Math.abs(at(segments,i+half).distanceTo(tail)-Math.sqrt(it/mt))<1e-5);
  }
});

for(const kind of ['whale','shark'])test(kind+' contact wires lie on the Modelica support faces',()=>{
  const {settings}=entityViews[kind];
  const bones=settings.contactBones??settings.jointNames;
  const frame=new T.Group();
  let pieces;
  const painter={swimmerSkin(group,parts){assert.equal(group,frame);pieces=parts;}};
  drawAnimalCollision(painter,frame,settings.kind);
  const {count,joint,planes}=swimmerHulls;
  const index=settings.contactType-1;
  const first=count.slice(0,index).reduce((a,b)=>a+b,0);
  const width=planes.length/joint.length;
  assert.equal(pieces.length,count[index]);
  for(const [i,{bone,wire}] of pieces.entries()){
    assert.equal(bone,bones[joint[first+i]-1]??null);
    assert.ok(wire.length>=6*6&&wire.length%6===0);
    const start=(first+i)*width;
    const faces=planes.slice(start,start+width);
    const edges=new Set();
    for(let k=0;k<wire.length;k+=6){
      const ends=[k,k+3].map(j=>wire.slice(j,j+3).map(x=>x.toFixed(7)).join(','));
      const id=ends.sort().join('/');
      assert.ok(!edges.has(id),'repeated support planes must not duplicate edges');
      edges.add(id);
      const distance=(p,j)=>p[0]*wire[j]+p[1]*wire[j+1]+p[2]*wire[j+2]-p[3];
      for(const p of faces)assert.ok(distance(p,k)<1e-7&&distance(p,k+3)<1e-7);
      const shared=faces.filter(p=>Math.abs(distance(p,k))<1e-7&&Math.abs(distance(p,k+3))<1e-7);
      assert.ok(shared.length>=2);
    }
  }
  const previous=pieces;
  drawAnimalCollision(painter,frame,settings.kind);
  assert.equal(previous,pieces);
});

test('displacement contours use the display name declared by the actor',t=>{
  const saved=Object.getOwnPropertyDescriptor(globalThis,'devicePixelRatio');
  globalThis.devicePixelRatio=1;
  t.after(()=>{if(saved)Object.defineProperty(globalThis,'devicePixelRatio',saved);else delete globalThis.devicePixelRatio;});
  const canvas={clientWidth:100,clientHeight:100,getContext:()=>({setTransform(){},clearRect(){}})};
  const status={},view=physicsView(T,canvas,status);
  const field={bounded:true,kind:settings.kind,length:1,values:new Float64Array(4)};
  const body={group:new T.Group(),water:{swimmers:[field],tide:0}};
  view.draw(new T.Camera(),body,{water:true,waveLayer:'contours'});
  assert.ok(status.textContent.includes(settings.label+' wake'));
});

test('collision wires follow the current joint transform relative to the neutral rig',()=>{
  const group=new T.Group(),painter=collisionOverlay(T);
  const rig=group.userData.collisionRig=new Map();
  for(const [i,name] of settings.jointNames.entries()){
    const bone=new T.Bone();
    group.add(bone);
    bone.position.set(i+1,0,0);
    bone.updateWorldMatrix(true,false);
    rig.set(T.PropertyBinding.sanitizeNodeName(name),{bone,inverseRest:bone.matrixWorld.clone().invert()});
    bone.rotation.y=Math.PI/4;
  }
  group.position.set(1,-4,2);
  let parts,lines;
  drawAnimalCollision({swimmerSkin:(_,pieces)=>{parts=pieces;}},group,settings.kind);
  painter.begin();
  drawAnimalCollision(painter,group,settings.kind);
  painter.render({render(scene){
    lines=scene.children.find(o=>o.isLineSegments&&o.geometry.drawRange.count).geometry;
  }});
  let cursor=0;
  for(const {wire,bone} of parts){
    const pivot=settings.jointNames.indexOf(bone)+1;
    const expected=new T.Vector3().fromArray(wire);
    if(pivot){
      expected.x-=pivot;
      expected.applyAxisAngle(new T.Vector3(0,1,0),Math.PI/4);
      expected.x+=pivot;
    }
    expected.add(group.position);
    const actual=new T.Vector3().fromBufferAttribute(lines.attributes.position,cursor);
    assert.ok(actual.distanceTo(expected)<1e-5);
    cursor+=wire.length/3;
  }
  assert.equal(lines.drawRange.count,cursor);
});
