// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {test} from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {entityViews} from '../viewer/generated/scene-projections.mjs';
import {skinCameraGuard} from '../viewer/skin-camera.mjs';
import {sprayEffects} from '../viewer/spray-effects.mjs';

const view=entityViews.whale;
const {presentation}=view;
const s=presentation.settings;
const close=(actual,expected)=>assert.ok(Math.abs(actual-expected)<1e-6,actual+' vs '+expected);

test('skin guard covers complete moving triangles, relative morphs and overlapping sections',()=>{
  const root=new T.Group(),bone=new T.Bone(),geometry=new T.BufferGeometry();
  const vertices=[-1,-1,0,1,-1,0,0,1,0,-1,-1,1,1,-1,1,0,1,1];
  geometry.setAttribute('position',new T.Float32BufferAttribute(vertices,3));
  geometry.setAttribute('skinIndex',new T.Uint16BufferAttribute(new Uint16Array(24),4));
  geometry.setAttribute('skinWeight',new T.Float32BufferAttribute(Array(6).fill([1,0,0,0]).flat(),4));
  geometry.setIndex([0,1,2,3,4,5]);
  const target=new T.Float32BufferAttribute(Array(6).fill([0,0,.9]).flat(),3);
  target.name=s.cameraMorph;
  geometry.morphAttributes.position=[target];
  geometry.morphTargetsRelative=true;
  const mesh=new T.SkinnedMesh(geometry);
  root.add(mesh);mesh.add(bone);mesh.bind(new T.Skeleton([bone]));
  const guard=skinCameraGuard(T,root,presentation);
  const camera=new T.PerspectiveCamera(60,2,.2,100);
  root.position.set(4,-5,2);bone.position.x=3;
  camera.position.set(7,-5,2.5);
  guard(camera);
  const padding=.015+.2*Math.sqrt(1+5/3);
  close(camera.position.z,2+1.9+padding+.001);
  const outside=camera.position.clone();
  guard(camera);
  assert.ok(camera.position.equals(outside));
  assert.equal(presentation.cameraBand({za:2,zb:2,zc:2,startZ:2,endZ:2,count:8}).band,0);
});

test('the airborne spray uses the recorded impact frame and the projected rim',()=>{
  const parcel={stamp:10,x:3,y:4,z:5,heading:Math.PI/2,dx:2,dy:1,vx:4,vy:3,vz:6,delayTime:.4};
  const drop=presentation.impactDrop({...parcel,index:2});
  close(drop.east,2);close(drop.north,6);close(drop.up,5.03);
  close(drop.ve,-3);close(drop.vn,4);close(drop.vu,6);
  close(drop.birth,10.4);close(drop.radius,.025);close(drop.clearance,.049);
  assert.deepEqual(presentation.impactDrop({...parcel,index:15}),drop);
  const {curtainColumns:columns,curtainRows:rows}=s;
  assert.deepEqual(presentation.curtainUV({column:columns-1,row:rows-1,columns,rows}),{u:1,v:1});
  assert.equal(presentation.wakeSection({displacement:4,fraction:.15}).area,.6);
});

test('surface entry audio obeys clearance, cooldown, discontinuities and impact suppression',()=>{
  const hit={previous:2,now:2.1,up:-.04,water:0,priorClearance:.2,armed:1,quietUntil:0,entrySpeed:0,age:0};
  const sound=presentation.slapSound(hit);
  close(sound.gain,1);close(sound.nextQuietUntil,2.8);
  assert.equal(sound.nextArmed,0);
  for(const change of [{armed:0},{quietUntil:2.5},{now:2.5},{entrySpeed:2},{previous:3}])
    assert.equal(presentation.slapSound({...hit,...change}).gain,0);
  close(presentation.slapSound({...hit,entrySpeed:2,age:.36}).gain,1);
});

test('the spray adapter samples the rig at model cadence while visibility follows every frame',t=>{
  // Keep the optional FMI particle buffers pending. Contact and visibility
  // remain available before the reactor downloads complete.
  const requests=t.mock.method(globalThis,'fetch',()=>new Promise(()=>{}));
  globalThis.innerHeight=720;
  t.after(()=>{delete globalThis.innerHeight;});
  const scene=new T.Scene(),sounds=[];
  const effects=sprayEffects(T,scene,()=>0,(event,at,gain)=>sounds.push([event,at.toArray(),gain]),view);
  assert.ok(requests.mock.calls.some(c=>c.arguments[0].pathname.endsWith('/'+s.sprayModel+'.json')));
  const frame=new Float64Array(319),socket=new T.Object3D();
  let probes=0,z=.2;
  const rig={socket,edgePoints(points){
    probes++;
    points[s.leftEdge].set(1,2,z);points[s.rightEdge].set(3,4,z);
  }};
  const update=now=>effects.update(frame,now,rig,[0,0]);
  const visible=name=>scene.getObjectByName(name).visible;
  update(0);
  assert.ok(visible(s.plumeName));
  socket.position.z=-.06;
  update(.01);
  assert.equal(probes,1);
  assert.ok(!visible(s.plumeName));
  z=-.04;update(.1);
  assert.equal(probes,2);
  assert.deepEqual(sounds[0].slice(0,2),[s.slapEvent,[2,3,0]]);
  close(sounds[0][2],1);
  frame[s.impactChannel+4]=2;
  update(.2);
  assert.ok(visible(s.curtainName)&&visible(s.bubblesName));
  update(2.8);
  assert.ok(!visible(s.curtainName)&&visible(s.bubblesName));
  update(8.5);
  assert.ok(!visible(s.bubblesName));
  update(.2);
  assert.ok(visible(s.curtainName));
  assert.equal(sounds.length,1);
  effects.dispose();
  assert.equal(scene.children.length,0);
});
