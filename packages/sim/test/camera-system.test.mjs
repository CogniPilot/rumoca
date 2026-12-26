import assert from 'node:assert/strict';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {cameraFlightKey,cameraSystem,modelCameraComponents} from '../viewer/camera-system.mjs';
import {waterlineCameraHeight} from '../viewer/harbor-cameras.mjs';

test('Waterline camera slows vertical movement near the surface',()=>{
  const surface=0.25;
  assert.equal(waterlineCameraHeight(surface,surface),surface);
  assert.equal(waterlineCameraHeight(surface+1,surface),surface+1);
  assert.equal(waterlineCameraHeight(surface-1,surface),surface-1);
  const above=waterlineCameraHeight(surface+.4,surface)-surface;
  const below=surface-waterlineCameraHeight(surface-.4,surface);
  assert(above>0&&above<.08);
  assert(Math.abs(above-below)<1e-12);
});

test('arrow keys move the independent free camera and keep their vehicle bindings elsewhere',()=>{
  const camera=new T.PerspectiveCamera();
  const controls=cameraSystem(T,camera,id=>({
    mount:{freeFlight:id==='free',range:4},orbit:{distance:4},
  }));
  assert.equal(cameraFlightKey('ArrowUp',false),undefined);
  assert.equal(cameraFlightKey('KeyW',true),undefined);
  assert.equal(cameraFlightKey('Numpad8',false),'Numpad8');
  camera.position.set(1,2,3);
  controls.select('free');
  camera.position.set(20,30,40);
  controls.keys.add('ArrowUp');
  controls.apply(4,.5,false);
  assert.deepEqual(camera.position.toArray(),[1,2,1]);
  controls.keys.clear();
  controls.keys.add('ArrowRight');
  controls.apply(4,.5,false);
  assert.deepEqual(camera.position.toArray(),[3,2,1]);
});

function fixture(){
  const camera=new T.PerspectiveCamera(52,1,.045,300);
  const controls=cameraSystem(T,camera,id=>({
    mount:{tracked:['surf','fpv','motorCabin'].includes(id),range:4,maxTilt:1.4,
      relative:id.startsWith('npc-'),waterline:id==='line',minDistance:2,maxDistance:22},
    orbit:{angle:1,tilt:.3,distance:10}
  }));
  function track(origin=new T.Vector3(),attitude=new T.Quaternion()){
    camera.position.copy(origin);
    camera.quaternion.copy(attitude);
    controls.projection(52);
    controls.apply(4,.1,false,()=>-14);
  }
  return {controls,camera,track};
}

test('each new view starts at its own mount, switching back restores adjustments and Home is local',()=>{
  const {controls,camera,track}=fixture();
  controls.select('surf');
  track();
  controls.turn(.5,.25);
  controls.pan(16,8,720);
  controls.zoom(.75);
  track();
  const pose=camera.clone();
  assert.ok(pose.position.length()>0 && pose.fov<52 && pose.quaternion.w<1);
  controls.select('fpv');
  track();
  assert.ok(camera.position.length()===0 && camera.quaternion.w===1);
  assert.ok(Math.abs(camera.fov-52)<1e-10);
  controls.zoom(1.5);
  controls.select('surf');
  track();
  assert.ok(pose.position.equals(camera.position) && pose.quaternion.equals(camera.quaternion));
  assert.equal(camera.fov,pose.fov);
  controls.reset('surf');
  track();
  assert.equal(camera.position.length(),0);
  assert.equal(camera.quaternion.w,1);
  assert.equal(controls.select('fpv').zoom,1.5);
});

test('the observer follows a moving sensor without changing the sensor or accumulating offsets',()=>{
  const {controls,camera,track}=fixture();
  controls.select('fpv');
  track();
  controls.turn(.4,-.2);
  controls.pan(10,-6,360);
  track();
  const first=camera.clone();
  const point=new T.Vector3(3,2,1);
  const q=new T.Quaternion().setFromAxisAngle(new T.Vector3(0,0,1),Math.PI/2);
  const expected=first.position.clone().applyQuaternion(q).add(point);
  const facing=q.clone().multiply(first.quaternion);
  // The sensor mount rotates its up vector with its body.
  camera.up.applyQuaternion(q);
  for(let i=0;i<10;i++)track(point,q);
  assert.ok(camera.position.distanceTo(expected)<1e-9);
  assert.ok(camera.quaternion.angleTo(facing)<1e-7);
  assert.deepEqual(point.toArray(),[3,2,1]);
  assert.ok(Math.abs(q.w-Math.SQRT1_2)<1e-9);
  controls.keys.add('Numpad8');
  track(point,q);
  assert.ok(camera.position.distanceTo(expected)>.39);
  controls.select('motorCabin');
  track(point,q);
  assert.equal(controls.keys.size,0);
  assert.ok(camera.position.equals(point));
});

test('orbit, waterline tilt, NPC zoom and mounted controls survive a session restore independently',()=>{
  const {controls,track}=fixture();
  for(const id of ['deck','line','npc-2','motorCabin']){
    controls.select(id);
    track();
    controls.turn(.3,.15);
    controls.zoom(.8);
    controls.pan(12,9,720);
  }
  assert.equal(controls.select('deck').orbit.distance,8);
  assert.equal(controls.select('line').look.pitch,-.15);
  assert.equal(controls.select('npc-2').zoom,.8);
  const next=fixture().controls;
  next.restore(JSON.parse(JSON.stringify(controls.snapshot())),'deck');
  assert.deepEqual(next.snapshot(),controls.snapshot());
  assert.equal(next.select('drone-deck').orbit.distance,10);
  next.remove('npc-2');
  assert.equal(next.select('npc-2').zoom,1);
});

test('a sideways drag on a pitched beach camera keeps the horizon level, including during free flight',()=>{
  const {controls,camera,track}=fixture();
  camera.up.set(0,0,1);
  camera.lookAt(-5,-1,-1);
  const base=camera.quaternion.clone();
  const direction=()=>camera.getWorldDirection(new T.Vector3());
  const height=direction().z;
  const roll=()=>new T.Vector3(1,0,0).applyQuaternion(camera.quaternion).z;
  controls.select('surf');
  controls.turn(-1,0);
  track(new T.Vector3(),base);
  assert.ok(Math.abs(roll())<1e-9);
  assert.ok(Math.abs(direction().z-height)<1e-9);
  controls.keys.add('Numpad4');
  track(new T.Vector3(),base);
  controls.turn(-.87,.18);
  track(new T.Vector3(),base);
  assert.ok(Math.abs(roll())<1e-9);
  assert.ok(direction().z<height);
});

test('pan, free flight and orbit stay above the local beach or seabed without clamping to sea level',()=>{
  const {camera,controls}=fixture();
  const bed=x=>x<0?-4:1;
  function draw(x,z,guard){
    camera.position.set(x,0,z);
    camera.quaternion.setFromAxisAngle(new T.Vector3(1,0,0),Math.PI/2);
    controls.apply(4,.1,false,bed,.20,guard);
    return camera.position.z;
  }
  controls.select('surf');
  draw(1,2);
  controls.pan(0,-800,360);
  assert.equal(draw(1,2),1.2);
  controls.pan(0,10,360);
  assert.ok(draw(1,2)>1.2);
  controls.reset('surf');
  assert.equal(draw(-2,-2),-2);
  assert.equal(draw(-2,-6),-3.8);
  controls.keys.add('Numpad2');
  assert.equal(draw(-2,-6),-3.8);
  controls.select('deck');
  assert.equal(draw(-2,-2,eye=>{eye.position.x=3;}),1.2);
});

test('F-16 follow tracks heading through a full roll with a level horizon',async()=>{
  const {readFile}=await import('node:fs/promises');
  const path=new URL('../../../modelica/packs/RumPakStd/Entities/F16/model.json',import.meta.url);
  const [follow,cockpit]=JSON.parse(await readFile(path)).cameras;
  const camera=new T.PerspectiveCamera(),body=new T.Group(),root=new T.Group();
  body.add(root);
  root.rotation.x=-Math.PI/2;
  const rig=cameraSystem(T,camera,id=>modelCameraComponents(id===follow.id?follow:cockpit));
  rig.select(follow.id);
  for(const heading of [0,.8,-2]){
    const axis=new T.Vector3(Math.cos(heading),0,-Math.sin(heading));
    for(let i=0;i<=16;i++){
      body.rotation.set(i*Math.PI/8,heading,0,'YXZ');
      rig.place({...follow,anchor:root,frame:root});
      assert(camera.up.distanceTo(new T.Vector3(0,1,0))<1e-8);
      const expected=axis.clone().multiplyScalar(-follow.orbit.distance*Math.cos(follow.orbit.tilt));
      expected.y=follow.offset[2]+follow.orbit.distance*Math.sin(follow.orbit.tilt);
      assert(camera.position.distanceTo(expected)<1e-8);
    }
  }
  rig.select(cockpit.id);
  body.rotation.set(Math.PI,0,0);
  rig.place({...cockpit,anchor:root,frame:root});
  assert(camera.up.y<-.99);
});
