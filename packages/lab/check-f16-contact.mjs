import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {pathToFileURL} from 'node:url';
import {loadFmuIndex,openFmuSession} from './viewer/fmu-session.mjs';
import {bindWater,waterIndex} from './viewer/worlds/city/flight-water.mjs';

const [root] = process.argv.slice(2);
const base = pathToFileURL(root + '/');
const fetch = async url => new Response(await readFile(new URL(url)));
const {index: file, sha256} = await (await fetch(new URL('manifest.json',base))).json();
const index = await loadFmuIndex(new URL(file,base).href,sha256,{fetch});
const knot=1852/3600;
const open=parameters=>openFmuSession({index,base,fetch,parameters});
const outputs=(session,...names)=>session.bind_outputs(JSON.stringify(names));

async function water() {
  const triangle=[[0,0],[0,12],[12,0]];
  const contains=waterIndex([triangle]);
  assert(contains(1,2) && contains(6,6) && !contains(8,8) && !contains(-2,0));
  for(const airborne of [false,true]){
    const session=await open({approachStart:Number(airborne)});
    const pose=outputs(session,'render.pose[1,1]','render.pose[1,2]');
    const read=outputs(session,'ditchTime','crashTime','wheelLoad');
    // A narrow flooded patch under the left main wheel only.
    const [x,y]=session.read_bound(outputs(session,'collisionWheels[2,1]','collisionWheels[2,2]'));
    const names=[1,2,3].flatMap(i=>[1,2].map(j=>`collisionWheels[${i},${j}]`));
    const wheels=outputs(session,...names);
    const update=bindWater(session,airborne?()=>true:(a,b)=>Math.hypot(x-a,y-b)<.6,names);
    for(let i=0;i<25;i++){
      update(...session.read_bound(pose),session.read_bound(wheels));
      session.step(.02);
    }
    const [ditch,crash,load]=session.read_bound(read);
    console.log({airborne,ditch,crash,load});
    assert(airborne ? ditch<0 && crash<0 : ditch>=0 && ditch===crash);
    session.reset();
    assert(session.read_bound(outputs(session,'ditchTime'))[0]<0);
    session.free();
  }
}

async function coast(soft) {
  const session=await open({rolloutAirspeed:15*knot,...(soft?{startHeading:-Math.PI/2}:{})});
  session.set_inputs('[["engineCutoffCommand",1]]');
  for(let i=0;i<150;i++)session.step(.02);
  const [speed,grass]=session.read_bound(outputs(session,'airspeed','grassContact[1]'));
  console.log({soft,speed,grass});
  assert.equal(grass,Number(soft));
  session.free();
  return speed;
}

async function turn() {
  const session=await open({rolloutAirspeed:20*knot});
  const read=outputs(session,'hudBank','hudHeading','damage');
  let peak=0;
  for(let i=0;i<300;i++){
    if(i===29)session.set_inputs(JSON.stringify([['rudderCommand',-8*Math.PI/180]]));
    session.step(.02);
    const [bank,,damage]=session.read_bound(read);
    peak=Math.max(peak,Math.abs(bank)*180/Math.PI);
    assert.equal(damage,0);
  }
  const heading=session.read_bound(read)[1];
  console.log({peak,heading});
  assert(peak<9 && heading>120);
  session.free();
}

async function stop() {
  const session=await open({rolloutAirspeed:140*knot});
  const read=outputs(session,'render.pose[1,1]','render.pose[1,2]','airspeed','damage','speedBrakeAngle');
  const [east,north]=session.read_bound(read);
  session.set_inputs('[["throttle",0],["brakeCommand",1],["speedBrakeCommand",1],["flapCommand",1]]');
  while(session.time()<35 && session.read_bound(read)[2]>.5)session.step(.02);
  const [x,y,v,d,angle]=session.read_bound(read);
  const metres=Math.hypot(x-east,y-north);
  console.log({metres,v,d,angle});
  assert(metres>600 && metres<1000 && v<=.5 && d===0 && angle>.7);
  session.free();
}

async function impact() {
  const damages=['leftWingDamage','rightWingDamage','leftStabilatorDamage','rightStabilatorDamage','finDamage'];
  const session=await open({rolloutAirspeed:115});
  for(const [part,i] of [4,5,24,25,7].entries()){
    session.reset();
    const bound=outputs(session,...[1,2,3,4].map(k=>'collisionProbes['+i+','+k+']'),...damages,'crashTime');
    const [x,y,z,r]=session.read_bound(bound);
    const yaw=-.158735;
    // Keep the back face clear of the neighboring wing when testing the stabilator.
    const length=.35;
    const box=[x+(r+length+.10)*Math.cos(yaw),y+(r+length+.10)*Math.sin(yaw),z,length,.18,.18,yaw];
    session.set_inputs(JSON.stringify(box.map((v,j)=>['placedObstacles[1,'+(j+1)+']',v])));
    session.step(.02);
    const values=session.read_bound(bound);
    assert.equal(values[3],0);
    assert.deepEqual(Array.from(values.slice(4,9)),damages.map((_,k)=>Number(k===part)));
    assert(values[9]<0);
  }
  session.free();
}

async function flapSchedule() {
  const degree=Math.PI/180;
  const angles=['flapExtension','leftFlaperon','rightFlaperon','leadingEdgeAngle'];
  const runway=await open({});
  runway.step(.02);
  const [extension,left,right,leading]=runway.read_bound(outputs(runway,...angles));
  assert.equal(extension,1);
  assert(Math.abs(left-20*degree)<1e-6 && Math.abs(right-left)<1e-6);
  assert(Math.abs(leading+2*degree)<1e-6);
  runway.free();
  const approach=await open({approachStart:1});
  const read=outputs(approach,...angles);
  approach.set_inputs('[["gearCommand",0]]');
  for(let i=0;i<90;i++)approach.step(.02);
  const [up,,,automatic]=approach.read_bound(read);
  assert(up<.01 && automatic>leading);
  approach.set_inputs('[["flapCommand",1]]');
  for(let i=0;i<90;i++)approach.step(.02);
  assert(approach.read_bound(read)[0]>.99);
  approach.free();
  const fast=await open({cloudStart:1,cloudAirspeed:270});
  fast.set_inputs('[["gearCommand",1],["flapCommand",1]]');
  for(let i=0;i<50;i++)fast.step(.02);
  assert(fast.read_bound(outputs(fast,...angles))[0]<.01);
  fast.free();
}

await flapSchedule();
await water();
assert(await coast(true)<await coast(false)-1);
await impact();
await turn();
await stop();
