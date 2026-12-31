// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import assert from 'node:assert/strict';
import {appendFileSync,mkdirSync,mkdtempSync,rmSync,writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {parseArgs} from 'node:util';
import {pollenRecording} from '../training/pollen.mjs';

function fixture(t,n=5,batch){
  const root=mkdtempSync(join(tmpdir(),'rumoca-pollen-'));
  t.after(()=>rmSync(root,{recursive:true,force:true}));
  const dir=batch===undefined?join(root,'Mjlab-Velocity-Flat-MicroDuck','rollout'):join(root,'rollouts');
  const frames=join(dir,'frames.npy'),index=join(dir,'index.jsonl');
  const reader=pollenRecording(root,n,2,batch);
  function start(overrides={}){
    mkdirSync(dir,{recursive:true});
    writeFileSync(frames,'');
    writeFileSync(index,'');
    writeFileSync(join(dir,'layout.json'),JSON.stringify({
      backend:'mujoco-warp',environments:n,worlds:Array.from({length:n},(_,i)=>i),
      seconds_per_frame:.02,positions:22,velocities:21,action_width:15,
      columns:['qpos','qvel','policy_action','reward','done'],...overrides,
    }));
  }
  function entry(iteration,offset){
    return JSON.stringify({iteration,offset,training_elapsed_seconds:iteration+.25,
      frames:24,total_steps:24*(batch??n)*(iteration+1)})+'\n';
  }
  return {root,frames,index,reader,start,entry};
}

function clip(n){
  const data=Buffer.alloc(128+n*24*60*4);
  data.write('\x93NUMPY\x01\x00',0,'latin1');
  data.writeUInt16LE(118,8);
  const header="{'descr': '<f4', 'fortran_order': False, 'shape': (24, "+n+", 60), }";
  data.write(header.padEnd(117)+'\n',10);
  for(let i=0;i<n*24;i++){
    const offset=128+i*240;
    // Deliberately distinct head roll, mouth and right hip yaw.
    const pose=[.125,-.25,.12,.5,-.5,.5,-.5, 1,2,3,4,5, 6,7,8,9,99, 10,11,12,13,14];
    pose.forEach((v,k)=>data.writeFloatLE(v,offset+k*4));
    data.writeFloatLE(i%2?2:-1,offset+232);
    data.writeFloatLE(i===n+1?1:0,offset+236);
  }
  return data;
}

test('Rumoca samples use full scene origins and full-batch step counts',t=>{
  const {frames,index,reader,start,entry}=fixture(t,2,4096);
  start({backend:'rumoca-cuda',environments:4096});
  appendFileSync(frames,clip(2));
  appendFileSync(index,entry(0,0));
  assert.equal(reader.read([]),2);
  const data=reader.window(0);
  assert.equal(data.length,24*2*88);
  assert.equal(data.readFloatLE(0),.125-63);
  assert.equal(data.readFloatLE(4),-.25+63);
  assert.equal(data.readFloatLE(92),-.25+61);
});

test('Pollen samples reject an unverified or mismatched full scene size',t=>{
  for(const layout of [{backend:'mujoco-warp',environments:4096},{backend:'rumoca-cuda',environments:64}]){
    const {reader,start}=fixture(t,2,4096);
    start(layout);
    assert.throws(()=>reader.read([]),/layout/);
  }
});

test('Pollen exposes the idle rig and honors the recorded budget during playback',t=>{
  const idle=pollenRecording(undefined,1,5);
  assert.equal(idle.read([]),0);
  assert.equal(idle.q0.length,21);
  assert.ok(idle.bytes>=24*60*4);
  const {root,reader,start}=fixture(t,1);
  start();
  writeFileSync(join(root,'manifest.json'),JSON.stringify({environments:1,iterations_override:17}));
  assert.equal(reader.read([]),17);
  assert.deepEqual(reader.q0,idle.q0);
});

test('Pollen publishes only complete updates and counts terminations across windows',t=>{
  const {frames,index,reader,start,entry}=fixture(t),history=[];
  const a=clip(5),b=clip(5);
  assert.equal(reader.read(history),0);
  start();
  assert.equal(reader.read(history),2);
  appendFileSync(frames,a.subarray(0,700));
  reader.read(history);
  assert.deepEqual(history,[]);
  appendFileSync(frames,a.subarray(700));
  appendFileSync(index,entry(0,0).trimEnd());
  reader.read(history);
  assert.throws(()=>reader.window(0),/Unpublished/);
  appendFileSync(index,'\n');
  reader.read(history);
  reader.read(history);
  assert.deepEqual(history,[[.25,.5,1]]);
  b.writeFloatLE(-4,128+232);
  b.writeFloatLE(1,128+236);
  appendFileSync(frames,b);
  appendFileSync(index,entry(1,a.length));
  assert.equal(reader.read(history),2);
  assert.deepEqual(history,[[.25,.5,1],[1.25,57/120,3]]);
  assert.equal(reader.window(1).readInt32LE(84),0);
  assert.equal(reader.window(0).readInt32LE(84),1);
  assert.throws(()=>reader.window(-1),RangeError);
  assert.throws(()=>reader.window(2),RangeError);
  writeFileSync(index,'');
  assert.throws(()=>reader.read(history),/Truncated/);
});

test('Pollen removes MJLab grid origins, preserves wxyz and skips only the mouth',t=>{
  const {frames,index,reader,start,entry}=fixture(t);
  start();
  appendFileSync(frames,clip(5));
  appendFileSync(index,entry(0,0));
  assert.equal(reader.steps,24);
  assert.equal(reader.dt,.02);
  assert.deepEqual(reader.q0,[0,0,.12,1,0,0,0,0,-.0872665,-.457924,-.00494,.452984,
    .349066,.349066,0,0,0,.0872665,.457924,.00494,-.452984]);
  const out=reader.window(0);
  assert.ok(Buffer.isBuffer(out));
  assert.equal(out.length,24*5*88);
  const origins=[[2,-1],[2,1],[0,-1],[0,1],[-2,-1]];
  for(let i=0;i<120;i++){
    const [x,y]=origins[i%5];
    assert.deepEqual(Array.from({length:21},(_,k)=>out.readFloatLE(88*i+4*k)),
      [.125-x,-.25-y,Math.fround(.12),.5,-.5,.5,-.5,1,2,3,4,5,6,7,8,9,10,11,12,13,14]);
    assert.equal(out.readInt32LE(88*i+84),i===6?0:1);
  }
});

for(const n of [1,257]){
  test('Pollen reads through the last step with '+n+(n===1?' world':' worlds'),t=>{
    const {frames,index,reader,start,entry}=fixture(t,n),history=[];
    start();
    const data=clip(n);
    data.writeFloatLE(1,data.length-4);
    data.writeFloatLE(-3,data.length-240+21*4);
    appendFileSync(frames,data);
    appendFileSync(index,entry(0,0));
    assert.equal(reader.read(history),2);
    assert.deepEqual(history,[[.25,.5,2]]);
    const packet=reader.window(0);
    assert.equal(packet.length,24*n*88);
    assert.equal(packet.readFloatLE(packet.length-8),-3);
    assert.equal(packet.readInt32LE(packet.length-4),0);
    if(n===1)assert.equal(packet.readFloatLE(0),.125);
  });
}

test('Pollen rejects skipped iterations, corrupt offsets and backwards training clocks',t=>{
  for(const patch of [{iteration:2},{offset:1},{total_steps:1},{training_elapsed_seconds:.125}]){
    const {frames,index,reader,start,entry}=fixture(t,1),a=clip(1),history=[];
    start();
    appendFileSync(frames,a);
    appendFileSync(index,entry(0,0));
    reader.read(history);
    appendFileSync(frames,a);
    appendFileSync(index,JSON.stringify({...JSON.parse(entry(1,a.length)),...patch})+'\n');
    assert.throws(()=>reader.read(history),/Inconsistent/);
    assert.equal(history.length,1);
  }
});

test('Pollen rejects mismatched dimensions, non-finite metrics and incomplete indexed arrays',t=>{
  for(const invalid of [{positions:21},{seconds_per_frame:.01},{worlds:[1]},{environments:2}]){
    const {start,reader}=fixture(t,1);
    start(invalid);
    assert.throws(()=>reader.read([]),/layout/);
  }
  for(const [edit,error] of [
    [a=>a.write('>f4',a.indexOf('<f4')),/NumPy/],
    [a=>a.writeFloatLE(NaN,128+232),/reward/],
    [a=>a.writeFloatLE(.5,128+236),/reset/],
    [a=>a.fill(0,0,8),/header/],
  ]){
    const {frames,index,reader,start,entry}=fixture(t,1),a=clip(1);
    start();
    edit(a);
    appendFileSync(frames,a);
    appendFileSync(index,entry(0,0));
    const history=[];
    assert.throws(()=>reader.read(history),error);
    assert.deepEqual(history,[]);
  }
  const {frames,index,reader,start,entry}=fixture(t,1);
  start();
  appendFileSync(frames,clip(1).subarray(0,-1));
  appendFileSync(index,entry(0,0));
  assert.throws(()=>reader.read([]),/Truncated/);
});

// Optional archived 8-world sample of the 4096-world walking-recorded run:
// node packages/lab/test/pollen-recording.test.mjs --archived FOLDER
const {values:{archived}}=parseArgs({options:{archived:{type:'string'}}});
test('Pollen replays the archived flat walk and original reset flags',{skip:!archived},()=>{
  const reader=pollenRecording(archived,8,5),history=[];
  assert.equal(reader.read(history),50000);
  assert.equal(history.length,117);
  assert.deepEqual(history[0],[5.6542727230116725,.011132987919457568,1]);
  assert.deepEqual(history.at(-1),[363.2912987059972,.10597643087385222,203]);
  const first=reader.window(0);
  assert.equal(first.readFloatLE(0),-.1718902587890625);
  assert.equal(first.readFloatLE(4),.057308197021484375);
  assert.equal(first.readInt32LE(first.length-4),0);
  let resets=0;
  for(let i=0;i<history.length;i++){
    const frame=reader.window(i);
    for(let j=84;j<frame.length;j+=88)if(frame.readInt32LE(j)===0)resets++;
    assert.equal(resets,history[i][2]);
  }
});
