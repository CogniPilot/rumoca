// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import assert from 'node:assert/strict';
import {appendFileSync,mkdtempSync,rmSync,truncateSync,writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {recording} from '../training/recording.mjs';

import {durationLabel} from '../viewer/training/reward.mjs';

test('elapsed times use minutes and seconds, carrying across minute boundaries',()=>{
  assert.equal(durationLabel(0),'0:00');
  assert.equal(durationLabel(59.7),'1:00');
  assert.equal(durationLabel(119.99,true),'2:00.0');
  assert.equal(durationLabel(875.23),'14:35');
  assert.equal(durationLabel(3602.43,true),'60:02.4');
  assert.equal(durationLabel(NaN),'—');
});

function fixture(t,{worlds=2,steps=8,width=21}={}){
  const dir=mkdtempSync(join(tmpdir(),'rumoca-training-test-'));
  t.after(()=>rmSync(dir,{recursive:true,force:true}));
  const task={worlds,steps,q0:[0,0,.25,1,...Array(width-4).fill(0)],dt:.02};
  const file=join(dir,'poses.bin'),header=Buffer.alloc(24);
  header.write('RUMLAB01');
  [worlds,steps,2,width].forEach((v,i)=>header.writeUInt32LE(v,8+4*i));
  const dataBytes=steps*worlds*(width+1)*4;
  function update(seconds,reward,falls){
    const data=Buffer.alloc(dataBytes+12);
    data.writeInt32LE(137,dataBytes-4);
    [seconds,reward,falls].forEach((v,i)=>data.writeFloatLE(v,dataBytes+4*i));
    return data;
  }
  return {dir,file,header,update,reader:recording(dir,task),dataBytes,task};
}

for(const shape of [{worlds:2,steps:8,width:21},{worlds:3,steps:5,width:7}]){
  test('Lab publishes complete RUMLAB01 windows without metrics for '+shape.width+' pose coordinates',t=>{
    const {file,header,update,reader,dataBytes,task}=fixture(t,shape),history=[];
    assert.equal(reader.read(history),0);
    appendFileSync(file,header.subarray(0,23));
    assert.equal(reader.read(history),0);
    appendFileSync(file,header.subarray(23));
    const a=update(.5,.0625,1),b=update(.75,-.25,2);
    assert.equal(reader.bytes,a.length);
    assert.deepEqual([reader.steps,reader.dt,reader.q0],[task.steps,task.dt,task.q0]);
    appendFileSync(file,a.subarray(0,-1));
    assert.equal(reader.read(history),2);
    assert.deepEqual(history,[]);
    appendFileSync(file,a.subarray(-1));
    reader.read(history);
    assert.deepEqual(history,[[.5,.0625,1]]);
    appendFileSync(file,b);
    reader.read(history);
    reader.read(history);
    assert.deepEqual(history,[[.5,.0625,1],[.75,-.25,2]]);
    const start=24+a.length;
    assert.deepEqual(reader.window(1),{file,range:{start,end:start+dataBytes-1}});
    appendFileSync(file,Buffer.of(0));
    assert.throws(()=>reader.read(history),/size/);
    truncateSync(file,start);
    assert.throws(()=>reader.read(history),/size/);
  });
}

test('Lab rejects obsolete headers and incompatible task shapes before reading metrics',t=>{
  const {file,header,task,reader,dir}=fixture(t);
  writeFileSync(file,header);
  for(const delta of [{worlds:1},{steps:4},{q0:task.q0.slice(1)}]){
    assert.throws(()=>recording(dir,{...task,...delta}).read([]),/layout/);
  }
  header.writeUInt32LE(0,16);
  writeFileSync(file,header);
  assert.throws(()=>reader.read([]),/size/);
  header.writeUInt32LE(2,16);
  header.write('RUMDUCK1');
  writeFileSync(file,header);
  assert.throws(()=>reader.read([]),/layout/);
});

test('invalid time, reward and cumulative terminations never enter the published history',t=>{
  const {file,header,reader,update}=fixture(t);
  const first=update(.5,.03,7);
  for(const bad of [[.5,.04,7],[Infinity,.04,7],[.7,NaN,10],[.7,.04,6],[.7,.04,7.5]]){
    const history=[];
    writeFileSync(file,Buffer.concat([header,first,update(...bad)]));
    assert.throws(()=>reader.read(history),/metrics/);
    assert.deepEqual(history,[[.5,Math.fround(.03),7]]);
  }
});
