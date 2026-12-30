// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import assert from 'node:assert/strict';
import childProcess from 'node:child_process';
import {EventEmitter,once} from 'node:events';
import {mkdtempSync,rmSync,writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {PassThrough} from 'node:stream';
import test from 'node:test';
import {gpu,observeMemory} from '../training/device.mjs';

const a='GPU-a0000000-0000-4000-8000-000000000001',b='GPU-a1111111-0000-4000-8000-000000000002';
const device={id:a+'@595.71.05',name:'Test A',freeBytes:100*1024**2,totalBytes:512*1024**2};
const first=[a,'Test A','595.71.05','100','512','00000000:21:00.0','[N/A]'];
const second=[b,'Test B','595.71.05','200','512','00000000:04:00.0','Disabled'];
const linux={skip:process.platform!=='linux'};

function environment(t,key,value){
  const before=process.env[key];
  if(value===undefined)delete process.env[key];
  else process.env[key]=value;
  t.after(()=>{
    if(before===undefined)delete process.env[key];
    else process.env[key]=before;
  });
}

function inventory(t){
  const folder=mkdtempSync(join(tmpdir(),'rumoca-smi-'));
  t.after(()=>rmSync(folder,{recursive:true,force:true}));
  environment(t,'PATH',folder);
  environment(t,'CUDA_VISIBLE_DEVICES');
  environment(t,'CUDA_DEVICE_ORDER');
  return (...rows)=>{
    const text=rows.map(row=>row.join(', ')).join('\n')+'\n';
    writeFileSync(join(folder,'nvidia-smi'),'#!'+process.execPath+'\n'+
      "if(!process.argv[2].startsWith('--query-gpu='))process.exit(1);\n"+
      'process.stdout.write('+JSON.stringify(text)+');\n',{mode:0o700});
  };
}

test('GPU identity includes the driver, never free memory, and disabled or unknown hardware gives no estimate',linux,async t=>{
  const show=inventory(t);
  assert.equal(await gpu(),null);
  show(first);
  assert.deepEqual(await gpu(),device);
  show(first.with(3,'0'));
  assert.deepEqual(await gpu(),{...device,freeBytes:0});
  show(first.with(2,'600.24'));
  assert.equal((await gpu()).id,a+'@600.24');
  for(const row of [first.with(3,'[N/A]'),first.with(3,'513'),first.with(4,'0'),first.with(6,'Enabled')]){
    show(row);
    assert.equal(await gpu(),null);
  }
  show(first);
  process.env.CUDA_VISIBLE_DEVICES='0';
  assert.deepEqual(await gpu(),device);
  for(const mask of ['','-1','1','0,1',b,'MIG-'+a]){
    process.env.CUDA_VISIBLE_DEVICES=mask;
    assert.equal(await gpu(),null);
  }
});

test('multiple GPUs require a unique UUID or an ordinal with known CUDA ordering',linux,async t=>{
  inventory(t)(first,second);
  assert.equal(await gpu(),null);
  process.env.CUDA_VISIBLE_DEVICES='GPU-a';
  assert.equal(await gpu(),null);
  process.env.CUDA_VISIBLE_DEVICES='GPU-a00';
  assert.deepEqual(await gpu(),device);
  process.env.CUDA_VISIBLE_DEVICES=b;
  assert.equal((await gpu()).name,'Test B');
  process.env.CUDA_VISIBLE_DEVICES='1';
  assert.equal(await gpu(),null);
  process.env.CUDA_DEVICE_ORDER='PCI_BUS_ID';
  assert.deepEqual(await gpu(),device);
});

// Give the sampler real procfs entries for the leader, a subprocess and this unrelated test runner.
async function launcher(t){
  const child=childProcess.spawn(process.execPath,['-e',`
    const worker=require('node:child_process').spawn(process.execPath,['-e','setInterval(()=>{},5000)']);
    worker.on('close',()=>process.exit());
    process.once('message',()=>worker.kill());
    process.once('disconnect',()=>worker.kill());
    process.send(worker.pid);
  `],{detached:true,stdio:['ignore','ignore','ignore','ipc']});
  t.after(()=>{
    if(child.exitCode===null&&child.signalCode===null)process.kill(-child.pid,'SIGKILL');
  });
  const [worker]=await once(child,'message');
  async function end(){
    const closed=once(child,'close');
    child.send('done');
    await closed;
  }
  return {child,worker,end};
}

function monitor(t){
  const smi=Object.assign(new EventEmitter(),{
    stdout:new PassThrough(),
    kill(signal){this.killed=signal;queueMicrotask(()=>this.emit('close',null,signal));},
  });
  const call=t.mock.method(childProcess,'spawn',()=>smi);
  return {smi,call};
}

const row=(pid,used,ms='000',uuid=a)=>[pid,used,uuid,'2026/12/30 00:00:00.'+ms].join(', ')+'\n';

test('peak sums simultaneous learner and worker rows across pipe chunks, excluding other jobs and devices',linux,async t=>{
  const {child,worker,end}=await launcher(t);
  const {smi,call}=monitor(t);
  const stop=observeMemory(child,device);
  assert.equal(call.mock.callCount(),1);
  const [bin,args]=call.mock.calls[0].arguments;
  assert.equal(bin,'nvidia-smi');
  assert.ok(args.includes('--query-compute-apps=pid,used_gpu_memory,gpu_uuid,timestamp'));
  assert.ok(args.some(x=>/^--loop-ms=\d+$/.test(x)));
  const samples=row(child.pid,28)+row(worker,8)+row(process.pid,300)+row(worker,400,'000',b)+
    row(child.pid,2,'200')+row(worker,31,'200');
  for(let i=0;i<samples.length;i+=37)smi.stdout.write(samples.slice(i,i+37));
  await end();
  assert.equal(smi.killed,'SIGKILL');
  assert.equal(await stop(),36*1024**2);
  assert.equal(await stop(),36*1024**2);
});

test('missing measurements, unsupported readings and ambiguous snapshots cannot authorize a batch',linux,async t=>{
  const {child,worker,end}=await launcher(t);
  for(const sample of ['',row(worker,0),row(process.pid,30),row(worker,400,'000',b),row(child.pid,10)+row(worker,'[N/A]'),
    row(worker,45)+row(worker,46),row(child.pid,450)+row(worker,80),'x'.repeat(4096)]){
    const {smi,call}=monitor(t);
    const stop=observeMemory(child,device);
    smi.stdout.write(sample);
    assert.equal(await stop(),null);
    assert.equal(smi.killed,'SIGKILL');
    call.mock.restore();
  }
  await end();
});

test('no sampler is launched without a detached group and an identified GPU',linux,async t=>{
  const {child,worker,end}=await launcher(t);
  const {call}=monitor(t);
  assert.equal(await observeMemory(child,null)(),null);
  assert.equal(await observeMemory({pid:worker,exitCode:null,signalCode:null},device)(),null);
  await end();
  assert.equal(await observeMemory(child,device)(),null);
  assert.equal(call.mock.callCount(),0);
});

test('a failed sampler discards partial readings and leaves the learner alive',linux,async t=>{
  const {child,worker,end}=await launcher(t);
  const {smi}=monitor(t);
  const stop=observeMemory(child,device);
  smi.stdout.write(row(worker,26));
  smi.emit('close',1,null);
  assert.equal(await stop(),null);
  assert.equal(child.exitCode,null);
  await end();
});

test('a monitor that never closes cannot block calibration or supply a partial peak',linux,async t=>{
  const {child,worker,end}=await launcher(t);
  const {smi}=monitor(t);
  smi.kill=()=>false;
  smi.unref=()=>{smi.detached=true;};
  const stop=observeMemory(child,device);
  smi.stdout.write(row(worker,52));
  await end();
  assert.equal(await stop(),null);
  assert.equal(smi.detached,true);
  assert.equal(smi.stdout.destroyed,true);
});

test('unavailable SMI executable leaves no monitor and no invented memory',linux,async t=>{
  const {child,end}=await launcher(t);
  inventory(t);
  const stop=observeMemory(child,device);
  await end();
  assert.equal(await stop(),null);
});
