// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtempSync,readFileSync,readdirSync,rmSync,writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {Deployment} from '../training/deployment.mjs';
import {schedule,Sizing,timing} from '../training/schedule.mjs';

const mib=1024**2,ms=1e6,horizon=4;
const device={id:'fixture@1',name:'Fixture',freeBytes:10*mib,totalBytes:12*mib};
const counts=[1,2,3,4,5,6,7,8,9],anchors=[2,4,6,8];

function folder(t){
  const root=mkdtempSync(join(tmpdir(),'lab-sizing-'));
  t.after(()=>rmSync(root,{recursive:true,force:true}));
  return root;
}

function row(count,milliseconds){
  const nanos=milliseconds*ms;
  return timing(count,horizon,{warm:count*horizon*1e9/nanos,samples:Array(5).fill(nanos)},count*mib);
}

// Use the shape of the hardware CLI's response. Five is predicted fastest,
// eight is the best calibration anchor, and six wins independent validation.
function plan({trials,counts,budget}){
  const candidates=counts.filter(n=>n>=trials[0].count&&n<=trials.at(-1).count&&n*mib<=budget).map(count=>{
    const {rate,bytes,nanos}=row(count,count===5?5:count+4);
    return {count,rate,bytes,nanos,measured:trials.some(t=>t.count===count)};
  });
  const selected=candidates.reduce((best,r)=>r.rate>(best?.rate??0)?r:best,null);
  return {method:'fixture',error_percent:3.5,candidates,selected:structuredClone(selected)};
}

function fixture(options={}){
  const probes=[],requests=[];
  const config={
    counts,anchors,horizon,reserveMiB:2,hardware:async()=>device,
    async probe(count,hardware,watch,validation){
      probes.push({count,hardware,watch,validation});
      return row(count,validation?({4:9,5:10,6:9,8:14}[count]??count+4):count+4);
    },
    async estimate(input){
      requests.push(input);
      return input.action==='plan'?plan(input):{warn:true};
    },
    ...options,
  };
  return {sizing:new Sizing(config),probes,requests};
}

test('validation measures the forecast, its two neighbors and the fastest anchor before recommending a batch',async()=>{
  const {sizing,requests,probes}=fixture();
  await sizing.run(true);
  assert.deepEqual(probes.map(p=>p.count),[...anchors,5,4,6,8]);
  assert.ok(probes.every((p,i)=>p.hardware===device&&p.watch&&p.validation===(i>=anchors.length)));
  assert.deepEqual(requests[0],{action:'plan',counts,horizon,budget:8*mib,
    trials:anchors.map(count=>({count,nanos:(count+4)*ms,bytes:count*mib}))});
  assert.deepEqual(requests[1],{action:'check',predicted:5*ms,samples:Array(5).fill(10*ms)});
  const {recommendation,planning}=sizing.status();
  assert.equal(recommendation,6);
  assert.equal(planning.chosen.count,6);
  assert.equal(planning.forecast.count,5);
  assert.equal(planning.loaded,false);
  assert.equal(planning.fitError,3.5);
  assert.equal(planning.check.drift,true);
  assert.equal(planning.check.error,100);
  assert.ok(Math.abs(planning.check.regret-100/3)<1e-8);
  assert.match(planning.notice,/recalibrate/i);

  const summary={warm:1200,samples:Array(5).fill(20*ms)};
  await sizing.compare(5,summary);
  assert.equal(requests.length,2);
  await sizing.compare(6,summary);
  assert.deepEqual(requests[2],{action:'check',predicted:10*ms,samples:summary.samples});
  assert.deepEqual(sizing.status().planning.actual,{count:6,rate:1200,nanos:20*ms,samples:5,drift:true,error:100});
  assert.match(sizing.status().planning.notice,/drift/i);
});

test('a ranking reversal shows up even when individual validation misses pass the drift test',async()=>{
  for(const overlap of [true,false]){
    const {sizing}=fixture();
    const probe=sizing.probe;
    sizing.estimate=async q=>q.action==='plan'?plan(q):{warn:false};
    sizing.probe=async(...args)=>{
      const r=await probe(...args);
      if(overlap&&r.count===6)r.samples=[8,8,8,8,13].map(n=>n*ms);
      return r;
    };
    await sizing.run(true);
    assert.equal(sizing.check.ranking,overlap?'overlap':'reversed');
    assert.equal(sizing.selected.count,6);
    assert.match(sizing.notice,overlap?/overlap/:/Recalibrate/);
  }
});

test('cached measurements retain their provenance and never replace validation',async t=>{
  const root=folder(t),model=join(root,'model');
  writeFileSync(model,'revision one');
  const options={folder:root,signature:{program:'pilot',seed:7},files:[model]};
  async function run({watch=false,force=false,...changes}={}){
    const {sizing,probes}=fixture({...options,...changes});
    await sizing.run(watch,force);
    const loaded=sizing.status().planning.loaded;
    assert.deepEqual(probes.map(r=>r.count),[...(loaded?[]:anchors),5,4,6,8]);
    return {loaded,file:sizing.file};
  }
  const first=await run();
  assert.equal(first.loaded,false);
  assert.deepEqual(JSON.parse(readFileSync(first.file,'utf8')).map(r=>r.count),anchors);
  assert.equal((await run()).loaded,true);
  assert.equal((await run({force:true})).loaded,false);
  assert.equal((await run({watch:true})).loaded,false);
  assert.equal((await run({signature:{program:'pilot',seed:8}})).loaded,false);
  assert.equal((await run({hardware:async()=>({...device,id:'fixture@2'})})).loaded,false);
  for(const bad of ['{','[]','[{"count":4,"bytes":200,"nanos":500}]','[{"count":2,"bytes":-1,"nanos":500}]']){
    writeFileSync(first.file,bad);
    assert.equal((await run()).loaded,false);
  }
  writeFileSync(model,'revision two');
  assert.equal((await run()).loaded,false);
});

test('a smaller live memory budget reprices the cache and invalidates a stale selection before launch',async t=>{
  let hardware=device;
  const options={folder:folder(t),signature:{id:'pilot'},hardware:async()=>hardware};
  await fixture(options).sizing.run(false);
  hardware={...device,freeBytes:6*mib};
  const {sizing,probes,requests}=fixture(options);
  await sizing.run(false);
  assert.equal(sizing.status().planning.loaded,true);
  assert.equal(requests[0].budget,4*mib);
  assert.deepEqual(probes.map(p=>p.count),[4,3]);
  assert.equal(sizing.status().recommendation,4);
  await assert.rejects(sizing.ready(4,true),/size/i);
  await assert.rejects(sizing.ready(3,false),/size/i);
  await sizing.ready(4,false);
  hardware={...hardware,freeBytes:6*mib-1};
  await assert.rejects(sizing.ready(4,false),/changed/i);
  assert.equal(sizing.status().recommendation,undefined);
  hardware=device;
  await sizing.run(false);
  hardware={...device,id:'other'};
  await assert.rejects(sizing.ready(6,false),/changed/i);
  hardware={...device,freeBytes:2*mib};
  await assert.rejects(sizing.run(false),/reserve/i);
});

test('auto launch reserves the larger of measured and projected memory',async()=>{
  for(const size of [5,7]){
    let hardware=device;
    const {sizing}=fixture({hardware:async()=>hardware});
    const measure=sizing.probe;
    sizing.probe=async(n,d,watch,validation)=>{
      const r=await measure(n,d,watch,validation);
      return validation&&n===6?{...r,bytes:size*mib}:r;
    };
    await sizing.run(false);
    const freeBytes=(Math.max(size,6)+2)*mib;
    hardware={...device,freeBytes};
    await sizing.ready(6,false);
    hardware={...device,freeBytes:freeBytes-1};
    await assert.rejects(sizing.ready(6,false),/changed/i);
  }
});

test('late drift reports cannot overwrite the next calibration',async()=>{
  const {sizing}=fixture();
  await sizing.run(false);
  const estimate=sizing.estimate;
  let release;
  sizing.estimate=()=>new Promise(resolve=>{release=resolve;});
  const delayed=sizing.compare(6,{warm:1200,samples:Array(5).fill(20*ms)});
  sizing.estimate=estimate;
  await sizing.run(true);
  release({warn:true});
  await delayed;
  assert.equal(sizing.status().planning.actual,null);
  assert.equal(sizing.status().planning.watch,true);
});

test('a validation allocation failure prevents still larger probes, including the best anchor',async()=>{
  for(const failed of [null,{...row(5,5),bytes:8*mib+1}]){
    const {sizing,probes}=fixture();
    const measure=sizing.probe;
    sizing.probe=(n,...rest)=>n===5?failed:measure(n,...rest);
    await sizing.run(true);
    assert.deepEqual(probes.filter(p=>p.validation).map(p=>p.count),[4]);
    assert.equal(sizing.status().recommendation,4);
    assert.match(sizing.status().limit,/5 worlds/);
    assert.match(sizing.status().planning.notice,/missed/i);
  }
});

test('missing hardware, memory counters or CLI use live measurements only',async t=>{
  const root=folder(t),options={folder:root,signature:{id:'pilot'}};
  for(const hardware of [null,device]){
    const {sizing,requests}=fixture({...options,hardware:async()=>hardware,
      probe:async n=>({...row(n,n+4),bytes:null})});
    await sizing.run(false);
    assert.equal(requests.length,0);
    assert.equal(sizing.status().recommendation,8);
    assert.match(sizing.status().planning.notice,/measured/i);
  }
  assert.deepEqual(readdirSync(root),[]);
  await fixture(options).sizing.run(false);
  const {sizing,probes}=fixture({...options,estimate:input=>schedule(input,join(root,'missing-cli'))});
  await sizing.run(false);
  assert.deepEqual(probes.map(p=>p.count),anchors);
  assert.equal(sizing.status().recommendation,8);
  assert.match(sizing.status().planning.notice,/measured/i);
});

test('invalid size domains, unpriced updates and inconsistent probe rows cannot train the model',async()=>{
  for(const options of [
    {horizon:0},{reserveMiB:-1},{counts:[]},{counts:[1,2,1]},{anchors:[]},{anchors:[7,2]},{anchors:[2,10]},
  ])assert.throws(()=>fixture(options),/domain/);
  for(const warm of [0,-1,null,NaN,Infinity])assert.throws(()=>timing(2,horizon,{warm},mib),/timing/);
  for(const bad of [{count:1},{rate:NaN},{nanos:-5}]){
    const {sizing}=fixture({probe:async n=>({...row(n,5),...bad})});
    await assert.rejects(sizing.run(true),/probe/i);
    assert.equal(sizing.status().recommendation,undefined);
  }
});

test('a malformed, over-budget or extrapolated forecast cannot start a validation probe',async()=>{
  const changes=[
    p=>{p.candidates=null;},
    p=>{p.candidates=[];},
    p=>{p.candidates.reverse();},
    p=>{p.candidates.splice(2,0,p.candidates[1]);},
    p=>{p.selected.bytes++;},
    p=>{p.candidates[0].measured=false;},
    p=>{p.candidates[1].rate=0;},
    p=>{p.candidates[1].nanos=1.5;},
    p=>{p.candidates[1].bytes=8*mib+1;},
    p=>{p.candidates[1].count=2.5;},
    p=>{p.candidates.unshift({...p.candidates[0],count:1,measured:false});},
    p=>{p.candidates.push({...p.candidates.at(-1),count:9,measured:false});},
  ];
  for(const change of changes){
    const {sizing,probes}=fixture({estimate:async input=>{
      const report=plan(input);
      change(report);
      return report;
    }});
    await assert.rejects(sizing.run(false),/schedule/i);
    assert.deepEqual(probes.map(r=>r.count),anchors);
    assert.equal(sizing.status().recommendation,undefined);
  }
});

test('a ramp can stop before an allocation that would consume the GPU reserve',async()=>{
  const {sizing,probes}=fixture({hardware:async()=>({...device,freeBytes:7*mib})});
  await sizing.run(true);
  assert.deepEqual(probes.map(p=>p.count),[2,4,4,3]);
  assert.match(sizing.limit,/Stopped before 6/);
  assert.equal(sizing.forecast.count,4);
  assert.equal(sizing.selected.count,4);
});

test('a failed calibration caps the interpolation domain, even when reusing the cache',async t=>{
  const options={folder:folder(t),signature:{id:'pilot'}};
  const first=fixture({...options,probe:async n=>n>=6?null:row(n,n+4)});
  await first.sizing.run(true);
  assert.deepEqual(first.requests[0].trials.map(r=>r.count),[2,4]);
  const {sizing,probes}=fixture(options);
  await sizing.run(true);
  assert.equal(sizing.status().planning.loaded,true);
  assert.deepEqual(probes.map(p=>p.count),[4,3]);
  assert.equal(sizing.status().recommendation,4);
  await assert.rejects(fixture({probe:async()=>null}).sizing.run(true),/memory budget/i);
});

test('cancellation during the last drift check cannot restore the recommendation',async()=>{
  const {sizing}=fixture({anchors:[2],counts:[2],estimate:async request=>{
    if(request.action==='plan')return plan(request);
    sizing.abort=true;
    return {warn:false};
  }});
  await sizing.run(true);
  assert.equal(sizing.abort,true);
  assert.equal(sizing.status().recommendation,undefined);
  assert.equal(sizing.status().planning.check,null);
});

// The fixture produces only a CPU timing receipt. The virtual device has
// no GPU UUID, so the process monitor cannot query the host GPU.
const learner=`
import {mkdirSync,writeFileSync} from 'node:fs';
import {join} from 'node:path';
const [folder,n,u,s,stop]=process.argv.slice(1);
const worlds=Number(n),updates=Number(u),nanos=(worlds+4)*1e6;
if(stop==='wait')setTimeout(()=>process.exit(1),15000);
else {
  mkdirSync(folder);
  writeFileSync(join(folder,'result.json'),JSON.stringify({
    worlds,updates,horizon:4,seed:Number(s),first_update_s:1,elapsed_s:1+(updates-1)*nanos/1e9,
    warm_update_ns:Array(updates-1).fill(nanos)
  }));
}
`;

function deployment(t,wait=false){
  const root=folder(t),mesh=join(root,'base.glb');
  writeFileSync(mesh,'fixture');
  const deployment=new Deployment({
    id:'pilot',kind:'native',mesh,model:'Example.Arm',title:'Reach',world:'Room',
    description:'Reach a point',method:'PPO',engine:'CPU',seed:1,steps:horizon,dt:.02,
    rig:{links:['base'],parents:[-1],height:.5,spacing:2},q0:[0,0,0,1,0,0,0],
    worlds:1,counts:[1,2],lengths:[7],probeUpdates:2,validationUpdates:3,reserveMiB:2,
    program:process.execPath,recordArgs:[],
    args:['--input-type=module','-e',learner,'--','{output}','{worlds}','{updates}','{seed}',wait?'wait':'go'],
  },root);
  deployment.planner.hardware=async()=>device;
  t.after(()=>deployment.stop());
  return deployment;
}

test('deployment isolates temporary probes, retains the last run, then checks the actual training receipt',async t=>{
  const d=deployment(t),original=d.current,probes=[];
  const measure=d.planner.probe;
  d.planner.probe=async(n,...args)=>{
    const pending=measure(n,...args);
    const status=d.status();
    probes.push([status.phase,status.probeWorlds,status.probeBudget]);
    return {...await pending,bytes:n*mib};
  };
  d.planner.estimate=async q=>q.action==='plan'?plan(q):q.samples.length<5?null:{warn:false};
  await d.size(false);
  assert.equal(d.busy,false);
  assert.equal(d.current,original);
  assert.deepEqual(readdirSync(original.output),[]);
  assert.deepEqual(probes,[['Sizing',1,2],['Sizing',2,2],['Sizing',2,3],['Sizing',1,3]]);
  assert.equal(d.status().review,true);
  assert.equal(d.status().recommendation,2);
  assert.match(d.status().planning.notice,/too few/i);
  await assert.rejects(d.launch(7,false,1,true),/size/i);
  assert.equal(d.current,original);
  assert.equal(d.busy,false);
  await d.launch(7,false,2,true);
  assert.equal(d.busy,true);
  await once(d.current.child,'close');
  const status=d.status();
  assert.equal(status.phase,'Complete');
  assert.equal(status.run,1);
  assert.equal(status.review,false);
  assert.equal(status.summary.transitions,56);
  assert.equal(status.planning.actual.samples,6);
  assert.equal(status.planning.actual.drift,false);
});

test('stopping a live sizing subprocess cleans its scratch directory without replacing the session',async t=>{
  const d=deployment(t,true),original=d.current;
  const measure=d.planner.probe;
  let launched;
  const started=new Promise(resolve=>{launched=resolve;});
  d.planner.probe=(...args)=>{
    const pending=measure(...args);
    launched();
    return pending;
  };
  const work=d.size(false);
  await started;
  assert.equal(d.busy,true);
  assert.equal(d.info().phase,'Sizing');
  assert.equal(d.stop(),true);
  assert.equal(d.status().phase,'Stopping');
  await work;
  assert.equal(d.current,original);
  assert.equal(d.busy,false);
  assert.equal(d.status().recommendation,undefined);
  assert.equal(d.status().review,false);
  assert.match(d.status().limit,/stopped/i);
  assert.deepEqual(readdirSync(original.output),[]);
});
