// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {preferredTask,trainingUrl,taskLabel} from '../../model-browser/training.mjs';
import {once} from 'node:events';
import {mkdirSync,mkdtempSync,rmSync,writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {setTimeout as delay} from 'node:timers/promises';
import {bindTask,catalog} from '../training/catalog.mjs';
import {serveLab} from '../training/host.mjs';
import {taskFrom} from '../training/tasks.mjs';

const declaration={
  kind:'native',id:'reach',model:'Example.Entities.Arm.Plant',name:'Arm',world:'Table',
  title:'Reach',method:'PPO',engine:'CPU',steps:2,dt:.02,description:'Reach the next point.',
};
const entries=[declaration,{...declaration,id:'lift',title:'Lift',method:'∇PO'},
  {...declaration,id:'uninstalled',title:'Stack',description:'Stack the boxes.'}];

// Only this test process supplies the executable. A three-update request
// publishes one window, then waits so concurrent requests can be checked.
const learner=`
import {mkdirSync,writeFileSync} from 'node:fs';
import {join} from 'node:path';
const [output,n,count,s,watch]=process.argv.slice(1);
const worlds=Number(n),updates=Number(count),seed=Number(s);
mkdirSync(output);
if(watch==='record'){
  const bytes=2*worlds*9*4+12;
  const data=Buffer.alloc(24+updates*bytes);
  data.write('RUMLAB01');
  [worlds,2,updates,8].forEach((x,i)=>data.writeUInt32LE(x,8+4*i));
  for(let i=0;i<updates;i++){
    const start=24+i*bytes;
    data.writeFloatLE(i+1,start);
    data.writeInt32LE(42+i,start+bytes-16);
    [.5*(i+1),-.25,i].forEach((x,j)=>data.writeFloatLE(x,start+bytes-12+j*4));
  }
  const length=updates===3?24+bytes*2-1:data.length;
  writeFileSync(join(output,'poses.bin'),data.subarray(0,length));
}
if(updates===3)setTimeout(()=>process.exit(1),15000);
else writeFileSync(join(output,'result.json'),JSON.stringify({
  worlds,updates,seed,horizon:2,elapsed_s:1,first_update_s:.75,warm_update_ns:[250000000]
}));
`;

function fixture(){
  const dir=mkdtempSync(join(tmpdir(),'lab-training-'));
  const site=join(dir,'site'),views=join(dir,'views'),output=join(dir,'runs');
  mkdirSync(site);
  mkdirSync(join(views,'generated'),{recursive:true});
  const manifest=join(views,'generated/training-tasks.json');
  writeFileSync(manifest,JSON.stringify(entries));
  for(const file of ['level-of-detail.mjs','generated/moving-materials.mjs'])writeFileSync(join(views,file),'');
  function activation(id){
    const mesh=join(dir,id+'.glb');
    writeFileSync(mesh,'fixture-'+id);
    return {
      id,kind:'native',mesh,program:process.execPath,worlds:1,counts:[1,2],lengths:[2,3],seed:7,
      rig:{links:['base','tip'],parents:[-1,0],height:.25,spacing:2},q0:[0,0,.25,1,0,0,0,0],
      args:['--input-type=module','-e',learner,'--','{output}','{worlds}','{updates}','{seed}'],
      recordArgs:['record'],
    };
  }
  const tasks=['reach','lift'].map(activation);
  return {site,output,views,manifest,tasks,cleanup:()=>rmSync(dir,{recursive:true,force:true})};
}

test('local activation binds only matching Modelica declarations and cannot change task settings',t=>{
  const f=fixture();
  t.after(f.cleanup);
  const all=catalog(f.views),[active]=f.tasks;
  assert.deepEqual(bindTask(all,active),{...active,...declaration});
  assert.throws(()=>bindTask(all,{kind:'native'}),/specify an id/);
  assert.throws(()=>bindTask(all,{...active,id:'unknown'}),/Unknown/);
  const single=new Map([[declaration.id,declaration]]);
  assert.equal(bindTask(single,{kind:'native'}).id,'reach');
  for(const update of [{kind:'carry'},{model:'Other'},{steps:1},{dt:.001},{method:'Other'},{world:'Other'}])
    assert.throws(()=>bindTask(all,{...active,...update}),/conflicts/);
  writeFileSync(f.manifest,JSON.stringify([declaration,declaration]));
  assert.throws(()=>catalog(f.views),/Duplicate/);
});

test('generated metadata cannot supply executable settings or unsupported fields',t=>{
  const f=fixture();
  t.after(f.cleanup);
  for(const field of [{id:undefined},{id:null},{id:'../wrong'},{program:'test'},{args:['test']},{root:'.'},{available:true},{unexpected:1}]){
    writeFileSync(f.manifest,JSON.stringify([{...declaration,...field}]));
    assert.throws(()=>catalog(f.views),/metadata/);
  }
});

test('native tasks validate the rig, legal batch sizes and the trainer argument slots',t=>{
  const f=fixture();
  t.after(f.cleanup);
  const config=bindTask(catalog(f.views),f.tasks[0]);
  const task=taskFrom(config);
  const args=task.command(f.output,2,true).args;
  assert.deepEqual(args.slice(-5),[f.output,'1','2','7','record']);
  assert.deepEqual(task.command(f.output,2,false).args,args.slice(0,-1));
  for(const delta of [
    {id:'bad/id'},{q0:[0]},{steps:0},{dt:Infinity},{worlds:0},{counts:[2]},{counts:[1,1]},
    {rig:{...config.rig,parents:[-1,1]}},{lengths:[]},{probeUpdates:1},
    {args:['{output}','{updates}']},{args:['{worlds}','{updates}']},
  ])assert.throws(()=>taskFrom({...config,...delta}));
});

test('measurement receipts must match the selected world count, horizon, seed and update budget',t=>{
  const f=fixture();
  t.after(f.cleanup);
  const task=taskFrom(bindTask(catalog(f.views),f.tasks[0]));
  const receipt={worlds:1,horizon:2,updates:2,seed:7,elapsed_s:1,first_update_s:.75,warm_update_ns:[250000000]};
  function result(fields){
    writeFileSync(join(f.output,'result.json'),JSON.stringify({...receipt,...fields}));
    return task.result(f.output,2);
  }
  mkdirSync(f.output);
  assert.deepEqual(result({}),{seconds:1,warm:8,transitions:4,samples:[250000000]});
  for(const other of [{worlds:2},{horizon:1},{updates:3},{seed:9},{elapsed_s:0}])
    assert.throws(()=>result(other),/disagrees/);
  for(const samples of [[0],[1.5],[1,2],'1'])assert.throws(()=>result({warm_update_ns:samples}),/samples/);
});

async function host(t){
  const f=fixture();
  const before=['SIGINT','SIGTERM'].map(signal=>process.listenerCount(signal));
  const server=serveLab({...f,port:0});
  await once(server,'listening');
  const origin='http://127.0.0.1:'+server.address().port;
  const api=(path,init)=>fetch(origin+'/api/training/'+path,init);
  const post=path=>api(path,{method:'POST',headers:{origin,'X-Rumoca-Lab':'1'}});
  t.after(async()=>{
    try{
      for(const task of f.tasks)await post(task.id+'/stop');
    }finally{
      const closed=once(server,'close');
      server.close();
      server.closeAllConnections();
      await closed;
      f.cleanup();
    }
    assert.deepEqual(['SIGINT','SIGTERM'].map(signal=>process.listenerCount(signal)),before);
  });
  async function state(id,phase){
    const deadline=performance.now()+6000;
    while(true){
      const response=await api(id+'/status');
      assert.equal(response.status,200);
      const status=await response.json();
      if(status.phase===phase)return status;
      if(status.phase==='Failed'||performance.now()>deadline)
        assert.fail('Expected '+phase+', got '+status.phase+' '+status.problem);
      await delay(15);
    }
  }
  return {origin,api,post,state};
}

test('Train opens a runnable learner first and attaches to an active session',()=>{
  const disabled={...declaration,available:false};
  const recording={...disabled,available:true,replayOnly:true,phase:'Replay'};
  const idle={...disabled,available:true,phase:'Replay'};
  const active={...idle,phase:'Training'};
  assert.equal(preferredTask([disabled]),disabled);
  assert.equal(preferredTask([disabled,recording]),recording);
  assert.equal(preferredTask([recording,idle]),idle);
  assert.equal(preferredTask([idle,active]),active);
});

test('legacy routes and task links open the same Lab library and shared training panel',async t=>{
  const {origin}=await host(t);
  const target=new URL(trainingUrl('reach'),origin+'/library/');
  assert.equal(target.href,origin+'/library/?sim=1&train=reach#entities');
  for(const route of ['/training','/training/','/training/index.html']){
    const response=await fetch(origin+route+'?task=reach',{redirect:'manual'});
    assert.equal(response.status,302);
    assert.equal(new URL(response.headers.get('location'),origin).href,target.href);
  }
  const icon=await fetch(origin+'/library/rumoca.svg');
  assert.equal(await icon.text(),await readFile(new URL('../viewer/rumoca-tab.svg',import.meta.url),'utf8'));
  const panel=await (await fetch(origin+'/training/panel.html')).text();
  assert.match(panel,/id="trainingTitle"/);
  assert.match(panel,/id="stage"/);
  assert.doesNotMatch(panel,/<!doctype|<html|<body|<iframe/i);
  assert.equal(taskLabel(declaration),'Reach · PPO · CPU');
});

test('the loopback catalog distinguishes installed tasks and explains unavailable tasks',async t=>{
  const {api,post}=await host(t);
  const list=await (await api('tasks')).json();
  const active=list.find(task=>task.id==='reach');
  assert.equal(active.model,declaration.model);
  assert.equal(active.phase,'Ready');
  assert.equal(active.method,'PPO');
  for(const key of ['program','mesh','args','profileFiles','output'])assert.ok(!(key in active));
  const missing=list.find(task=>task.id==='uninstalled');
  assert.equal(missing.available,false);
  assert.equal(missing.phase,'Unavailable');
  assert.match(missing.reason,/trainer/i);
  assert.equal((await post('uninstalled/train?updates=2&mode=watch')).status,404);
  assert.equal(await (await api('reach/mesh')).text(),'fixture-reach');
  assert.equal(await (await api('lift/mesh')).text(),'fixture-lift');
});

test('a task without its own files is served every module its page imports',async t=>{
  const {origin}=await host(t);
  // npm installs the mesh simplifier, so a plain checkout has no file for it.
  const installed='/training/meshopt.mjs',seen=new Set([installed]),pending=['/training/monitor.mjs'];
  while(pending.length){
    const path=pending.pop();
    if(seen.has(path))continue;
    seen.add(path);
    const response=await fetch(origin+path);
    assert.equal(response.status,200,path);
    for(const [,name] of (await response.text()).matchAll(/(?:from|import) ?\(?'(\.[^']+)'/g))
      pending.push(new URL(name,origin+path).pathname);
  }
  assert.ok(seen.has('/training/frame-errors.mjs'));
});

test('unknown routes, unsupported budgets and requests from outside Lab cannot launch a run',async t=>{
  const {origin,api,post,state}=await host(t);
  const run='reach/train?updates=2&mode=watch';
  for(const headers of [{origin},{origin:'https://example.com','X-Rumoca-Lab':'1'}])
    assert.equal((await api(run,{method:'POST',headers})).status,403);
  assert.equal((await api(run,{method:'PUT'})).status,405);
  for(const path of ['reach/train','reach/window?i=0&run=0','unknown/status','reach/unknown'])
    assert.equal((await api(path)).status,404);
  assert.equal((await post('reach/unknown')).status,404);
  for(const query of [
    'updates=2','mode=watch','mode=invalid&updates=2','mode=watch&updates=1','mode=watch&worlds=4&updates=2',
    'mode=watch&updates=2e0','mode=watch&updates=02','mode=watch&updates=2&updates=3',
    'mode=watch&updates=2&worlds=0x2','mode=watch&updates=2&worlds=1&worlds=2',
  ])
    assert.equal((await post('reach/train?'+query)).status,400);
  assert.equal((await post('reach/size?mode=other')).status,400);
  assert.equal((await post('reach/stop')).status,409);
  assert.equal((await state('reach','Ready')).run,0);
});

test('one live session blocks both tasks until stopped and only complete windows belong to the current run',async t=>{
  const {api,post,state}=await host(t);
  assert.equal((await post('reach/train?updates=3&mode=watch&worlds=2')).status,202);
  const live=await state('reach','Training');
  assert.equal(live.worlds,2);
  assert.deepEqual(live.history,[[.5,-.25,0]]);
  for(const suffix of [
    '','?run=1','?i=0','?run=1&i=-1','?run=1&i=.5','?run=1&i=1','?run=2&i=0',
    '?run=1&i=','?run=1&run=0&i=0','?run=01&i=0','?run=1&i=0x0','?run=1&i=0&i=1','?run=1&i=0e0',
  ])
    assert.equal((await api('reach/window'+suffix)).status,404);
  const window=await api('reach/window?run=1&i=0');
  assert.equal(window.status,200);
  const data=Buffer.from(await window.arrayBuffer());
  assert.equal(data.length,2*2*9*4);
  assert.equal(data.readFloatLE(),1);
  assert.equal(data.readInt32LE(data.length-4),42);
  for(const id of ['reach','lift']){
    assert.equal((await post(id+'/train?updates=2&mode=measure')).status,409);
    assert.equal((await post(id+'/size?mode=watch')).status,409);
  }
  assert.equal((await post('lift/stop')).status,409);
  assert.equal((await post('reach/stop')).status,202);
  await state('reach','Stopped');

  assert.equal((await post('lift/train?updates=2&mode=measure')).status,202);
  const measured=await state('lift','Complete');
  assert.deepEqual(measured.history,[]);
  assert.equal(measured.summary.transitions,4);
  assert.equal(measured.summary.warm,8);
  assert.deepEqual(measured.summary.samples,[250000000]);
  assert.equal((await api('lift/window?run=1&i=0')).status,404);

  assert.equal((await post('reach/train?updates=2&worlds=1&mode=watch')).status,202);
  const replay=await state('reach','Complete');
  assert.equal(replay.run,2);
  assert.deepEqual(replay.history,[[.5,-.25,0],[1,-.25,1]]);
  assert.equal((await api('reach/window?run=1&i=0')).status,404);
  const next=Buffer.from(await (await api('reach/window?run=2&i=1')).arrayBuffer());
  assert.equal(next.length,2*9*4);
  assert.equal(next.readFloatLE(),2);
});

test('study tasks expose a variable world count without a local count list',t=>{
  const scratch=mkdtempSync(join(tmpdir(),'lab-counts-'));
  t.after(()=>rmSync(scratch,{recursive:true,force:true}));
  const initial=join(scratch,'initial.json');
  writeFileSync(initial,JSON.stringify({worlds:1750,seed:23,q0:Array(21).fill(0)}));
  const config={...declaration,kind:'microduck-bam',initial,bundle:scratch,program:process.execPath,steps:8};
  const walk=taskFrom(config);
  assert.equal(walk.worlds,1750);
  assert.deepEqual(walk.probes,[128,256,512,1024,1750]);
  assert.ok(walk.counts.includes(1536));
  assert.throws(()=>taskFrom({...config,counts:[1750,2048]}),/initial states/);
  const custom=taskFrom({...config,counts:[16,23,1750],worlds:23});
  assert.deepEqual(custom.probes,custom.counts);
  const tiny=taskFrom({...config,worlds:1});
  assert.ok(tiny.counts.includes(1));
  const ppo=taskFrom({...declaration,kind:'pollen-ppo',upstream:scratch,steps:24});
  assert.deepEqual(ppo.probes,[128,512,1024,2048,4096,8192]);
  assert.ok(ppo.counts.includes(6144));
});
