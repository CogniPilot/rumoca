// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdirSync,mkdtempSync,readFileSync,readdirSync,rmSync,statSync,symlinkSync,writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {dirname,join} from 'node:path';
import test from 'node:test';
import {setImmediate as turn} from 'node:timers/promises';
import {Deployment} from '../training/deployment.mjs';
import {serveLab} from '../training/host.mjs';
import {policies} from '../training/policies.mjs';
import {taskFrom} from '../training/tasks.mjs';
import {policyControls} from '../viewer/training/policies.mjs';

const pollen='Mjlab-Velocity-Flat-MicroDuck';
const weights=Buffer.alloc(4*(16*52+15*17));
weights.writeFloatLE(-.25,weights.length-4);
const zip=Buffer.from([0x50,0x4b,0x03,0x04]);

function scratch(t){
  const root=mkdtempSync(join(tmpdir(),'rumoca-policies-'));
  t.after(()=>rmSync(root,{recursive:true,force:true}));
  return root;
}

function put(file,data){
  mkdirSync(dirname(file),{recursive:true});
  writeFileSync(file,data);
  return file;
}

function upload(data,length=data.length){
  return {
    headers:{'content-length':String(length)},
    async *[Symbol.asyncIterator](){
      yield data.subarray(0,3);
      yield data.subarray(3);
    },
  };
}

function store(root,kind='microduck-ppo',id='walk',sample){
  mkdirSync(join(root,id),{recursive:true});
  return policies({kind,id,sample},root);
}

test('only named checkpoints under this training task or its installed sample are discoverable',t=>{
  const root=scratch(t),sample=join(root,'sample'),run=join(root,'walk','run-r1','learner');
  const files=store(root,'microduck-ppo','walk',sample);
  put(join(sample,'policy.f32'),weights);
  put(join(run,'ckpt','actor_000015','policy.f32'),weights);
  for(const name of ['actor_000000','actor_015.tmp','backup','actor_-3'])
    put(join(run,'ckpt',name,'policy.f32'),weights);
  for(const name of ['policy.tmp','policy.pt','policy.json','weights.f32'])put(join(run,name),weights);
  put(join(run,'policy.f32'),weights.subarray(1));
  put(join(root,'walk','probe-1','learner','policy.f32'),weights);
  put(join(root,'walk','imports','arbitrary.f32'),weights);
  put(join(root,'other','run-r1','learner','policy.f32'),weights);
  const {ext,items}=files.index();
  assert.equal(ext,'f32');
  assert.deepEqual(items.map(i=>i.label).sort(),['Final','Update 15']);
  assert.equal(new Set(items.map(i=>i.id)).size,2);
  for(const item of items){
    assert.deepEqual(Object.keys(item).sort(),['id','label','name','time']);
    assert.match(item.id,/^[a-f0-9]{64}$/);
    assert.match(item.name,/^walk-[a-f0-9]{10}\.f32$/);
    assert.deepEqual(readFileSync(files.resolve(item.id).file),weights);
    assert.throws(()=>store(root,'microduck-ppo','other').resolve(item.id),/Unknown/);
  }
  const saved=files.resolve(items[0].id);
  assert.throws(()=>files.resolve(saved.file),/Unknown/);
  rmSync(saved.file);
  assert.throws(()=>files.resolve(saved.id),/Unknown/);
  assert.equal(store(root,'native'),null);
});

test('symlinks cannot publish or overwrite files outside the task',{skip:process.platform==='win32'},async t=>{
  const root=scratch(t),base=join(root,'walk'),files=store(root);
  const external=join(root,'walk-private'),path=put(join(external,'policy.f32'),weights);
  const run=join(base,'run-a','learner');
  mkdirSync(run,{recursive:true});
  symlinkSync(path,join(run,'policy.f32'));
  mkdirSync(join(base,'run-b'));
  symlinkSync(external,join(base,'run-b','learner'),'dir');
  symlinkSync(external,join(base,'imports'),'dir');
  assert.deepEqual(files.index().items,[]);
  await assert.rejects(files.import(upload(weights)));
  assert.deepEqual(readdirSync(external),['policy.f32']);
  assert.deepEqual(readFileSync(path),weights);
});

test('raw PPO imports reject truncated, oversized and nonfinite weights and deduplicate exact bytes',async t=>{
  const root=scratch(t),files=store(root);
  for(const length of [0,1,weights.length+1,NaN])await assert.rejects(files.import(upload(weights,length)));
  await assert.rejects(files.import(upload(weights.subarray(1),weights.length)),/Incomplete/);
  await assert.rejects(files.import(upload(weights.subarray(1))));
  for(const bad of [NaN,Infinity,-Infinity]){
    const data=Buffer.from(weights);
    data.writeFloatLE(bad,data.length-4);
    await assert.rejects(files.import(upload(data)),/nonfinite/i);
  }
  assert.deepEqual(files.index().items,[]);
  const id=await files.import(upload(weights));
  assert.equal(await files.import(upload(weights)),id);
  assert.equal(files.index().items.length,1);
  const {file}=files.resolve(id);
  if(process.platform!=='win32')assert.equal(statSync(file).mode&0o077,0);
  assert.deepEqual(readFileSync(file),weights);
  const other=Buffer.alloc(weights.length);
  writeFileSync(file,other);
  await assert.rejects(files.import(upload(weights)));
  assert.deepEqual(readFileSync(file),other);
});

function bam(){
  const vector=n=>Array(n).fill(0);
  const net=[[51,64],[64,64],[64,14]].map(([n,m])=>[Array.from({length:n},()=>vector(m)),vector(m)]);
  return {actor:{net,obs_norm:[vector(51),vector(51)]},count:42};
}

test('BAM imports enforce actor dimensions, tuple lengths, f32 values and observation statistics',async t=>{
  const files=store(scratch(t),'microduck-bam');
  const json=value=>upload(Buffer.from(JSON.stringify(value)));
  await assert.rejects(files.import(upload(Buffer.from('{'))));
  for(const change of [
    p=>p.actor.net.pop(),p=>p.actor.net[0].push([]),p=>p.actor.net[1][0].pop(),
    p=>p.actor.net[0][0][1].pop(),p=>p.actor.net[2][1].pop(),p=>p.actor.obs_norm.pop(),
    p=>p.actor.obs_norm[0].pop(),p=>{p.actor.obs_norm[1][0]=-1;},p=>{p.actor.obs_norm[0][0]='0';},
    p=>{p.actor.net[1][0][1][2]=1e39;},p=>{p.actor.net[1][1][3]=null;},
    p=>{p.count=1e39;},p=>{p.count=1e-99;},p=>{p.count=0;},p=>{p.count=-1;},p=>{p.count='1';},
  ]){
    const policy=bam();
    change(policy);
    await assert.rejects(files.import(json(policy)),String(change));
  }
  assert.deepEqual(files.index().items,[]);
  await files.import(json(bam()));
  await files.import(json({actor:bam().actor}));
  assert.equal(files.index().items.length,2);
});

test('Pollen discovery converts zero-based saves to updates and checks the container before tensor validation',async t=>{
  const root=scratch(t),files=store(root,'pollen-ppo');
  const run=join(root,'walk','run-pollen','learner');
  for(const name of ['model_0.pt','model_49.pt','model_5.pt.tmp','model_-1.pt','model.pt'])put(join(run,pollen,name),zip);
  put(join(run,'model_10.pt'),zip);
  assert.deepEqual(files.index().items.map(i=>i.label).sort(),['Update 1','Update 50']);
  await assert.rejects(files.import(upload(zip,16*1024**2+1)),/size/);
  await assert.rejects(files.import(upload(weights)));
  const id=await files.import(upload(zip));
  assert.match(files.resolve(id).name,/\.pt$/);
});

function configs(root){
  const initial=put(join(root,'initial.json'),JSON.stringify({
    worlds:2,seed:17,q0:[0,0,.25,1,...Array(17).fill(0)],
  }));
  const common={worlds:1,counts:[1,2],lengths:[2],seed:17,mesh:initial,program:process.execPath,
    bundle:root,upstream:root,policy:initial,initial,steps:8,dt:.02,model:'Example.Duck',
    title:'Walk',world:'Floor',method:'PPO',engine:'CPU',description:'Fixture'};
  return [
    {...common,id:'walk',kind:'microduck-ppo'},
    {...common,id:'bam',kind:'microduck-bam',method:'∇PO'},
    {...common,id:'pollen',kind:'pollen-ppo',steps:24},
  ];
}

test('each trainer gets the selected local file, with fresh world and training budgets',async t=>{
  const root=scratch(t);
  for(const config of configs(root)){
    const d=new Deployment(config,root),files=d.policies;
    const data={f32:weights,json:Buffer.from(JSON.stringify(bam())),pt:zip}[files.ext];
    const id=await files.import(upload(data));
    const session=d.fresh(2),task=session.task;
    assert.equal(d.status().policyFormat,files.ext);
    const {file}=files.resolve(id);
    const {args}=task.command(root,2,true,file);
    assert.equal(args.filter(a=>a==='--warm-start').length,1);
    assert.equal(args[args.indexOf('--warm-start')+1],file);
    assert.ok(args.includes(files.ext==='pt'?'--record-worlds':'--record-poses'));
    const flags=files.ext==='pt'?['--environments','--iterations']:['--worlds','--updates'];
    for(const flag of flags)assert.equal(args[args.indexOf(flag)+1],'2');
    const measured=taskFrom(config).command(root,2,false).args;
    assert.ok(!measured.includes(file)&&!measured.includes('--warm-start'));
    await assert.rejects(d.launch(2,false,1,false,id),/live/);
    await assert.rejects(d.launch(2,true,1,false,file),/Unknown/);
    assert.equal(d.status().run,0);
    assert.equal(d.busy,false);
  }
});

async function server(t,root){
  const views=join(root,'views'),site=join(root,'site'),output=join(root,'output');
  mkdirSync(site);
  const tasks=configs(root);
  const declarations=tasks.map(({kind,id,model,steps,dt})=>({kind,id,model,steps,dt}));
  put(join(views,'generated/training-tasks.json'),JSON.stringify(declarations));
  for(const file of ['generated/moving-materials.mjs','level-of-detail.mjs'])put(join(views,file),'');
  const host=serveLab({views,site,output,tasks,port:0});
  await once(host,'listening');
  t.after(async()=>{
    const closed=once(host,'close');
    host.close();
    host.closeAllConnections();
    await closed;
  });
  const origin='http://127.0.0.1:'+host.address().port;
  const get=(path,init)=>fetch(origin+'/api/training/'+path,init);
  const post=(path,body)=>get(path,{method:'POST',headers:{origin,'X-Rumoca-Lab':'1'},body});
  return {get,post,output};
}

test('checkpoint HTTP requests use only task-local IDs and cannot warm start a benchmark',async t=>{
  const root=scratch(t),{get,post,output}=await server(t,root);
  assert.equal((await get('walk/checkpoint',{method:'POST',body:weights})).status,403);
  assert.equal((await post('walk/checkpoint',Buffer.of(1))).status,400);
  const response=await post('walk/checkpoint',weights);
  assert.equal(response.status,201);
  const {id}=await response.json();
  const index=await (await get('walk/checkpoints')).json();
  assert.equal(index.items.length,1);
  assert.equal(index.items[0].id,id);
  assert.equal(JSON.stringify(index).includes(root),false);
  assert.deepEqual((await (await get('bam/checkpoints')).json()).items,[]);
  const url='walk/checkpoint?id='+id;
  const saved=await get(url);
  assert.equal(saved.headers.get('content-disposition'),'attachment; filename="'+index.items[0].name+'"');
  assert.deepEqual(Buffer.from(await saved.arrayBuffer()),weights);
  for(const path of [url+'&id=other','walk/checkpoint','walk/checkpoint?id=..%2Fprivate','bam/checkpoint?id='+id]){
    const rejected=await get(path);
    assert.equal(rejected.status,400);
    assert.equal((await rejected.text()).includes(output),false);
  }
  for(const path of [
    'walk/train?updates=2&mode=measure&checkpoint='+id,
    'bam/train?updates=2&mode=watch&checkpoint='+id,
    'walk/train?updates=2&mode=watch&checkpoint='+id+'&checkpoint=other',
    'walk/train?updates=2&mode=watch&checkpoint=..%2Fprivate',
  ])assert.equal((await post(path)).status,400);
  assert.equal((await (await get('walk/status')).json()).run,0);
  const imported=store(output).resolve(id);
  writeFileSync(imported.file,Buffer.alloc(weights.length));
  const conflict=await post('walk/checkpoint',weights);
  assert.equal(conflict.status,400);
  assert.equal((await conflict.text()).includes(root),false);
});

// A CPU-only learner records the argument vector it received. It makes a
// minimal timing receipt and poses independently of the checkpoint service.
const learner=`
const {appendFileSync,mkdirSync,writeFileSync}=require('node:fs');
const {join}=require('node:path');
const args=process.argv.slice(2),value=flag=>args[args.indexOf(flag)+1];
const worlds=+value('--worlds'),updates=+value('--updates'),seed=+value('--seed');
const output=value('--out');
appendFileSync(join(__dirname,'commands'),JSON.stringify(args)+'\\n');
mkdirSync(output);
if(args.includes('--record-poses')){
  const stride=worlds*8*22*4+12,poses=Buffer.alloc(24+updates*stride);
  poses.write('RUMLAB01');
  [worlds,8,updates,21].forEach((x,i)=>poses.writeUInt32LE(x,8+4*i));
  for(let i=1;i<=updates;i++)poses.writeFloatLE(i,24+i*stride-12);
  writeFileSync(join(output,'poses.bin'),poses);
}
writeFileSync(join(output,'result.json'),JSON.stringify({
  worlds,updates,horizon:8,seed,elapsed_s:updates,first_update_s:1
}));
`;

test('a warm live run cannot contaminate subsequent sizing probes or benchmark timing',{skip:process.platform==='win32'},async t=>{
  const root=scratch(t),[config]=configs(root);
  config.program=join(root,'trainer.cjs');
  writeFileSync(config.program,'#!'+process.execPath+'\n'+learner,{mode:0o700});
  const d=new Deployment(config,root);
  d.planner.hardware=async()=>null;
  const id=await d.policies.import(upload(weights));
  const {file,name}=d.policies.resolve(id);
  await d.launch(2,true,2,false,id);
  await once(d.current.child,'close');
  const live=d.status();
  assert.equal(live.phase,'Complete');
  assert.equal(live.warmStart,name);
  assert.equal(live.history.length,2);
  assert.ok(!JSON.stringify(live).includes(root));
  const sizing=d.size(false,true);
  assert.equal(d.status().phase,'Sizing');
  assert.equal(d.status().policyFormat,'f32');
  await sizing;
  assert.equal(d.status().warmStart,name);
  assert.equal(d.status().trials.length,2);
  const starting=d.launch(2,false,2,true);
  assert.equal(d.status().phase,'Starting');
  assert.equal(d.status().policyFormat,'f32');
  await starting;
  await once(d.current.child,'close');
  const benchmark=d.status();
  assert.equal(benchmark.phase,'Complete');
  assert.equal(benchmark.warmStart,undefined);
  assert.deepEqual(benchmark.history,[]);
  assert.equal(benchmark.summary.transitions,32);
  const [first,...rest]=readFileSync(join(root,'commands'),'utf8').trim().split('\n').map(s=>JSON.parse(s));
  assert.equal(first[first.indexOf('--warm-start')+1],file);
  assert.equal(rest.length,3);
  for(const args of rest){
    assert.ok(!args.includes('--warm-start')&&!args.includes(file)&&!args.includes('--record-poses'));
  }
});

test('the viewer keeps warm start opt-in, accepts only the task extension and clears removed choices',async t=>{
  const ui={policy:{
    value:'',
    replaceChildren(first){this.options=[first];this.value=first.value;},
    add(option){this.options.push(option);},
  }};
  globalThis.document={getElementById:id=>ui[id]??={}};
  globalThis.Option=class {constructor(text,value){Object.assign(this,{text,value});}};
  t.after(()=>{delete globalThis.document;delete globalThis.Option;});
  const errors=[],requests=[],latest={id:'a',label:'Final',time:123,name:'walk-a.f32'};
  let items=[latest];
  const controls=policyControls('/api/training/walk',async(path,options)=>{
    requests.push(path);
    if(path==='/checkpoints')return Response.json({items});
    assert.equal(options.method,'POST');
    assert.equal(options.headers['X-Rumoca-Lab'],'1');
    assert.equal(options.body,ui.file.files[0]);
    items=[{...latest,id:'b',name:'walk-b.f32'},latest];
    return Response.json({id:'b'});
  },'f32',error=>errors.push(error));
  const state={run:1,phase:'Ready'};
  controls.show(state,false,false);
  assert.equal(ui.policies.hidden,true);
  assert.deepEqual(requests,[]);
  controls.show(state,true,false);
  await turn();
  assert.equal(ui.policies.hidden,false);
  assert.equal(ui.file.accept,'.f32');
  assert.equal(controls.argument(),'');
  assert.equal(ui.save.download,'walk-a.f32');
  assert.equal(ui.save.href,'/api/training/walk/checkpoint?id=a');
  ui.file.files=[{name:'actor.f32.tmp'}];
  await ui.file.onchange();
  assert.match(errors[0].message,/\.f32/);
  assert.deepEqual(requests,['/checkpoints']);
  ui.file.files=[{name:'actor.F32'}];
  await ui.file.onchange();
  assert.deepEqual(requests,['/checkpoints','/checkpoint','/checkpoints']);
  assert.equal(ui.import.disabled,false);
  assert.equal(ui.warm.hidden,false);
  assert.equal(ui.save.download,'walk-b.f32');
  assert.equal(controls.argument(),'&checkpoint=b');
  ui.policy.value='a';
  ui.policy.onchange();
  assert.equal(controls.argument(),'&checkpoint=a');
  assert.equal(ui.save.download,'walk-a.f32');
  controls.show(state,true,true);
  assert.equal(ui.policies.hidden,true);
  items=[];
  controls.show({...state,run:2,phase:'Complete'},true,false);
  await turn();
  assert.equal(controls.argument(),'');
  assert.equal(ui.warm.hidden,true);
  assert.equal(ui.policyTools.hidden,true);
  assert.equal(errors.length,1);
});
