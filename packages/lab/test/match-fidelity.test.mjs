import test from 'node:test';
import assert from 'node:assert/strict';
import widgets,{pilotViews} from '../viewer/gui-actions.mjs';
import {relaunchURL} from '../viewer/session-hud.mjs';
import {pilotLaunch} from '../viewer/catalog-placements.mjs';
import {physicsChoices,selectPhysics} from '../viewer/session-index.mjs';
import {readFile} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import {viewerModules} from '../session-files.mjs';
import {flightTraining, formation} from '../viewer/gui-f16-deck.mjs';
import {f16Task} from '../viewer/f16-training.mjs';
import {controllerWeights,selectedControllerWeights,storePolicy,policyForTask,validateTrainingCheckpoint,
  trainingPolicyShape,validateWeights} from '../viewer/policy-checkpoints.mjs';
import {PolicyDemand} from '../viewer/gui-launcher.mjs';
import {matchArmed, matchLink, parseFormation} from '../viewer/match-setup.mjs';

const traffic = {
  model:'Entities.F16.F16',controllers:[{value:'pi'},{value:'rl'}],
  match:{spawn:['one','two','three'],seats:[[1,'one','pi'],[2,'two','rl']]},
};

test('pilot actions replace a local roster without carrying another vehicle’s physics or losing host settings',()=>{
  const pilot={...traffic,id:'practice',spawn:'one',observer:'tower'};
  const base=new URL('https://example.test/?renderer=three&room=7&pilot=match&seats=1.one.manual&armed=0&controller=pi&fidelity=low');
  const {law,links}=pilotLaunch(pilot,'rl',pilotViews);
  for(const [i,view] of links.entries()){
    const target={pilot,spawn:pilot.spawn,view,law,sameEntity:false};
    const params=relaunchURL(base,target,'low',()=>true).searchParams;
    assert.equal(params.get('renderer'),'three');
    assert.equal(params.get('room'),'7');
    assert.equal(params.get('entity'),pilot.model);
    assert.equal(params.get('spawn'),'one');
    for(const key of ['seats','armed','fidelity'])assert(!params.has(key));
    assert.equal(params.get('camera'),['tower','cockpit',null][i]);
    assert.equal(params.get('pilot'),i===2?null:'practice');
    assert.equal(params.get('controller'),i===2?null:'rl');
  }
});

test('a compatible spawn swaps the lead without replacing the roster, controllers, armament or per-seat physics',()=>{
  const base=new URL('https://example.test/?pilot=match&armed=0&seats=1.one.manual,2.two.rl.low,1.three.pi&fidelity=medium');
  const move=(spawn,tier)=>relaunchURL(base,{spawn,sameEntity:true,match:traffic},tier,
    (point,id)=>point==='two'&&id==='medium').searchParams;
  const seat=move('two','medium');
  assert.equal(seat.get('spawn'),'two');
  assert.equal(seat.get('seats'),'1.two.manual,2.one.rl.low,1.three.pi');
  assert.equal(seat.get('armed'),'0');
  assert.equal(seat.get('fidelity'),'medium');
  assert.equal(move('three','medium').get('fidelity'),null);
  const solo=move('other','medium');
  for(const key of ['seats','armed','pilot','fidelity'])assert(!solo.has(key));
  base.searchParams.set('seats','1.one.rl,2.three.pi');
  assert.equal(move('two','full').get('seats'),'1.two.rl,2.three.pi');
});

test('the first pilot uses the flight setting and teammates may override it', () => {
  const rows=[[1,'one','manual','surrogate'],[1,'two','rl','full'],[2,'three','pi','']];
  const url=matchLink(traffic,rows,true,'https://example.test/sim/?renderer=three');
  assert.equal(url.searchParams.get('fidelity'),'surrogate');
  assert.equal(url.searchParams.get('renderer'),'three');
  const seats=parseFormation(traffic,url.searchParams.get('seats'));
  assert.deepEqual(seats.map(s=>s.fidelity??url.searchParams.get('fidelity')),['surrogate','full','surrogate']);
  const preset=matchLink(traffic,traffic.match.seats,false,url);
  assert.equal(preset.searchParams.get('fidelity'),'surrogate');
  assert.equal(preset.searchParams.get('seats'),'1.one.pi,2.two.rl');
  rows[0][3]='full';
  assert.equal(matchLink(traffic,rows,true,url).searchParams.has('fidelity'),false);
});

test('the formation binds chart labels and groups independently of armament', () => {
  const {labelSignal,groupSignal,colors,silhouette}=formation.tracks;
  const vertices=silhouette.split(',');
  assert.ok(vertices.length>=3);
  for(const vertex of vertices) assert.match(vertex.trim(),/^(?:100|\d{1,2})% (?:100|\d{1,2})%$/);
  const rows=[[1,'one','manual'],[2,'two','pi'],[1,'three','rl']];
  for (const armed of [false,true]) {
    const {searchParams}=matchLink(traffic,rows,armed,'https://example.test/sim/');
    const members=parseFormation(traffic,searchParams.get('seats'));
    assert.deepEqual(members.map(m=>m[labelSignal]),['Falcon 1','Viper 1','Falcon 2']);
    const [lead,other,wing]=members.map(m=>colors[m[groupSignal]]);
    assert.equal(lead,wing);
    assert.notEqual(lead,other);
    for (const color of [lead,other]) assert.match(color,/^#[0-9a-f]{6}$/i);
  }
});

test('malformed overrides and duplicate first-pilot settings fail before starting workers', () => {
  for (const spec of ['1.one.pi.full','1.one.pi,2.two.rl.bad/entry','1.one.pi,2.two.rl.full.invalid']){
    assert.throws(()=>parseFormation(traffic,spec),/Unknown/);
  }
});

test('physics choices keep High as the default independent of pack file order',()=>{
  const full={};
  const rows=['surrogate','low','medium'].map(id=>({fidelity:{id,label:id}}));
  const entries=[...rows,full];
  assert.deepEqual(physicsChoices(entries).map(e=>e.fidelity.id),['medium','low','surrogate']);
  const extra=['beta','alpha'].map(id=>({fidelity:{id,label:'Custom'}}));
  assert.deepEqual(physicsChoices([...extra,...entries]).map(e=>e.fidelity.id),
    ['medium','low','surrogate','alpha','beta']);
  assert.equal(selectPhysics(entries),full);
  assert.equal(selectPhysics(entries,'full'),full);
  for(const row of rows)assert.equal(selectPhysics(entries,row.fidelity.id),row);
  assert.throws(()=>selectPhysics([full],'low'),/unavailable/);
  assert.equal(widgets.fidelity.initialValue,'full');
  for(const factor of [1,2,4,8,16,20,32,64]){
    assert.ok(widgets.speed.choices.some(c=>Number(c.value)===factor),'missing '+factor+'×');
  }
});

test('mixed physics choices survive a shared match URL for every seat',()=>{
  const rows=[[1,'one','manual','medium'],[1,'two','rl','low'],[2,'three','pi','surrogate']];
  const url=matchLink(traffic,rows,true,'https://example.test/sim/?renderer=three&fidelity=full');
  const pilots=parseFormation(traffic,url.searchParams.get('seats'));
  assert.deepEqual(pilots.map(p=>p.fidelity??url.searchParams.get('fidelity')),['medium','low','surrogate']);
});

test('a fresh team flight has stores and an explicit practice session stays unarmed',()=>{
  const base='https://example.test/sim/';
  assert.equal(matchArmed(new URL(base).searchParams),true);
  for(const armed of [true,false]){
    const url=matchLink(traffic,[[1,'one','manual'],[2,'two','pi']],armed,base);
    assert.equal(matchArmed(url.searchParams),armed);
    if(armed)assert.equal(url.searchParams.get('camera'),'cockpit');
  }
});

test('the Modelica deck names all roster meters and controller channels',()=>{
  assert.deepEqual(formation.parts,['L wing','R wing','L tail','R tail','Fin','Engine','Tank']);
  assert.deepEqual(flightTraining.actionNames,['roll','pitch','throttle']);
  assert.equal(flightTraining.actionNames.length,flightTraining.actions);
  assert.equal(flightTraining.featureNames.length,flightTraining.features);
  assert.equal(f16Task.dt*f16Task.ticksPerDecision,.2);
  assert.deepEqual(f16Task.scenario(()=>.5),{inputs:{bank:0,path:0,speed:190}});
});

test('the training host loads the selected world controller by its Modelica task',async t=>{
  const source=new URL('../../../modelica/packs/RumPakStd/Worlds/PurdueAirport/model.json',import.meta.url);
  const {traffic}=JSON.parse(await readFile(source,'utf8'));
  t.mock.method(globalThis,'fetch',async url=>{
    assert.ok(url.pathname.endsWith('/library/catalog.json'));
    return Response.json([{model:'other',traffic:[]},{model:flightTraining.world,traffic}]);
  });
  assert.deepEqual(await f16Task.pretrained(),await controllerWeights(flightTraining,traffic[0]));
});

test('both hosts read the same flight controller from the world',async()=>{
  const src=new URL('../../../modelica/packs/RumPakStd/Worlds/PurdueAirport/model.json',import.meta.url);
  const {traffic:[pilot]}=JSON.parse(await readFile(src,'utf8'));
  assert.equal(pilot.entity,flightTraining.entity);
  assert.equal(pilot.id,flightTraining.pilot);
  const policy=await controllerWeights(flightTraining,pilot);
  assert.equal(policy.length,3);
  assert.equal(policy[0].length,9);
  assert.deepEqual(await selectedControllerWeights(flightTraining,pilot),policy.flat());
  try {
    const weights=policy.map(row=>row.map(()=>0));
    storePolicy(flightTraining.id,{weights});
    assert.deepEqual(await selectedControllerWeights(flightTraining,pilot),weights.flat());
  } finally {
    storePolicy(flightTraining.id,null);
  }
  policy[0][0]=Infinity;
  assert.ok(Number.isFinite((await controllerWeights(flightTraining,pilot))[0][0]));
  const invalid={...pilot,controllers:[{value:'rl',weights:policy}]};
  await assert.rejects(()=>controllerWeights(flightTraining,invalid),/3 × 9 policy matrix/);
  for(const changed of [{id:'other'},{entity:'other'}]){
    await assert.rejects(()=>controllerWeights(flightTraining,{...pilot,...changed}),/controller source/);
  }
});

test('all team orders keep independent callsigns and only the lead may fly manually',()=>{
  const spawn=Array.from({length:8},(_,i)=>'seat-'+i);
  const pilot={...traffic,match:{spawn}};
  for(let count=1;count<=spawn.length;count++){
    for(let mask=0;mask<2**count;mask++){
      const rows=spawn.slice(0,count).map((id,i)=>[(mask>>i&1)+1,id,i?'rl':'manual']);
      const seats=parseFormation(pilot,rows.map(r=>r.join('.')).join(','));
      const serial=[0,0,0];
      for(const [i,s] of seats.entries()){
        assert.equal(s.manual,i===0);
        assert.equal(s.name,(s.team===1?'Falcon ':'Viper ')+(++serial[s.team]));
      }
    }
  }
  for(const row of ['1.one.pi,2.two.manual','0.one.pi','1.5.one.pi','no.one.pi','2.none.pi','2.one.unknown']){
    assert.throws(()=>parseFormation(traffic,row),/Unknown/);
  }
  assert.throws(()=>parseFormation(traffic,'1.one.pi,2.one.rl'),/different spawn/);
  assert.throws(()=>parseFormation(pilot,Array(9).fill('1.one.pi').join(',')),/one to eight/);
});

test('formation setup swaps occupied presets and supports shared and per-seat physics',async()=>{
  const {FleetPlacement,FleetSlot,FleetPlan,FleetAddition}=await import('../viewer/generated/flight.mjs');
  const seats=[0,1,2,3];
  const placed=seats.map(seat=>FleetPlacement({seat,selected:1,occupant:1,fly:1}));
  assert.deepEqual(placed.map(p=>p.source),[-1,0,2,3]);
  assert.deepEqual(placed.map(p=>p.manual),[1,0,0,0]);
  const profiles=overrides=>seats.map(seat=>FleetSlot({seat,count:4,overrides})).map(p=>p.valid?p.profile:null);
  assert.deepEqual(profiles(0),[-1,-1,-1,-1]);
  assert.deepEqual(profiles(1),[-1,0,0,0]);
  assert.deepEqual(profiles(2),[null,null,null,null]);
  assert.deepEqual(profiles(3),[-1,0,1,2]);
  const plan={count:4,capacity:8,armed:1,groups:2};
  assert.equal(FleetPlan(plan).contested,1);
  for(const change of [{count:0},{count:9},{armed:0},{groups:1}]){
    assert.equal(FleetPlan({...plan,...change}).contested,0);
  }
  const editor={count:5,capacity:8,controllers:4,spare:1};
  assert.deepEqual(FleetAddition(editor),{enabled:1,team:2,controller:1});
  for(const change of [{spare:0},{controllers:0},{count:8}]){
    assert.equal(FleetAddition({...editor,...change}).enabled,0);
  }
});

test('a pilot keeps a cockpit selection in practice and observers start wide',()=>{
  const camera=(law,armed,preset='')=>matchLink(traffic,[[2,'one',law]],armed,
    'https://example.test/sim/?camera='+preset).searchParams.get('camera');
  assert.equal(camera('manual',false),'follow');
  assert.equal(camera('manual',false,'cockpit'),'cockpit');
  assert.equal(camera('manual',true,'follow'),'cockpit');
  assert.equal(camera('rl',false),'duel');
});

test('policy selection uses the current pilot and active seats, not a stale solo choice',()=>{
  const input={sameEntity:1,samePilot:1,formation:0,selected:1,inRoster:0};
  const demand=change=>PolicyDemand({...input,...change}).required;
  assert.equal(demand({}),1);
  assert.equal(demand({selected:0,inRoster:1}),0);
  assert.equal(demand({formation:1}),0);
  assert.equal(demand({formation:1,selected:0,inRoster:1}),1);
  assert.equal(demand({samePilot:0}),0);
  assert.equal(demand({sameEntity:0,formation:1,inRoster:1}),0);
});

test('checkpoint dimensions come from the task and every stored numeric value is checked',()=>{
  const task=flightTraining;
  const shape=trainingPolicyShape(task);
  assert.deepEqual(shape,[task.actions,task.features]);
  assert.deepEqual(shape,[task.actionNames.length,task.featureNames.length]);
  const weights=Array.from({length:task.actions},()=>Array(task.features).fill(0));
  const valid={task:task.id,version:1,bestRound:0,score:0,weights};
  assert.equal(validateTrainingCheckpoint(task,valid),valid);
  for(const edit of [{task:'other'},{version:2},{version:'1'},{version:undefined},
    {bestRound:-1},{bestRound:.5},{bestRound:2**53},{score:NaN},{score:Infinity},{flightMode:0}]){
    assert.throws(()=>validateTrainingCheckpoint(task,{...valid,...edit}),/checkpoint/);
  }
  for(const invalid of [weights.flat(),weights.slice(1),weights.map(x=>x.slice(1)),[...weights.slice(1),[]],
    weights.map(x=>[Infinity,...x.slice(1)]),Array(task.actions),weights.map(x=>Array(x.length))]){
    assert.throws(()=>validateWeights(task,invalid),/policy matrix/);
  }
});

test('a shared slot resolves a legacy Acro mode even if a survey player reads it first',async t=>{
  const {getAppliedDronePolicy,getTrainingTask,getAppliedPolicy,setAppliedPolicy}=
    await import('../viewer/live-training-tasks.mjs');
  const survey=getTrainingTask('drone'), acro=getTrainingTask('drone-acro');
  const [rows,cols]=trainingPolicyShape(acro);
  const weights=Array.from({length:rows},()=>Array(cols).fill(.7));
  const key='ocean.live-training.applied.v1.'+survey.id;
  const data=new Map([[key,JSON.stringify({flightMode:acro.flightMode,round:4,validation:{trained:1},weights})]]);
  const prior=Object.getOwnPropertyDescriptor(globalThis,'localStorage');
  Object.defineProperty(globalThis,'localStorage',{configurable:true,value:{
    getItem:key=>data.get(key),removeItem:key=>data.delete(key),
  }});
  t.after(()=>{
    storePolicy(survey.id,null);
    if(prior)Object.defineProperty(globalThis,'localStorage',prior);
    else delete globalThis.localStorage;
  });
  assert.equal(policyForTask(survey),null);
  assert.equal(getAppliedPolicy(survey.id),null);
  setAppliedPolicy(survey.id,null);
  assert.ok(data.has(key));
  assert.equal(getAppliedDronePolicy().task,acro.id);
  assert.deepEqual(getAppliedPolicy(acro.id).weights,weights);
  setAppliedPolicy(acro.id,null);
  assert.ok(!data.has(key));
});

test('standalone legacy policies follow declared signatures and shared controller slots',async()=>{
  const {trainingTasks,importTrainingCheckpoint,getAppliedDronePolicy,setAppliedPolicy,getAppliedPolicy}=
    await import('../viewer/live-training-tasks.mjs');
  const matrix=task=>{
    const [rows,cols]=trainingPolicyShape(task);
    return Array.from({length:rows},()=>Array(cols).fill(1));
  };
  const file=task=>({round:4,validationReward:10,weights:matrix(task)});
  for(const task of trainingTasks){
    const saved=importTrainingCheckpoint(file(task),task.id);
    assert.equal(saved.task,task.id);
    assert.equal(saved.version,1);
    assert.equal(saved.bestRound,4);
    assert.equal(saved.flightMode,task.flightMode);
  }
  const task=id=>trainingTasks.find(t=>t.id===id);
  const shark=file(task('shark'));
  assert.deepEqual(importTrainingCheckpoint({...shark,weights:shark.weights.flat()},'shark').weights,shark.weights);
  assert.equal(importTrainingCheckpoint({...shark,weights:shark.weights.flat()},'drone').task,'shark');
  assert.equal(importTrainingCheckpoint(file(task('diver')),'shark').task,'diver');
  // Several unrelated controllers have a 3 × 9 matrix. A declared task wins,
  // and an unlabelled matrix stays with the selected controller.
  const shared=file(task('f16'));
  assert.equal(importTrainingCheckpoint(shared,'gull').task,'gull');
  assert.equal(importTrainingCheckpoint({...shared,task:'f16'},'gull').task,'f16');
  assert.throws(()=>importTrainingCheckpoint({...shared,task:'missing'},'gull'),/Unknown training task/);
  assert.throws(()=>importTrainingCheckpoint({...shared,task:'f16',flightMode:task('drone').flightMode},'drone'),/flight mode/);
  const acro=task('drone-acro');
  const imported=importTrainingCheckpoint({...file(acro),flightMode:acro.flightMode},'drone');
  assert.equal(imported.task,acro.id);
  try{
    setAppliedPolicy(acro.id,imported);
    assert.equal(getAppliedPolicy('drone'),null);
    assert.deepEqual(await selectedControllerWeights(acro,{}),imported.weights.flat());
    const survey=task('drone'),weights=matrix(survey);
    assert.deepEqual(await selectedControllerWeights(survey,{controllers:[{weights}]}),weights.flat());
    setAppliedPolicy('drone',null);
    assert.equal(getAppliedDronePolicy().task,acro.id);
    assert.equal(getAppliedPolicy(acro.id).task,acro.id);
  }finally{
    setAppliedPolicy(acro.id,null);
  }
  assert.equal(getAppliedDronePolicy(),null);
});

test('both standalone training and player workers load policies without presentation assets',async()=>{
  const viewer=fileURLToPath(new URL('../viewer/',import.meta.url));
  for(const entry of ['policy-checkpoints.mjs','live-training-worker.mjs','placement-worker.mjs','arena-worker.mjs']){
    const files=await viewerModules(viewer,[entry],true);
    assert(files.includes('gui-launcher.mjs'));
    assert(!files.includes('vendor/three.module.mjs'));
    assert(!files.includes('generated/earth-materials.mjs'));
    if(entry!=='live-training-worker.mjs')assert(!files.includes('live-training-tasks.mjs'));
    else{
      assert(files.includes('gui-charts.mjs'));
      assert(!files.includes('microduck-runtime.mjs'));
      assert(!files.includes('station-layout.mjs'));
    }
  }
});

test('live controllers and offline training keep the same random draw counts and feature order',async()=>{
  const {getTrainingTask}=await import('../viewer/live-training-tasks.mjs');
  const draws={shark:11,gull:9,manta:8,whale:9,hobie16:6,sailboat:6,
    submarine:9,drone:7,'drone-acro':9,motorboat:5,whaler:5,onrt:7,microduck:1};
  const vectors=new Set(['position','velocity','orientation','attitude','estimatedPosition','estimatedVelocity',
    'boatPose','engine','boat.slip','x','memory','surfaceMotion','state','swimmerState']);
  const vector=new Float64Array(18);
  const model={time:0,get:key=>vectors.has(key)?vector:0};
  for(const [id,count] of Object.entries(draws)){
    const task=getTrainingTask(id);
    let calls=0;
    const target=task.scenario(()=>{calls++;return .5;});
    assert.equal(calls,count,id);
    const features=task.observe(model,target);
    assert.equal(features.length,task.featureNames.length,id);
    assert(features.every(Number.isFinite),id);
    assert(Number.isFinite(task.reward(model,target)),id);
    if(id!=='microduck')assert.equal(features[0],1,id);
  }
  const launch=id=>getTrainingTask(id).scenario(()=>.5).inputs;
  assert.equal(launch('gull').startState[7],.3);
  assert.deepEqual(launch('manta').initialState.slice(13),[.34,0,60]);
  for(const [id,mode] of [['drone',0],['drone-acro',2]]){
    assert.equal(getTrainingTask(id).flightMode,mode);
    assert.equal(launch(id).flightMode,mode);
  }
  const acro=getTrainingTask('drone-acro');
  const values={attitude:[.2,.3,Math.PI/2],estimatedPosition:[5,0,1],
    estimatedVelocity:[0,1,-2],throttle:.75};
  const input=acro.observe({get:key=>values[key]},{position:[6,2,1.5],yaw:Math.PI});
  const expected=[1,1,-.5,.5,.5,0,-1,.2,.3,.5,.5];
  for(const [i,value] of expected.entries())assert.ok(Math.abs(input[i]-value)<1e-12,acro.featureNames[i]);
});

test('Humpback cruise uses the same checkpoint, targets and stroke in training and play',async()=>{
  const {getTrainingTask}=await import('../viewer/live-training-tasks.mjs');
  const task=getTrainingTask('whale');
  const {previewSize}=await import('../viewer/training-model-rig.mjs');
  const draws=[.75,.5,.75,1,.25,.5,.5,1,0];
  const {inputs,...commands}=task.scenario(()=>draws.shift());
  assert.deepEqual(draws,[]);
  assert.equal(task.dt,.01);
  assert.equal(task.ticksPerDecision,28);
  assert.deepEqual(task.outputs,['swimmerState','tailPower']);
  assert.deepEqual(trainingPolicyShape(task),[5,13]);
  assert.deepEqual(previewSize[task.id],{length:10,underwater:true});
  assert.deepEqual(inputs,{
    initialSwimmer:[-900,-200,-10,1.9,0,0,0,0,0,Math.PI/2,0,0,0,3.14,0,0,0,0],
    currentVelocity:[.3,-.3],whalePilot:[1,0,.4,-1],whaleDirect:1
  });
  const live=task.target({whalePilot:[1,.35,.5,-1],whaleTurn:.5,whaleBank:-.225});
  assert.deepEqual(live,{speed:2.25,turn:.5,pitch:.35,roll:-.225});
  assert.deepEqual(commands,live);
  const state=[3,-9,-7,2,0,.35,.11,-.15,.02,.9,.15,-.225,-.2,.6,.2,.31,-.24,.71];
  const writes=[];
  const model={time:.5,get:key=>({swimmerState:state,tailPower:210000})[key],set:(...pair)=>writes.push(pair)};
  const observation=task.observe(model,live);
  const expected=[1,2.25/4,.5,.35,-.225,.5,.15,.35,-.225,.11,-.2,Math.sin(1.8),Math.cos(1.8)];
  for(const [i,v] of expected.entries())assert.ok(Math.abs(observation[i]-v)<1e-12,task.featureNames[i]);
  assert.ok(Math.abs(task.reward(model,live)-(1-(.25/2)**2-.015))<1e-12);
  assert.deepEqual(task.pose(model),[3,-9,-7,.9,.35,-.225]);
  assert.deepEqual(task.rigPose(model),[-.5,.31,-.24,.71]);
  task.act(model,live,[.8,-.6,.4,-.2,0]);
  assert.deepEqual(writes,[['whaleActuators',[.8,-.6,.4,-.2,0]]]);
});

test('the common sailing, walking and powered-boat controls preserve limits and shaft reversal',async()=>{
  const {getTrainingTask}=await import('../viewer/live-training-tasks.mjs');
  const {microduckPace,microduckFast,walkCommand}=await import('../viewer/microduck-training.mjs');
  assert.deepEqual([-1,0,1].map(microduckPace),[-.45,0,.3]);
  assert.deepEqual(microduckFast([-.45,.15,1.4]),[-.7,.3,2.8]);
  assert.deepEqual(walkCommand([-.45,.15,1.4],[-1,1,1]),[-.4,.15,1.4]);
  const helm=getTrainingTask('hobie16'),values={};
  helm.act({set:(key,value)=>values[key]=value},null,[1,-1,-1,1,1,-1,1,-1,1,-1]);
  assert.deepEqual(values,{rudderInput:1,trimInput:-1,mainCarInput:0,jibCarInput:.88,jibTrimInput:1,
    downhaulInput:0,outhaulInput:1,jibHalyardInput:0,ballastCmdX:.72,ballastCmdY:-2.10});
  const boat=getTrainingTask('whaler'),visual={};
  const frame=(time,sign)=>boat.rigPose({time,get:()=>[115.2,0,sign,0]},visual);
  assert.deepEqual(frame(0,-1),[0,0]);
  assert.ok(Math.abs(frame(.5,-1)[1]+Math.PI)<1e-12);
  assert.ok(Math.abs(frame(1,1)[1]+Math.PI)<1e-12);
  assert.ok(Math.abs(frame(1.5,1)[1])<1e-12);
});
