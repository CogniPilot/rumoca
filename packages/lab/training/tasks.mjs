// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {readFileSync,realpathSync} from 'node:fs';
import {join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {rateAfterWarmup} from './progress.mjs';
import {recording} from './recording.mjs';
import {pollenRecording} from './pollen.mjs';

const repo=fileURLToPath(new URL('../../../',import.meta.url));
const json=file=>JSON.parse(readFileSync(file,'utf8'));
const positive=n=>Number.isSafeInteger(n)&&n>0;
const named=s=>typeof s==='string'&&s.trim().length>0;

function verify(receipt,task,updates){
  const {steps,worlds}=task;
  if(receipt.updates!==updates||receipt.worlds!==worlds||receipt.steps!==steps||
     receipt.seed!==task.seed||!(receipt.seconds>0)||!Number.isFinite(receipt.seconds))
    throw Error('Training result disagrees with the selected run');
  const warm=rateAfterWarmup(steps*worlds,receipt.seconds,updates,receipt.first);
  const samples=receipt.samples??[];
  if(!Array.isArray(samples)||samples.length>updates-1||!samples.every(positive))throw Error('Invalid timing samples');
  return {seconds:receipt.seconds,transitions:updates*steps*worlds,warm,samples};
}

// A locally installed trainer can publish arbitrary entity/task pairs through
// the same protocol. Browser inputs never substitute a path or an executable.
export function nativeTask(task){
  const {program,args,recordArgs,worlds}=task;
  const file=realpathSync(program);
  if(![args,recordArgs].every(list=>Array.isArray(list)&&list.every(arg=>typeof arg==='string'))||
    !args.includes('{output}')||!args.includes('{updates}'))throw Error('Invalid native task arguments');
  return {
    ...task,profileFiles:[file,...(task.profileFiles??[])],bytes:recording(null,task).bytes,
    source:folder=>recording(folder,task),
    command(folder,updates,watch,checkpoint){
      const slots=new Map([['{output}',folder],['{updates}',String(updates)],
        ['{seed}',String(task.seed)],['{worlds}',String(worlds)]]);
      const resolved=[...args,...(watch?recordArgs:[])].map(s=>slots.get(s)??s);
      if(checkpoint)resolved.push('--warm-start',checkpoint);
      return {file,args:resolved};
    },
    result(folder,updates){
      const r=json(join(folder,'result.json'));
      return verify({worlds:r.worlds,steps:r.horizon,updates:r.updates,seed:r.seed,first:r.first_update_s,seconds:r.elapsed_s,samples:r.warm_update_ns},task,updates);
    },
  };
}

export const duck={
  mesh:join(repo,'modelica/packs/RumPakStd/Entities/Microduck/Resources/Visualization/Microduck.glb'),
  rig:{
    links:['trunk_base','yaw2roll','hip_l','upper_leg_left','leg','ankle_left','neck','neck_pitch',
      'yaw_roll_motion','jaw_soft','bearing_roll','hip_l_2','upper_leg_right','leg_2','ankle_right'],
    parents:[-1,0,1,2,3,4,0,6,7,8,0,10,11,12,13],height:.25,spacing:1.25,
  },
};

// Only the deployment knows how many independent initial states it has.
// Measure a geometric ladder and leave intermediate counts to the scheduler.
function batches(config,capacity,ppo=false){
  if(!positive(capacity))throw Error('Invalid world capacity');
  const counts=config.counts??[...new Set([
    1,128,256,512,768,1024,1536,2048,3072,4096,6144,8192,
    ...(ppo?[]:[384,2560,3584,5120,7168]),config.worlds,capacity,
  ].filter(n=>n&&n<=capacity))].sort((a,b)=>a-b);
  if(!Array.isArray(counts)||counts.some(n=>n>capacity))throw Error('Too few initial states for world counts');
  const probes=config.probes??(config.counts?counts:counts.filter(n=>
    n===capacity||n>=128&&(!ppo||n!==256)&&Number.isInteger(Math.log2(n))));
  return {counts,probes};
}

function bam(config,programs){
  const initial=realpathSync(config.initial);
  const {worlds:capacity,seed,q0}=json(initial);
  const worlds=config.worlds??capacity;
  if(worlds>capacity)throw Error('Too few initial episode ages for requested count');
  if(config.steps!==8||config.dt!==.02)throw Error('Unexpected walking deployment cadence');
  const ppo=config.kind==='microduck-ppo';
  const policy=ppo?realpathSync(config.policy):null;
  const args=ppo?['ppo','--policy',policy,'--seed','{seed}']:['train','--device','cuda'];
  return nativeTask({
    ...duck,program:programs.walkTrainer,lengths:[100,300,600],validationUpdates:50,
    ...config,...batches(config,capacity),worlds,seed:ppo?(config.seed??42):seed,q0,
    profileFiles:[initial,join(config.bundle,'walk.cubin'),policy??join(config.bundle,'walk.so')],
    args:[...args,'--bundle',realpathSync(config.bundle),'--initial',initial,
       '--out','{output}','--updates','{updates}','--worlds','{worlds}'],recordArgs:['--record-poses'],
  });
}

function pollen(config){
  const name='Mjlab-Velocity-Flat-MicroDuck';
  const upstream=realpathSync(config.upstream);
  if(config.steps!==24||config.dt!==.02)throw Error('Unexpected Pollen task cadence');
  const task={...duck,lengths:[5,100,300,600],worlds:4096,seed:42,...config,...batches(config,8192,true),
    detail:join(name,'train.log')};
  const {worlds,seed}=task;
  const source=(folder,updates)=>pollenRecording(folder,worlds,updates);
  const {bytes,q0}=source(null,1);
  return {
    ...task,source,q0,bytes,
    profileFiles:[join(upstream,'uv.lock'),...['manifest.json','train_task.py','startup.py','run.py','rollout.py']
      .map(name=>join(repo,'examples/benchmarks/microduck_training',name))],
    command(folder,updates,watch,checkpoint){
      return {
        file:join(upstream,'.venv/bin/python'),
        args:[join(repo,'examples/benchmarks/microduck_training/run.py'),folder,'--upstream',upstream,
          '--no-sync','--profile','full','--task',name,'--seed',String(seed),'--environments',String(worlds),
          '--iterations',String(updates),...(checkpoint?['--warm-start',checkpoint]:[]),...(watch?['--record-worlds',String(worlds)]:[])],
      };
    },
    result(folder,updates){
      const r=json(join(folder,name,'metrics.json'));
      if(r.task!==name||r.backend!=='mujoco-warp'||r.transitions!==worlds*updates*task.steps)
        throw Error('Invalid Pollen training result');
      const receipt=verify({worlds:r.environments,steps:task.steps,updates:r.iterations,seed:r.seed,
        first:r.first_update_seconds,seconds:r.training_wall_seconds,samples:r.warm_update_ns},task,updates);
      return {...receipt,collection:r.collection_seconds,learning:r.learning_seconds};
    },
  };
}

export function taskFrom(config,programs={}){
  const factory=new Map([['native',nativeTask],['microduck-bam',bam],['microduck-ppo',bam],['pollen-ppo',pollen]]).get(config.kind);
  if(!factory)throw Error('Unknown training adapter');
  const t=factory(config,programs);
  if(!named(t.id)||!/^[a-z][a-z0-9-]{0,63}$/.test(t.id)||![t.model,t.title,t.world,t.method,t.engine,t.description].every(named)||
    !Array.isArray(t.lengths)||!t.lengths.length||!t.lengths.every(positive)||
    !positive(t.worlds)||!positive(t.steps)||!Number.isInteger(t.seed)||!(t.dt>0)||!Number.isFinite(t.dt)||
    !Array.isArray(t.q0)||!t.q0.every(Number.isFinite)||!(t.rig.height>0)||!(t.rig.spacing>0)||
    !t.rig.links.length||!t.rig.links.every(named)||t.rig.links.length+6!==t.q0.length||
    t.rig.parents.length!==t.rig.links.length||t.rig.parents.some((p,i)=>i===0?p!==-1:!Number.isInteger(p)||p<0||p>=i)||
    !Number.isSafeInteger(t.bytes)||t.bytes>256*1024**2)throw Error('Invalid model or trainer layout');
  t.mesh=realpathSync(t.mesh);
  if(t.sample)t.sample=resolve(t.sample);
  if(!t.counts)t.counts=[t.worlds];
  if(!Array.isArray(t.counts)||!t.counts.includes(t.worlds)||!t.counts.every((n,i)=>positive(n)&&n>(t.counts[i-1]??0)))
    throw Error('Expected increasing world counts including the default');
  if(t.kind==='native'&&t.counts.length>1&&!config.args.includes('{worlds}'))throw Error('Expected {worlds} for variable batch sizes');
  t.probeUpdates??=t.kind==='pollen-ppo'?7:15;
  if(!positive(t.probeUpdates)||t.probeUpdates<2)throw Error('Expected two or more sizing updates');
  t.validationUpdates??=t.probeUpdates;
  if(!positive(t.validationUpdates)||t.validationUpdates<2)throw Error('Expected two or more validation updates');
  return t;
}
