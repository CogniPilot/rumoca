// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {existsSync,readFileSync,realpathSync,statSync} from 'node:fs';
import {join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {runCodegen} from '../build-weather-runtime.mjs';
import {integer,stream} from '../training/host.mjs';
import {bindTask,catalog} from '../training/catalog.mjs';
import {checkpoints,importPolicy} from './checkpoints.mjs';
import {Session,metrics} from './session.mjs';

const repo=fileURLToPath(new URL('../../../',import.meta.url));
const taskId=/^[a-z][a-z0-9-]{0,63}$/;
const viewer=fileURLToPath(new URL('../viewer/',import.meta.url));
const robots={
  g1:{model:'RumPakStd.Entities.UnitreeG1.Plant',name:'Unitree G1'},
  agibot:{model:'RumPakStd.Entities.AgibotA3Ultra.Plant',name:'AgiBot A3 Ultra'},
};

function identity(id,robot){
  if(typeof id!=='string'||!taskId.test(id)||typeof robot!=='string'||!Object.hasOwn(robots,robot))throw Error('Invalid carry task identity');
}

function describe(task,robot){
  const {model,kind,steps,dt,rewardScale,name,world,title,method,engine,description,reference}=task??{};
  if(kind!=='carry'||model!==robots[robot].model||steps!==64||dt!==.02||rewardScale!==.14)
    throw Error('Unsupported carry model, horizon, timing or reward scale');
  if(![name,world,title,method,engine,description].every(s=>typeof s==='string'&&s.trim().length))
    throw Error('Incomplete carry task description');
  return {model,kind,steps,dt,rewardScale,name,world,title,method,engine,description,reference};
}

function legacyDescription({views,robot}){
  if(!existsSync(join(views,'generated/training-tasks.json')))return robots[robot];
  const entry=[...catalog(views).values()].find(t=>t.kind==='carry'&&t.model===robots[robot].model);
  return describe(entry,robot);
}

function rigFiles({repo,robot,task,assets=task}){
  if(robot==='agibot')return {mesh:join(assets,'robot.glb'),rig:join(assets,'rig.json')};
  const g1=join(repo,'modelica/packs/RumPakStd/Entities/UnitreeG1');
  return {mesh:join(g1,'Resources/Visualization/UnitreeG1.glb'),rig:join(g1,'model.json')};
}

function path(value,name){
  if(typeof value!=='string'||!value.trim())throw Error('Missing carry '+name);
  return resolve(value);
}

function file(value,name){
  const target=realpathSync(path(value,name));
  const stat=statSync(target);
  if(!stat.isFile()||!stat.size)throw Error('Expected a nonempty carry '+name+' file');
  return target;
}

// Server configuration owns the binaries and optional recording archive.
// A UI selection supplies only the task ID. The visual export can be stored
// separately from the headless A3 deployment.
export function carryTask(config,output,views,programs={}){
  const {kind,id,robot}=config;
  identity(id,robot);
  if(kind!=='carry')throw Error('Invalid carry adapter');
  const metadata=describe(config.model===undefined?bindTask(catalog(views),config):config,robot);
  const task=realpathSync(path(config.task,'task'));
  for(const name of ['motion.f32','labels.f32','valid.u8','goal.f32','task.cubin'])file(join(task,name),name);
  if(existsSync(join(task,'agibot.sha256'))!==(robot==='agibot'))throw Error('Carry task and robot disagree');
  const options={
    id,robot,task,repo,metadata,programs,views:path(views,'viewer directory'),output:path(config.root??join(output,id),'output'),
    physics:file(config.physics,'physics'),fit:file(config.fit,'fit'),targets:file(config.targets,'targets'),
    cublas:file(config.cublas,'cublas'),reserveMiB:config.reserveMiB,
  };
  if(existsSync(options.output)){
    options.output=realpathSync(options.output);
    if(!statSync(options.output).isDirectory())throw Error('Expected a carry output directory');
  }
  if(config.assets!=null)options.assets=realpathSync(path(config.assets,'assets'));
  const {mesh,rig}=rigFiles(options);
  file(mesh,'mesh');
  const links=JSON.parse(readFileSync(file(rig,'rig'),'utf8')).visualization?.links;
  if(!Array.isArray(links)||links.length!==30||links[15]!==(robot==='agibot'?'torso_Link':'torso_link'))
    throw Error('Invalid carry rig for '+robot);
  if(config.sample!=null){
    options.sample=realpathSync(path(config.sample,'sample'));
    file(join(options.sample,'poses.bin'),'poses');
  }
  const carry=new Carry(options);
  includeArchive(carry);
  return carry;
}

// A completed sample outside the launcher tree may have its own checkpoint
// history. Reuse the allowlisted archive reader without attaching to a PID.
function includeArchive(carry){
  const {sample}=carry.options;
  if(!sample||carry.selected||checkpoints(carry.options).some(c=>c.dir===sample))return;
  const final=checkpoints({...carry.options,attach:sample}).find(c=>c.dir===sample&&c.update===600);
  if(final&&metrics(sample).at(-1)?.[0]===final.update&&existsSync(join(sample,'clip.bin'))){
    carry.options.attach=sample;
    carry.selected=final;
    carry.phase='replay';
    carry.message=final.label;
  }
}

function carryFiles({views,programs}){
  const generated=['gui-actions.mjs','agibot-visor.mjs','carry/replay-audio.mjs'];
  if(!generated.every(name=>existsSync(join(views,name))))runCodegen(['--training-only','--output',views],undefined,programs?.codegen);
  const files=new Map([
    ['/training/servo.wav',join(viewer,'assets/audio/agibot-servo-loop.wav')],
  ]);
  for(const file of generated)files.set('/training/'+file.replace(/^carry\//,''),join(views,file));
  for(const file of ['frame-errors.mjs','audio-system.mjs'])files.set('/training/'+file,join(viewer,file));
  for(const file of ['app.mjs','world.mjs','fleet.mjs','playback.mjs','audio.mjs','visor.mjs',
    'kick.mp3','lift.mp3','land.mp3','drag.mp3','left-step.mp3','right-step.mp3','a3-kokoro-fenrir.mp3','a3-whistle.mp3'])
    files.set('/training/'+file,join(viewer,'carry',file));
  const world='worlds/moving-company/';
  for(const file of ['carton.mjs','printing.mjs','shell.mjs','surfaces.mjs','variations.mjs','kraft.webp','movers.webp'])
    files.set('/training/'+world+file,join(viewer,world,file));
  return files;
}

export class Carry extends Session {
  constructor(options){
    const id=options.id??'carry';
    identity(id,options.robot);
    super(options);
    this.id=id;
    this.assets=rigFiles(options);
    this.files=carryFiles(options);
    this.metadata=options.metadata??legacyDescription(options);
    if(id==='carry'){
      this.files.set('/training/robot.glb',this.assets.mesh);
      this.files.set('/training/rig.json',this.assets.rig);
    }
  }

  info(){
    this.refresh();
    return {id:this.id,renderer:'carry',...this.metadata,phase:this.phase};
  }

  async request(req,res,url,active){
    const id=url.searchParams.get('id'),action=url.pathname.split('/').at(-1);
    const send=(code,body='',type='text/plain')=>{
      res.writeHead(code,{'Content-Type':type+'; charset=utf-8'});
      res.end(body);
    };
    if(req.method==='POST'){
      if(action==='upload'){
        try{return send(200,await importPolicy(req,this.options.output,this.options.robot));}
        catch(error){return send(400,error.message);}
      }
      if(!['size','go','watch','stop'].includes(action))return send(404);
      if(active&&action!=='stop')return send(409,'A training session is active. Stop it before launching another.');
      const query=url.searchParams,mode=query.get('mode')??'watch';
      if(!['watch','measure'].includes(mode))return send(400,'Invalid training mode');
      const options={worlds:integer(query,'worlds'),length:integer(query,'updates'),watch:mode==='watch',
        refresh:query.get('refresh')==='1'};
      return send(this.action(action,id,options)?204:409);
    }
    if(action==='mesh'||action==='rig')return stream(req,res,this.assets[action]);
    if(action==='plan')return send(200,JSON.stringify(this.plan()),'application/json');
    if(action==='status')return send(200,this.status(),'text/tab-separated-values');
    if(action==='checkpoints'){
      const rows=checkpoints(this.options).map(c=>c.id+'\t'+c.label);
      return send(200,rows.join('\n'),'text/tab-separated-values');
    }
    if(action==='download'){
      const checkpoint=checkpoints(this.options).find(c=>c.id===id);
      if(!checkpoint)return send(404);
      res.setHeader('Content-Disposition','attachment; filename="'+this.options.robot+'-policy-'+id+'.f32"');
      return stream(req,res,checkpoint.path);
    }
    if(this.current&&(action==='poses'||action==='clip'))return stream(req,res,join(this.current,action+'.bin'));
    return send(404);
  }
}
