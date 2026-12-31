// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {createServer} from 'node:http';
import {createReadStream,existsSync,realpathSync,statSync} from 'node:fs';
import {extname,join,resolve,sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {runCodegen} from '../build-weather-runtime.mjs';
import {carryTask} from '../carry-lab/service.mjs';
import {catalog,bindTask} from './catalog.mjs';
import {Deployment} from './deployment.mjs';

const lab=fileURLToPath(new URL('../',import.meta.url)),viewer=join(lab,'viewer');
const types={wav:'audio/wav',mp3:'audio/mpeg',html:'text/html',css:'text/css',mjs:'text/javascript',js:'text/javascript',json:'application/json',
  glb:'model/gltf-binary',svg:'image/svg+xml',png:'image/png',webp:'image/webp',wasm:'application/wasm',
  jpg:'image/jpeg',woff2:'font/woff2',mo:'text/plain'};

function trainingFiles(views,codegen){
  const generated=['level-of-detail.mjs','generated/moving-materials.mjs','generated/training-tasks.json'];
  if(!generated.every(name=>existsSync(join(views,name))))runCodegen(['--training-only','--output',views],undefined,codegen);
  const files=new Map([['/library/training.mjs',join(lab,'../model-browser/training.mjs')],
    ['/library/rumoca.svg',join(viewer,'rumoca-tab.svg')],
    ['/training/meshopt.mjs',join(lab,'node_modules/meshoptimizer/meshopt_simplifier.module.js')]]);
  function add(dir,names){
    for(const name of names)files.set('/training/'+name,join(dir,name));
  }
  add(viewer,['vendor/three.module.mjs','vendor/gltf-loader.mjs','training-asset.mjs','render-instances.mjs',
    'training-studio.mjs','planar-reflection.mjs','frame-errors.mjs']);
  add(join(viewer,'training'),['panel.html','style.css','reward.mjs','start.mjs','monitor.mjs','articulation.mjs','sizing.mjs','policies.mjs']);
  add(views,generated);
  return files;
}

function siteFile(root,path){
  let file=realpathSync(resolve(root,'.'+path));
  if(statSync(file).isDirectory())file=realpathSync(join(file,'index.html'));
  if(!file.startsWith(root+sep))throw Error('outside site');
  return file;
}

export function stream(req,res,file,range){
  const stat=statSync(file);
  if(!stat.isFile())throw Error('not a file');
  const type=types[extname(file).slice(1)]??'application/octet-stream';
  res.writeHead(200,{'Content-Type':type,'Content-Length':range?range.end-range.start+1:stat.size});
  if(req.method==='HEAD')return res.end();
  const source=createReadStream(file,range);
  res.on('close',()=>source.destroy());
  source.on('error',()=>res.destroy()).pipe(res);
}

export function integer(params,key,fallback){
  const value=params.get(key);
  if(value===null)return fallback;
  return params.getAll(key).length===1&&/^(0|[1-9]\d*)$/.test(value)&&Number.isSafeInteger(+value)?+value:NaN;
}

async function api(req,res,url,session,send,busy){
  const action=url.pathname.split('/').at(-1),params=url.searchParams;
  if(params.getAll('id').length>1||params.getAll('checkpoint').length>1)return send(400,'Duplicate checkpoint parameter');
  if(session.policies&&action==='checkpoints'&&req.method!=='POST')return send(200,session.policies.index());
  if(session.policies&&action==='checkpoint'){
    try{
      if(req.method==='POST')return send(201,{id:await session.policies.import(req)});
      const {file,name}=session.policies.resolve(params.get('id'));
      res.setHeader('Content-Disposition','attachment; filename="'+name+'"');
      return stream(req,res,file);
    }catch(error){return send(400,error.code?'Unable to access checkpoint':error.message);}
  }
  if(req.method==='POST'){
    if(action==='stop')return send(session.stop()?202:409,'Stopping');
    if(busy())return send(409,'A training session is active. Stop it before launching another.');
    if(action==='size'){
      const mode=params.get('mode');
      if(!['watch','measure'].includes(mode))return send(400,'Invalid sizing mode');
      void session.size(mode==='watch',params.get('refresh')==='1');
      return send(202,'Sizing');
    }
    if(action!=='train')return send(404,'Unknown command');
    const worlds=integer(params,'worlds',session.current.task.worlds);
    const updates=integer(params,'updates'),mode=params.get('mode');
    if(!session.counts.includes(worlds)||!session.current.task.lengths.includes(updates)||!['watch','measure'].includes(mode))
      return send(400,'Invalid budget or mode');
    const id=params.get('checkpoint');
    if(id&&(!session.policies||mode!=='watch'))return send(400,'Invalid checkpoint mode');
    if(id&&!session.policies.index().items.some(entry=>entry.id===id))return send(400,'Unknown checkpoint');
    await session.launch(updates,mode==='watch',worlds,params.get('auto')==='1',id);
    return send(202,'Starting');
  }
  if(action==='status')return send(200,session.status());
  const {task,run,history,source}=session.current;
  if(action==='mesh')return stream(req,res,task.mesh);
  if(action==='window'){
    const i=integer(params,'i');
    if(!params.has('i')||integer(params,'run')!==run||
      !Number.isInteger(i)||i<0||i>=history.length)return send(404,'Unknown window');
    const data=source.window(i);
    if(!Buffer.isBuffer(data))return stream(req,res,data.file,data.range);
    res.writeHead(200,{'Content-Type':'application/octet-stream','Content-Length':data.length});
    return res.end(data);
  }
  send(404,'Unknown operation');
}

// `programs` names the locally built tools a launcher prepared: codegen,
// scheduler, xtask, carryTrainer and walkTrainer. Each one left out is found
// the way a plain checkout finds it.
export function serveLab({site,output,tasks=[],recordings=[],views=viewer,port=48652,carry,programs={}}){
  const root=realpathSync(site),host='127.0.0.1';
  const files=trainingFiles(resolve(views),programs.codegen),sessions=new Map(),special=new Map();
  const declarations=catalog(views);
  function install(session){
    const {id}=session.info();
    if(sessions.has(id)||special.has(id))throw Error('Duplicate training task '+id);
    if(session instanceof Deployment)sessions.set(id,session);
    else {
      special.set(id,session);
      for(const [path,file] of session.files)files.set(path,file);
    }
    declarations.delete(id);
  }
  for(const recording of recordings)install(recording);
  if(carry){
    install(carry);
    for(const task of declarations.values()){
      if(task.kind==='carry'&&task.model===carry.info().model)declarations.delete(task.id);
    }
  }
  for(const activation of tasks){
    const config=bindTask(declarations,activation);
    install(config.kind==='carry'?carryTask(config,output,views,programs):new Deployment(config,output,programs));
  }
  const active=except=>Array.from(sessions.values()).some(s=>s.busy)||
    Array.from(special.values()).some(s=>s!==except&&s.busy());
  const server=createServer(async(req,res)=>{
    const send=(code,value)=>{
      res.writeHead(code,{'Content-Type':'application/json'});
      res.end(JSON.stringify(value));
    };
    res.setHeader('Cache-Control','no-store');
    res.setHeader('Cross-Origin-Opener-Policy','same-origin');
    res.setHeader('Cross-Origin-Embedder-Policy','require-corp');
    res.setHeader('Cross-Origin-Resource-Policy','same-origin');
    res.setHeader('X-Frame-Options','DENY');
    res.setHeader('X-Content-Type-Options','nosniff');
    const base=host+':'+server.address().port;
    if(req.headers.host!==base)return send(403,'Invalid host');
    if(req.method==='POST'){
      if(req.headers.origin!=='http://'+base||req.headers['x-rumoca-lab']!=='1')return send(403,'Expected local Lab');
    }else if(!['GET','HEAD'].includes(req.method))return send(405,'Unsupported method');
    try{
      const url=new URL(req.url,'http://'+base),path=decodeURIComponent(url.pathname);
      if(path==='/training/'||path==='/training'||path==='/training/index.html'){
        const params=new URLSearchParams({sim:'1'});
        const task=url.searchParams.get('task');
        if(task)params.set('train',task);
        res.writeHead(302,{Location:'/library/?'+params+'#entities'});
        return res.end();
      }
      if(['/api/training/tasks','/library/training-tasks.json'].includes(path)&&req.method==='GET'){
        const items=Array.from(sessions.values(),s=>s.info());
        for(const service of special.values()){
          const info=service.info();
          items.push(recordings.includes(service)?{...info,replayOnly:true}:info);
        }
        for(const task of items)task.available=true;
        for(const task of declarations.values())items.push({...task,phase:'Unavailable',available:false,
          reason:'Install the local trainer and model assets to run this task.'});
        return send(200,items);
      }
      const route=path.match(/^\/api\/training\/([a-z0-9-]+)\/[a-z]+$/);
      if(route){
        const service=special.get(route[1]);
        if(service)return await service.request(req,res,url,active(service));
        const session=sessions.get(route[1]);
        if(!session)return send(404,'Unknown task');
        return await api(req,res,url,session,send,()=>active());
      }
      if(req.method==='POST')return send(404,'Unknown operation');
      if(path==='/'){res.writeHead(302,{Location:'/library/?sim=1#entities'});return res.end();}
      if(path==='/favicon.ico'){res.writeHead(204);return res.end();}
      stream(req,res,files.get(path)??siteFile(root,path));
    }catch(error){
      if(error.code==='ENOENT'||error.code==='ENOTDIR')return send(404,'File not found');
      console.error(error);
      if(!res.headersSent)send(500,error.message);else res.destroy();
    }
  });
  server.listen(port,host,()=>console.log('Rumoca Lab http://'+host+':'+server.address().port+'/'));
  function shutdown(){
    for(const session of sessions.values())session.stop();
    for(const service of special.values())service.stop();
    server.close();
  }
  for(const name of ['SIGINT','SIGTERM']){
    process.once(name,shutdown);
    server.once('close',()=>process.off(name,shutdown));
  }
  return server;
}
