// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A loopback-only host for a built Lab site and a fixed, precompiled native task.
import {createServer} from 'node:http';
import {createReadStream,existsSync,realpathSync,statSync} from 'node:fs';
import {dirname,join,resolve,extname,sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {parseArgs} from 'node:util';
import {generateViews} from '../build-weather-runtime.mjs';
import {checkpoints,importPolicy} from './checkpoints.mjs';
import {Session} from './session.mjs';

const repo=resolve(dirname(fileURLToPath(import.meta.url)),'../../..');
const names=['site','physics','task','targets','fit','cublas','output','port','attach','pid','worlds','robot','sample','sizing'];
const {values:opts}=parseArgs({options:Object.fromEntries(names.map(name=>[name,{type:'string'}]))});
for(const key of names.slice(0,7)){
  if(!opts[key])throw Error('Missing --'+key);
  opts[key]=key==='output'?resolve(opts[key]):realpathSync(opts[key]);
}
if(opts.attach) {
  opts.attach=realpathSync(opts.attach);
  if(!/^[1-9]\d*$/.test(opts.pid)||!/^[1-9]\d*$/.test(opts.worlds))throw Error('Attach requires --pid and --worlds');
  opts.pid=Number(opts.pid);opts.worlds=Number(opts.worlds);
}
opts.robot??='g1';
if(!['g1','agibot'].includes(opts.robot))throw Error('Unknown robot');
const a3=opts.robot==='agibot';
if(a3)opts.output=join(opts.output,'agibot');
if(opts.sample)opts.sample=realpathSync(opts.sample);
if(opts.sizing){
  opts.sizing=realpathSync(opts.sizing);
  if(!opts.sample||dirname(opts.sizing)!==realpathSync(opts.output))throw Error('Pass a sizing run for the selected robot and a sample.');
}
const session=new Session({...opts,repo});
const host='127.0.0.1',port=Number(opts.port??48641),base=host+':'+port;
const viewer=fileURLToPath(new URL('../viewer/',import.meta.url));
const generated=['gui-actions.mjs','level-of-detail.mjs','agibot-visor.mjs','carry/replay-audio.mjs','generated/moving-materials.mjs'];
if(generated.some(name=>!existsSync(join(viewer,name))))generateViews();
const g1=join(repo,'modelica/packs/RumPakStd/Entities/UnitreeG1');
const files=new Map([
  ['/training/meshopt.mjs',fileURLToPath(new URL('../node_modules/meshoptimizer/meshopt_simplifier.module.js',import.meta.url))],
  ['/training/planar-reflection.mjs',join(viewer,'planar-reflection.mjs')],
  ['/training/frame-errors.mjs',join(viewer,'frame-errors.mjs')],
  ['/training/audio-system.mjs',join(viewer,'audio-system.mjs')],
  ['/training/gui-actions.mjs',join(viewer,'gui-actions.mjs')],
  ['/training/servo.wav',join(viewer,'assets/audio/agibot-servo-loop.wav')],
  ['/training/agibot-visor.mjs',join(viewer,'agibot-visor.mjs')],
  ['/training/generated/moving-materials.mjs',join(viewer,'generated/moving-materials.mjs')],
  ['/training/visor.mjs',join(viewer,'carry/visor.mjs')],
  ['/training/render-instances.mjs',join(viewer,'render-instances.mjs')],
  ['/training/level-of-detail.mjs',join(viewer,'level-of-detail.mjs')],
  ...['three.module.mjs','gltf-loader.mjs'].map(name=>['/training/vendor/'+name,join(viewer,'vendor',name)]),
  ...['carton.mjs','printing.mjs','shell.mjs','surfaces.mjs','variations.mjs','kraft.webp','movers.webp']
    .map(name=>['/training/worlds/moving-company/'+name,join(viewer,'worlds/moving-company',name)]),
  ['/training/',join(viewer,'carry/index.html')],
  ['/training/robot.glb',a3?join(opts.task,'robot.glb'):join(g1,'Resources/Visualization/UnitreeG1.glb')],
  ['/training/rig.json',a3?join(opts.task,'rig.json'):join(g1,'model.json')],
  ...['app.mjs','world.mjs','fleet.mjs','playback.mjs','audio.mjs','replay-audio.mjs','reward.mjs','kick.mp3','lift.mp3','land.mp3','drag.mp3','left-step.mp3','right-step.mp3','a3-kokoro-fenrir.mp3','a3-whistle.mp3','style.css'].map(name=>['/training/'+name,join(viewer,'carry',name)]),
  ['/library/training.mjs',join(repo,'packages/model-browser/training.mjs')],
]);
const types={wav:'audio/wav',mp3:'audio/mpeg',html:'text/html',css:'text/css',mjs:'text/javascript',js:'text/javascript',json:'application/json',
  glb:'model/gltf-binary',svg:'image/svg+xml',png:'image/png',webp:'image/webp',wasm:'application/wasm',
  jpg:'image/jpeg',woff2:'font/woff2',mo:'text/plain'};
function siteFile(path){
  let file=realpathSync(resolve(opts.site,'.'+path));
  if(statSync(file).isDirectory())file=realpathSync(join(file,'index.html'));
  if(!file.startsWith(opts.site+sep))throw Error('outside site');
  return file;
}
const server=createServer(async(req,res)=>{
  function end(code,body=''){res.writeHead(code);res.end(body);}
  res.setHeader('Cache-Control','no-store');
  res.setHeader('Cross-Origin-Opener-Policy','same-origin');
  res.setHeader('Cross-Origin-Embedder-Policy','require-corp');
  res.setHeader('Cross-Origin-Resource-Policy','same-origin');
  res.setHeader('X-Frame-Options','DENY');
  res.setHeader('X-Content-Type-Options','nosniff');
  if(req.headers.host!==base)return end(403);
  try{
    const url=new URL(req.url,'http://'+base);
    const path=decodeURIComponent(url.pathname);
    const id=url.searchParams.get('id');
    const action=path.match(/^\/api\/training\/carry\/(status|size|go|stop|poses|clip|checkpoints|watch|upload|download)$/)?.[1];
    if(req.method==='POST'){
      if(req.headers.origin!=='http://'+base ||req.headers['x-rumoca-lab']!=='1')return end(403);
      if(action==='upload'){
        try{return end(200,await importPolicy(req,opts.output,opts.robot));}
        catch(error){return end(400,error.message);}
      }
      return end(session.action(action,id)?204:409);
    }
    if(req.method!=='GET' && req.method!=='HEAD')return end(405);
    if(action==='checkpoints') {
      res.setHeader('Content-Type','text/tab-separated-values');
      return end(200,checkpoints(opts).map(c=>c.id+'\t'+c.label).join('\n'));
    }
    if(action==='status'){
      res.setHeader('Content-Type','text/tab-separated-values; charset=utf-8');
      return end(200,session.status());
    }
    if(path==='/'){res.setHeader('Location','/library/?sim=1#entities');return end(302);}
    if(path==='/favicon.ico')return end(204);
    let file;
    if(action==='download'){
      const checkpoint=checkpoints(opts).find(c=>c.id===id);
      if(!checkpoint)return end(404);
      res.setHeader('Content-Disposition','attachment; filename="'+opts.robot+'-policy-'+id+'.f32"');
      file=checkpoint.path;
    }else if(action==='poses'||action==='clip')file=join(session.current,action+'.bin');
    else file=files.get(path)??siteFile(path);
    const stat=statSync(file);
    res.setHeader('Content-Type',types[extname(file).slice(1)]??'application/octet-stream');
    if(action!=='poses'&&action!=='clip')res.setHeader('Content-Length',stat.size);
    if(req.method==='HEAD')return end(200);
    createReadStream(file).on('error',()=>res.destroy()).pipe(res);
  }catch{return end(404);}
});
server.listen(port,host,()=>console.log('Rumoca Lab http://'+base+'/'));
for(const name of ['SIGINT','SIGTERM'])process.once(name,()=>{session.stop();server.close();});
