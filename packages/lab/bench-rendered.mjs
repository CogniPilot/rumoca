// Time the simulation clock at completed canvas draws, including repeated poses.
// Usage: node packages/lab/bench-rendered.mjs --url http://localhost:8080/sim/
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {parseArgs} from 'node:util';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';

const {values:args}=parseArgs({options:{
  url:{type:'string'}, quality:{type:'string',default:'high'},
  speed:{type:'string',default:'20'}, seconds:{type:'string',default:'6'},
  warmup:{type:'string',default:'2'}, filter:{type:'string',default:'.*'},
  screenshots:{type:'string'}, key:{type:'string',multiple:true}, extraInstances:{type:'string'}, allSpawns:{type:'boolean'},
}});
const base=new URL(args.url);
const speed=Number(args.speed), warmup=Number(args.warmup), seconds=Number(args.seconds);
assert.ok(speed>0 && seconds>=1 && warmup>=0 && Number.isFinite(speed+seconds+warmup));
const round=n=>Number(n.toFixed(3));

async function json(path){
  const response=await fetch(new URL(path,base));
  assert.ok(response.ok,path+' returned '+response.status);
  return response.json();
}

async function placements(){
  const [{placements},catalog]=await Promise.all([json('sessions/index.json'),json('../library/catalog.json')]);
  const match=new RegExp(args.filter), seen=new Set(), rows=[];
  for(const entry of placements){
    const {world,entity,spawn}=entry;
    const fidelity=entry.fidelity?.id??'full';
    const name=[entity,fidelity,spawn].join('/');
    const id=entity+'/'+fidelity+'/'+world;
    if(!match.test(name)||(!args.allSpawns && seen.has(id)))continue;
    const vehicle=catalog.find(e=>e.kind==='Entities'&&e.key===entity);
    const place=catalog.find(e=>e.kind==='Worlds'&&(e.environment??e.model)===world);
    assert(vehicle&&place,'Missing model or world for '+name);
    seen.add(id);
    const url=new URL(base);
    url.search=new URLSearchParams({placement:place.id,entity:vehicle.id,spawn,
      fidelity,renderer:'three',profile:'samples'});
    rows.push({name,url,prepared:!!entry.browser,fidelity,world,entity,spawn});
  }
  assert.ok(rows.length,'No matching placements');
  return rows;
}

function observe({quality,speed}){
  for(const [key,value] of Object.entries({quality,speed,speechMode:'recorded'}))
    localStorage.setItem('rumoca.sim.value.'+key,value);
  const run=window.playback={frames:[],jobs:[],gpu:[]};
  // Count changed values at worker delivery as well as completed draws.
  // An advancing session clock alone does not show a held hull or sheet.
  const last=new Map();
  function changed(key,values){
    if(!values?.length)return undefined;
    const previous=last.get(key);
    last.set(key,values);
    return !previous || previous.length!==values.length || values.some((x,i)=>x!==previous[i]);
  }
  function activity({poses,instances,points,water}){
    const end=6+32*32;
    return {
      body:changed('body',poses?.subarray(0,7)),
      links:changed('links',poses?.subarray(7)),
      paths:changed('paths',points),
      instances:changed('instances',instances),
      swell:changed('swell',water?.subarray(2,6)),
      grid:changed('grid',water?.subarray(6,end)),
      wake:changed('wake',water?.subarray(end)),
    };
  }
  const Base=window.Worker;
  window.Worker=class extends Base {
    constructor(url,...rest){
      super(url,...rest);
      if(!String(url).includes('placement-worker'))return;
      this.addEventListener('message',({data})=>{
        if(data.error)run.error=data.error;
        if(data.info)run.ready=performance.now();
        if(data.instances){
          let active=0;
          for(let i=0;i<data.instances.length;i+=8)if(data.instances[i]>0)active++;
          run.initialInstances??=active;
          run.activeInstances=active;
        }
        if(data.terminal)run.terminal=true;
        if(data.poses && (!data.poses.every(Number.isFinite)||!Number.isFinite(data.time)))
          run.error='Non-finite simulation state';
        if(data.solveMs!=null)run.jobs.push({ms:performance.now(),sim:data.time,cost:data.solveMs,changes:activity(data)});
      });
    }
    postMessage(data,...rest){
      if(data?.entry)run.model=data.entry.fidelity?.id??'full';
      if(data?.speed!=null)run.speed=data.speed;
      return super.postMessage(data,...rest);
    }
  };
  addEventListener('rumoca-render',({detail:d})=>{
    if(d.type==='gpu-draw')run.gpu.push({ms:performance.now(),cost:d.gpuMs});
    if(d.type!=='render-work'||!run.ready||!(d.time>0))return;
    const canvas=document.querySelector('canvas[data-session]');
    if(canvas?.dataset.session==='live')run.frames.push({ms:d.endMs,sim:d.time,cost:d.durationMs,position:canvas.dataset.enu});
  });
}

function mean(rows){
  return rows.length ? round(rows.reduce((sum,r)=>sum+r.cost,0)/rows.length) : null;
}

function stats(run){
  const initial=run.frames[0];
  const frames=run.frames.filter(f=>f.ms-initial.ms>=1000*warmup);
  assert.ok(frames.length>1,'Too few rendered frames');
  const start=frames[0],end=frames.at(-1), wall=(end.ms-start.ms)/1000;
  assert(wall>0&&end.sim>start.sim,'Playback stalled');
  const between=r=>r.ms>=start.ms && r.ms<=end.ms;
  const jobs=run.jobs.filter(between);
  assert.ok(jobs.length>=2,'Missing simulation samples');
  const gaps=frames.slice(1).map((f,i)=>f.ms-frames[i].ms);
  assert.ok(frames.slice(1).every((f,i)=>f.sim>=frames[i].sim),'Simulation time regressed');
  const newPoses=frames.slice(1).filter((f,i)=>f.sim>frames[i].sim);
  const channels=new Map();
  for(const {changes} of jobs){
    for(const [key,value] of Object.entries(changes)){
      if(value!==undefined)channels.set(key,(channels.get(key)??0)+Number(value));
    }
  }
  const changedPerSecond=Object.fromEntries([...channels].map(([key,n])=>[key,round(n/wall)]));
  const moved=frames.slice(1).filter((f,i)=>f.position!==frames[i].position);
  let longest=0,last=start.ms;
  for(const f of newPoses){
    longest=Math.max(longest,f.ms-last);
    last=f.ms;
  }
  return {readyMs:round(run.ready),firstFrameMs:round(initial.ms),wallSeconds:round(wall),
    simSeconds:round(end.sim-start.sim),realTime:round((end.sim-start.sim)/wall),
    fromFirstFrame:round((end.sim-initial.sim)*1000/(end.ms-initial.ms)),
    fps:round(gaps.length/wall),updatesPerSecond:round(newPoses.length/wall),
    solverFramesPerSecond:round(jobs.length/wall),changedPerSecond,
    positionUpdatesPerSecond:round(moved.length/wall),longestHoldMs:round(Math.max(end.ms-last,longest)),
    frameP95Ms:round(gaps.sort((a,b)=>a-b)[Math.floor(.95*gaps.length)]),
    cpuFrameMs:mean(frames),gpuMs:mean(run.gpu.filter(between)),solveMs:mean(jobs),
    solverBusy:round(jobs.reduce((s,j)=>s+j.cost,0)/(1000*wall)),
    terminal:!!run.terminal};
}

function graphics(){
  const canvas=document.querySelector('canvas[data-session]');
  const gl=canvas.getContext('webgl2');
  const debug=gl.getExtension('WEBGL_debug_renderer_info');
  return {renderer:canvas.dataset.engine,width:canvas.width,height:canvas.height,
    gpu:gl.getParameter(debug?.UNMASKED_RENDERER_WEBGL??gl.RENDERER)};
}

async function measure(page,row){
  const errors=[];
  page.on('pageerror',err=>errors.push(err.message));
  await page.addInitScript(observe,{quality:args.quality,speed:args.speed});
  await page.goto(row.url.href);
  await page.waitForFunction(()=>playback.error||playback.frames.length||
    document.body?.textContent.includes('Session stopped'),null,{timeout:120000,polling:100});
  const startError=await page.evaluate(()=>playback.error||
    (!playback.frames.length && document.body.innerText.slice(0,220)));
  assert.ok(!startError,String(startError));
  for(const key of args.key??[]){
    await page.keyboard.press(key,{delay:120});
  }
  if(args.extraInstances!=null){
    await page.waitForFunction(extra=>playback.activeInstances===playback.initialInstances+extra,
      Number(args.extraInstances),{timeout:10000});
  }
  if(args.key)await page.evaluate(()=>{playback.frames.length=0;});

  await page.waitForFunction(t=>playback.error ||
    (playback.frames.length>1&&playback.frames.at(-1).ms-playback.frames[0].ms>=t),(warmup+seconds)*1000,{timeout:30000+(warmup+seconds)*1000});
  const run=await page.evaluate(()=>playback);
  assert.ok(!run.error,run.error);
  assert.deepEqual(errors,[]);
  assert.equal(run.speed,speed);
  assert.equal(run.model,row.fidelity);
  const info=await page.evaluate(graphics);
  assert.match(info.renderer,/three/i);
  if(args.screenshots)await page.screenshot({path:join(args.screenshots,row.name.replaceAll('/','-')+'.png')});
  return {...info,...stats(run),initialInstances:run.initialInstances,activeInstances:run.activeInstances};
}

const {chromium}=createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE??'playwright-core');
const rows=await placements();
if(args.screenshots)await mkdir(args.screenshots,{recursive:true});
const browser=await chromium.launch({
  headless:!process.env.SHOW_BROWSER,executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args:['--mute-audio',...(process.env.PLAYWRIGHT_CHROMIUM_ARGS??'').split(' ').filter(Boolean)],
});
try {
  for(const row of rows){
    const page=await browser.newPage({viewport:{width:1280,height:720}});
    const {url,...result}=row;
    try{
      Object.assign(result,{requested:speed,quality:args.quality},await measure(page,row));
    }catch(error){
      result.error=error.message;
      result.status=await page.evaluate(()=>document.body.innerText.slice(0,220)).catch(()=>null);
      process.exitCode=1;
    }finally{
      console.log(JSON.stringify(result));
      await page.close();
    }
  }
}finally{await browser.close();}
