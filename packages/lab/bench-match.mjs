// Run against a served build with the real renderer, airframe workers and game clock.
// Usage: node packages/lab/bench-match.mjs --url http://localhost:8080/sim/ --model surrogate
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {parseArgs} from 'node:util';
import {writeFile} from 'node:fs/promises';

const {values:args}=parseArgs({options:{
  url:{type:'string'}, model:{type:'string',default:'surrogate'},
  speed:{type:'string',default:'20'}, seconds:{type:'string',default:'110'},
  quality:{type:'string',default:'high'}, output:{type:'string'}, screenshot:{type:'string'},
  profile:{type:'string'}, stages:{type:'boolean'}, spawn:{type:'string',default:'west-lead'},
}});
const url=new URL(args.url);
const speed=Number(args.speed), seconds=Number(args.seconds);
assert.ok(speed>0 && seconds>10 && Number.isFinite(speed+seconds));
const models=args.model.split(',');
if(models.length===1)models.push(...Array(3).fill(models[0]));
assert.ok(models.length===4&&models.every(id=>/^[a-z][a-z0-9-]*$/.test(id)),
  'Use one model for all pilots or four comma-separated model IDs');
const {spawn}=args;
assert.ok(['west-lead','runway10'].includes(spawn));
url.search=new URLSearchParams({
  placement:'Worlds.PurdueAirport.World', entity:'Entities.F16.F16',
  spawn, renderer:'three', camera:'cockpit', pilot:'match', armed:'1',
  seats:[`1.${spawn}.manual`,'1.west-wing.nmpc','2.east-lead.mppi','2.east-wing.rl']
    .map((seat,i)=>i&&models[i]!==models[0] ? seat+'.'+models[i] : seat).join(','),
  fidelity:models[0],
});
if(args.stages)url.searchParams.set('profile','samples');

// The arena samples every physics tick. The page publishes fewer snapshots
// when running fast, so use the clock seen at animation frames for playback.
function observe({quality,speed}) {
  for(const [key,value] of Object.entries({quality,speed,speechMode:'recorded'}))
    localStorage.setItem('rumoca.sim.value.'+key,value);
  const run=window.flightRun={frames:[],snapshots:[],loading:[]};
  addEventListener('rumoca-render',({detail})=>{
    if(run.last && !run.loss && run.last.time>=3)(run.render??=[]).push(detail);
  });
  const Base=window.Worker;
  window.Worker=class extends Base {
    constructor(url,...options) {
      super(url,...options);
      if(!String(url).includes('arena-worker'))return;
      this.addEventListener('message',({data})=>{
        if(data.error)run.error=data.error;
        if(data.phase)run.loading.push([performance.now(),data.phase]);
        if(data.arena){
          if(data.arena.pilots.some(p=>!p.health))run.loss=true;
          const {height,airspeed}=data.fleet[0];
          if(!run.loss) {
            run.startHeight??=height;
            run.peakHeight=Math.max(run.peakHeight??height,height);
            run.peakSpeed=Math.max(run.peakSpeed??0,airspeed);
          }
          run.last={timing:data.timing,time:data.arena.elapsed,airspeed,height};
          if(!run.loss)run.snapshots.push({ms:data.timing.ms,sim:data.arena.elapsed,timing:data.timing});
        }
      });
      this.addEventListener('error',e=>{run.error=e.message||'Arena worker failed';});
    }
    postMessage(data,...transfer) {
      if(data?.match){
        run.models=data.match.map(s=>s.entry.fidelity?.id??'full');
        run.prepared=data.match.map(s=>Boolean(s.entry.browser && typeof DecompressionStream==='function'));
        data={...data,measure:true};
      }
      if(data?.speed!=null)run.speed=data.speed;
      super.postMessage(data,...transfer);
    }
  };
  function frame(){
    const canvas=document.querySelector('canvas[data-match]');
    if(run.last && canvas && !run.loss && canvas.dataset.session==='live'){
      run.frames.push({ms:performance.now(),sim:Number(canvas.dataset.time),...run.last});
    }
    if(!run.loss && !run.error) requestAnimationFrame(frame);
  }
  requestAnimationFrame(frame);
}

const round=x=>Number(x.toFixed(3));
function stats(frames,visible=true) {
  assert.ok(frames.length>=2,'Need visible frames with all four aircraft alive');
  const a=frames[0],b=frames.at(-1);
  const wall=(b.ms-a.ms)/1000;
  const delta=key=>b.timing[key]-a.timing[key];
  const ticks=delta('ticks');
  const gaps=frames.slice(1).map((f,i)=>f.ms-frames[i].ms).sort((a,b)=>a-b);
  assert.ok(ticks>0 && wall>0 && b.sim>a.sim);
  return {simSeconds:round(b.sim-a.sim),wallSeconds:round(wall),realTime:round((b.sim-a.sim)/wall),
    ...(visible && {intervals:gaps.length,framesPerSecond:round(gaps.length/wall),p95FrameMs:round(gaps[Math.floor(.95*gaps.length)])}),
    ticks,packets:delta('packets'),workerGroupMsPerTick:round(delta('waitMs')/ticks),
    longestSolveMsPerTick:round(delta('solveMs')/ticks),arenaMsPerTick:round(delta('commitMs')/ticks)};
}

function renderStats(samples=[]) {
  const draws=samples.filter(s=>s.type==='render-work');
  assert.ok(draws.length,'The served build did not send any render timings');
  const groups=new Map();
  function push(name,ms) {
    if(!groups.has(name))groups.set(name,[]);
    groups.get(name).push(ms);
  }
  for(const d of draws){
    for(const phase of d.stages)push(phase.name,phase.wallMs);
    push('CPU frame',d.durationMs);
  }
  for(const s of samples)if(s.type==='gpu-draw')push('GPU draw',s.gpuMs);
  return Object.fromEntries([...groups].map(([name,ms])=>{
    ms.sort((a,b)=>a-b);
    const at=p=>round(ms[Math.floor(ms.length*p)]);
    return [name,{count:ms.length,meanMs:round(ms.reduce((a,b)=>a+b,0)/ms.length),
      medianMs:at(.5),p95Ms:at(.95),worstMs:round(ms.at(-1))}];
  }));
}

const {chromium}=createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE??'playwright-core');
const browser=await chromium.launch({
  headless:!process.env.SHOW_BROWSER,executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args:['--mute-audio',...(process.env.PLAYWRIGHT_CHROMIUM_ARGS??'').split(' ').filter(Boolean)],
});
try {
  const page=await browser.newPage({viewport:{width:1280,height:720}});
  const errors=[];
  page.on('pageerror',error=>errors.push(error.message));
  await page.addInitScript(observe,{quality:args.quality,speed:String(speed)});
  const cdp=args.profile && await page.context().newCDPSession(page);
  await page.goto(url.href);
  await page.waitForFunction(()=>flightRun.frames.length||flightRun.error,null,{timeout:120000});
  if(spawn==='runway10'){
    await page.keyboard.press('KeyE');
    await page.keyboard.press('KeyB');
    await page.keyboard.down('KeyW');
  }
  if(cdp){
    await cdp.send('Profiler.enable');
    await cdp.send('Profiler.start');
  }
  await page.waitForFunction(t=>flightRun.last?.time>=t||flightRun.loss||flightRun.error,seconds,
    {timeout:120000+seconds*1000/speed});
  const run=await page.evaluate(()=>window.flightRun);
  assert.ifError(run.error);
  assert.deepEqual(errors,[]);
  assert.equal(run.speed,speed);
  assert.deepEqual(run.models,models);
  const info=await page.evaluate(()=>{
    const canvas=document.querySelector('canvas[data-match]');
    const gl=canvas.getContext('webgl2')??canvas.getContext('webgl');
    const debug=gl.getExtension('WEBGL_debug_renderer_info');
    return {renderer:canvas.dataset.engine,width:canvas.width,height:canvas.height,
      gpu:gl.getParameter(debug?.UNMASKED_RENDERER_WEBGL??gl.RENDERER)};
  });
  assert.match(info.renderer,/three/i);
  if(cdp){
    const {profile}=await cdp.send('Profiler.stop');
    await writeFile(args.profile,JSON.stringify(profile));
  }
  if(args.screenshot)await page.screenshot({path:args.screenshot});
  const report={...info,browser:browser.version(),quality:args.quality,models:run.models,
    prepared:run.prepared,
    ...(args.stages && {render:renderStats(run.render)}),
    spawn,peakAirspeed:round(run.peakSpeed),heightGain:round(run.peakHeight-run.startHeight),
    requested:speed,firstFrameMs:round(run.frames[0].ms),endedAtFirstLoss:!!run.loss,
    fromFirstFrame:stats(run.frames),warm:stats(run.frames.filter(f=>f.sim>=3)),
    // The renderer can be several simulated seconds behind a worker on a slow GPU.
    // Measure publication times at the source, independent of frame boundaries.
    worker:stats(run.snapshots.filter(f=>f.sim>=3),false)};
  console.log(JSON.stringify(report,null,2));
  if(args.output)await writeFile(args.output,JSON.stringify({report,...run}));
}finally{
  await browser.close();
}
