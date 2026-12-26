import widgets,{timeline} from './gui-actions.mjs';
import {clearWorkerSamples,watchWorkers,workerSnapshot,timingCategories,simulationDeadlineMs} from './worker-profile.mjs';
const refreshMs=500;
const networkSampleMs=250;
const ms=value=>Number.isFinite(value)?value.toFixed(1)+' ms':'—';
const frameCategories={
  'simulation and inputs':'input','audio updates':'audio','bow spray':'waves','foam and caustics':'waves','water captures':'waves','HUD':'graphics',
};

function perFrame(duration,span,target){
  if(Number.isFinite(duration)&&Number.isFinite(span)&&span>0)return duration/span*target;
}

function frameShares(draw){
  const shares={input:0,graphics:0,audio:0,waves:0,solve:0,io:0,other:0};
  let measured=0;
  for(const {name,wallMs} of draw.stages){
    shares[frameCategories[name]??'graphics']+=wallMs;
    measured+=wallMs;
  }
  // These finer measurements already belong to a draw stage. Move their time
  // to the appropriate category so the breakdown remains exclusive.
  function move(from,to,elapsed){
    const amount=Math.min(shares[from],Math.max(0,elapsed??0));
    shares[from]-=amount;shares[to]+=amount;
  }
  move('input','waves',draw.waveFieldMs);
  move('input','solve',draw.inlinePhysicsMs);
  move('graphics','io',draw.networkFrameMs);
  shares.other+=Math.max(0,draw.durationMs-measured);
  return shares;
}

function deadlineStats(samples,measure,budget){
  let measured=0,late=0,worstMsOver=0;
  for(const sample of samples){
    const elapsed=measure(sample),allowance=budget(sample);
    if(!Number.isFinite(elapsed)||!Number.isFinite(allowance)||allowance<=0)continue;
    measured++;
    const over=elapsed-allowance;
    if(over>0){late++;worstMsOver=Math.max(worstMsOver,over);}
  }
  return {samples:measured,late,worstMsOver};
}

function deadlines(cadence,physics,targetMs,simulationRate){
  const batchBudget=sample=>simulationDeadlineMs(sample.simulatedMs,simulationRate);
  // Leave 4 ms for refresh phase and timer jitter in the late-callback count.
  // Full missed render slots are counted separately by the scheduler.
  const render=deadlineStats(cadence,sample=>sample.deadlineLateMs,()=>4);
  render.targetMs=targetMs;
  render.graceMs=4;
  render.missedSlots=cadence.reduce((sum,sample)=>sum+(sample.missedSlots??0),0);
  return {render,physicsService:deadlineStats(physics,sample=>sample.serviceMs,batchBudget),
    physicsRoundTrip:deadlineStats(physics,sample=>sample.wallMs,batchBudget)};
}

const panelMarkup=`<div class="performance-heading"><button type="button" data-move>↕</button><h2 id="performanceTitle"></h2><button type="button" data-close></button></div>
<output aria-live="off"></output>
<label><span></span> <select data-bar-window></select></label>
<label data-peak-control hidden><span></span> <select data-peak-window></select></label>
<div class="frame-legend" role="group"></div>
<section class="frame-budget">
  <header><strong></strong><span data-frame-total></span></header>
  <div class="frame-segments" aria-hidden="true"></div>
  <small data-frame-stages></small>
</section>
<div data-worker-rows tabindex="0" role="region"></div>
<div class="performance-actions"><button type="button" data-freeze></button><button type="button" data-clear></button></div>`;

function configureRange(select,label,field){
  select.previousElementSibling.textContent=label;
  for(const range of timeline.ranges){
    const selected=range.durationMs===timeline.initialMs;
    select.add(new Option(range[field],String(range.durationMs),selected,selected));
  }
}

function phaseSwatch({phase,pattern,color,label}){
  const swatch=document.createElement('span');
  swatch.className='timing-'+phase;
  if(pattern)swatch.classList.add('pattern-'+pattern);
  swatch.style.setProperty('--segment','#'+color);
  swatch.title=label;
  return swatch;
}

export function createPerformancePanel(){
  const panel=document.createElement('section');
  panel.id='performanceTimeline';panel.className='hud-panel';panel.hidden=true;
  panel.setAttribute('aria-labelledby','performanceTitle');
  panel.innerHTML=panelMarkup;
  const find=selector=>panel.querySelector(selector);
  panel.style.setProperty('--timeline-width',timeline.width+'px');
  panel.style.setProperty('--idle','#'+timeline.idleColor);
  find('h2').textContent=widgets.timeline.label;
  for(const action of ['close','freeze','clear'])find('[data-'+action+']').textContent=widgets[action].label;
  find('[data-move]').setAttribute('aria-label',timeline.move);
  find('[data-move]').title=timeline.moveHint;
  find('.frame-budget').setAttribute('aria-label',timeline.frame);
  find('.frame-budget strong').textContent=timeline.lane;
  find('[data-frame-total]').textContent=timeline.waiting;
  find('[data-worker-rows]').setAttribute('aria-label',timeline.workers);
  configureRange(find('[data-bar-window]'),timeline.bars,'label');
  configureRange(find('[data-peak-window]'),timeline.peak,'hold');
  const legend=find('.frame-legend');
  legend.setAttribute('aria-label',timeline.legend);
  const idle={phase:'idle',label:timeline.idle,color:timeline.idleColor};
  for(const phase of [...timeline.phases,idle]){
    const swatch=phaseSwatch(phase);
    swatch.textContent=phase.label;
    legend.append(swatch);
  }
  return panel;
}

export function performanceHud(panel,{signal,buttons,targetMs=1000/timeline.targetHz,mode,primaryFmu,state,network,onToggle,simulationRate=()=>1}){
  const status=panel.querySelector('output');
  const barWindow=panel.querySelector('[data-bar-window]');
  const peakWindow=panel.querySelector('[data-peak-window]');
  const peakControl=panel.querySelector('[data-peak-control]');
  const frameBar=panel.querySelector('.frame-segments');
  const freeze=panel.querySelector('[data-freeze]');
  const move=panel.querySelector('[data-move]');
  const frameTotal=panel.querySelector('[data-frame-total]');
  const frameStages=panel.querySelector('[data-frame-stages]');

  function createSegments(bar){
    return timeline.phases.map(phase=>{
      const category=phase.phase,segment=phaseSwatch(phase);
      bar.append(segment);
      return {category,segment};
    });
  }

  function drawSegments(segments,durations,scale){
    for(const {category,segment} of segments){
      const width=scale>0?Number((100*(durations[category]??0)/scale).toFixed(3))+'%':'0%';
      if(segment.style.width!==width)segment.style.width=width;
    }
  }

  const frameSegments=createSegments(frameBar);
  const history={physics:[],npc:[],graphics:[],waves:[],cadence:[],network:[],browser:[],maneuvers:[]};
  const panelPaint=[];
  const peaks={};
  const expiredSteps=new Map();
  let frozen,nextPaint=0,nextNetworkSample=0,gpuSupported,queuedPaint;

  function positionPanel(x,y,width,height){
    panel.style.left=Math.max(0,Math.min(x,innerWidth-width))+'px';
    panel.style.top=Math.max(0,Math.min(y,innerHeight-height))+'px';
    panel.style.right='auto';
    panel.style.bottom='auto';
  }
  let drag;
  move.addEventListener('pointerdown',event=>{
    if(event.button!==0||drag)return;
    const box=panel.getBoundingClientRect();
    drag={id:event.pointerId,x:event.clientX-box.left,y:event.clientY-box.top,width:box.width,height:box.height};
    move.setPointerCapture(event.pointerId);
  },{signal});
  move.addEventListener('pointermove',event=>{
    if(drag?.id===event.pointerId)positionPanel(event.clientX-drag.x,event.clientY-drag.y,drag.width,drag.height);
  },{signal});
  move.addEventListener('lostpointercapture',()=>{drag=undefined;},{signal});
  move.addEventListener('keydown',event=>{
    if(event.key==='Home'){
      event.preventDefault();
      for(const side of ['left','top','right','bottom'])panel.style.removeProperty(side);
      return;
    }
    const delta={ArrowLeft:[-1,0],ArrowRight:[1,0],ArrowUp:[0,-1],ArrowDown:[0,1]}[event.key];
    if(!delta)return;
    event.preventDefault();event.stopPropagation();
    const {left,top,width,height}=panel.getBoundingClientRect();
    positionPanel(left+16*delta[0],top+16*delta[1],width,height);
  },{signal});
  window.addEventListener('resize',()=>{
    if(panel.hidden||!panel.style.left)return;
    const {left,top,width,height}=panel.getBoundingClientRect();
    positionPanel(left,top,width,height);
  },{signal});

  function remember(track,sample,metric){
    const samples=history[track];
    samples.push(sample);
    if(samples.length>2048)samples.shift();
    if(metric)rememberPeak(track,sample,metric);
  }

  function rememberPeak(key,sample,metric){
    if(Number.isFinite(sample[metric])&&
      (!peaks[key]||sample[metric]>peaks[key][metric]))peaks[key]=sample;
  }

  const workerPanel=panel.querySelector('[data-worker-rows]');
  let stopWatching=panel.hidden?undefined:watchWorkers();
  function drawPeak(bar,ratio){
    if(!(ratio>0)){
      if(bar.hasAttribute('data-peak')){
        bar.removeAttribute('data-peak');
        bar.removeAttribute('title');
        bar.setAttribute('aria-hidden','true');
        bar.removeAttribute('aria-label');
        bar.removeAttribute('role');
      }
      return;
    }
    bar.dataset.peak=ratio>=1?'over':'under';
    bar.style.setProperty('--peak',Math.min(100,ratio*100)+'%');
    const label='Peak over '+Number(peakWindow.value)/1000+' s · '+(ratio*100).toFixed(1)+'% of deadline';
    if(bar.title!==label){
      bar.title=label;
      bar.removeAttribute('aria-hidden');
      bar.setAttribute('role','img');
      bar.setAttribute('aria-label',label);
    }
  }

  const workerViews=new Map();
  function drawWorkers(rows){
    const windowSeconds=(Number(barWindow.value)||Number(peakWindow.value)||timeline.initialMs)/1000;
    // A worker appears once it has started a task.
    rows=rows.filter(row=>!row.idle);
    for(const [id,view] of workerViews){
      if(!rows.some(row=>row.id===id)){
        view.block.remove();
        workerViews.delete(id);
      }
    }
    for(const {id,name,job,running,at,late,measured,peakRatio} of rows){
      let view=workerViews.get(id);
      if(!view){
        const block=document.createElement('section');
        block.className='frame-budget';
        block.innerHTML='<header><strong></strong><span data-misses></span><span></span></header>'+
          '<div class="frame-segments" aria-hidden="true"></div>';
        const [header,bar]=block.children;

        view={block,heading:header.firstChild,total:header.lastChild,misses:header.children[1],bar,segments:createSegments(bar)};
        workerViews.set(id,view);
        workerPanel.append(block);
      }
      const {block,heading,total,misses,bar,segments}=view;
      if(heading.textContent!==name)heading.textContent=heading.title=name;
      const elapsed=job?(running?at:job.end)-job.start:0;
      const budget=job?.budgetMs;
      const atDeadline=budget>0 && elapsed>=budget;
      const timing=job?elapsed.toFixed(1)+(budget?' / '+ms(budget):' ms · on demand'):'—';
      if(total.textContent!==timing)total.textContent=timing;
      block.classList.toggle('at-deadline',atDeadline);
      bar.style.visibility=job?'visible':'hidden';
      drawPeak(bar,budget && peakRatio);
      const count=late+'/'+measured+' over · '+windowSeconds+' s';
      if(misses.textContent!==count)misses.textContent=count;
      misses.title='Completed tasks over deadline / measured in the selected interval';
      misses.classList.toggle('has-misses',late>0);

      const durations={};
      let recorded=0;
      for(const [,duration,key] of job?.phases??[]){
        const category=Object.hasOwn(timingCategories,key)?key:'other';
        durations[category]=(durations[category]??0)+duration;
        recorded+=duration;
      }
      durations.other=(durations.other??0)+Math.max(0,elapsed-recorded);
      drawSegments(segments,durations,Math.max(elapsed,budget??0));
    }
  }

  function drawFrameShares(draw,frame,gpu){
    const breakdown=draw?frameShares(draw):undefined;
    const work=draw?.durationMs;
    const label=breakdown?ms(work)+' / '+ms(targetMs)+(work>targetMs?' · '+ms(work-targetMs)+' over':'')+
      // A page that draws only when something changes has no frame interval: the gap is idle time.
      (frame&&!frame.onDemand?' · '+ms(frame.gapMs)+' interval':''):timeline.waiting;
    frameTotal.closest('.frame-budget').classList.toggle('at-deadline',work>=targetMs);
    if(frameTotal.textContent!==label)frameTotal.textContent=label;
    const stages=draw?.stages.filter(stage=>stage.wallMs>=.1)
      .sort((a,b)=>b.wallMs-a.wallMs).slice(0,3)
      .map(stage=>stage.name+' '+ms(stage.wallMs)).join(' · ')??'';
    const detail=[stages,gpu && 'GPU sample '+ms(gpu.gpuMs)].filter(Boolean).join(' · ');
    if(frameStages.textContent!==detail)frameStages.textContent=detail;
    drawSegments(frameSegments,breakdown??{},Math.max(work??0,targetMs));
  }

  function barSnapshots(time){
    const at=performance.timeOrigin+time;
    const snapshots={};
    const rate=simulationRate();
    for(const {value} of barWindow.options){
      if(Number(value))snapshots[value]=workerSnapshot(at,Number(value),0,rate);
    }
    for(const {value} of peakWindow.options)snapshots['live-'+value]=workerSnapshot(at,0,Number(value),rate);
    return snapshots;
  }
  function drawBars(now){
    const window=Number(barWindow.value);
    const samples=frozen?.details??history, cutoff=now-window;
    const cadence=samples.cadence;
    let frame;
    for(let i=cadence.length-1;i>=0;i--){
      const c=cadence[i];
      if(c.endMs>now)continue;
      if(window && c.endMs<cutoff)break;
      if(!frame || c.gapMs>frame.gapMs)frame=c;
      if(!window)break;
    }
    const draw=frame && samples.graphics.findLast(s=>s.type==='render-work' && s.startMs===frame.startMs);
    const gpu=samples.graphics.findLast(s=>s.type==='gpu-draw' && s.endMs<=now && s.endMs>=now-1000);
    drawFrameShares(draw,frame,gpu);
    peakControl.hidden=window!==0;
    const hold=window?0:Number(peakWindow.value);
    let peakWork=0;
    if(hold){
      // GPU query replies can arrive out of order in the graphics history.
      for(const sample of samples.graphics){
        if(sample.type==='render-work' && sample.endMs>=now-hold && sample.endMs<=now)
          peakWork=Math.max(peakWork,sample.durationMs);
      }
    }
    drawPeak(frameBar,peakWork/targetMs);
    const snapshotKey=window?barWindow.value:'live-'+hold;
    drawWorkers(frozen?.workers[snapshotKey]??workerSnapshot(performance.timeOrigin+now,window,hold,simulationRate()));
  }
  for(const control of [barWindow,peakWindow]){
    control.addEventListener('change',()=>drawBars(frozen?.time??performance.now()),{signal});
  }
  function freezeAt(time){
    frozen={time,workers:barSnapshots(time),details:{cadence:history.cadence.slice(),graphics:history.graphics.slice()},
      state:state(),expired:totalExpiredSteps()};
    freeze.textContent=widgets.freeze.activeLabel;
  }

  function totalExpiredSteps(){
    let total=0;
    for(const row of expiredSteps.values())total+=row.steps;
    return total;
  }

  function update(){
    if(panel.hidden||document.hidden)return;
    const started=performance.now(),now=frozen?.time??started;
    const cadence=frozen?.details.cadence??history.cadence;
    const steady=cadence.filter(sample=>sample.endMs>=now-2000 && sample.endMs<=now);
    const total=steady.reduce((sum,sample)=>sum+sample.gapMs,0);
    const {pending,running,online,reflections}=frozen?.state??state();
    const first=steady[0],last=steady.at(-1);
    const rate=last?.endMs>first?.endMs&&last.time>=first.time?
      (last.time-first.time)*1000/(last.endMs-first.endMs):undefined;
    const displayedRate=online&&Number.isFinite(rate)?Math.min(1,rate):rate;
    const fps=total?(1000*steady.length/total).toFixed(1)+' fps':'— fps';
    const expired=frozen?.expired??totalExpiredSteps();
    const summary=fps+' / '+Math.round(1000/targetMs)+' target · '+mode+' · '+
      (running?Number.isFinite(displayedRate)?displayedRate.toFixed(2)+'× real time':'measuring':'paused')+
      (reflections?' · water '+reflections.toLowerCase():'')+
      (online&&expired?' · '+expired+' expired solver steps':'')+
      (!frozen&&pending!==undefined?' · batch pending '+ms(performance.now()-pending):'');
    if(status.value!==summary)status.value=summary;
    if(frozen||Number(barWindow.value))drawBars(now);
    recordPaint(started,'summary');
  }

  const schedulePaint=(callback,timeout=500)=>typeof requestIdleCallback==='function'?
    requestIdleCallback(callback,{timeout}):setTimeout(callback,0);
  function recordPaint(start,kind){
    const endMs=performance.now();
    panelPaint.push({kind,endMs,durationMs:endMs-start});
    if(panelPaint.length>256)panelPaint.shift();
  }
  function queueUpdate(){
    if(queuedPaint!==undefined||panel.hidden||document.hidden)return;
    const paint=()=>{queuedPaint=undefined;update();};
    queuedPaint=schedulePaint(paint);
  }

  function cancelUpdate(){
    if(queuedPaint===undefined)return;
    if(typeof cancelIdleCallback==='function')cancelIdleCallback(queuedPaint);
    else clearTimeout(queuedPaint);
    queuedPaint=undefined;
  }

  function setOpen(open,trigger){
    panel.hidden=!open;
    stopWatching?.();stopWatching=open?watchWorkers():undefined;
    for(const button of buttons)button.setAttribute('aria-expanded',String(open));
    if(open){
      frozen=undefined;
      freeze.textContent=widgets.freeze.label;
      queueUpdate();
      panel.querySelector('[data-close]').focus({preventScroll:true});
    }else{
      cancelUpdate();
      trigger?.focus({preventScroll:true});
    }
    onToggle(open);
  }
  let opener;
  for(const button of buttons)button.addEventListener('click',()=>{
    opener=button;setOpen(panel.hidden,button);
  },{signal});
  signal.addEventListener('abort',()=>{
    stopWatching?.();cancelUpdate();
    panel.hidden=true;
    for(const button of buttons)button.setAttribute('aria-expanded','false');
  },{once:true});
  panel.querySelector('[data-close]').addEventListener('click',()=>setOpen(false,
    opener?.getClientRects().length?opener:document.querySelector(opener===buttons[0]?'#settings':'#hudInstruments')),{signal});
  freeze.addEventListener('click',()=>{
    if(frozen){
      frozen=undefined;
      freeze.textContent=widgets.freeze.label;
    }else freezeAt(performance.now());
    update();
  },{signal});
  panel.querySelector('[data-clear]').addEventListener('click',reset,{signal});

  function reset(){
    clearWorkerSamples();
    for(const samples of Object.values(history))samples.length=0;
    panelPaint.length=0;
    expiredSteps.clear();
    for(const key of Object.keys(peaks))delete peaks[key];
    frozen=undefined;
    freeze.textContent=widgets.freeze.label;
    update();
  }

  return {
    get active(){return !panel.hidden;},
    setGpuSupported(supported){
      gpuSupported=supported;
    },
    frame(sample){
      if(sample.gapMs>0){
        sample.afterDrawMs=Math.max(0,sample.gapMs-(sample.previousDrawMs??0));
        remember('cadence',sample,'gapMs');
      }
      if(!panel.hidden&&!document.hidden&&!frozen&&!Number(barWindow.value))drawBars(sample.endMs);
    },
    render(sample){
      sample.waterCaptureMs=sample.stages?.find(stage=>stage.name==='water captures')?.wallMs;
      sample.audioMs=sample.stages?.find(stage=>stage.name==='audio updates')?.wallMs;
      remember('graphics',sample,'durationMs');
      if(sample.type==='render-work')remember('waves',{type:'waves-draw',endMs:sample.endMs,
        fieldMs:sample.waveFieldMs,foamMs:sample.stages.find(stage=>stage.name==='foam and caustics')?.wallMs,
        captureMs:sample.waterCaptureMs});
    },
    physics(sample){
      const simulatedMs=sample.steps*10;
      const duck=sample.kind==='MicroDuck physics batch';
      const waveFmu=sample.profile?.waveFmu;
      if(waveFmu){
        const span=waveFmu.simulatedMs??simulatedMs;
        remember('waves',{...waveFmu,simulatedMs:span,type:'waves-worker',endMs:sample.endMs,
          workerFrameMs:perFrame(waveFmu.wallMs,span,targetMs)});
      }
      if(sample.kind==='Wave worker batch'){
        return;
      }
      const batch={...sample,simulatedMs,
        [duck?'duckRoundTripFrameMs':'roundTripFrameMs']:perFrame(sample.wallMs,simulatedMs,targetMs),
        [duck?'duckWorkerFrameMs':'workerFrameMs']:perFrame(sample.serviceMs,simulatedMs,targetMs),
        replyFrameMs:perFrame(sample.profile?.responseMs,simulatedMs,targetMs),
        solveFrameMs:perFrame(sample.profile?.solveMs,simulatedMs,targetMs)};
      remember('physics',batch,'serviceMs');
      rememberPeak('round-trip',batch,'wallMs');
      rememberPeak('solve',batch,'slowestCallMs');
    },
    npc(sample){
      if(sample.type==='npc-batch'){
        remember('npc',{...sample,workerFrameMs:perFrame(sample.workerMs,sample.simulatedMs,targetMs),
          vesselRoundTripFrameMs:perFrame(sample.wallMs,sample.simulatedMs,targetMs)});
      }else if(sample.type==='wildlife-batch'){
        remember('npc',{...sample,wildlifeWorkerFrameMs:perFrame(sample.wildlifeWorkerMs,sample.simulatedMs,targetMs)});
      }else remember('npc',sample);
      const costMs=Math.max(sample.wallMs??0,sample.buildMs??0,sample.sceneMs??0,sample.wildlifeDrawMs??0);
      rememberPeak('npc',{...sample,costMs},'costMs');
    },
    maneuver(sample){remember('maneuvers',sample);},
    expireSteps(clock,durationMs,steps){
      let row=expiredSteps.get(clock);
      if(!row){row={steps:0,durationMs:0,recent:[]};expiredSteps.set(clock,row);}
      row.steps+=steps;row.durationMs+=durationMs;
      row.recent.push({atMs:performance.now(),durationMs,steps});
      if(row.recent.length>32)row.recent.shift();
    },
    browser(event){
      remember('browser',{...event,endMs:event.startMs+event.durationMs});
    },
    tick(now){
      if(!panel.hidden&&!document.hidden&&now>=nextNetworkSample){
        const sample={type:'network-sample',endMs:now,...network(now)};
        remember('network',sample,'poseAgeMs');
        nextNetworkSample=now+networkSampleMs;
      }
      if(panel.hidden||frozen||now<nextPaint)return;
      nextPaint=now+refreshMs;
      queueUpdate();
    },
    snapshot(){
      const requestedRate=simulationRate();
      return {series:history,peaks,panelPaint,gpuSupported,targetMs,mode,primaryFmu,requestedRate,
        expiredSteps:Object.fromEntries(expiredSteps),deadlines:deadlines(history.cadence,history.physics,targetMs,requestedRate)};
    },
  };
}
