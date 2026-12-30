import widgets,{timeline,TimingAdvance,TimingBatch,TimingCadence,TimingChoice,TimingCost,TimingCursor,TimingJob,TimingPanel,
  TimingPeak,TimingPhases,TimingRates,TimingRefresh,TimingScale,TimingScene,TimingSegment,TimingStatus} from './gui-actions.mjs';
import {clearWorkerSamples,watchWorkers,workerSnapshot,emptyLedger,timingCategories,timingLedger,timingWindow,timingWork} from './worker-profile.mjs';
const ms=value=>Number.isFinite(value)?value.toFixed(1)+' ms':'—';
const {stages,refreshMs,sampleMs}=timeline;
const scale=TimingScale(timeline);
const cursor=(nowMs,sample,spanMs,live=0)=>TimingCursor({nowMs,startMs:sample.startMs??sample.endMs,endMs:sample.endMs,spanMs,live});
const frameCategories=Object.fromEntries(Object.values(stages).map(({name,category})=>[name,category]));

function perFrame(durationMs,spanMs,targetMs){
  if(!Number.isFinite(durationMs)||!Number.isFinite(spanMs))return;
  const cost=TimingCost({durationMs,spanMs,targetMs});
  if(cost.valid)return cost.perFrameMs;
}

function frameShares(draw){
  const totals={input:0,graphics:0,waves:0,audio:0};
  let recordedMs=0;
  for(const {name,wallMs} of draw.stages){
    totals[frameCategories[name]??'graphics']+=wallMs;
    recordedMs+=wallMs;
  }
  const {setup,...rest}=TimingPhases({setupMs:totals.input,graphicsMs:totals.graphics,wavesMs:totals.waves,
    fieldMs:draw.waveFieldMs??0,physicsMs:draw.inlinePhysicsMs??0,networkMs:draw.networkFrameMs??0,
    elapsedMs:draw.durationMs,recordedMs});
  return {...totals,...rest,input:setup};
}

function deadlineStats(samples,metric,simulationRate,wallBudget){
  let ledger=emptyLedger;
  for(const sample of samples){
    if(!Number.isFinite(sample[metric])||!Number.isFinite(wallBudget??sample.simulatedMs))continue;
    const work=timingWork(sample[metric],wallBudget??sample.simulatedMs,simulationRate,wallBudget!==undefined);
    ledger=timingLedger(ledger,work);
  }
  return {samples:ledger.samples,late:ledger.late,worstMsOver:ledger.worstMsOver};
}

function deadlines(cadence,physics,targetMs,simulationRate){
  const render=deadlineStats(cadence,'deadlineLateMs',simulationRate,timeline.graceMs);
  render.targetMs=targetMs;
  render.graceMs=timeline.graceMs;
  render.missedSlots=cadence.reduce((sum,sample)=>sum+(sample.missedSlots??0),0);
  return {render,physicsService:deadlineStats(physics,'serviceMs',simulationRate),
    physicsRoundTrip:deadlineStats(physics,'wallMs',simulationRate)};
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

export function performanceHud(panel,{signal,buttons,targetMs=scale.targetMs,mode,primaryFmu,state,network,onToggle,simulationRate=()=>1}){
  const status=panel.querySelector('output');
  status.title=timeline.stateHint;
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

  function drawSegments(segments,durations,elapsedMs,budgetMs){
    for(const {category,segment} of segments){
      const {percent}=TimingSegment({elapsedMs,budgetMs,phaseMs:durations[category]??0});
      const width=Number(percent.toFixed(3))+'%';
      if(segment.style.width!==width)segment.style.width=width;
    }
  }

  const frameSegments=createSegments(frameBar);
  const history={physics:[],npc:[],graphics:[],waves:[],cadence:[],network:[],browser:[],maneuvers:[]};
  const panelPaint=[];
  const peaks={};
  const expiredSteps=new Map();
  let frozen,nextPaint=0,nextNetworkSample=0,gpuSupported,queuedPaint;
  const refresh=nowMs=>TimingRefresh({nowMs,paintDueMs:nextPaint,sampleDueMs:nextNetworkSample,refreshMs,sampleMs,
    visible:Number(!panel.hidden&&!document.hidden),frozen:Number(!!frozen),live:Number(!Number(barWindow.value))});

  function positionPanel(left,top,width,height,stepX=0,stepY=0){
    const {x,y}=TimingPanel({docked:0,left,top,width,height,stepX,stepY,viewWidth:innerWidth,viewHeight:innerHeight});
    panel.style.left=x+'px';
    panel.style.top=y+'px';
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
    positionPanel(left,top,width,height,...delta);
  },{signal});
  window.addEventListener('resize',()=>{
    if(panel.hidden||!panel.style.left)return;
    const {left,top,width,height}=panel.getBoundingClientRect();
    positionPanel(left,top,width,height);
  },{signal});

  function remember(track,sample,metric){
    const samples=history[track];
    samples.push(sample);
    if(samples.length>timeline.historyLimit)samples.shift();
    if(metric)rememberPeak(track,sample,metric);
  }

  function rememberPeak(key,sample,metric){
    const elapsedMs=sample[metric], previous=peaks[key];
    if(!Number.isFinite(elapsedMs))return;
    const rank=TimingChoice({intervalMs:-1,elapsedMs,measured:0,ratio:0,
      previousMeasured:previous?0:-1,previousScore:previous?.[metric]??0});
    if(rank.choose)peaks[key]=sample;
  }

  const workerPanel=panel.querySelector('[data-worker-rows]');
  let stopWatching=panel.hidden?undefined:watchWorkers();
  function drawPeak(bar,ratio=0){
    const peak=TimingPeak({ratio,limitPercent:100});
    if(!peak.visible){
      if(bar.hasAttribute('data-peak')){
        bar.removeAttribute('data-peak');
        bar.removeAttribute('title');
        bar.setAttribute('aria-hidden','true');
        bar.removeAttribute('aria-label');
        bar.removeAttribute('role');
      }
      return;
    }
    bar.dataset.peak=peak.atLimit?'over':'under';
    bar.style.setProperty('--peak',peak.marker+'%');
    const {peakSeconds}=timingWindow(0,Number(peakWindow.value));
    const label=timeline.peakHint.replace('{window}',peakSeconds).replace('{ratio}',peak.percent.toFixed(1));
    if(bar.title!==label){
      bar.title=label;
      bar.removeAttribute('aria-hidden');
      bar.setAttribute('role','img');
      bar.setAttribute('aria-label',label);
    }
  }

  const workerViews=new Map();
  function drawWorkers(rows,windowSeconds){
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
      const durations={};
      let recordedMs=0;
      for(const [,duration,key] of job?.phases??[]){
        const category=Object.hasOwn(timingCategories,key)?key:'other';
        durations[category]=(durations[category]??0)+duration;
        recordedMs+=duration;
      }
      const budget=job?.budgetMs??0;
      const viewJob=TimingJob({startMs:job?.start??0,endMs:job?.end??0,nowMs:at,running:Number(running),
        recordedMs,otherMs:durations.other??0,budgetMs:budget,measured,missed:late,peakRatio});
      const elapsed=viewJob.elapsedMs;
      const {atLimit}=timingWork(elapsed,budget);
      const timing=job?elapsed.toFixed(1)+(budget?' / '+ms(budget):' '+timeline.taskTime):'—';
      if(total.textContent!==timing)total.textContent=timing;
      block.classList.toggle('at-deadline',!!atLimit);
      bar.style.visibility=job?'visible':'hidden';
      drawPeak(bar,viewJob.peak);
      const count=viewJob.showCounts ? timeline.misses.replace('{late}',late).replace('{measured}',measured)
        .replace('{window}',windowSeconds) : '';
      if(misses.textContent!==count)misses.textContent=count;
      total.title=budget?'':timeline.taskHint;
      misses.title=timeline.missesHint;
      misses.classList.toggle('has-misses',!!viewJob.hasMisses);
      durations.other=viewJob.other;
      drawSegments(segments,durations,elapsed,budget);
    }
  }

  function drawFrameShares(draw,frame,gpu){
    const breakdown=draw?frameShares(draw):undefined;
    const work=draw?.durationMs??0;
    const {atLimit,late,overMs}=timingWork(work,targetMs);
    const label=breakdown?ms(work)+' / '+ms(targetMs)+(late?' · '+ms(overMs)+' '+timeline.over:'')+
      // A page that draws only when something changes has no frame interval: the gap is idle time.
      (frame&&!frame.onDemand?' · '+ms(frame.gapMs)+' '+timeline.interval:''):timeline.waiting;
    frameTotal.closest('.frame-budget').classList.toggle('at-deadline',!!atLimit);
    if(frameTotal.textContent!==label)frameTotal.textContent=label;
    const stages=draw?.stages.filter(stage=>stage.wallMs>=scale.stageFloorMs)
      .sort((a,b)=>b.wallMs-a.wallMs).slice(0,timeline.stageLimit)
      .map(stage=>stage.name+' '+ms(stage.wallMs)).join(' · ')??'';
    const detail=[stages,gpu && timeline.gpuSample+' '+ms(gpu.gpuMs)].filter(Boolean).join(' · ');
    if(frameStages.textContent!==detail)frameStages.textContent=detail;
    drawSegments(frameSegments,breakdown??{},work,targetMs);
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
    const {live,peakMs:hold,spanMs,spanSeconds}=timingWindow(window,Number(peakWindow.value));
    const samples=frozen?.details??history;
    const cadence=samples.cadence;
    let frame;
    for(let i=cadence.length-1;i>=0;i--){
      const c=cadence[i];
      const position=cursor(now,c,spanMs,live);
      if(position.latest){frame=c;break;}
      if(position.expired)break;
      if(!position.recent)continue;
      if(!frame || TimingChoice({intervalMs:c.gapMs,elapsedMs:0,measured:1,ratio:0,
        previousMeasured:1,previousScore:frame.gapMs}).choose)frame=c;
    }
    const draw=frame && samples.graphics.findLast(s=>s.type==='render-work' && s.startMs===frame.startMs);
    const gpu=samples.graphics.findLast(s=>s.type==='gpu-draw' && cursor(now,s,timeline.gpuHistoryMs).recent);
    drawFrameShares(draw,frame,gpu);
    peakControl.hidden=!live;
    let ledger=emptyLedger;
    if(hold){
      // Skip stale rows before projecting. GPU replies can interleave, so don't stop at the first one.
      for(const sample of samples.graphics){
        if(sample.type!=='render-work')continue;
        const position=cursor(now,sample,hold);
        if(position.recent)ledger=timingLedger(ledger,timingWork(sample.durationMs,targetMs),hold,position.ageMs);
      }
    }
    drawPeak(frameBar,ledger.peakRatio);
    const snapshotKey=window?barWindow.value:'live-'+hold;
    drawWorkers(frozen?.workers[snapshotKey]??workerSnapshot(performance.timeOrigin+now,window,hold,simulationRate()),spanSeconds);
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
    let first,series={frameCount:0,gapTotalMs:0,stateCount:0,spanMs:0,advanceSeconds:0};
    for(const sample of cadence){
      if(!cursor(now,sample,timeline.initialMs).recent)continue;
      first??=sample;
      series=TimingCadence({priorFrames:series.frameCount,priorGapMs:series.gapTotalMs,priorStates:series.stateCount,
        firstMs:first.endMs,firstSeconds:first.time,endMs:sample.endMs,endSeconds:sample.time,gapMs:sample.gapMs,fresh:sample.fresh});
    }
    const {pending,running,online,reflections}=frozen?.state??state();
    const rates=TimingRates({...series,online:Number(!!online)});
    const view=TimingStatus({targetMs,gapTotalMs:series.gapTotalMs,ready:rates.ready,running:Number(!!running),
      online:Number(!!online),expired:frozen?.expired??totalExpiredSteps(),frozen:Number(!!frozen),
      nowMs:started,pendingSinceMs:pending??-1});
    const fps=view.hasFrames?rates.fps.toFixed(1):'—';
    const updates=rates.ready?rates.updates.toFixed(1)+' '+timeline.newStates+' · ':'';
    const speed=view.showRate?rates.pace.toFixed(2)+timeline.pace:view.measuring?timeline.measuring:timeline.paused;
    const summary=fps+' '+timeline.fps+' / '+view.targetHz+' '+timeline.target+' · '+updates+mode+' · '+speed+
      (reflections?' · '+timeline.water+' '+reflections.toLowerCase():'')+
      (view.expiredSteps?' · '+view.expiredSteps+' '+timeline.expired:'')+
      (view.delayMs>=0?' · '+timeline.pending+' '+ms(view.delayMs):'');
    if(status.value!==summary)status.value=summary;
    if(refresh(now).paintBars)drawBars(now);
    recordPaint(started,'summary');
  }

  const schedulePaint=(callback,timeout=refreshMs)=>typeof requestIdleCallback==='function'?
    requestIdleCallback(callback,{timeout}):setTimeout(callback,0);
  function recordPaint(start,kind){
    const endMs=performance.now();
    panelPaint.push({kind,endMs,durationMs:endMs-start});
    if(panelPaint.length>timeline.paintLimit)panelPaint.shift();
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
        const tick=TimingAdvance({currentSeconds:sample.time??0,previousSeconds:history.cadence.at(-1)?.time??sample.time??0,
          gapMs:sample.gapMs,previousDrawMs:sample.previousDrawMs??0});
        sample.afterDrawMs=tick.afterDrawMs;
        sample.fresh=tick.fresh;
        remember('cadence',sample,'gapMs');
      }
      if(refresh(sample.endMs).liveBars)drawBars(sample.endMs);
    },
    render(sample){
      sample.waterCaptureMs=sample.stages?.find(stage=>stage.name===stages.captureStage.name)?.wallMs;
      sample.audioMs=sample.stages?.find(stage=>stage.name===stages.audioStage.name)?.wallMs;
      remember('graphics',sample,'durationMs');
      if(sample.type==='render-work')remember('waves',{type:'waves-draw',endMs:sample.endMs,
        fieldMs:sample.waveFieldMs,foamMs:sample.stages.find(stage=>stage.name===stages.foamStage.name)?.wallMs,
        captureMs:sample.waterCaptureMs});
    },
    physics(sample){
      const duck=sample.kind===timeline.duckBatch;
      const waveFmu=sample.profile?.waveFmu;
      const {simulatedMs,waveMs:span}=TimingBatch({count:sample.steps,stepMs:timeline.stepMs,seconds:-1,waveSpanMs:waveFmu?.simulatedMs??-1});
      if(waveFmu){
        remember('waves',{...waveFmu,simulatedMs:span,type:'waves-worker',endMs:sample.endMs,
          workerFrameMs:perFrame(waveFmu.wallMs,span,targetMs)});
      }
      if(sample.kind===timeline.waveBatch){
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
      const {costMs}=TimingScene({wallMs:sample.wallMs??0,buildMs:sample.buildMs??0,sceneMs:sample.sceneMs??0,wildlifeDrawMs:sample.wildlifeDrawMs??0});
      rememberPeak('npc',{...sample,costMs},'costMs');
    },
    maneuver(sample){remember('maneuvers',sample);},
    expireSteps(clock,durationMs,steps){
      let row=expiredSteps.get(clock);
      if(!row){row={steps:0,durationMs:0,recent:[]};expiredSteps.set(clock,row);}
      row.steps+=steps;row.durationMs+=durationMs;
      row.recent.push({atMs:performance.now(),durationMs,steps});
      if(row.recent.length>timeline.expiredLimit)row.recent.shift();
    },
    browser(event){
      remember('browser',{...event,endMs:event.startMs+event.durationMs});
    },
    tick(now){
      const action=refresh(now);
      if(action.sample){
        const sample={type:'network-sample',endMs:now,...network(now)};
        remember('network',sample,'poseAgeMs');
      }
      nextNetworkSample=action.nextSampleMs;
      nextPaint=action.nextPaintMs;
      if(action.paint)queueUpdate();
    },
    snapshot(){
      const requestedRate=simulationRate();
      return {series:history,peaks,panelPaint,gpuSupported,targetMs,mode,primaryFmu,requestedRate,
        expiredSteps:Object.fromEntries(expiredSteps),deadlines:deadlines(history.cadence,history.physics,targetMs,requestedRate)};
    },
  };
}
