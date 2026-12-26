const logCapacity=256;
const visibleStallMs=100;
const reportIntervalMs=1000;
const loopbackHosts=['127.0.0.1','localhost','[::1]'];

// Every event is recorded (the log, onRecord and the stall monitor); showWarning() decides only whether a long frame
// gap also shows the 'Frame stalled' overlay.
export function responsivenessLog(warning,context,signal,onRecord,showWarning=()=>true){
  const monitor=new URLSearchParams(location.search).get('stallMonitor')==='1'
    &&loopbackHosts.includes(location.hostname);
  const events=Array(logCapacity),pending=[];
  const session=monitor?crypto.randomUUID():null;
  let count=0,warningTimer,flushTimer;

  function flush(){
    clearTimeout(flushTimer);flushTimer=undefined;
    if(!pending.length)return;
    const report={session,timeOrigin:performance.timeOrigin,events:pending.splice(0)};
    navigator.sendBeacon('/__stalls',new Blob([JSON.stringify(report)],{type:'application/json'}));
  }

  function record(event){
    const entry={atMs:performance.now(),...context(),...event};
    events[count++%logCapacity]=entry;
    onRecord?.(entry);
    if(monitor){
      pending.push(entry);
      if(pending.length>=25)flush();
      else flushTimer??=setTimeout(flush,reportIntervalMs);
    }
    if(entry.type!=='render-gap'||entry.gapMs<visibleStallMs||!showWarning())return;
    warning.textContent=`Frame stalled · ${Math.round(entry.gapMs)} ms`;
    warning.hidden=false;
    clearTimeout(warningTimer);
    warningTimer=setTimeout(()=>{warning.hidden=true;},5000);
  }

  let observer;
  function observe(enabled){
    if(!monitor&&!enabled){observer?.disconnect();observer=undefined;return;}
    if(observer||typeof PerformanceObserver==='undefined')return;
    const available=PerformanceObserver.supportedEntryTypes??[];
    const type=available.includes('long-animation-frame')?'long-animation-frame':
      available.includes('longtask')?'longtask':null;
    if(type){
      observer=new PerformanceObserver(list=>{
        if(document.hidden)return;
        for(const item of list.getEntries()){
          record({type,startMs:item.startTime,durationMs:item.duration,
            blockingMs:item.blockingDuration,renderStartMs:item.renderStart,
            scripts:item.scripts?.slice(0,4).map(script=>({
              durationMs:script.duration,entry:script.invoker,
              source:script.sourceURL?.split(/[?#]/,1)[0],function:script.sourceFunctionName,
              layoutMs:script.forcedStyleAndLayoutDuration,
            }))});
        }
      });
      observer.observe({type});
    }
  }
  observe(false);
  const heartbeat=monitor?setInterval(()=>{
    if(!document.hidden)record({type:'monitor-active'});
  },8000):null;
  document.addEventListener('visibilitychange',()=>{
    if(document.hidden){warning.hidden=true;flush();}
  },{signal});
  addEventListener('pagehide',flush,{signal});
  signal.addEventListener('abort',()=>{
    clearInterval(heartbeat);clearTimeout(warningTimer);warning.hidden=true;
    observer?.disconnect();flush();
  },{once:true});
  if(monitor)record({type:'monitor-start'});
  return {record,monitor,observe,snapshot:()=>({
    version:2,timeOrigin:performance.timeOrigin,
    events:Array.from({length:Math.min(count,logCapacity)},(_,index)=>
      events[(Math.max(0,count-logCapacity)+index)%logCapacity]),
  })};
}

export function renderProbe(gl,record,signal,sample){
  const extension=gl?.getExtension('EXT_disjoint_timer_query_webgl2');
  const stages=[];
  let startedAt,checkpoint,query,queryStartedAt,queryEndedAt,nextQueryAt=0;
  signal.addEventListener('abort',()=>{if(query)gl.deleteQuery(query);},{once:true});

  return {
    get gpuSupported(){return Boolean(extension);},
    begin(start){
      startedAt=checkpoint=start;
      stages.length=0;
      if(!extension)return;
      if(query&&gl.getQueryParameter(query,gl.QUERY_RESULT_AVAILABLE)){
        if(!gl.getParameter(extension.GPU_DISJOINT_EXT)){
          const result={type:'gpu-draw',startMs:queryStartedAt,endMs:queryEndedAt,
            gpuMs:gl.getQueryParameter(query,gl.QUERY_RESULT)/1e6};
          record(result);sample(result);
        }
        gl.deleteQuery(query);query=undefined;
      }
      if(!query&&start>=nextQueryAt){
        query=gl.createQuery();
        if(!query)return;
        queryStartedAt=start;queryEndedAt=undefined;nextQueryAt=start+250;
        gl.beginQuery(extension.TIME_ELAPSED_EXT,query);
      }
    },
    mark(name){
      const now=performance.now();
      stages.push({name,wallMs:now-checkpoint});checkpoint=now;
    },
    end(end,time,frame){
      if(query&&queryEndedAt===undefined){
        gl.endQuery(extension.TIME_ELAPSED_EXT);queryEndedAt=end;
      }
      const result={type:'render-work',time,startMs:startedAt,endMs:end,
        durationMs:end-startedAt,stages:[...stages],...frame};
      if(result.durationMs>=50)record(result);
      sample(result);
    },
  };
}
