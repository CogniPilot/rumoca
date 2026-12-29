import {guardedFrame,showPageError} from './frame-errors.mjs';

// Retain each visible lane's identity, plus the selected lane when it is
// outside the overview. Leave the other instances in the physics rollout.
export function trainingReplay(overviewLanes){
  const legSeconds=2.4,bytesPerTake=12*1024*1024;
  let current=[],previous=[],playing=[],started=0,index=-1,lastTime=-1,count=0,lanes=[],overview=new Set();
  function clear(){
    current=[];previous=[];playing=[];index=-1;lastTime=-1;count=0;
  }
  const ready=take=>take.length>=2&&take.at(-1).time-take[0].time>=.2-1e-6;
  function record(rows,time,focus=-1,rig){
    if(!rows.length||!Number.isFinite(time))return;
    if(rows.length!==count){
      clear();count=rows.length;
      overview=new Set([0,...overviewLanes(count)]);lanes=[...overview];
    }else if(time<lastTime){
      if(ready(current))previous=current;
      current=[];
    }
    lastTime=time;
    const poseWidth=rows[0].length,rigWidth=rig?.[0]?.length??0,width=poseWidth+rigWidth;
    const samples=Math.floor(bytesPerTake/(4*width*Math.min(count,lanes.length+1)));
    if(samples<2)return;
    const interval=Math.max(1/30,legSeconds/(samples-1));
    const tail=current.at(-1);
    if(tail&&(time<=tail.time+1e-6||time-tail.time<interval-1e-6&&time<legSeconds-1e-6))return;
    const extra=focus>=0&&focus<count&&!overview.has(focus)?focus:-1;
    const captured=extra<0?lanes:[...lanes,extra];
    const data=new Float32Array(width*captured.length);
    for(const [i,lane] of captured.entries()){
      data.set(rows[lane],i*width);
      if(rigWidth)data.set(rig[lane],i*width+poseWidth);
    }
    current.push({time,data,poseWidth,rigWidth,count,captured,extra});
  }
  function clip(focus){
    if(focus<0||overview.has(focus))return ready(previous)?previous:current;
    const focused=previous.filter(frame=>frame.extra===focus);
    return ready(focused)?focused:current.filter(frame=>frame.extra===focus);
  }
  function available(focus=-1){return ready(clip(focus));}
  function stop(){playing=[];index=-1;}
  function sample(now,focus=-1){
    if(!playing.length||now-started>=(playing.at(-1).time-playing[0].time)*1000){
      const take=clip(focus);
      if(!ready(take))return;
      playing=take.slice();started=now;index=-1;
    }
    const time=playing[0].time+(now-started)/1000;
    let next=index;
    while(next+1<playing.length&&playing[next+1].time<=time)next++;
    if(next===index)return;
    index=next;
    const {count,poseWidth,rigWidth,data,captured,extra,time:batchSeconds}=playing[index];
    const width=poseWidth+rigWidth,frames=new Array(count),rig=rigWidth?new Array(count):undefined;
    const hideExtra=extra>=0&&extra!==focus;
    for(const [i,lane] of captured.entries()){
      if(hideExtra&&lane===extra)continue;
      frames[lane]=data.subarray(i*width,i*width+poseWidth);
      if(rig)rig[lane]=data.subarray(i*width+poseWidth,(i+1)*width);
    }
    return {frames,rig,batchSeconds,recorded:true,recordedCount:captured.length-Number(hideExtra)};
  }
  return {clear,record,sample,available,stop};
}

export function trainingPlaybackView(view,playback,signal,overviewLanes){
  const recorded=playback.querySelector('[value=replay]'),replay=trainingReplay(overviewLanes);
  let raf,latest,selected=-1;
  function showRecorded(now){
    const frame=replay.sample(now,selected);
    if(frame)view.frames(frame);
  }
  const play=guardedFrame(now=>{
    showRecorded(now);
    raf=requestAnimationFrame(play);
  },error=>showPageError(error,{title:'The replay stopped',part:true}));
  function syncPlayback(){
    recorded.disabled=!replay.available(selected);
    if(recorded.disabled&&playback.value==='replay'){
      playback.value='live';cancelAnimationFrame(raf);replay.stop();
    }
    if(playback.value==='live'&&latest)view.frames(latest);
  }
  playback.value='live';recorded.disabled=true;
  playback.addEventListener('change',()=>{
    cancelAnimationFrame(raf);replay.stop();
    if(playback.value==='replay')raf=requestAnimationFrame(play);
    else if(latest)view.frames(latest);
  },{signal});
  signal.addEventListener('abort',()=>{
    cancelAnimationFrame(raf);replay.clear();
    playback.value='live';recorded.disabled=true;
  },{once:true});
  return {...view,frames(data){
    latest=data;
    if(data.phase!=='sizing')replay.record(data.frames,data.batchSeconds,selected,data.rig);
    syncPlayback();
  },focus(i){
    if(i===selected)return;
    selected=i;replay.stop();view.focus(i);syncPlayback();
    if(playback.value==='replay')showRecorded(performance.now());
  }};
}
