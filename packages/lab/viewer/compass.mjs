// The FMI instrument supplies observations. Rumoca.GUI.Sailing projects them
// into bow-up dial coordinates, clock phases and accessible descriptions.
import {
  sailingPanel as text, CourseTrack, DialCourse, DialFace, DialMark, DialRows, DialWind,
  RaceClock, RaceStart, SeaScale, SeaCode, SeaHeight, SeaSample,
} from './gui-charts.mjs';

const format=(pattern,values)=>pattern.replace(/{(\w+)}/g,(_,key)=>values[key]);
const clock=(minutes,seconds)=>minutes+':'+String(seconds).padStart(2,'0');
const bearingText=degrees=>String(degrees).padStart(3,'0')+'°';
const knots=value=>format(text.knots,{speed:value.toFixed(1)});

export function raceClock(stage,remaining,elapsed,heatAge,early=false,roomHeat=false){
  const t=RaceClock({stage,remaining,elapsed,heatAge,early:Number(early),roomHeat:Number(roomHeat)});
  const next={time:clock(t.nextMinutes,t.nextSeconds)};
  return {phase:format(text['phase'+t.phase],{leg:t.leg,time:clock(t.minutes,t.seconds)}),
    next:format(text['next'+t.racing],next),compact:format(text['compact'+t.racing],next),countdown:next.time};
}

export function readRace({race,scorer,start,utc,previous,connected,drone}){
  const stage=scorer?.get('stage')??0, heat=scorer?.has('heatStart')?scorer.get('heatStart'):undefined;
  const early=Boolean(scorer?.has('earlyStart')&&scorer.get('earlyStart'));
  const lap=scorer?.get('lapTime')??0;
  const row=RaceStart({stage,remaining:race.get('countdown'),previous:previous??0,hasPrevious:Number(previous!==null),
    lapTime:lap,utc,heat:heat??0,hasHeat:Number(heat!==undefined),start,
    nextStart:heat===undefined?race.get('nextStart'):0,connected:Number(!!connected),scored:Number(!!scorer),early:Number(early),drone:Number(!!drone)});
  const timing=raceClock(stage,row.left,scorer?.get('elapsed')??0,row.heatAge,early,row.roomHeat);
  return {...row,stage,heat,lap,early,timing,label:row.starting?text.start:timing.countdown,cue:text['cue'+row.cue]};
}

export function raceCaption(row,mark,named,timer,last){
  let cue=row.cue;
  if(mark&&row.showMark)cue=(named?mark.label:cue)+' · '+mark.bearing+' · '+mark.metres+' m';
  const lap=format(text.lap,{time:timer});
  const prior=last?format(text.lastLap,{time:last}):'';
  const start=row.starting?text.startNow:format(text.startIn,{time:row.label});
  return {status:[cue,row.onCourse?lap:prior].filter(Boolean).join(' · '),
    summary:(row.onCourse?lap:start)+' · '+cue};
}

export function raceGroundTrack(model){
  let key,last,speed;
  return (id,position,time,current)=>{
    const valid=!!position&&Number.isFinite(time);
    const step=CourseTrack({same:Number(key===id),valid:Number(valid),prior:Number(!!last),
      previousTime:last?.time??0,currentTime:valid?time:0});
    if(step.reset){key=id;last=null;speed=undefined;}
    if(step.measure){
      model.set('track',[last.x,last.y,current?last.z:0,position[0],position[1],current?position[2]??0:0,
        step.interval,current?.[0]??0,current?.[1]??0,current?.[2]??0]);
      const value=model.get('trackedSpeed');
      speed=value>=0?value:undefined;
    }
    if(step.writeSample)last={x:position[0],y:position[1],z:position[2]??0,time};
    return speed;
  };
}

export function compassReading(model,{heading,trueWind,cupSpeed,vane,flow,noGo}){
  model.set('heading',heading);
  model.set('wind',trueWind?[1,trueWind[0],trueWind[1]]:[0,0,0]);
  model.set('vane',[Number.isFinite(cupSpeed)?cupSpeed:-1,vane??0]);
  model.set('current',flow?[1,flow[0],flow[1]]:[0,0,0]);
  model.set('noGo',Number.isFinite(noGo)?noGo:-1);
  const [bearing,trueSpeed,trueFrom,apparentSpeed,apparentFrom,inside,currentSpeed,currentBearing,hasWind]=model.get('readout');
  const angle=(speed,angle)=>DialWind({speed,angle}).directional?angle:null;
  return {bearing,trueSpeed,sector:angle(trueSpeed,trueFrom),apparentSpeed,
    apparentFrom:angle(apparentSpeed,apparentFrom),inside:Boolean(inside),currentSpeed,currentBearing,hasWind:Boolean(hasWind)};
}

export function compassWaypoint(model,racer,target){
  if(!target||!racer||![racer[0],racer[1],target.x,target.y].every(Number.isFinite))return null;
  model.set('waypoint',[racer[0],racer[1],target.x,target.y]);
  const [range,angle,degrees]=model.get('navigation');
  const point=DialCourse({distance:range,speed:0,animal:0,vessel:0});
  return point.hasWaypoint?{label:target.label,range,metres:point.metres,angle,bearing:bearingText(degrees)+'T'}:null;
}

function drawFace(canvas,{heading,reading,noGo,target,detailed=false,pointer},mini){
  const {sector,apparentFrom,inside}=reading, small=Number(mini);
  const selectedFrom=!mini&&pointer==='apparent'?apparentFrom:sector;
  const exclusion=sector!==null&&Number.isFinite(noGo);
  const face=DialFace({heading,sector:sector??0,selectedFrom:selectedFrom??0,noGo:exclusion?noGo:0,
    targetAngle:target?.angle??0,small,canvasWidth:canvas.width});
  const {radius,rotation,scale}=face,ctx=canvas.getContext('2d');
  if(!mini&&canvas.height!==face.pixelHeight)canvas.height=face.pixelHeight;
  ctx.setTransform(scale,0,0,scale,0,0);ctx.clearRect(0,0,face.width,face.height);
  ctx.save();ctx.translate(face.centerX,face.centerY);
  ctx.beginPath();ctx.arc(0,0,radius,0,face.fullCircle);ctx.fillStyle=text.background;ctx.fill();
  if(exclusion){
    ctx.save();ctx.rotate(face.sectorRotation);
    ctx.fillStyle=text.danger;ctx.beginPath();ctx.moveTo(0,0);
    ctx.arc(0,0,radius,-noGo,noGo);ctx.closePath();ctx.fill();
    ctx.strokeStyle=text.limit;ctx.lineWidth=face.limitWidth;
    ctx.beginPath();ctx.moveTo(face.limitX,-face.limitY);ctx.lineTo(face.edgeX,-face.edgeY);ctx.stroke();
    ctx.beginPath();ctx.moveTo(face.limitX,face.limitY);ctx.lineTo(face.edgeX,face.edgeY);ctx.stroke();
    ctx.lineWidth=face.arcWidth;ctx.beginPath();ctx.arc(0,0,radius,-noGo,noGo);ctx.stroke();
    ctx.restore();
  }
  if(selectedFrom!==null){
    ctx.save();ctx.rotate(face.pointerRotation);ctx.fillStyle=text.wind;
    ctx.beginPath();ctx.moveTo(face.arrowTip,0);ctx.lineTo(face.arrowTail,-face.arrowWidth);
    ctx.lineTo(face.arrowTail,face.arrowWidth);ctx.closePath();ctx.fill();ctx.restore();
  }
  const marks=Array.from({length:face.markCount},(_,tick)=>DialMark({tick,radius,rotation,small,detailed:Number(detailed)}));
  for(const major of [0,1]){
    ctx.strokeStyle=major?text.major:text.minor;
    ctx.beginPath();
    for(const m of marks)if(m.visible&&m.major===major){
      ctx.lineWidth=m.stroke;
      ctx.moveTo(m.x0,m.y0);ctx.lineTo(m.x1,m.y1);
    }
    ctx.stroke();
  }
  ctx.textAlign='center';ctx.textBaseline='middle';ctx.font=mini?text.miniFont:text.normalFont;
  for(const m of marks)if(m.letter){
    ctx.fillStyle=m.cardinal===1?text.north:text.ink;
    ctx.fillText(text['cardinal'+m.cardinal]??String(m.degrees),m.textX,m.textY);
  }
  ctx.fillStyle=text.bow;ctx.fill(new Path2D(text.indexPath));
  ctx.fillStyle=inside?text.warning:text.boat;ctx.fill(new Path2D(text.hull));
  if(target){
    ctx.save();ctx.rotate(face.markRotation);
    const path=new Path2D(text.targetPath);
    ctx.strokeStyle=text.outline;ctx.lineWidth=face.outlineWidth;ctx.stroke(path);
    ctx.fillStyle=text.mark;ctx.fill(path);ctx.restore();
  }
  ctx.restore();
  return {ctx,exclusion};
}

export function drawMiniCompass(canvas,state){
  drawFace(canvas,state,true);
}

export function drawRaceDial(canvas,state){
  const {ctx,exclusion}=drawFace(canvas,state,false);
  const {boatSpeed,reading,pointer,target,detailed=false,timing,drone=false,animal=false,vessel=true}=state;
  const {bearing,trueSpeed,sector,apparentSpeed,apparentFrom,inside,currentSpeed,currentBearing,hasWind}=reading;
  const apparent=pointer==='apparent';
  const row=DialRows({detailed:Number(detailed),apparent:Number(apparent),hasWind:Number(hasWind),
    drone:Number(drone),hasPhase:Number(!!timing?.phase),currentSpeed,currentBearing});
  const course=DialCourse({distance:target?.range??0,speed:boatSpeed??0,animal:Number(animal),vessel:Number(vessel)});
  const speedLabel=[text.speed,text.boatSpeed,text.groundSpeed][course.label];
  function write(msg,x,y,color,font=text.textFont,align='left'){
    ctx.fillStyle=color;ctx.font=font;ctx.textAlign=align;ctx.fillText(msg,x,y);
  }
  const speed=Number.isFinite(boatSpeed)?knots(course.knots):undefined;
  write(speedLabel+'  '+(speed??'—'),row.x,row.speedY,text.bow,text.speedFont);
  if(detailed)write(bearingText(bearing)+'T',row.right,row.speedY,text.ink,text.textFont,'right');
  function windRow(label,speed,angle,y,selected,show){
    const wind=DialWind({speed,angle:angle??0});
    if(!wind.present)return '';
    const color=selected?text.wind:text.muted, values={angle:wind.degrees};
    if(show){
      write(label,row.x,y,color);
      write(knots(wind.knots),row.windX,y,color,text.textFont,'right');
      if(detailed)write(format(text['direction'+wind.direction],values),row.right,y,color,text.textFont,'right');
    }
    return label+' '+knots(wind.knots)+format(text['from'+wind.direction],values)+'.';
  }
  let windText='';
  if(hasWind)windText=windRow(drone?text.estimate:text.trueWind,trueSpeed,sector,row.trueY,!apparent,row.showTrue);
  else if(row.pending)write(text.pending,row.x,row.pendingY,text.muted,text.smallFont);
  const observed=windRow(text.apparentWind,apparentSpeed,apparentFrom,row.apparentY,apparent,row.showApparent);
  if(observed)windText+=' '+observed;
  if(row.hasCurrent){
    const current=format(text.current,{bearing:row.showBearing?bearingText(currentBearing)+'T':'—',speed:currentSpeed.toFixed(1)});
    write(current,row.x,row.currentY,text.water,text.smallFont);windText+=' '+current+'.';
  }
  const mark=target&&{...target,range:course.metres};
  if(mark)write(format(text.waypoint,mark),row.x,row.targetY,text.mark);
  if(timing){
    if(timing.phase)write(timing.phase,row.x,row.phaseY,text.ink);
    write(timing.next,row.x,row.nextY,text.clockInk);
  }
  const aria=format(text.heading,{bearing:bearingText(bearing)})+(speed?format(text.overGround,{speed}):'')+
    windText+(exclusion?inside?text.exclusion:text.clear:'')+(mark?format(text.reached,mark):'')+
    (timing?' '+[timing.phase,timing.next].filter(Boolean).join('. ')+'.':'');
  if(canvas.getAttribute('aria-label')!==aria)canvas.setAttribute('aria-label',aria);
}

function seaObservation(tile,{x:amplitude,z:waveEast=0,w:waveNorth=0}){
  if(!tile?.length||!Number.isFinite(amplitude))return;
  let total=0,squares=0;
  for(const level of tile){
    const p=SeaSample({level,total,squares});
    total=p.nextTotal;squares=p.nextSquares;
  }
  return SeaHeight({samples:tile.length,total,squares,amplitude,waveEast,waveNorth});
}

export const significantHeight=(tile,amplitude)=>seaObservation(tile,{x:amplitude})?.height;
export function seaCode(height){
  if(!Number.isFinite(height))return;
  const {code}=SeaCode({height});
  return code<0?undefined:code;
}

export function seaReport(panel){
  const scale=panel.querySelector('dl'),summary=panel.querySelector('summary'),wave=panel.querySelector('span');
  const bands=Object.entries(SeaScale({}));
  bands.push(['extreme',Infinity]);
  const rows=bands.map(([key,limit],code)=>{
    const term=document.createElement('dt'),value=document.createElement('dd');
    term.textContent=code+' · '+text[key];
    const lower=bands[code-1]?.[1];
    value.textContent=(lower===undefined?limit:Number.isFinite(limit)?lower+'–'+limit:'> '+lower)+' m';
    scale.append(term,value);
    return [term,value];
  });
  let previous;
  return (tile,swell)=>{
    const report=seaObservation(tile,swell);
    const code=seaCode(report?.height);
    if(code===undefined)return;
    const label=format(text.report,{code,name:text[bands[code][0]],height:report.height.toFixed(2)});
    if(label!==summary.textContent)summary.textContent=label;
    if(code!==previous){
      rows.forEach((row,i)=>row.forEach(el=>el.classList.toggle('selected',i===code)));
      previous=code;
    }
    const description=report.hasSwell?format(text.swell,{height:report.crestToTrough.toFixed(2),length:report.wavelength.toFixed(1)}):text.noSwell;
    if(wave.textContent!==description)wave.textContent=description;
  };
}
