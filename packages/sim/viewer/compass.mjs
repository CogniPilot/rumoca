// Angles from the model are east-zero and counterclockwise. The sailing dial
// is bow-up and clockwise, with zero at twelve o'clock.
export function raceClock(stage,next,elapsed,heatAge,early=false,roomHeat=false){
  const clock=seconds=>Math.floor(seconds/60)+':'+String(seconds%60).padStart(2,'0');
  const countdown=clock(Math.max(0,Math.ceil(next)));
  const race=clock(Math.max(0,Math.floor(elapsed)));
  if(stage>=2)return {phase:stage===5?'Finished · '+race:'Leg '+(stage-1)+'/3 · Race '+race,next:'Next start '+countdown};
  if(stage===1)return {phase:(early?'Over early':'Start open')+' · Race '+clock(Math.max(0,Math.floor(heatAge))),next:'Next start '+countdown};
  if(roomHeat&&heatAge>=0)return {phase:'Current heat '+clock(Math.floor(heatAge)),next:'Next start '+countdown};
  return {phase:early?'Return behind line':'',next:'Starts in '+countdown};
}

export function raceGroundTrack(model){
  let key,last,speed;
  return (id,position,time,current)=>{
    if(key!==id||!position||!Number.isFinite(time)||!last||time<last.time){
      key=id;last=null;speed=undefined;
    }
    if(position&&Number.isFinite(time)&&(!last||time>last.time)){
      if(last){
        model.set('track',[last.x,last.y,current?last.z:0,position[0],position[1],current?position[2]??0:0,
          time-last.time,current?.[0]??0,current?.[1]??0,current?.[2]??0]);
        const value=model.get('trackedSpeed');
        speed=value>=0?value:undefined;
      }
      last={x:position[0],y:position[1],z:position[2]??0,time};
    }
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
  return {bearing,trueSpeed,sector:trueSpeed>.01?trueFrom:null,apparentSpeed,
    apparentFrom:apparentSpeed>.01?apparentFrom:null,inside:Boolean(inside),currentSpeed,currentBearing,hasWind:Boolean(hasWind)};
}

const bearingText=degrees=>String(degrees).padStart(3,'0')+'°';
export function compassWaypoint(model,racer,target){
  if(!target||!racer||![racer[0],racer[1],target.x,target.y].every(Number.isFinite))return null;
  model.set('waypoint',[racer[0],racer[1],target.x,target.y]);
  const [range,angle,degrees]=model.get('navigation');
  return range<.01?null:{label:target.label,range,angle,bearing:bearingText(degrees)+'T'};
}

const marks=Array.from({length:36},(_,i)=>{
  const major=i%3===0,a=i*Math.PI/18;
  return {major,sine:Math.sin(a),cosine:Math.cos(a),cardinal:{0:'N',9:'E',18:'S',27:'W'}[i],label:String(i*10)};
});
const dialRadius=39,targetColor='#ffade3';
// The compass face about the origin: the no-go sector, the wind pointer, the true card under a fixed
// bow index, the hull and the mark. `small` is the face drawn a few millimetres across, where only
// north is lettered and the strokes are heavier.
function drawDialFace(ctx,{heading,sector,selectedFrom,noGo,inside,target,detailed=false,small=false}){
  const r=dialRadius,heavy=small?2:1;
  ctx.beginPath();ctx.arc(0,0,r,0,2*Math.PI);ctx.fillStyle='#112a34';ctx.fill();
  if(sector!==null&&Number.isFinite(noGo)){
    ctx.save();ctx.rotate(sector-Math.PI/2);
    ctx.fillStyle='rgba(242,104,81,.28)';ctx.beginPath();ctx.moveTo(0,0);
    ctx.arc(0,0,r,-noGo,noGo);ctx.closePath();ctx.fill();
    ctx.strokeStyle='#f28c74';ctx.lineWidth=1.5*heavy;
    for(const limit of [-noGo,noGo]){
      ctx.beginPath();ctx.moveTo(11*Math.cos(limit),11*Math.sin(limit));ctx.lineTo(r*Math.cos(limit),r*Math.sin(limit));ctx.stroke();
    }
    ctx.strokeStyle='#f28c74';ctx.lineWidth=3;ctx.beginPath();ctx.arc(0,0,r,-noGo,noGo);ctx.stroke();
    ctx.restore();
  }
  if(selectedFrom!==null){
    ctx.save();ctx.rotate(selectedFrom-Math.PI/2);
    ctx.fillStyle='#ffd091';ctx.beginPath();ctx.moveTo(r-14*heavy,0);ctx.lineTo(r+3,-4*heavy);ctx.lineTo(r+3,4*heavy);ctx.closePath();ctx.fill();
    ctx.restore();
  }
  // True compass card rotates beneath a fixed bow index.
  const bowBearing=Math.PI/2-heading;
  const c=Math.cos(bowBearing),s=Math.sin(bowBearing);
  for(const major of small?[true]:[false,true]){
    ctx.strokeStyle=major?'#d2e4e8':'#77949c';ctx.lineWidth=(major?1.5:1)*heavy;
    ctx.beginPath();
    for(const m of marks)if(m.major===major){
      const x=m.sine*c-m.cosine*s,y=-(m.cosine*c+m.sine*s);
      ctx.moveTo((r-1)*x,(r-1)*y);ctx.lineTo((r-(major?7:3))*x,(r-(major?7:3))*y);
    }
    ctx.stroke();
  }
  ctx.textAlign='center';ctx.textBaseline='middle';
  ctx.font=small?'bold 19px monospace':'bold 10px monospace';
  for(const {major,sine,cosine,cardinal,label} of marks)if(major&&(small?cardinal==='N':cardinal||detailed)){
    const at=small?r-18:r-15;
    ctx.fillStyle=cardinal==='N'?'#ffc46e':'#e2eff0';
    ctx.fillText(cardinal||label,at*(sine*c-cosine*s),-at*(cosine*c+sine*s));
  }
  ctx.fillStyle='#fff';ctx.beginPath();ctx.moveTo(0,-r+2);
  ctx.lineTo(-4,-r-7);ctx.lineTo(4,-r-7);ctx.closePath();ctx.fill();
  ctx.beginPath();ctx.moveTo(0,-21);ctx.quadraticCurveTo(11,-7,7,15);ctx.lineTo(-7,15);ctx.quadraticCurveTo(-11,-7,0,-21);
  ctx.fillStyle=inside?'#ffb6a4':'#f0f8f6';ctx.fill();
  if(target){
    ctx.save();ctx.rotate(heading-target.angle);
    ctx.beginPath();ctx.moveTo(0,-31);ctx.lineTo(4,-21);ctx.lineTo(0,-23);ctx.lineTo(-4,-21);ctx.closePath();
    ctx.strokeStyle='#172831';ctx.lineWidth=2;ctx.stroke();ctx.fillStyle=targetColor;ctx.fill();ctx.restore();
  }
}

/** The compass alone, for a control a few millimetres across: heading under the bow index and where the true wind comes from. */
export function drawMiniCompass(canvas,{heading,reading,noGo,target}){
  const ctx=canvas.getContext('2d'),scale=canvas.width/100;
  ctx.setTransform(scale,0,0,scale,0,0);ctx.clearRect(0,0,100,100);
  ctx.save();ctx.translate(50,53);
  drawDialFace(ctx,{heading,sector:reading.sector,selectedFrom:reading.sector,noGo,inside:reading.inside,target,small:true});
  ctx.restore();
}

export function drawRaceDial(canvas,{heading,boatSpeed,reading,pointer,noGo,target,detailed=false,
  timing,speedLabel='Boat speed',drone=false}){
  const ctx=canvas.getContext('2d');
  const centerX=51,centerY=48;
  const {bearing,trueSpeed,sector,apparentSpeed,apparentFrom,inside,currentSpeed,currentBearing,hasWind}=reading;
  const selectedFrom=pointer==='apparent'?apparentFrom:sector;
  if(canvas.height!==192)canvas.height=192;
  ctx.setTransform(2,0,0,2,0,0);ctx.clearRect(0,0,274,132);
  ctx.save();ctx.translate(centerX,centerY);
  drawDialFace(ctx,{heading,sector,selectedFrom,noGo,inside,target,detailed});
  ctx.restore();
  ctx.textAlign='left';
  function text(msg,x,y,color,font,align='left'){
    ctx.fillStyle=color;ctx.font=font;ctx.textAlign=align;ctx.fillText(msg,x,y);
  }
  const knots=speed=>(speed*1.94384449).toFixed(1)+' kn';
  text(speedLabel+'  '+(Number.isFinite(boatSpeed)?knots(boatSpeed):'—'),98,14,'#fff','bold 13px system-ui');
  if(detailed)text(bearingText(bearing)+'T',271,14,'#e2eff0','bold 12px system-ui','right');
  function windRow(label,speed,angle,y,selected){
    const degrees=angle===null?null:Math.round(Math.abs(angle)*180/Math.PI);
    const side=angle<0?'port':'starboard';
    const direction=degrees===null?'Calm':degrees===0?'Bow':degrees===180?'Aft':degrees+'° '+(angle<0?'P':'S');
    const color=selected?'#ffd091':'#c9dfe1';
    if(detailed||selected){
      const row=detailed?y:32;
      text(label+' wind',98,row,color,'bold 12px system-ui');
      text(knots(speed),detailed?226:266,row,color,'bold 12px system-ui','right');
      if(detailed)text(direction,271,row,color,'bold 12px system-ui','right');
    }
    const from=degrees===null?'':degrees===0?' from the bow':degrees===180?' from astern':' from '+degrees+' degrees '+side;
    return label+' wind '+knots(speed)+from+'.';
  }
  let windText='';
  if(hasWind)windText=windRow(drone?'Est. true':'True',trueSpeed,sector,28,pointer!=='apparent');
  else if(drone)text('Wind estimate pending',98,32,'#c9dfe1','11px system-ui');
  if(apparentSpeed>=0)windText+=' '+windRow('Apparent',apparentSpeed,apparentFrom,42,pointer==='apparent');
  if(currentSpeed>=0){
    const direction=currentBearing>=0?bearingText(currentBearing)+'T':'—';
    const current='Current to '+direction+'  '+currentSpeed.toFixed(1)+' m/s';
    text(current,98,45,'#71dce4','11px system-ui');windText+=' '+current+'.';
  }
  if(target)text(target.label+'  '+target.bearing+'  '+Math.round(target.range)+' m',98,61,targetColor,'bold 12px system-ui');
  if(timing){
    if(timing.phase)text(timing.phase,98,77,'#e2eff0','bold 12px system-ui');
    text(timing.next,98,timing.phase?92:80,'#a5e5e0','bold 12px system-ui');
  }
  const noGoText=sector===null||!Number.isFinite(noGo)?'':inside?' Heading inside the no-go sector.':' Heading clear of the no-go sector.';
  const aria='Heading '+bearingText(bearing)+' true. '+(Number.isFinite(boatSpeed)?'Speed over ground '+knots(boatSpeed)+'. ':'')+windText+noGoText+
    (target?' '+target.label+' bearing '+target.bearing+', '+Math.round(target.range)+' metres.':'')+
    (timing?' '+[timing.phase,timing.next].filter(Boolean).join('. ')+'.':'');
  if(canvas.getAttribute('aria-label')!==aria)canvas.setAttribute('aria-label',aria);
}
