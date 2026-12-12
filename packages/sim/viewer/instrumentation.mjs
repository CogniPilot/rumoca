import {clothTopology} from './board/sail-battens.mjs';

export function forceDisplay(T,scene,sub,yacht,cat,model,observe){
  function makeArrow(parent,origin,color){
    const glyph=new T.ArrowHelper(new T.Vector3(1,0,0),new T.Vector3(...origin),1,color);
    for(const mesh of [glyph.line,glyph.cone]){
      mesh.material.depthTest=false;
      mesh.renderOrder=12;
      mesh.layers.set(3); // Main-view instruments, excluded from optical sensors.
    }
    parent.add(glyph);
    return glyph;
  }
  const boatForces=new T.Group(),subForces=new T.Group();
  boatForces.name='Sailboat body-frame forces';
  yacht?.add(boatForces);
  scene.add(subForces);
  boatForces.visible=subForces.visible=false;
  const sails=[],foils=[],thrusters=[];
  let buoyancy,subBuoyancy,contact;
  function boatArrow(origin,color){
    const glyph=makeArrow(boatForces,origin,color);
    return {glyph,start:new T.Vector3(),end:new T.Vector3(),
      startArm:glyph.position.clone(),endArm:glyph.position.clone()};
  }
  if(yacht){
    sails.push(boatArrow(cat?[-.6,0,3.3]:[-.28,0,1.1],0xffad4d),
      boatArrow(cat?[1.1,0,2.2]:[.62,0,.93],0xffad4d));
    for(const [i,sail] of sails.entries()){
      sail.label=i?'Jib':'Mainsail';sail.glyph.name=sail.label+' · fluid force';
      sail.startMoment=new T.Vector3();sail.endMoment=new T.Vector3();
      sail.startRadius=sail.endRadius=0;
    }
    for(let i=0;i<(cat?4:2);i++)foils.push(boatArrow([0,0,0],0x6cbcff));
    buoyancy=boatArrow([0,0,-.08],0x77e7ba);
  }
  if(sub){
    for(const r of sub.userData.rotors)thrusters.push(makeArrow(subForces,r.center.toArray(),0xff82af));
    subBuoyancy=makeArrow(subForces,[0,0,.055],0x77e7ba);
    contact=makeArrow(subForces,[0,0,0],0xff524b);
  }
  const direction=new T.Vector3(),inverse=new T.Quaternion(),angles=new T.Euler();
  const center=new T.Vector3(),delta=new T.Vector3(),moment=new T.Vector3(),cross=new T.Vector3();
  const clothRotation=new T.Matrix3(),points=Array.from({length:24},()=>new T.Vector3());
  let fields,hasCloth,hasWrench;
  function sampleCloth(sail,i,vertices,rotation,origin,previous){
    for(let k=0;k<points.length;k++)points[k].fromArray(vertices,72*i+3*k);
    let area=0;center.set(0,0,0);
    for(let j=0;j<clothTopology.length;j+=3){
      const a=points[clothTopology[j]],b=points[clothTopology[j+1]],c=points[clothTopology[j+2]];
      const weight=delta.subVectors(b,a).cross(cross.subVectors(c,a)).length();
      center.addScaledVector(a,weight).addScaledVector(b,weight).addScaledVector(c,weight);area+=weight;
    }
    if(area>0)center.divideScalar(3*area);
    else for(const p of points)center.addScaledVector(p,1/points.length);
    let radius=0;
    for(const p of points)radius=Math.max(radius,p.distanceTo(center));
    sail.startRadius+=(sail.endRadius-sail.startRadius)*previous;sail.endRadius=radius;
    // Cloth vertices are sail-local. The sheet rotation maps them into the hull,
    // while Modelica reports the rig origin in the unheeled heading frame.
    clothRotation.set(...rotation.slice(i*9,i*9+9));
    sail.startArm.lerp(sail.endArm,previous);
    sail.endArm.fromArray(origin,3*i).applyQuaternion(inverse).add(center.applyMatrix3(clothRotation));
    if(stamp===undefined){sail.startArm.copy(sail.endArm);sail.startRadius=radius;}
  }
  function drawSail(sail,blend){
    const p=sail.glyph.position.lerpVectors(sail.startArm,sail.endArm,blend);
    const force=direction.lerpVectors(sail.start,sail.end,blend);
    if(hasWrench){
      moment.lerpVectors(sail.startMoment,sail.endMoment,blend);
      // The component of M about the centroid perpendicular to F is carried by
      // shifting F onto its central axis. Bound the arm by the cloth radius when
      // opposing panel forces nearly cancel, retaining the exact residual couple.
      moment.sub(cross.crossVectors(p,force));
      delta.crossVectors(force,moment);
      const f2=force.lengthSq(),d=delta.length(),radius=sail.startRadius+(sail.endRadius-sail.startRadius)*blend;
      if(d&&f2){
        delta.multiplyScalar(Math.min(1/f2,radius/d));
        p.add(delta);moment.sub(cross.crossVectors(delta,force));
      }
      if(observe&&moment.lengthSq()>1e-16)observe(boatForces,sail.label+' · residual couple',true,p.toArray(),moment.toArray());
    }
    if(observe){
      sail.glyph.visible=false;
      observe(boatForces,sail.label+' · fluid force',false,p.toArray(),force.toArray(),false,0xffad4d);
    }else draw(sail.glyph,force);
  }
  let stamp;
  function draw(glyph,vector){
    const n=vector.length();
    if(observe&&glyph.name)observe(glyph.parent,glyph.name,false,glyph.position.toArray(),vector.toArray());
    glyph.visible=n>.03;
    if(!glyph.visible)return;
    const len=.24*Math.log1p(n);
    glyph.setDirection(vector.normalize());
    glyph.setLength(len,Math.min(.18,len*.32),Math.min(.10,len*.18));
  }
  function sample(arrow,values,i,previous){
    arrow.start.lerp(arrow.end,previous);
    arrow.end.fromArray(values,3*i).applyQuaternion(inverse);
    if(stamp===undefined)arrow.start.copy(arrow.end);
  }
  return (enabled,b,f,showSub,time,blend,previous)=>{
    boatForces.visible=Boolean(enabled&&!showSub&&b&&model.has('rigForce'));
    subForces.visible=Boolean(enabled&&showSub&&f?.thrust);
    if(boatForces.visible){
      foils.forEach((a,i)=>{a.glyph.name='Foil '+(i+1)+' · water';});
      buoyancy.glyph.name='Hull · buoyancy';
      if(time!==stamp){
        // Modelica reports loads and wet-foil arms in a level heading frame.
        // Undo pitch and heel once per sample. The hull supplies the display pose.
        inverse.setFromEuler(angles.set(b[4],b[5],0,'ZYX')).invert();
        if(!fields){
          hasCloth=['sailVertex','sheetRotation','origin'].every(key=>model.has(key));
          hasWrench=hasCloth&&model.has('rigMoment');
          fields=['rigForce','foilLoad','foilArm',...(hasCloth?['sailVertex','sheetRotation','origin']:[]),...(hasWrench?['rigMoment']:[])];
        }
        const [rig,load,arm,vertices,rotation,origin,moments]=model.getMany(fields);
        sails.forEach((sail,i)=>{
          sample(sail,rig,i,previous);
          if(hasCloth)sampleCloth(sail,i,vertices,rotation,origin,previous);
          if(hasWrench){
            sail.startMoment.lerp(sail.endMoment,previous);
            sail.endMoment.fromArray(moments,3*i).applyQuaternion(inverse);
            if(stamp===undefined)sail.startMoment.copy(sail.endMoment);
          }
        });
        foils.forEach((a,i)=>{
          sample(a,load,i,previous);
          a.startArm.lerp(a.endArm,previous);
          a.endArm.fromArray(arm,3*i).applyQuaternion(inverse);
          if(stamp===undefined)a.startArm.copy(a.endArm);
        });
        buoyancy.start.lerp(buoyancy.end,previous);
        buoyancy.end.set(0,0,b[29]);
        if(stamp===undefined)buoyancy.start.copy(buoyancy.end);
        stamp=time;
      }
      for(const sail of sails)drawSail(sail,blend);
      for(const a of foils){
        a.glyph.position.lerpVectors(a.startArm,a.endArm,blend);
        draw(a.glyph,direction.lerpVectors(a.start,a.end,blend));
      }
      // Buoyancy is vertical in the world even while the hull heels.
      inverse.copy(yacht.quaternion).invert();
      draw(buoyancy.glyph,direction.lerpVectors(buoyancy.start,buoyancy.end,blend).applyQuaternion(inverse));
    }else stamp=undefined;
    if(subForces.visible){
      thrusters.forEach((g,i)=>{g.name='Thruster '+(i+1)+' · thrust';});
      contact.name='Hull · resultant contact force';subBuoyancy.name='Hull · buoyancy';
      subForces.position.copy(sub.position);
      subForces.quaternion.copy(sub.quaternion);
      thrusters.forEach((glyph,i)=>draw(glyph,direction.copy(sub.userData.rotors[i].axis).multiplyScalar(f.thrust[i])));
      draw(subBuoyancy,direction.fromArray(f.buoyancy));
      draw(contact,direction.fromArray(f.contact).applyQuaternion(inverse.copy(sub.quaternion).invert()));
    }
    // The diagnostic overlay also handles picking and moment arcs.
    if(observe)boatForces.visible=subForces.visible=false;
  };
}
export function sonarPlot(ctx,frame,az){
 const origin=[224,165],scale=13;
 const project=(x,y,z)=>[origin[0]+scale*(x*Math.sin(az)-y*Math.cos(az)),origin[1]-scale*(.44*(x*Math.cos(az)+y*Math.sin(az))+.9*z)];
 ctx.fillStyle='#0a2029';ctx.fillRect(0,0,460,220);
 ctx.strokeStyle='#38545b';ctx.beginPath();
 for(const b of [-60,0,60]){const r=b*Math.PI/180;ctx.moveTo(...origin);ctx.lineTo(...project(18*Math.cos(r),18*Math.sin(r),0));}ctx.stroke();
 function hit(r,col,e,count,color){
   if(!r)return;const a=(col/(count-1)-.5)*2*Math.PI/3,h=r*Math.cos(e);
   const [x,y]=project(h*Math.cos(a),h*Math.sin(a),r*Math.sin(e));
   ctx.fillStyle=color;ctx.fillRect(x-2,y-2,4,4);
 }
 frame.scan.forEach((r,i)=>hit(r,i,0,49,'#b7d9d5'));
 frame.elevationRanges.forEach((r,i)=>{const row=Math.floor(i/25);hit(r,i%25,[-24,-12,12,24][row]*Math.PI/180,25,['#548acc','#6bb8de','#91dfb0','#ffd17d'][row]);});
 ctx.fillStyle='white';ctx.fillRect(origin[0]-3,origin[1]-3,6,6);
 ctx.font='16px monospace';ctx.fillStyle='#91adb4';ctx.fillText('18 m · drag to rotate',10,211);
}

export function firstPersonInstruments(canvas){
  const ctx=canvas.getContext('2d'),deg=Math.PI/180;
  function line(x,y,X,Y){ctx.beginPath();ctx.moveTo(x,y);ctx.lineTo(X,Y);ctx.stroke();}
  function box(x,y,text){
    const w=ctx.measureText(text).width/2+6;
    ctx.fillStyle='#032224c9';ctx.fillRect(x-w,y-9,2*w,18);ctx.strokeRect(x-w,y-9,2*w,18);
    ctx.fillStyle=ctx.strokeStyle;ctx.fillText(text,x,y);
  }
  return function draw(values,fov,height,target){
    const {roll,pitch,yaw,speed,level,sub,vertical,mode,batteryVoltage,baseStationRssi}=values;
    const w=canvas.clientWidth,h=canvas.clientHeight,dpr=Math.min(2,devicePixelRatio);
    if(canvas.width!==Math.round(w*dpr)||canvas.height!==Math.round(h*dpr)){
      canvas.width=Math.round(w*dpr);canvas.height=Math.round(h*dpr);
    }
    ctx.setTransform(dpr,0,0,dpr,0,0);ctx.clearRect(0,0,w,h);ctx.translate(w/2,h/2);
    ctx.strokeStyle='#71fff2';ctx.fillStyle=ctx.strokeStyle;ctx.lineWidth=1.5;
    ctx.shadowColor='#052024';ctx.shadowBlur=2;ctx.font='bold 12px ui-monospace, monospace';
    ctx.textAlign='center';ctx.textBaseline='middle';
    const heading=(90-yaw/deg+3600)%360,top=-h*.39,side=w*.39;
    for(let i=Math.ceil((heading-30)/5)*5;i<=heading+30;i+=5){
      const x=(i-heading)*w/125,n=(i+360)%360;
      line(x,top+13,x,top+(n%10===0?20:17));
      if(n%10===0)ctx.fillText(({0:'N',90:'E',180:'S',270:'W'})[n]??String(n),x,top+28);
    }
    box(0,top,String(Math.round(heading)%360).padStart(3,'0')+'°T');
    line(-3,top+11,0,top+15);line(0,top+15,3,top+11);
    if(target){
      // Use the same bow-relative bearing as the heading tape. Targets outside
      // its ±30 degree span stay at the edge and point toward the required turn.
      const turn=Math.atan2(Math.sin(yaw-target.angle),Math.cos(yaw-target.angle))/deg;
      const x=Math.max(-30,Math.min(30,turn))*w/125,y=top+42;
      ctx.save();ctx.strokeStyle=ctx.fillStyle='#ffade3';ctx.translate(x,y);
      ctx.save();ctx.rotate(turn>30?Math.PI/2:turn < -30?-Math.PI/2:0);
      ctx.beginPath();ctx.moveTo(0,-6);ctx.lineTo(5,4);ctx.lineTo(-5,4);ctx.closePath();ctx.fill();ctx.restore();
      ctx.fillText(target.label+' · '+target.bearing+' · '+Math.round(target.range)+' m',0,17);
      ctx.restore();
    }
    const focal=height/(2*Math.tan(fov*deg/2));
    ctx.save();ctx.beginPath();ctx.rect(-w*.31,-h*.25,w*.62,h*.5);ctx.clip();ctx.rotate(-roll);
    const ladderLimit=sub?90:80;
    for(let angle=-ladderLimit;angle<=ladderLimit;angle+=5){
      if(Math.abs(angle*deg+pitch)>Math.PI/3)continue;
      const y=-focal*Math.tan(angle*deg+pitch),span=w*(angle===0?.23:angle%10===0?.13:.075);
      ctx.setLineDash(angle<0?[4,3]:[]);
      for(const s of [-1,1]){
        line(s*12,y,s*span,y);
        if(angle!==0)line(s*span,y,s*span,y+Math.sign(angle)*4);
        if(angle!==0)ctx.fillText(String(Math.abs(angle)),s*(span+14),y);
      }
    }
    ctx.restore();
    line(-22,0,-10,0);line(-10,0,-5,4);line(5,4,10,0);line(10,0,22,0);
    ctx.beginPath();ctx.arc(0,0,4,0,Math.PI*2);ctx.stroke();
    for(const [x,v,label] of [[-side,speed,'GS m/s'],[side,level,sub?'DEPTH m':'ALT m']]){
      const inward=x<0?1:-1;
      for(let k=Math.ceil(v-3);k<=v+3;k++){
        if(k<0 && (x<0||sub))continue;
        const y=(v-k)*17;
        if(Math.abs(y)<12)continue;
        line(x,y,x+inward*(k%2===0?8:4),y);
        if(k%2===0)ctx.fillText(String(k),x+inward*19,y);
      }
      box(x,0,v.toFixed(1));ctx.fillText(label,x,64);
    }
    const margin=w*.46;
    if(Number.isFinite(batteryVoltage)){
      ctx.textAlign='left';ctx.fillText('BAT '+batteryVoltage.toFixed(1)+' V',-margin,top);
    }
    if(Number.isFinite(baseStationRssi)){
      ctx.textAlign='right';ctx.fillText('RSSI '+Math.round(baseStationRssi)+' dBm',margin,top);
    }
    ctx.textAlign='center';
    const verticalRate=Number.isFinite(vertical)?vertical.toFixed(1):null;
    const status=[verticalRate===null?'':'V/S '+verticalRate+' m/s',mode].filter(Boolean).join(' · ');
    if(status)ctx.fillText(status,0,h*.36,w*.92);
    const description=(sub?'Piccard Sub':'Drone')+' heading '+Math.round(heading)%360+' degrees true, '+(sub?'depth ':'altitude ')+level.toFixed(1)+' metres, speed '+speed.toFixed(1)+' metres per second'+(mode?', mode '+mode:'')+
      (verticalRate===null?'':', vertical speed '+verticalRate+' metres per second')+
      (Number.isFinite(batteryVoltage)?', battery '+batteryVoltage.toFixed(1)+' volts':'')+
      (Number.isFinite(baseStationRssi)?', base station RSSI '+Math.round(baseStationRssi)+' dBm':'')+
      (target?', '+target.label+' bearing '+target.bearing+', '+Math.round(target.range)+' metres':'');
    if(canvas.getAttribute('aria-label')!==description)canvas.setAttribute('aria-label',description);
  };
}
