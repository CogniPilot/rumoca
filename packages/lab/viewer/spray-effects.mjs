import {loadInstance} from './fmi3/instance.mjs';
import {emitDrop} from './planing-spray.mjs';
import {surfaceSpray,waterStreaks} from './water-spray.mjs';

import {MistVertexStage,MistFragmentStage,CurtainVertexStage,CurtainFragmentStage,curtainPoint} from './generated/earth-materials.mjs';

export function mistCloud(T,scene,name,n,color){
  const geo=new T.BufferGeometry(),buffer=new T.InterleavedBuffer(new Float32Array(n*5),5).setUsage(T.DynamicDrawUsage);
  geo.setAttribute('position',new T.InterleavedBufferAttribute(buffer,3,0));
  geo.setAttribute('sprite',new T.InterleavedBufferAttribute(buffer,2,3));
  const material=new T.ShaderMaterial({transparent:true,depthWrite:false,
    uniforms:{pixels:{value:600},tint:{value:new T.Color(color)}},
    vertexShader:MistVertexStage,fragmentShader:MistFragmentStage});
  const mesh=new T.Points(geo,material);mesh.name=name;mesh.frustumCulled=false;scene.add(mesh);mesh.visible=false;
  return {mesh,update(values){buffer.array.set(values);buffer.needsUpdate=true;material.uniforms.pixels.value=innerHeight;},
    dispose(){mesh.removeFromParent();geo.dispose();material.dispose();}};
}

function impactCurtain(T,scene,{settings,curtainUV}){
  const {curtainColumns:n,curtainRows:rows,curtainName}=settings;
  const geo=new T.BufferGeometry(),xyz=new T.BufferAttribute(new Float32Array(n*rows*3),3).setUsage(T.DynamicDrawUsage);
  const coverage=new T.BufferAttribute(new Float32Array(n*rows),1).setUsage(T.DynamicDrawUsage),indices=[],uv=[];
  for(let i=0;i<n;i++)for(let j=0;j<rows;j++){
    const {u,v}=curtainUV({column:i,row:j,columns:n,rows});
    uv.push(u,v);
    if(i&&j){const k=i*rows+j;indices.push(k-rows-1,k-1,k,k-rows-1,k,k-rows);}
  }
  geo.setIndex(indices);geo.setAttribute('uv',new T.Float32BufferAttribute(uv,2));geo.setAttribute('position',xyz);geo.setAttribute('coverage',coverage);
  const material=new T.ShaderMaterial({transparent:true,depthWrite:false,side:T.DoubleSide,uniforms:{age:{value:0}},
    vertexShader:CurtainVertexStage,fragmentShader:CurtainFragmentStage});
  const mesh=new T.Mesh(geo,material);mesh.name=curtainName;mesh.visible=false;mesh.frustumCulled=false;scene.add(mesh);
  return {mesh,update(values,t){
    material.uniforms.age.value=t;
    for(let i=0;i<n;i++)for(let j=0;j<rows;j++){
      const k=i*rows+j;
      const point=curtainPoint(values[4*i],values[4*i+1],values[4*i+2],uv[2*k+1]);
      xyz.setXYZ(k,point.east,point.north,point.up);
      coverage.setX(k,values[4*i+3]);
    }
    xyz.needsUpdate=coverage.needsUpdate=true;
  },dispose(){mesh.removeFromParent();geo.dispose();material.dispose();}};
}

// The host follows deformed edge vertices, samples the live surface and retains
// the previous projection outputs independently for each instance.
export function sprayEffects(T,scene,surface,playSound,{settings:channels,presentation}){
  const {settings:s,edgeContact,slapSound,wakeSection,impactDrop,effectFrame}=presentation;
  const plume=mistCloud(T,scene,s.plumeName,s.plumeCount,s.plumeColor);
  const bubbles=mistCloud(T,scene,s.bubblesName,s.bubblesCount,s.bubblesColor);
  const curtain=impactCurtain(T,scene,presentation),spray=waterStreaks(T,scene,s.sprayName,s.sprayCount);
  const runoff=surfaceSpray(T,scene,s.runoffName,s.runoffCount,surface),areas=new Float64Array(s.runoffCount);
  const contact=new T.Vector3(),origin=curtain.mesh.position;
  let model,impactStamp,last,slap;
  loadInstance(s.sprayModel,{}).then(m=>{model=m;}).catch(console.error);
  function sampleEdge(frame,now,entrySpeed,age,speed,heading){
    const a=runoff.positions[s.leftEdge],b=runoff.positions[s.rightEdge];
    const {east,north,up}=edgeContact({x1:a.x,y1:a.y,z1:a.z,x2:b.x,y2:b.y,z2:b.z});
    const water=surface(east,north);
    slap=slapSound({now,previous:last??now,up,water,priorClearance:slap?.clearance??0,
      armed:slap?.nextArmed??0,quietUntil:slap?.nextQuietUntil??now,entrySpeed,age});
    if(slap.gain)playSound?.(s.slapEvent,contact.set(east,north,water),slap.gain);
    const start=channels.wakeColumn+s.firstSection*s.wakeStride;
    for(let i=s.edgeCount,k=start;i<s.runoffCount;i++,k+=s.wakeStride){
      runoff.positions[i].set(frame[k],frame[k+1],frame[s.surfaceChannel]);
      areas[i]=wakeSection({displacement:frame[k+2],fraction:frame[k+4]}).area;
    }
    runoff.sample(now,areas,speed,heading,s.edgeCount);
  }
  function burst(now,stamp,heading){
    impactStamp=stamp;curtain.mesh.rotation.z=heading;spray.clear();
    const launch=model.get('droplets'),{x,y,z}=origin;
    for(let index=0,k=0;k<launch.length;index++,k+=6){
      emitDrop(spray,impactDrop({stamp,x,y,z,heading,index,dx:launch[k],dy:launch[k+1],
        vx:launch[k+2],vy:launch[k+3],vz:launch[k+4],delayTime:launch[k+5]}));
    }
    spray.draw(now);
  }
  function update(frame,now,actor,wind){
    const stamp=frame[s.impactChannel],entrySpeed=frame[s.impactChannel+4],breathAge=frame[s.breathChannel];
    const heading=frame[channels.yawColumn],speed=frame[channels.surgeColumn],socket=plume.mesh.position;
    actor.socket.getWorldPosition(socket);
    const effect=effectFrame({now,previous:last??now,hasPrevious:Number(last!==undefined),
      stamp,entrySpeed,breathAge,socketUp:socket.z,water:surface(socket.x,socket.y),speed,heading});
    plume.mesh.visible=Boolean(effect.plume);
    bubbles.mesh.visible=Boolean(effect.bubbles);
    curtain.mesh.visible=Boolean(effect.curtain);
    if(effect.rewind){impactStamp=undefined;spray.clear();runoff.clear();}
    spray.draw(now);runoff.draw(now);
    if(!effect.refresh)return;
    actor.edgePoints(runoff.positions);
    sampleEdge(frame,now,entrySpeed,effect.age,speed,heading);
    last=now;
    if(!model||(!effect.plume&&!effect.bubbles))return;
    model.set('breathAge',breathAge);model.set('impactAge',effect.age);model.set('impactSpeed',entrySpeed);
    model.set('wind',wind);model.set('swimVelocity',[effect.ve,effect.vn]);
    if(effect.plume)plume.update(model.get('plume'));
    if(!effect.bubbles)return;
    origin.fromArray(frame,s.impactChannel+1);
    if(stamp!==impactStamp)burst(now,stamp,heading);
    bubbles.mesh.position.copy(origin);bubbles.mesh.rotation.copy(curtain.mesh.rotation);
    if(effect.curtain)curtain.update(model.get('curtain'),effect.age);
    bubbles.update(model.get('bubbles'));
  }
  return {update,dispose(){for(const effect of [plume,bubbles,curtain,spray,runoff])effect.dispose();}};
}
