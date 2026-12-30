import {
  VesselSprayVertexStage,VesselSprayFragmentStage,hullAxes,reentryDrop,sprayInterval,
  sprayBatch,spraySection,parcelBudget,sectionDrop,shoulderPoint,shoulderDrop
} from './generated/earth-materials.mjs';
import {emitDrop} from './planing-spray.mjs';
import {loadInstance} from './fmi3/instance.mjs';

// Each quad represents a small volume of water released at a particular time.
// Its endpoints span a short exposure of a ballistic trajectory in world space.
export function waterStreaks(T,scene,name,capacity,bow=false,light){
  const geometry=new T.InstancedBufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute([-1,0,0,1,0,0,-1,1,0,1,1,0],3));
  geometry.setIndex([0,1,2,2,1,3]);
  function attribute(key,n){
    const a=new T.InstancedBufferAttribute(new Float32Array(n*capacity),n).setUsage(T.DynamicDrawUsage);
    geometry.setAttribute(key,a);return a;
  }
  const origin=attribute('origin',4),launch=attribute('launch',4),water=attribute('water',2);
  const clock={value:0},pixels={value:600};
  const material=new T.ShaderMaterial({defines:bow?{BOW_DROPLETS:1}:{},uniforms:{clock,pixels,...light},transparent:true,depthWrite:false,side:T.DoubleSide,
    vertexShader:VesselSprayVertexStage,fragmentShader:VesselSprayFragmentStage
  });
  const mesh=new T.Mesh(geometry,material);mesh.name=name;mesh.frustumCulled=false;mesh.renderOrder=1;
  mesh.userData.waterSpray=true;
  geometry.instanceCount=0;mesh.visible=false;scene.add(mesh);
  let cursor=0,last=-Infinity,dirty=false;
  function emit(x,y,z,t,vx,vy,vz,r,level,exposure){
    origin.setXYZW(cursor,x,y,z,t);launch.setXYZW(cursor,vx,vy,vz,r);water.setXY(cursor,level,exposure);
    cursor=(cursor+1)%capacity;geometry.instanceCount=Math.min(capacity,geometry.instanceCount+1);
    dirty=true;last=Math.max(last,t);
  }
  function draw(t){clock.value=t;pixels.value=innerHeight;
    mesh.visible=Boolean(sprayBatch(t,last,geometry.instanceCount).visible);
    if(dirty){origin.needsUpdate=launch.needsUpdate=water.needsUpdate=true;dirty=false;}
  }
  function clear(){geometry.instanceCount=0;cursor=0;last=-Infinity;mesh.visible=false;}
  return {mesh,emit,draw,clear,dispose(){mesh.removeFromParent();geometry.dispose();material.dispose();}};
}

export function emitReentrySpray(drops,{x,y,z,time,yaw,eastSpeed,northSpeed,downSpeed,halfBeam,halfLength}){
  const {c,s}=hullAxes(yaw);
  const at=i=>reentryDrop(x,y,z,time,c,s,eastSpeed,northSpeed,downSpeed,halfBeam,halfLength,i);
  const first=at(0);
  emitDrop(drops,first);
  for(let i=1;i<first.count;i++)emitDrop(drops,at(i));
}

export function surfaceSpray(T,scene,name,count,surface,{bow=false,light}={}){
  const drops=waterStreaks(T,scene,name,bow?768:2048,bow,light),positions=Array.from({length:count},()=>new T.Vector3());
  const before=positions.map(p=>p.clone()),wetAt=new Float64Array(count).fill(-Infinity);
  const sections=new Float64Array(80),lastArea=new Float64Array(count),carry=new Float64Array(count);
  const levels=new Float64Array(count);
  let previous,shoulderTime,model,seed=7561;
  loadInstance('SurfaceSpray',{}).then(m=>{model=m;}).catch(console.error);
  function clear(){previous=shoulderTime=undefined;wetAt.fill(-Infinity);carry.fill(0);lastArea.fill(0);drops.clear();}
  // A sampler fills world positions and wetted cross-sections from the solved
  // boat or animal. For runoff, sample actual animated trailing-edge vertices.
  function sample(time,area,speed,heading,edgeCount=0){
    const {dt,reset,sampleNow}=sprayInterval(time,previous??time,0);
    if(reset)clear();
    if(!sampleNow)return;
    if(time===previous)return;
    const {c,s}=hullAxes(heading);
    let active=false;
    for(let i=0;i<count;i++){
      const p=positions[i],k=4*i;
      levels[i]=surface(p.x,p.y);
      const row=spraySection(dt,p.z,levels[i],area[i],lastArea[i],speed,Number(i<edgeCount),time-wetAt[i]);
      if(row.wet)wetAt[i]=time;
      sections[k]=row.wetted;sections[k+1]=row.advance;
      sections[k+2]=row.entry;sections[k+3]=row.emerged;
      active||=row.active;
      lastArea[i]=area[i];
    }
    if(model&&active&&dt>0){
      model.set('sections',sections);
      const release=model.get('release');
      for(let i=0;i<count;i++){
        const p=positions[i],old=before[i],k=i*4,edge=Number(i<edgeCount);
        const budget=parcelBudget(carry[i],dt,release[k],release[k+3],edge,Number(bow),0);
        const n=budget.count;carry[i]=budget.carry;
        for(let j=0;j<n;j++){
          const drop=sectionDrop(old.x,old.y,old.z,p.x,p.y,p.z,previous,dt,c,s,speed,release[k+1],release[k+2],
            levels[i],edge,Number(bow),i,j,n,seed);
          seed=drop.nextSeed;
          if(drop.visible)emitDrop(drops,drop);
        }
      }
    }
    for(let i=0;i<count;i++)before[i].copy(positions[i]);
    previous=time;drops.draw(time);
  }
  function sampleShoulders(time,release,[east,north,c,s]){
    const {dt,reset}=sprayInterval(time,shoulderTime??time,1);
    if(reset)clear();
    if(shoulderTime===time)return;
    for(let i=0;i<count;i++){
      const k=i*6,old=before[i];
      const {east:x,north:y}=shoulderPoint(east,north,c,s,release[k],release[k+1]);
      const budget=parcelBudget(carry[i],dt,release[k+5],0,0,1,1);
      carry[i]=budget.carry;
      for(let j=0;j<budget.count;j++){
        const d=shoulderDrop(old.x,old.y,x,y,c,s,shoulderTime,dt,release[k+2],release[k+3],release[k+4],
          j,budget.count,seed);
        seed=d.nextSeed;
        const level=surface(d.east,d.north,true);
        drops.emit(d.east,d.north,level+d.rise,d.birth,d.ve,d.vn,d.vu,d.radius,level,d.clearance);
      }
      old.set(x,y,0);
    }
    shoulderTime=time;drops.draw(time);
  }
  return {positions,sample,sampleShoulders,draw:drops.draw,points:drops.mesh,clear,dispose:drops.dispose};
}
