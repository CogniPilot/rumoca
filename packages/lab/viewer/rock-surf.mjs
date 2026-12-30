import {CoastalStages} from './generated/earth-materials.mjs';
import {waterStreaks} from './water-spray.mjs';
import {emitDrop} from './planing-spray.mjs';
import {
  rockLayout,rockFrame,rockBoulder,rockFace,rockWaterline,
  rockImpact,rockTrace,rockAdvect,rockStrip,rockDrop
} from './generated/scene-projections.mjs';

const {sides,count,capacity}=rockLayout();

function boulder({elements:m},[east,north]){
  const section=rockBoulder(m[0],m[1],m[2],m[4],m[5],m[6],m[8],m[9],m[10],m[12],m[13],m[14],east,north);
  return {...section,foam:new Float32Array(count),level:0,rise:0,carry:0};
}

const {rockVertex:vertex,rockFragment:fragment}=CoastalStages;

function foamStrip(T,ocean,capacity){
  const geo=new T.BufferGeometry(),indices=[];
  for(let j=0;j<capacity;j++)for(let i=0;i<count;i++){
    const k=2*(j*count+i),l=2*(j*count+(i+1)%count);
    indices.push(k,k+1,l,l,k+1,l+1);
  }
  for(const [key,n] of [['position',3],['froth',2]]){
    const values=new Float32Array(2*capacity*count*n);
    geo.setAttribute(key,new T.BufferAttribute(values,n).setUsage(T.DynamicDrawUsage));
  }
  geo.setIndex(indices);
  const mesh=new T.Mesh(geo,new T.ShaderMaterial({uniforms:ocean.U,transparent:true,depthWrite:false,
    vertexShader:ocean.heightShader+vertex,fragmentShader:fragment}));
  mesh.name='Boulder wash';
  mesh.frustumCulled=false;
  mesh.visible=false;
  return mesh;
}

// Write from the lee towards the impact face so both flanks still read the previous frame.
function wash(f,{travel,decay,front}){
  for(let i=sides;i>0;i--){
    const {a,b,mix}=rockTrace(i,travel);
    const {port,starboard}=rockAdvect(f[a],f[a+1],f[b],f[count-a-1],mix,decay);
    f[i]=port;
    if(i<sides)f[count-i]=starboard;
  }
  f[0]=front;
}

function writeStrip({position,froth},start,r,{centerX,centerY,scale},angle,wet){
  for(let i=0;i<count;i++){
    const {nearX,nearY,farX,farY,foam}=rockStrip(centerX,centerY,r.ax,r.ay,r.bx,r.by,angle,scale,i,wet,r.foam[i]);
    const k=start+2*i;
    position.setXYZ(k,nearX,nearY,0);
    position.setXYZ(k+1,farX,farY,0);
    froth.setXY(k,0,foam);
    froth.setXY(k+1,1,foam);
  }
}

function splash(drops,wind,r,{centerX,centerY,scale},angle,{count,speed},time,dt){
  for(let i=0;i<count;i++){
    emitDrop(drops,rockDrop(centerX,centerY,r.ax,r.ay,r.bx,r.by,angle,scale,speed,wind.x,wind.y,
      r.level,time,dt,i,count,Math.random(),Math.random(),Math.random(),Math.random(),Math.random()));
  }
}

export function rockSurf(T,terrain,ocean){
  const rocks=terrain.rocks.map(pose=>boulder(pose,terrain.center));
  const {water,U,sampleSurface,sampleWind}=ocean,wind=new T.Vector2();
  const mesh=foamStrip(T,ocean,rocks.length),geo=mesh.geometry;
  water.add(mesh);
  const drops=waterStreaks(T,water,'Rock spray',capacity,true,{sunDir:U.sunDir,storm:U.storm});
  let previous;
  function update(visible,detail,eye){
    const time=U.tm.value;
    const frame=rockFrame(+visible,detail,time,previous??time,+(previous!==undefined));
    if(frame.reset){previous=undefined;mesh.visible=false;}
    if(frame.clearDrops)drops.clear();
    if(!frame.advance)return;
    previous=time;
    const tide=U.tide.value,s=U.swell.value,origin=U.swellCenter.value;
    let active=0;
    for(const r of rocks){
      if(frame.reset){r.foam.fill(0);r.carry=0;}
      const face=rockFace(r.x,r.y,r.ax,r.ay,r.bx,r.by,s.z,s.w);
      const level=sampleSurface(face.east,face.north,true);
      const line=rockWaterline(level,r.level,r.rise,frame.dt,r.x,r.y,r.z,r.h,r.sx,r.sy,
        face.dx,face.dy,terrain.center[0],terrain.center[1]);
      r.rise=line.rise;
      r.level=level;
      if(!line.active){r.foam.fill(0);continue;}
      const impact=rockImpact(level,tide,terrain.height(line.u,line.v),line.immersion,r.rise,line.radius,
        line.px,line.py,origin.x,origin.y,s.y,s.z,s.w,frame.dt,detail,eye.x,eye.y,eye.z,r.carry,r.foam[0]);
      r.carry=impact.remainder;
      wash(r.foam,impact);
      if(!impact.wet)continue;
      writeStrip(geo.attributes,active++*2*count,r,line,face.angle,impact.wet);
      if(impact.count)splash(drops,sampleWind(line.px,line.py,wind),r,line,face.angle,impact,time,frame.dt);
    }
    mesh.visible=active>0;
    geo.setDrawRange(0,6*count*active);
    geo.attributes.position.needsUpdate=geo.attributes.froth.needsUpdate=true;
    if(frame.drawDrops)drops.draw(time);
  }
  function dispose(){mesh.removeFromParent();geo.dispose();mesh.material.dispose();drops.dispose();}
  return {update,dispose};
}
