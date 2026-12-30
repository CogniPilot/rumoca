import {swimmerKinds as wakeKinds} from './swimmer-bindings.mjs';
// Modified by Rumoca for shared swimmer sampling and hull loads.
import {loadInstance} from './fmi3/instance.mjs';

import {
  swimmerLayout,swimmerCell,swimmerHeight,swimmerTexel,swimmerBlend,swimmerTrace,
  swimmerWakeFrame,swimmerWakeRegion,swimmerWakeRange,swimmerWakePanel,swimmerWakeAxes,swimmerWakeSlope
} from './generated/scene-projections.mjs';

export const greatWhiteLength=swimmerLayout.sharkLength;
const n=swimmerLayout.size,count=n*n;
function probe({region,field},x,y){
  if(!field||!region.z)return 0;
  const {column,row,dx,dy,gain}=swimmerCell(x,y,region.x,region.y,region.z,n);
  if(!gain)return 0;
  const k=n*row+column;
  return swimmerHeight(field[k],field[k+1],field[k+n],field[k+n+1],dx,dy,gain).height;
}
const blend=(previous,current,a)=>swimmerBlend(previous,current,a).value;

// Each fixed-time field keeps its own world origin as the solver recentres.
// The mesh and the water are presented at the same point between harbor packets.
export function wildlifeWater(T,uniforms,load=loadInstance,halfFloat=false){
  // A signed byte over a metre quantizes the little fin ridge in 3.9 mm
  // increments. Half floats preserve its submillimetre profile on WebGL 2.
  const pixels=halfFloat?new Uint16Array(16*count):new Uint8Array(16*count);
  const texture=new T.DataTexture(pixels,n,4*n,T.RGBAFormat,halfFloat?T.HalfFloatType:T.UnsignedByteType);
  uniforms.swimmerHalfFloat={value:Number(halfFloat)};
  texture.minFilter=texture.magFilter=T.LinearFilter;
  uniforms.swimmerWater={value:texture};
  const mix=new T.Vector2(1,1),fin=new T.Vector4();
  uniforms.swimmerFin={value:fin};
  uniforms.swimmerBlend={value:mix};
  const patches=swimmerLayout.cell.map((cell,i)=>{
    const key=wakeKinds[i]+'Patch';
    const frames=[0,1].map(slot=>({region:new T.Vector4(0,0,0,2*i+slot),field:null}));
    const patch={cell,previous:frames[0],current:frames[1],key};
    uniforms[key]={value:patch.current.region};
    uniforms[key+'Previous']={value:patch.previous.region};
    return patch;
  });
  function clear(){
    fin.set(0,0,0,0);
    for(const p of patches){
      p.stamp=undefined;
      for(const f of [p.current,p.previous]){f.region.z=0;f.field=f.height=null;f.inspection=null;}
    }
  }
  function sample(i,time,sources,impact,id,blend){
    const p=patches[i],m=p.model;
    mix.setComponent(i,blend);
    if(!m){
      p.loading??=load('SwimmerWake',{cell:p.cell}).then(model=>{p.model=model;}).catch(console.error);
      return;
    }
    if(time===p.stamp&&id===p.id)return;
    // The sixth displacement source follows the dorsal fin.
    const x=sources[25],y=sources[26];
    const {restart,deltaX,deltaY}=swimmerWakeFrame(p.stamp??time,time,Number(id===p.id),
      x,y,p.finX??x,p.finY??y);
    if(restart){
      p.current.region.z=0;
      p.current.inspection=null;
    }
    if(i===1){
      fin.set(x,y,deltaX,deltaY);p.finX=x;p.finY=y;
    }
    m.set('restart',restart);m.set('clock',time);m.set('sources',sources);m.set('impact',impact);
    m.advance(swimmerLayout.interval);p.stamp=time;p.id=id;
    [p.previous,p.current]=[p.current,p.previous];
    const {current,previous}=p;
    uniforms[p.key].value=current.region;
    uniforms[p.key+'Previous'].value=previous.region;
    const [center,active]=m.getMany(['center','active']);
    const {east,north,width}=swimmerWakeRegion(center[0],center[1],n,p.cell,active);
    current.region.set(center[0],center[1],width,current.region.w);
    current.inspection=null;
    if(!active)return;
    // Each ping-pong slot owns its storage across solver calls. Copy from
    // Wasm directly without allocating and boxing 12,288 numbers per sample.
    const field=current.field??=new Float64Array(3*count);
    m.get('field',field);
    current.inspection={id,kind:wakeKinds[i],stamp:time,values:current.height??=field.subarray(0,count),
      sources:Float64Array.from(sources),east,north,
      length:width,size:n,stride:2,bounded:true,heightAt:heightReaders[i]};
    for(let k=0;k<count;k++){
      const out=4*(current.region.w*count+k);
      const horizontal=k%n>0&&k%n<n-1,vertical=k>=n&&k<count-n;
      const {elevation,coverage,dx,dy}=swimmerTexel(field[k],field[2*count+k],
        horizontal?field[k-1]:0,horizontal?field[k+1]:0,vertical?field[k-n]:0,vertical?field[k+n]:0,
        p.cell,Number(halfFloat));
      pixels[out]=halfFloat?T.DataUtils.toHalfFloat(elevation):elevation;
      pixels[out+1]=halfFloat?T.DataUtils.toHalfFloat(coverage):coverage;
      pixels[out+2]=halfFloat?T.DataUtils.toHalfFloat(dx):dx;
      pixels[out+3]=halfFloat?T.DataUtils.toHalfFloat(dy):dy;
    }
    texture.needsUpdate=true;
  }
  function patchElevation(i,x,y){
    const p=patches[i],a=mix.getComponent(i);
    if(!p.previous.region.z&&!p.current.region.z)return 0;
    const trace=i===1?swimmerTrace(x,y,fin.x,fin.y,fin.z,fin.w,a):null;
    const before=a<1?probe(p.previous,trace?.oldEast??x,trace?.oldNorth??y):0;
    const after=a>0?probe(p.current,trace?.newEast??x,trace?.newNorth??y):0;
    return blend(before,after,a);
  }
  const heightReaders=patches.map((_,i)=>(x,y)=>patchElevation(i,x,y));
  function inspection(kind,id){
    const i=wakeKinds.indexOf(kind),p=patches[i];
    if(!p)return null;
    if(p.id!==id)return null;
    const a=mix.getComponent(i),current=p.current.inspection,previous=p.previous.inspection;
    if(current?.id!==id)return a<1&&previous?.id===id?previous:null;
    if(a>=1||previous?.id!==id)return current;
    // Solver patches recenter in whole cells. Present both the grid anchor and
    // its source markers between packet centers, just like the visible wake.
    const sources=p.inspectionSources??=new Float64Array(current.sources.length);
    for(let k=0;k<sources.length;k++)sources[k]=blend(previous.sources[k],current.sources[k],a);
    return {...current,sources,east:blend(previous.east,current.east,a),
      north:blend(previous.north,current.north,a)};
  }
  function elevation(x,y){
    let z=0;
    for(let i=0;i<patches.length;i++)z+=patchElevation(i,x,y);
    return z;
  }
  function inspections(){
    return patches.flatMap(({current,previous},i)=>{
      const visible=current.inspection??(mix.getComponent(i)<1?previous.inspection:null);
      return visible?[visible]:[];
    });
  }
  const loads=new Float64Array(15);
  function hullWater(x,y,yaw,{stripEast,stripNorth,stations,separation,heel,pitch}){
    loads.fill(0);
    const near=({region:r})=>swimmerWakeRange(x,y,r.x,r.y,r.z).nearHull;
    if(!patches.some(p=>near(p.current)||near(p.previous)))return loads;
    // The cruiser supplies the actual strip locations. Sailing panels use
    // the current station table, including any per-vehicle overrides.
    if(stripEast&&stripNorth){
      for(let k=0;k<12;k++)loads[k]=elevation(stripEast[k],stripNorth[k]);
    }else if(stations){
      for(let h=0;h<2;h++)for(let j=0;j<6;j++){
        const point=swimmerWakePanel(x,y,yaw,heel,pitch,separation,h,stations[j],stations[j+1]);
        loads[6*h+j]=elevation(point.x,point.y);
      }
    }
    const p=swimmerWakeAxes(x,y,yaw);
    const slope=swimmerWakeSlope(elevation(p.bowX,p.bowY),elevation(p.sternX,p.sternY),
      elevation(p.portX,p.portY),elevation(p.starboardX,p.starboardY));
    loads[12]=elevation(x,y);
    loads[13]=slope.forward;
    loads[14]=slope.left;
    return loads;
  }
  return {sample,clear,elevation,hullWater,inspection,inspections};
}
