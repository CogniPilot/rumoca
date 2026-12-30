import {
  walkingBerth,walkingClosest,walkingEquipment,walkingFall,walkingFootprint,walkingLocal,
  walkingPlane,walkingProbe,walkingRoof,walkingSection,walkingSegment,walkingSupport,
  walkingTaxi,walkingWorld,
} from './generated/scene-projections.mjs';
import {stationHeight} from './station-layout.mjs';
import {islandIndex,rampHeight,rampSolids} from './island-boardwalk.mjs';
// Modified by Rumoca to include the south jetty in the walking surface.
import {pierDecks,pierHeight} from './ocean-pier.mjs';
import {towelRise} from './boardwalk-towel.mjs';

export function boardwalkSurfaceFromLayout(layout,roof){
  const {deckHeight,halfWidth,helipadSpurBounds}=layout,points=JSON.parse(layout.centerline);
  const segments=points.map(([x,y,z=deckHeight],i)=>{
    const [nx,ny,nz=deckHeight]=points[(i+1)%points.length];
    return {x,y,z,...walkingSegment(x,y,z,nx,ny,nz,halfWidth)};
  });
  const normals=layout.deckNormals?JSON.parse(layout.deckNormals):segments.map(({nx,ny})=>[nx,ny]);
  const sections=points.map(([x,y,z=deckHeight],i)=>{
    const {ax,ay,bx,by}=walkingSection(x,y,...normals[i],halfWidth);
    return [[ax,ay,z],[bx,by,z]];
  });
  const wire=[];
  sections.forEach(([left,right],i)=>{
    const [nextLeft,nextRight]=sections[(i+1)%sections.length];
    wire.push(...left,...right,...left,...nextLeft,...right,...nextRight);
  });
  function rectangle(west,east,south,north,z){
    wire.push(west,south,z,east,south,z,east,south,z,east,north,z,east,north,z,west,north,z,west,north,z,west,south,z);
  }
  for(const deck of pierDecks)rectangle(...deck);
  if(helipadSpurBounds)rectangle(...helipadSpurBounds,deckHeight);
  const pad=roof&&walkingRoof(roof.x,roof.y,roof.width,roof.length);
  if(pad)rectangle(pad.west,pad.east,pad.south,pad.north,roof.height);
  const ramp=layout.beachRamp;
  if(ramp)for(const row of rampSolids(ramp.patches)){
    for(const i of [0,9])wire.push(...row.slice(i,i+3),...row.slice(3,6),...row.slice(i,i+3),...row.slice(6,9));
  }
  const planks=islandIndex(ramp?.patches??[],p=>[p.x0,p.y0,p.x1,p.y1]);
  const runs=islandIndex(segments,p=>[p.xMin,p.yMin,p.xMax,p.yMax]);
  function deckAt(x,y,slope,zRef){
    if(slope)slope.fill(0);
    if(layout.station){
      const floor=stationHeight(layout.station,x,y,zRef,slope);
      if(floor!==null)return floor;
    }
    for(const p of planks(x,y)){
      if(walkingFootprint(x,y,p.x0,p.x1,p.y0,p.y1).inside)return rampHeight(p,x,y,slope);
    }
    for(const [west,east,south,north,z] of pierDecks)if(walkingFootprint(x,y,west,east,south,north).inside){
      const level=layout.dock?.level??z;
      return walkingBerth(x).inclined?pierHeight(y,level,slope):level;
    }
    if(pad&&walkingFootprint(x,y,pad.west,pad.east,pad.south,pad.north).inside)return roof.height;
    if(helipadSpurBounds){
      const [west,east,south,north]=helipadSpurBounds;
      if(walkingFootprint(x,y,west,east,south,north).inside)return deckHeight;
    }
    let nearest=Infinity,height=null;
    for(const segment of runs(x,y)){
      if(!walkingFootprint(x,y,segment.xMin,segment.xMax,segment.yMin,segment.yMax).inside)continue;
      const {x:sx,y:sy,z,dx,dy,dz,squared}=segment;
      const hit=walkingClosest(x,y,sx,sy,z,dx,dy,dz,squared,halfWidth,nearest);
      if(hit.hit){
        nearest=hit.distance;
        height=hit.height;
        if(slope){slope[0]=hit.gx;slope[1]=hit.gy;}
      }
    }
    return height;
  }
  function heightAt(x,y,slope,zRef){
    const deck=deckAt(x,y,slope,zRef);
    return deck===null||!layout.towel?deck:deck+towelRise(layout.towel,x,y,slope);
  }
  return {deckHeight,heightAt,centerline:points,sections,ramp,wire,contains:(x,y)=>heightAt(x,y)!==null};
}

export function microduckSurface(walk,ground,site,start,top,localX,localY,localZ,slope){
  const {x,y,z}=walkingProbe(site.x,site.y,start[0],start[1],top,localX,localY,localZ);
  const deck=walk.heightAt(x,y,slope,z);
  const wood=deck!==null&&Boolean(walkingSupport(z,deck,top).wood);
  const worldHeight=wood?deck:ground(x,y,slope);
  return {x,y,height:walkingSupport(z,worldHeight,top).height,worldHeight,wood};
}

export function microduckTipped(up,aboveGround,walking){
  return Boolean(walkingFall(up,aboveGround,+walking,0).tipped);
}
export function microduckHasFallSupport(aboveGround,soleForces){
  return Boolean(walkingFall(1,aboveGround,0,Math.max(0,...(soleForces??[]))).supported);
}

// The upstream sphere calibration only applies to plants with spherical ground contacts.
export function groundParameters(parameters,fittedGround){
  if(!fittedGround)return parameters;
  return Object.fromEntries(Object.entries(parameters).filter(([name])=>
    !/^plant\.\w+Contact\.(k|d|mu|v_eps)$/.test(name)));
}

// Walk and skate FMUs use their own upright starting pose. Register the new
// plant's local frame to the same patch of ground and the outgoing heading.
export function microduckEquipmentFrame(previous, initial, groundHeight) {
  const pose=frame=>[frame.rig[0],frame.rig[1],frame.rig[3],frame.rig[6],frame.time];
  const {yaw,c,s,dx,dy,dt}=walkingEquipment(...pose(previous),...pose(initial));
  function rotate(values,i,j){
    const {x,y}=walkingWorld(c,s,0,0,0,values[i],values[j],0);
    values[i]=x;values[j]=y;
  }
  function toWorld(values,stride,pose=false){
    if(!values)return;
    for(let i=0;i<values.length;i+=stride){
      const point=walkingWorld(c,s,dx,dy,groundHeight,values[i],values[i+1],values[i+2]);
      values[i]=point.x;values[i+1]=point.y;values[i+2]=point.z;
      if(pose)for(let j=i+3;j<i+6;j++)rotate(values,j,j+3);
    }
  }
  function toLocal(values,i,box=false){
    const point=walkingLocal(c,s,dx,dy,groundHeight,values[i],values[i+1],values[i+2],box?values[i+6]:0,yaw);
    values[i]=point.x;values[i+1]=point.y;values[i+2]=point.z;
    if(box)values[i+6]=point.angle;
  }
  return {
    groundHeight,
    pointToLocal(point){toLocal(point,0);},
    vectorToLocal(v){
      const {x,y}=walkingLocal(c,s,0,0,0,v[0],v[1],0,0,0);
      v[0]=x;v[1]=y;
    },
    localPlane(intercept,slope){
      const plane=walkingPlane(c,s,dx,dy,groundHeight,intercept,slope[0],slope[1]);
      slope[0]=plane.x;slope[1]=plane.y;
      return plane.intercept;
    },
    place(frame){
      frame.time+=dt;
      if(frame.grip)for(const i of [0,4])rotate(frame.grip,i,i+1);
      toWorld(frame.rig,12,true);
      toWorld(frame.wheelPose,12,true);
      toWorld(frame.probes,3);
      toWorld(frame.wheelProbe,3);
      toWorld(frame.groundShapes,4);
      toWorld(frame.headGroundWire,3);
      if(frame.selfShapes){
        toWorld(frame.selfShapes,7);
        toWorld(frame.selfShapes.subarray(3),7);
      }
      return frame;
    },
    obstacles(values){
      const local=values.slice();
      const capStart=local.length/2;
      for(let i=0;i<local.length;i+=7){
        if(i<capStart){
          if(!(local[i+3]>0))continue;
          toLocal(local,i,true);
        }else if(local[i+6]>0){
          toLocal(local,i);
          toLocal(local,i+3);
        }
      }
      return local;
    }
  };
}

export function taxiDeckHeight(deck,x,y){
  if(!deck)return;
  const sample=walkingTaxi(x,y,...deck);
  if(sample.inside)return sample.height;
}
