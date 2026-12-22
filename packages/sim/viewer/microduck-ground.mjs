import {stationHeight} from './station-layout.mjs';
import {rampHeight,rampSolids} from './island-boardwalk.mjs';
// Modified by Rumoca to include the south jetty in the walking surface.
import {pierDecks,pierHeight} from './ocean-pier.mjs';
import {towelRise} from './boardwalk-towel.mjs';
export function boardwalkSurfaceFromLayout(layout,roof){
  const {deckHeight,halfWidth,helipadSpurBounds}=layout,points=JSON.parse(layout.centerline);
  const segments=points.map(([x,y,z=deckHeight],i)=>{
    const [nx,ny,nz=deckHeight]=points[(i+1)%points.length],dx=nx-x,dy=ny-y;
    return {x,y,z,dx,dy,dz:nz-z,lengthSquared:dx*dx+dy*dy,
      xMin:Math.min(x,nx)-halfWidth,xMax:Math.max(x,nx)+halfWidth,
      yMin:Math.min(y,ny)-halfWidth,yMax:Math.max(y,ny)+halfWidth};
  });
  const normals=layout.deckNormals?JSON.parse(layout.deckNormals):segments.map(({dx,dy,lengthSquared})=>{
    const length=Math.sqrt(lengthSquared);return [dy/length,-dx/length];
  });
  const sections=points.map(([x,y,z=deckHeight],i)=>{
    const [nx,ny]=normals[i];
    return [-1,1].map(side=>[x+side*halfWidth*nx,y+side*halfWidth*ny,z]);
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
  if(roof)rectangle(roof.x-roof.width/2,roof.x+roof.width/2,roof.y-roof.length/2,roof.y+roof.length/2,roof.height);
  const ramp=layout.beachRamp;
  if(ramp)for(const row of rampSolids(ramp.patches)){
    for(const i of [0,9])wire.push(...row.slice(i,i+3),...row.slice(3,6),...row.slice(i,i+3),...row.slice(6,9));
  }
  function deckAt(x,y,slope,zRef){
    if(slope)slope.fill(0);
    if(layout.station){
      const floor=stationHeight(layout.station,x,y,zRef,slope);
      if(floor!==null)return floor;
    }
    if(ramp)for(const p of ramp.patches){
      if(x>=p.x0&&x<=p.x1&&y>=p.y0&&y<=p.y1)return rampHeight(p,x,y,slope);
    }
    for(const [west,east,south,north,z] of pierDecks)if(x>=west&&x<=east&&y>=south&&y<=north){
      const level=layout.dock?.level??z;
      return Math.abs(x-40)<=1?pierHeight(y,level,slope):level;
    }
    if(roof&&Math.abs(x-roof.x)<=roof.width/2&&Math.abs(y-roof.y)<=roof.length/2)return roof.height;
    if(helipadSpurBounds){
      const [west,east,south,north]=helipadSpurBounds;
      if(x>=west&&x<=east&&y>=south&&y<=north)return deckHeight;
    }
    let nearest=halfWidth*halfWidth,height=null;
    for(const segment of segments){
      if(x<segment.xMin||x>segment.xMax||y<segment.yMin||y>segment.yMax)continue;
      const {x:sx,y:sy,z,dx,dy,dz,lengthSquared}=segment,rx=x-sx,ry=y-sy;
      const u=Math.min(1,Math.max(0,(rx*dx+ry*dy)/lengthSquared)),ex=rx-u*dx,ey=ry-u*dy;
      const d=ex*ex+ey*ey;
      if(d<=nearest){
        nearest=d;height=z+u*dz;
        if(slope){
          const rate=u>0&&u<1?dz/lengthSquared:0;
          slope[0]=rate*dx;slope[1]=rate*dy;
        }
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
  const x=site.x+localX-start[0],y=site.y+localY-start[1];
  const support=walk.heightAt(x,y,slope,top+localZ);
  const elevated=support!==null&&top+localZ>=support-.055;
  const worldHeight=elevated?support:ground(x,y,slope);
  return {x,y,height:worldHeight-top,worldHeight,wood:elevated};
}

export function microduckTipped(up,aboveGround,walking){
  return up<.5||aboveGround<.035&&walking;
}
export function microduckHasFallSupport(aboveGround,soleForces){
  return aboveGround<.16||soleForces.some(load=>load>.5);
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
  const yaw=Math.atan2(previous.rig[6],previous.rig[3])-Math.atan2(initial.rig[6],initial.rig[3]);
  const c=Math.cos(yaw),s=Math.sin(yaw);
  const dx=previous.rig[0]-c*initial.rig[0]+s*initial.rig[1];
  const dy=previous.rig[1]-s*initial.rig[0]-c*initial.rig[1];
  const dt=previous.time-initial.time;
  function toWorld(values,stride,pose=false){
    if(!values)return;
    for(let i=0;i<values.length;i+=stride){
      const x=values[i],y=values[i+1];
      values[i]=dx+c*x-s*y;
      values[i+1]=dy+s*x+c*y;
      values[i+2]+=groundHeight;
      if(pose)for(let j=i+3;j<i+6;j++){
        const a=values[j],b=values[j+3];
        values[j]=c*a-s*b;
        values[j+3]=s*a+c*b;
      }
    }
  }
  function toLocal(values,i){
    const x=values[i]-dx,y=values[i+1]-dy;
    values[i]=c*x+s*y;
    values[i+1]=-s*x+c*y;
    values[i+2]-=groundHeight;
  }
  return {
    groundHeight,
    pointToLocal(point){toLocal(point,0);},
    vectorToLocal(v){const x=v[0],y=v[1];v[0]=c*x+s*y;v[1]=-s*x+c*y;},
    localPlane(intercept,slope){
      // z_world = groundHeight + z_plant and xy_world = translation + R * xy_plant.
      const [gx,gy]=slope;
      slope[0]=c*gx+s*gy;
      slope[1]=-s*gx+c*gy;
      return intercept+gx*dx+gy*dy-groundHeight;
    },
    place(frame){
      frame.time+=dt;
      if(frame.grip)for(const i of [0,4]){const x=frame.grip[i],y=frame.grip[i+1];frame.grip[i]=c*x-s*y;frame.grip[i+1]=s*x+c*y;}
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
          toLocal(local,i);
          local[i+6]-=yaw;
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
  const [cx,cy,cz,yaw,gx,gy]=deck,dx=x-cx,dy=y-cy,c=Math.cos(yaw),s=Math.sin(yaw);
  if(Math.abs(c*dx+s*dy)<=.80&&Math.abs(-s*dx+c*dy)<=.62)return cz+dx*gx+dy*gy;
}
