import {hullCorner,hullRim,piccardDuct,piccardSurvey} from './generated/scene-projections.mjs';

const {shapes,ducts,scale,window:port}=piccardSurvey;
export const piccardScale=scale;
export const viewport={center:port.slice(0,3),radius:port[3]};
const basis=[[1,0,0],[0,1,0],[0,0,1]];

function primitive([x,y,z,hx,hy,hz,axis]){
  const body={center:[x,y,z],half:[hx,hy,hz],basis};
  return axis?{...body,kind:'cylinder',axis:axis-1}:{...body,kind:'plate'};
}

export function piccardParts(mounts,axes){
  const parts=shapes.map(primitive);
  if(mounts){
    const measured=mounts.map((mount,i)=>{
      const direction=axes?.[i]??basis[parts[i+1].axis];
      const {x,y,z,hx,hy,hz,axis}=piccardDuct(...mount,direction[2]);
      return primitive([x,y,z,hx,hy,hz,axis]);
    });
    parts.splice(1,ducts,...measured);
  }
  return {parts};
}

export function piccardWireframe({parts}){
  const lines=[];
  for(const {kind,center,half,axis} of parts){
    if(kind==='cylinder'){
      const rim=i=>hullRim(axis+1,i,...center,...half);
      let a=rim(0);
      for(let i=1;i<=a.segments;i++){
        const b=rim(i);
        lines.push(a.ax,a.ay,a.az,b.ax,b.ay,b.az,a.bx,a.by,a.bz,b.bx,b.by,b.bz);
        if(a.rail)lines.push(a.ax,a.ay,a.az,a.bx,a.by,a.bz);
        a=b;
      }
    }else{
      const corner=i=>hullCorner(i,...center,...half);
      const corners=Array.from({length:corner(0).vertices},(_,i)=>corner(i));
      for(const a of corners)for(const j of [a.toX,a.toY,a.toZ]){
        if(j<0)continue;
        const b=corners[j];
        lines.push(a.cx,a.cy,a.cz,b.cx,b.cy,b.cz);
      }
    }
  }
  return lines;
}
