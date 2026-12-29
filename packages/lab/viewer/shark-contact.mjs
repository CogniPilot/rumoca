// Bind the scanned hulls to the Modelica swimmer frames and halfspace clipper.
import oceanContacts from './ocean-contacts.json' with {type:'json'};
import {hoistFrame,swimmerBounds,swimmerExtent,swimmerJoint,swimmerOverlap,swimmerRelative,swimmerRow,
  swimmerSweep,swimmerVertex,sweepClip,sweepEarlier} from './generated/scene-projections.mjs';
const {pieces,pivots}=oceanContacts;

function jointFrames(actor){
  const angles=actor.joints??[];
  const f=hoistFrame(actor.yaw??0,actor.heel??0,actor.pitch??0);
  const r=[[f.fx,f.px,f.nx],[f.fy,f.py,f.ny],[f.fz,f.pz,f.nz]];
  const frames=[{r,o:[actor.x,actor.y,actor.z]}];
  pivots.forEach((pivot,i)=>{
    const {parent,yaw,pitch}=swimmerJoint(i,angles[i]??0,angles[i-1]??0,Number(angles[i]!=null));
    const base=frames[parent];
    const rows=base.r.map((row,k)=>swimmerRow(...row,base.o[k],...pivot,yaw,pitch));
    frames.push({r:rows.map(p=>[p.u,p.v,p.w]),o:rows.map(p=>p.shift)});
  });
  return frames;
}

export function sharkCollision(actor){
  const frames=jointFrames(actor),velocity=[actor.ve??0,actor.vn??0,actor.vz??0];
  const shape=pieces.map(piece=>{
    const {r,o}=frames[piece.joint],inverse=r[0].map((_,i)=>r.map(row=>row[i]));
    const bounds=r.map((row,k)=>swimmerBounds(...row,o[k],...piece.bounds));
    return {piece,r,o,inverse,bounds};
  });
  function nearby(box,t,dt,visit){
    for(const part of shape){
      if(part.bounds.every(({lo,hi},k)=>swimmerOverlap(velocity[k],t,dt,lo,hi,box[k],box[k+3]).active))visit(part);
    }
  }
  return {
    triangles(box,t,dt,visit){
      nearby(box,t,dt,({piece,r,o})=>{
        const vertices=piece.vertices.map(p=>r.map((row,k)=>swimmerVertex(...row,...p,o[k],velocity[k],t).value));
        for(const [a,b,c] of piece.faces)visit([vertices[a],vertices[b],vertices[c]],velocity);
      });
    },
    sweep(start,end,radius,t,dt){
      const axes=start.map((v,i)=>swimmerSweep(v,end[i],radius));
      const box=[...axes.map(a=>a.lo),...axes.map(a=>a.hi)];
      let best;
      nearby(box,t,dt,({piece,r,o,inverse})=>{
        const local=inverse.map(row=>swimmerRelative(...row,...o,...start,...end,...velocity,t,dt));
        const p=local.map(a=>a.start),d=local.map(a=>a.direction);
        let entry=0,exit=1,gap=-Infinity,normal,penetration;
        for(const plane of piece.planes){
          const clip=sweepClip(p[0],p[1],p[2],d[0],d[1],d[2],...plane,radius,entry,exit,gap);
          if(clip.miss)return;
          if(clip.useNormal)normal=plane;
          penetration=clip.penetration;
          entry=clip.start;exit=clip.finish;gap=clip.deepest;
        }
        if(!best||sweepEarlier(entry,penetration,best.fraction,best.penetration).replace){
          const [x,y,z]=normal;
          const n=r.map(row=>swimmerVertex(...row,x,y,z,0,0,0).value);
          best={fraction:entry,nx:n[0],ny:n[1],nz:n[2],penetration,velocity};
        }
      });
      return best;
    }
  };
}
export const sharkExtents=pieces.reduce((axes,piece)=>{
  const {forward,left,vertical}=swimmerExtent(...axes,...piece.bounds);
  return [forward,left,vertical];
},[0,0,0]);
