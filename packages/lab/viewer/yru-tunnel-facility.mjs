import {
  Layout, Workshop as W, Structure as S, Parts as P,
  Frame, Support, Vane, Ring, Blade, Guard, Cell, Screen,
} from './generated/yru-geometry.mjs';

export const tunnelLayout=Layout;
const sides=[-1,1];
const point=({x,y,z})=>[x,y,z];

export function surfaceGrid(rows,columns,sample){
  const positions=[],triangles=[];
  for(let row=0;row<rows;row++)for(let col=0;col<columns;col++){
    const next=positions.length,prev=next-columns;
    positions.push(sample(row,col));
    if(row&&col)triangles.push([prev-1,prev,next],[prev-1,next,next-1]);
  }
  return [positions,triangles];
}

function quad(vertices,faces,points){
  const i=vertices.length;
  vertices.push(...points);
  faces.push([i,i+1,i+2],[i,i+2,i+3]);
}

export function buildTunnelShell(t,emit){
  const f=Frame({...t,...Layout});
  const box=([name,finish,group],at,size,tilt=0)=>emit.box(name,at,size,finish,0,group,tilt);
  const tube=([name,finish,group],a,b,radius)=>emit.tube(name,a,b,radius,finish,group);
  const surface=([name,finish,group],points,faces)=>emit.surface(name,points,faces,finish,group);
  box(P.slab,[f.slabX,0,f.slabZ],W.slab);
  box(P.deck,[f.deckX,0,f.deckBottom/2],[f.deckLength,Layout.deckWidth,Layout.deckHeight]);
  box(P.approach,[f.approachX,0,f.floorZ],[Layout.approachLength,t.width,f.floorDepth]);
  box(P.canopy,[f.canopyX,0,f.roofZ],[f.canopyLength,f.roofWidth,f.roofDepth]);
  box(P.ceiling,[f.approachX,0,f.roofZ],[Layout.approachLength,f.ceilingWidth,f.roofDepth]);
  box(P.fascia,[t.roofEnd,0,f.fasciaZ],[f.fasciaDepth,f.fasciaWidth,f.fasciaHeight]);
  box(P.step,[f.stepX,f.stepY,f.stepZ],W.step);
  surface(P.sign,[[f.signX,f.signY,f.signBottom],[f.signX,-f.signY,f.signBottom],
    [f.signX,-f.signY,f.signTop],[f.signX,f.signY,f.signTop]],[[0,2,1],[0,3,2]]);
  for(const side of sides){
    const frame={...f,side,height:t.height,deckWidth:Layout.deckWidth,approachLength:Layout.approachLength,count:W.uprights};
    const s=Support({...frame,index:0,fraction:0});
    box(P.lining,[f.approachX,s.liningY,t.height/2],[Layout.approachLength,S.lining,t.height]);
    const [z,width,depth]=S.baseRail;
    box(P.rail,[f.approachX,s.railY,z],[Layout.approachLength,width,depth]);
    for(let index=0;index<W.uprights;index++){
      const {uprightX}=Support({...frame,index,fraction:0});
      box(P.upright,[uprightX,s.uprightY,s.uprightZ],[...S.upright,s.uprightHeight]);
    }
    box(P.girder,[f.canopyX,s.postY,s.girderZ],[f.canopyLength,...S.girder]);
    for(const x of [f.rearPost,f.canopyX,f.frontPost]){
      box(P.column,[x,s.postY,f.roofTop/2],[...S.post,f.roofTop]);
      box(P.foot,[x,s.postY,S.footZ],W.postFoot);
    }
    box(P.brace,[f.frontPost,s.braceY,s.braceZ],[...S.brace,s.braceLength],s.tilt);
    box(P.braceFoot,[f.frontPost,s.footY,s.plateZ],W.braceFoot);
    for(const fraction of W.ties){
      const tie=Support({...frame,index:0,fraction});
      box(P.tie,[f.frontPost,tie.tieY,tie.tieZ],[S.tie[0],tie.tieLength,S.tie[1]]);
    }
  }
  for(const x of [f.rearPost,...W.crossmembers,f.frontPost])
    box(P.timber,[x,0,f.memberZ],[S.cross[0],f.memberWidth,S.cross[1]]);
  const {width,height,sidewallEnd}=t;
  for(let vane=0;vane<W.vanes;vane++){
    surface(P.vane,...surfaceGrid(W.vaneRows+1,W.vaneSteps+1,(row,col)=>point(Vane({
      width,height,sidewallEnd,vane,vanes:W.vanes,row,rows:W.vaneRows,col,steps:W.vaneSteps}))));
  }
  for(const z of W.railHeight)box(P.profile,[f.profileX,0,z],[S.bar[0],f.profileWidth,S.bar[1]]);
  for(const z of W.cableHeight)tube(P.cable,[f.cableX,-f.halfWidth,z],[f.cableX,f.halfWidth,z],f.cableRadius);
  fans(f,box,tube,surface);
  plenum(t,f,tube,surface);
  screens(t,f,surface);
}

function ringPoint(f,center,offset,radius,index){
  return Ring({face:Layout.fanFace,center,hub:W.hubHeight,offset,radius,index,steps:W.ringSteps,
    backWidth:f.backWidth,backLow:f.backLow,backHigh:f.backHigh});
}

function fans(f,box,tube,surface){
  const face=Layout.fanFace,hub=W.hubHeight;
  for(const center of W.hubs){
    const ring=(part,profile)=>surface(part,...surfaceGrid(profile.length,W.ringSteps+1,
      (row,index)=>point(ringPoint(f,center,...profile[row],index))));
    ring(P.bell,W.bell);
    ring(P.rim,[[S.rimLead,f.radius],[0,f.radius],[0,S.rimRadius]]);
    for(const [x,r] of W.seams)ring(P.seam,[[x-f.seamHalf,r],[x+f.seamHalf,r]]);
    tube(P.hub,[f.hubA,center,hub],[f.hubB,center,hub],f.hubRadius);
    for(let blade=0;blade<W.blades;blade++){
      surface(P.blade,...surfaceGrid(W.blade.length,W.bladeSteps+1,(row,col)=>{
        const [radius,sweep,width,pitch]=W.blade[row];
        return point(Blade({face,center,hub,blade,blades:W.blades,col,steps:W.bladeSteps,radius,sweep,width,pitch}));
      }));
    }
    const positions=[],triangles=[];
    for(const sign of [1,-1]){
      const guard=(index,along,across)=>Guard({face,center,hub,radius:f.radius,sign,index,along,across});
      for(let i=-W.gridHalf;i<=W.gridHalf;i++)
        quad(positions,triangles,W.corners.map(([along,across])=>point(guard(i,along,across))));
      const brace=along=>{
        const {braceX,braceY,braceZ}=guard(0,along,0);
        return [braceX,braceY,braceZ];
      };
      tube(P.diagonal,brace(-1),brace(1),f.guardRadius);
    }
    surface(P.grille,positions,triangles);
  }
  box(P.base,[f.baseX,0,f.baseZ],W.fanBase);
}

function plenum(t,f,tube,surface){
  const face=(part,points)=>surface(part,points,[[0,1,2],[0,2,3]]);
  const {back,backWidth,backLow,backHigh,joinX,halfWidth}=f;
  for(const side of sides){
    face(P.plenum,[[back,side*backWidth,backLow],[joinX,side*halfWidth,0],
      [joinX,side*halfWidth,t.height],[back,side*backWidth,backHigh]]);
    for(const [a,b] of [[backLow,0],[f.stringerA,f.stringerB],[backHigh,t.height]])
      tube(P.stringer,[back,side*f.stringerWidth,a],[joinX,side*f.stringerEnd,b],f.stringerRadius);
  }
  for(const center of W.hubs){
    const points=[],triangles=[];
    for(let i=0;i<=W.ringSteps;i++){
      const {y,z,edgeY,edgeZ}=ringPoint(f,center,0,S.outletRadius,i);
      points.push([back,y,z],[back,edgeY,edgeZ]);
      if(i)triangles.push([2*i-2,2*i-1,2*i],[2*i,2*i-1,2*i+1]);
    }
    surface(P.bulkhead,points,triangles);
  }
  for(const [part,a,b] of [[P.plenumFloor,backLow,0],[P.plenumCeiling,backHigh,t.height]])
    face(part,[[back,-backWidth,a],[back,backWidth,a],[joinX,halfWidth,b],[joinX,-halfWidth,b]]);
}

function screens({width,height},f,surface){
  const points=[],faces=[],count=W.cellSides;
  for(let row=0;row<W.cellRows;row++)for(let col=0;col<W.cellCols;col++){
    const cell=side=>Cell({width,height,row,col,cols:W.cellCols,side,sides:count});
    const first=cell(0);
    if(!first.includeCell)continue;
    const start=points.length;
    const profile=Array.from({length:count},(_,i)=>i?cell(i):first);
    for(const x of [f.inletX,f.outletX])for(const {y,z} of profile)points.push([x,y,z]);
    for(let j=0;j<count;j++){
      const a=start+j,b=start+(j+1)%count;
      faces.push([a,b,b+count],[a,b+count,a+count]);
    }
  }
  surface(P.cells,points,faces);
  const screen=(row,col)=>Screen({width,height,row,rows:W.wireRows,col,cols:W.wireCols});
  for(const offset of W.faceOffset){
    const vertices=[],triangles=[],x=f.outletX+offset;
    for(let row=0;row<=W.wireRows;row++){
      const {z,edgeZ}=screen(row,0);
      quad(vertices,triangles,[[x,-f.halfWidth,z],[x,f.halfWidth,z],[x,f.halfWidth,edgeZ],[x,-f.halfWidth,edgeZ]]);
    }
    for(let col=0;col<=W.wireCols;col++){
      const {y,edgeY}=screen(0,col);
      quad(vertices,triangles,[[x,y,0],[x,edgeY,0],[x,edgeY,height],[x,y,height]]);
    }
    surface(P.screen,vertices,triangles);
  }
}
