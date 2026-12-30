import {buildTunnelShell,surfaceGrid} from './yru-tunnel-facility.mjs';
import {
  Equipment as E, Parts as P, Section, Finishes, Taps, PaperPoint, Platform, Plate, Fixture, Sail, PressureRun, PressureLine,
} from './generated/yru-geometry.mjs';
export {Finishes as finishes,Taps as tapCounts};

const {yaw}=PaperPoint({aft:0,up:0,transverse:0,degrees:E.yawDegrees,plateTop:Section.plateTop});
export const testSection=Object.freeze({...Section,yaw});

function fixture([x,y,z]){
  const {east,north}=Fixture({x,y,yaw});
  return [east,north,z];
}

export function yruFacilityParts(){
  const parts=[];
  const box=(name,at,size,finish,yaw=0,group,tilt=0)=>parts.push({name,at,size:[...size],finish,yaw,group,tilt});
  const tube=(name,start,end,radius,finish,group)=>parts.push({name,start,end,radius,finish,group});
  const surface=(name,positions,triangles,finish,group)=>parts.push({name,positions,triangles,finish,group});
  buildTunnelShell(testSection,{box,tube,surface});
  const mount=([name,finish,group],at,size)=>box(name,fixture(at),size,finish,-yaw,group);
  const [low,base,radius]=E.turntable;
  const stand=Platform({...Section,base,shoe:E.shoe[2],rail:E.rail[2]});
  const plate=(x0,x1,y0,y1)=>{
    const p=Plate({x0,x1,y0,y1});
    mount(P.plate,[p.x,p.y,stand.plateZ],[p.width,p.depth,Section.plateThickness]);
  };
  const {half}=stand,[left,right,bottom,top]=E.slot;
  plate(-half,left,-half,half);plate(right,half,-half,half);
  plate(left,right,-half,bottom);plate(left,right,top,half);
  tube(P.turntable[0],[0,0,low],[0,0,base],radius,P.turntable[1],P.turntable[2]);
  for(const x of E.stations)for(const field of ['pressureCase','pressureLid','pressureManifold']){
    const [y,z,...size]=E[field];
    mount(P[field],[x,y,z],size);
  }
  rig(parts,P.mainsail,E.main,1);
  rig(parts,P.genoa,E.genoa,0);
  for(const y of E.legY){
    mount(P.bearer,[0,y,stand.bearerZ],E.rail);
    for(const x of E.legX){
      mount(P.shoe,[x,y,stand.shoeZ],E.shoe);
      mount(P.leg,[x,y,stand.legZ],[E.leg,E.leg,stand.length]);
    }
  }
  return parts;
}

function rig(parts,[name,finish,group],levels,main){
  function sample(row,column,columns=E.columns){
    const [height,luff,length,depth,angle]=levels[row];
    return Sail({height,luff,length,depth,angle,column,columns});
  }
  const [positions,triangles]=surfaceGrid(levels.length,E.columns,(row,col)=>{
    const {x,y,z}=sample(row,col);
    return fixture([x,y,z]);
  });
  parts.push({name,positions,triangles,finish,group});
  for(const [section,row] of E.taps.entries()){
    const tapePoints=[],tapeFaces=[];
    for(let n=0;n<E.columns;n++){
      const {x,tapeY,tapeLow,tapeHigh}=sample(row,n);
      tapePoints.push(fixture([x,tapeY,tapeLow]),fixture([x,tapeY,tapeHigh]));
      if(n)tapeFaces.push([2*n-2,2*n,2*n+1],[2*n-2,2*n+1,2*n-1]);
    }
    parts.push({name:name+P.mask[0]+(section+1)+' mask',positions:tapePoints,triangles:tapeFaces,
      finish:P.mask[1],group:P.mask[2]});
  }
  const count=Taps[name].reduce((sum,quantity)=>sum+quantity,0);
  for(let run=0;run<count;run++){
    const port=PressureRun({run,count,main,station:E.stations[main]});
    const {x,y,z}=sample(0,port.chord,2);
    const p=PressureLine({...port,main,x,y,z});
    const path=[[x,y,p.firstZ],[p.exitX,p.exitY,p.exitZ],[p.routeX,p.routeY,p.routeZ],
      [p.bendX,p.bendY,p.bendZ],[port.entryX,port.entryY,p.entryZ],[p.lowX,p.lowY,p.lowZ],
      [p.turnX,p.turnY,p.turnZ],[port.endX,port.endY,p.endZ]];
    parts.push({name:name+P.line[0]+(run+1),path:path.map(fixture),radius:E.pipeRadius,finish:P.line[1],group:P.line[2]});
  }
}
