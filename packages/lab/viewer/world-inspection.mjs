// SPDX-License-Identifier: Apache-2.0
import {sceneToEnu} from './frames.mjs';
import {InspectionBox,InspectionRegion} from './gui-charts.mjs';

// Use the same ENU rows sent to the physics worker. Retain the nearest
// resident shapes between camera redraws and highlight the solver's page.
export function worldInspection() {
  let source,cell,near=[];
  function resident(rows,position) {
    if(!rows?.length) {
      near=[];
      source=undefined;
      return near;
    }
    const centre=sceneToEnu(position);
    const key=centre.map(Math.floor).join('/');
    if(rows===source && key===cell)return near;
    source=rows;
    cell=key;
    const [eyeEast,eyeNorth,eyeUp]=centre;
    const hits=[];
    let limit=0;
    for(let i=0;i+6<rows.length;i+=7) {
      const info=InspectionRegion({east:rows[i],north:rows[i+1],up:rows[i+2],
        hx:rows[i+3],hy:rows[i+4],hz:rows[i+5],yaw:rows[i+6],eyeEast,eyeNorth,eyeUp});
      if(info.visible)hits.push({i,d:info.squaredDistance});
      limit=info.limit;
    }
    hits.sort((a,b)=>a.d-b.d);
    near=hits.slice(0,limit).map(({i})=>rows.subarray(i,i+7));
    return near;
  }
  function draw(row,color,stroke,edgeLine) {
    const [east,north,up,hx,hy,hz,yaw]=row;
    let line;
    for(let edge=0;!line || edge<line.count;edge++) {
      line=InspectionBox({east,north,up,hx,hy,hz,yaw,edge});
      edgeLine([line.ax,line.ay,line.az,line.bx,line.by,line.bz],color,stroke);
    }
  }
  return (rows,position,active,edgeLine)=>{
    const committed=new Map();
    for(let i=0;i+6<(active?.length??0);i+=7) {
      const row=active.subarray(i,i+7);
      committed.set(row.join(','),row);
    }
    let count=0;
    for(const row of resident(rows,position)) {
      if(committed.has(row.join(',')))continue;
      draw(row,'#64dcef99',1,edgeLine);
      count++;
    }
    for(const row of committed.values())draw(row,'#ffdc69',1.6,edgeLine);
    return {active:committed.size,nearby:count};
  };
}
