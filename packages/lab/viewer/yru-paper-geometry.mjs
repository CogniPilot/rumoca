import {PaperPoint, Equipment, Section} from './generated/yru-geometry.mjs';

export function tunnelPoint([aft,up,transverse],yaw=Equipment.yawDegrees){
  const {x,y,z}=PaperPoint({aft,up,transverse,degrees:yaw,plateTop:Section.plateTop});
  return [x,y,z];
}

export function paperPanels(surfaces,key,yaw=Equipment.yawDegrees){
  const panels=[];
  for(const trim of [key.slice(0,2),key.slice(2)]){
    const sections=surfaces[trim].sections.map(row=>row.map(p=>tunnelPoint(p,yaw)));
    for(let row=1;row<sections.length;row++)for(let col=1;col<sections[row].length;col++){
      const a=sections[row-1],b=sections[row];
      panels.push([a[col-1],a[col],b[col],b[col-1]]);
    }
  }
  return panels;
}
