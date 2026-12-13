// FreeCAD model coordinates in mm to tunnel coordinates in m (+X downwind, +Z up).
export function tunnelPoint([aft,up,transverse],yaw=19){
  const angle=yaw*Math.PI/180,c=Math.cos(angle),s=Math.sin(angle);
  return [(aft*c-transverse*s)/1000,(aft*s+transverse*c)/1000,.6+up/1000];
}

export function paperPanels(surfaces,key,yaw=19){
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
