import {forEachHullSectionEdge} from './physics-geometry.mjs';
import {hullLayout, hullStation} from './generated/scene-projections.mjs';

// Bring both representations into the hull frame. Keep the rake of the
// powered hull's supplied vertex rings and the native hydrostatic stations
// of the sailing hulls. A ring is geometry, not another displacement sample.
export function forEachSection(hull,begin,edge,end){
  if(hull.vertices){
    const {vertices,ring}=hull,stride=3*ring;
    for(let start=0;start+stride<=vertices.length;start+=stride){
      begin(undefined);
      for(let i=start;i<start+stride;i+=3){
        const j=i+3===start+stride?start:i+3;
        edge(vertices[i],vertices[i+1],vertices[i+2],vertices[j],vertices[j+1],vertices[j+2]);
      }
      end();
    }
    return;
  }
  const {stations,fractions,separation,volume}=hull;
  const count=stations.length/6;
  const {hulls}=hullLayout(separation);
  for(let side=0;side<hulls;side++)for(let i=0;i<count;i++){
    const wet=volume[count*side+i],k=i*6;
    const {offset,anchor,label}=hullStation(separation,side,stations[k+1],i,count);
    begin(wet);
    forEachHullSectionEdge(stations,fractions,i,offset,(x,a,b,c,d)=>edge(x,a,b,x,c,d));
    end(stations[k],anchor,stations[k+5],label?wet:undefined);
  }
}
