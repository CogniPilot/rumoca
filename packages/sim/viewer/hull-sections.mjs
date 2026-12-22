import {forEachHullSectionEdge} from './physics-geometry.mjs';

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
  for(let side=0;side<(separation>0?2:1);side++)for(let i=0;i<count;i++){
    const y=(1-2*side)*separation,wet=volume[count*side+i],k=i*6;
    begin(wet);
    forEachHullSectionEdge(stations,fractions,i,y,(x,a,b,c,d)=>edge(x,a,b,x,c,d));
    end(stations[k],y+stations[k+1],stations[k+5],count<=6||i%2===0?wet:undefined);
  }
}
