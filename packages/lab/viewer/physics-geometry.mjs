import {hullEdge,hullGrid,hullLayout} from './generated/scene-projections.mjs';

export const surfaceGridColor='#d8faff';

// Iterate adjacent nodes in the same order in the diagnostic views.
export function forEachGridEdge(columns,rows,edge,diagonals=false){
  for(let i=0;i<columns*rows;i++){
    const {row,column,across,along,diagonal}=hullGrid(columns,rows,i,Number(diagonals));
    if(across>=0)edge(i,across,row);
    if(along>=0)edge(i,along,column);
    if(diagonal>=0)edge(i,diagonal,-1);
  }
}

const {levels}=hullLayout(0);
export function forEachHullSectionEdge(stations,fractions,section,offset,edge){
  const i=6*section,x=stations[i],beam=stations[i+1];
  for(const port of [false,true])for(let level=0;level<levels-1;level++){
    const pair=hullEdge(offset,beam,fractions[level],fractions[level+1]);
    edge(x,port?pair.portA:pair.starboardA,stations[i+2+level],
      port?pair.portB:pair.starboardB,stations[i+3+level]);
  }
  const top=hullEdge(offset,beam,1,1);
  edge(x,top.starboardA,stations[i+5],top.portA,stations[i+5]);
}
