// Bind the keeper's house survey to the local frame centred on the front threshold.
import {
  keeperAttic,keeperChimney,keeperColumn,keeperDormer,keeperFloor,keeperHearth,
  keeperLayout,keeperSlab,keeperSpiral,keeperStairs,keeperWall,
} from './generated/scene-projections.mjs';

const plan=keeperLayout();
export const {upstairs,attic,eave,gallery,wallThickness,roofRidge,roofPitch}=plan;
function flight({finish,...parameters}){return {...parameters,end:finish};}
export const stairs=flight(keeperStairs()),atticStairs=flight(keeperAttic());
const {radius,...helical}=keeperSpiral();
export const spiral={...helical,outer:radius};
export const dormer=keeperDormer(),chimney=keeperChimney();

export function fireplaceSites(depth){
  return [keeperHearth(depth,0),keeperHearth(depth,1)];
}

function panels(depth,level,length){
  return Array.from({length},(_,i)=>{
    const {west,east,south,north}=keeperSlab(depth,level,i);
    return [west,east,south,north];
  });
}
export const houseSlabs=depth=>panels(depth,0,4);
export const atticSlabs=depth=>panels(depth,1,4);
export const mainRoofSections=depth=>panels(depth,2,5);

export function stationHeight(s,e,n,z=s.deck,slope){
  const {west,east,back}=s.porch;
  const sample=keeperFloor(e,n,z,...s.tower,s.radius,west,east,back,s.north,s.deck);
  if(!sample.valid)return null;
  if(slope&&sample.setX)slope[0]=sample.gx;
  if(slope&&sample.setY)slope[1]=sample.gy;
  return sample.height;
}

export function wallPacket({x,y,z,hx,hy,hz,yaw}){
  return [x,y,z,hx,hy,hz,yaw];
}

export function roomBounds({porch:{west,east,back},deck,north,tower}){
  const rows=[];
  for(let i=0;i<plan.walls;i++)rows.push(wallPacket(keeperWall(west,east,back,north,deck,...tower,i)));
  for(let i=0;i<=plan.faces;i++)rows.push(wallPacket(keeperColumn(...tower,deck,i)));
  return rows;
}
