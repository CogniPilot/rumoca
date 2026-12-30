// SPDX-License-Identifier: Apache-2.0
import {courseCatalog,Grid,Lane,FlightPlan,Block,Pickup} from '../../generated/moving-materials.mjs';

const {flights,routes,names,direction}=courseCatalog;
export const {count,boxes}=courseCatalog,grid=Grid({count});
export const title=({label,hand})=>names[label]+direction[hand];

export function variation(base,id,columns=grid.columns) {
  const {flightIndex,routeIndex,...spec}=Lane({
    id,columns,boxCount:boxes.length,flightCount:flights.length,routeCount:routes.length,
    halfRun:base.steps[0][3],halfRise:base.steps[0][5],halfWidth:base.steps[0][4],
    halfDepth:base.landing[3],halfSpan:base.landing[4],baseMass:base.cartonMass,
  });
  const route=routes[routeIndex],plan=FlightPlan({id,baseCount:base.steps.length,
    flight:flights[flightIndex],route,destinationE:base.destination[0]});
  const {n,turns,label,hand}=plan,state={...spec,...plan,route};
  const steps=[],pads=[],solids=[],path=[];
  for(let i=0;i<plan.count;i++){
    const r=Block(state),{dx,dy}=state;
    const row=[r.x,r.y,r.halfZ,r.halfX,r.halfY,r.halfZ,r.yaw];
    solids.push(row);
    (r.isPad?pads:steps).push(row);
    path.push({x:r.x,y:r.y,top:r.top,dx,dy,isPad:!!r.isPad});
    Object.assign(state,{east:r.nextX,north:r.nextY,dx:r.nextDx,dy:r.nextDy,
      corner:r.nextCorner,level:r.nextLevel,pad:r.nextPad,
      westBound:r.west,southBound:r.south,eastBound:r.right,northBound:r.upper});
  }
  const {pickupE,pickupN,yaw}=Pickup({...path.at(-1),depth:spec.depth,
    baseCenter:base.landing[0],baseHalfDepth:base.landing[3],basePickup:base.pickup[0]});
  return {...base,...spec,n,turns,route,label,hand,steps,pads,solids,path,landing:solids.at(-1),
    pickup:[pickupE,pickupN],bounds:[state.westBound,state.southBound,state.eastBound,state.northBound],
    yaw,cartonSize:base.cartonSizes[spec.kind],cartonMass:spec.mass};
}
