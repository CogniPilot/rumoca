import {sheetKnot, sheetMast, sheetRoute} from '../generated/scene-projections.mjs';

// The live rig supplies XYZ rows at increasing heights. Older packs use the nominal mast.
function mast(stations,height,dx=0,dy=0){
  if(!stations)return sheetMast(0,height,0,0,0,0,0,0,dx,dy);
  let i=0;
  while(i+6<stations.length&&height>stations[i+5])i+=3;
  return sheetMast(1,height,stations[i],stations[i+1],stations[i+2],
    stations[i+3],stations[i+4],stations[i+5],dx,dy);
}

export function routeMastSheet(from,to,sag,stations,radius,points,priorSide=0){
  if(stations&&(stations.length<6||stations.length%3))return 0;
  const a=mast(stations,from.z),b=mast(stations,to.z);
  const route=sheetRoute(from.x,from.y,from.z,to.x,to.y,to.z,a.x,a.y,b.x,b.y,
    stations?.[2]??a.bottom,radius,priorSide);
  if(!route.side)return 0;
  const {side,ax,ay,bx,by,clearance,startAngle,sweep,first,arc,last,distance}=route;
  const count=points.length/3;
  for(let i=1;i<count-1;i++){
    const knot=sheetKnot(i,count,from.z,to.z,sag,side,ax,ay,bx,by,clearance,startAngle,sweep,first,arc,last,distance);
    const {x,y}=mast(stations,knot.z,knot.x,knot.y);
    points[3*i]=x;
    points[3*i+1]=y;
    points[3*i+2]=knot.z;
  }
  points[0]=from.x;points[1]=from.y;points[2]=from.z;
  const end=points.length-3;
  points[end]=to.x;points[end+1]=to.y;points[end+2]=to.z;
  return side;
}
