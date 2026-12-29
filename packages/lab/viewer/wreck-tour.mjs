// Bind the surveyed polyline to the camera without smoothing across hull walls.
import {wreckAim,wreckSample,wreckSegment,wreckWindow} from './generated/scene-projections.mjs';

export function cabinTour(route){
  const travel=[0];
  for(let i=1;i<route.length;i++){
    travel.push(travel[i-1]+wreckSegment(...route[i-1],...route[i]).length);
  }
  const length=travel.at(-1);
  function sample(s){
    let i=1;while(i<route.length-1&&s>travel[i])i++;
    return wreckSample(s,travel[i-1],travel[i],...route[i-1],...route[i]);
  }
  return {length,pose(camera,s){
    const {behind,ahead,turn}=wreckWindow(s,length);
    const {x,y,z}=sample(s),a=sample(behind),b=sample(ahead);
    const {dx,dy,dz}=wreckAim(a.x,a.y,a.z,b.x,b.y,b.z,turn);
    camera.position.set(x,y,z);
    camera.lookAt(x+dx,y+dy,z+dz);
  }};
}
