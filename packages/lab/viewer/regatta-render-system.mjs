import {enuEulerQuaternion, poseAt} from './render-system.mjs';

export function raceBuoyPositions(race) {
  if(!race.has('activeBuoys')){
    const [east,north]=race.getMany(['markEast','markNorth']);
    return [[race.get('pinEast'),race.get('pinNorth')],...Array.from(east,(x,i)=>[x,north[i]])];
  }
  const [east,north,count]=race.getMany(['buoyEast','buoyNorth','activeBuoys']);
  return Array.from(east.slice(0,count),(x,i)=>[x,north[i]]);
}

// Rebuilt Ocean FMUs publish the resolved course directly. Archived FMUs
// expose either local entity rows or the older position and attitude fields.
export function courseRenderFrame(race) {
  const ids=race.has('render.id')?race.get('render.id'):null;
  const poses=race.has('render.pose')?race.get('render.pose'):null;
  const meshes=race.has('render.meshId')?race.get('render.meshId'):null;
  const count=race.has('activeBuoys')?race.get('activeBuoys'):3;
  const fleet=race.has('useFleetCourse')&&race.get('useFleetCourse')>.5;
  const external=race.has('externalCourse')&&race.get('externalCourse')>.5;
  const launchIndex=ids?ids.length-2:-1;
  if(ids&&poses&&(meshes?.[launchIndex]>0||!fleet&&!external)){
    return {
      marks:Array.from({length:count},(_,i)=>({id:ids[i],mesh:meshes?.[i]||2,...poseAt(poses,i)})),
      launch:{id:ids[launchIndex],mesh:meshes?.[launchIndex]||3,...poseAt(poses,launchIndex)},
    };
  }
  const markPose=race.get('markPose'),[x,y,z,yaw,roll,pitch]=race.get('deckState');
  return {
    marks:raceBuoyPositions(race).map(([e,n],i)=>({id:ids?.[i]??i+1,mesh:2,r:[e,n,markPose[3*i]],
      q:enuEulerQuaternion(markPose[3*i+1],-markPose[3*i+2],0)})),
    launch:{id:ids?.[launchIndex]??count+1,mesh:3,r:[x,y,z],q:enuEulerQuaternion(roll,-pitch,yaw)},
  };
}
