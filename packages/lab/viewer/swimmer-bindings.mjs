// Ocean packets reserve one slot for each actor in the shared solver.
import {entityViews} from './generated/scene-projections.mjs';

export const swimmers=Object.values(entityViews)
  .filter(view=>Number.isInteger(view.settings.slot))
  .sort((a,b)=>a.settings.slot-b.settings.slot);
export const swimmerKinds=swimmers.map(({settings})=>settings.kind);
export const actorKinds=[...swimmerKinds,'manta','diver'];

export function swimmerPosition(settings,packet,seed){
  const {poseColumn,restartInput,restartColumn}=settings;
  if(seed?.[restartInput])return seed[restartInput].slice(restartColumn,restartColumn+3);
  return packet?.slice(poseColumn,poseColumn+3)??settings.restart.slice(restartColumn,restartColumn+3);
}

export function jointPose(view,row,offset=view.settings.stateColumn){
  const [torso,tail,feather,leftFin,rightFin]=view.settings.jointChannels;
  return view.motion.articulation({torso:row[offset+torso]??0,tail:row[offset+tail]??0,
    feather:row[offset+feather]??0,leftFin:row[offset+leftFin]??0,rightFin:row[offset+rightFin]??0});
}
export function individualSwimmer(kind){return kind==='manta'||kind==='diver';}
