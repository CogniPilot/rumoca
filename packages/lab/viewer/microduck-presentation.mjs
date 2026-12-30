import {StatePresentation} from './fleet-state.mjs';
import {PeerMotionStats,motionStatsEnabled} from './fleet-motion-stats.mjs';
import {addSpawnedModel} from './model-spawn.mjs';

// The MicroDuck adapter owns its model-specific presentation layout. The fleet
// sends only a catalog record and never addresses the fields in its payload.
export const microduckPoseLength = 7 + 15 * 12 + 1 + 4;
const wheelLength = 4 * 12;
const eventBytes = 32;
const replicaTimeout = 2000;
// A 134 ms p95 hosted TURN arrival interval plus one display interval.
const presentationDelay = 150;
export const microduckEffectLimit = 8;
const bytesPerFloat = Float32Array.BYTES_PER_ELEMENT;
const within = value => Number.isFinite(value) && Math.abs(value) <= 1e6;

export function packMicroduckPresentation(pose, wheels, effects) {
  if (pose.length !== microduckPoseLength || effects.length > microduckEffectLimit) return;
  const wheelCount = wheels?.length === wheelLength ? wheelLength : 0;
  const shapeBytes = 4 + (microduckPoseLength + wheelCount) * bytesPerFloat;
  const bytes = new Uint8Array(shapeBytes + effects.length * eventBytes);
  const view = new DataView(bytes.buffer);
  view.setUint8(0, Number(wheelCount > 0));
  view.setUint8(1, effects.length);
  for (let i = 0; i < pose.length; i++) view.setFloat32(4 + i * bytesPerFloat, pose[i], true);
  for (let i = 0; i < wheelCount; i++)
    view.setFloat32(4 + (i + pose.length) * bytesPerFloat, wheels[i], true);
  for (const [i, effect] of effects.entries()) {
    const at = shapeBytes + i * eventBytes;
    view.setUint32(at, effect.id, true);
    view.setFloat64(at + 4, effect.sampledAt, true);
    view.setFloat32(at + 12, effect.x, true);
    view.setFloat32(at + 16, effect.y, true);
    view.setFloat32(at + 20, effect.worldHeight, true);
    view.setFloat32(at + 24, effect.load, true);
    view.setUint8(at + 28, Number(effect.wood));
    view.setUint8(at + 29, Number(effect.kind === 'splash'));
  }
  return bytes;
}

export const microduckPresentationSchema = {
  revision: 1,
  maxBytes: 4 + (microduckPoseLength + wheelLength) * bytesPerFloat + microduckEffectLimit * eventBytes,
  read(bytes, record) {
    if (bytes.length < 4 || bytes[0] > 1 || bytes[1] > microduckEffectLimit || bytes[2] || bytes[3]) return;
    const floats = microduckPoseLength + bytes[0] * wheelLength;
    const shapeBytes = 4 + floats * bytesPerFloat;
    if (bytes.length !== shapeBytes + bytes[1] * eventBytes) return;
    const shape = new Float32Array(floats);
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    for (let i = 0; i < floats; i++) shape[i] = view.getFloat32(4 + i * bytesPerFloat, true);
    const mouth = shape[187];
    const norm = Math.hypot(...shape.subarray(3, 7));
    if (!shape.every(within) || norm < 0.9 || norm > 1.1 || mouth < 0 || mouth > 1) return;

    const effects = [];
    let previousId = 0;
    for (let i = 0; i < bytes[1]; i++) {
      const at = shapeBytes + i * eventBytes;
      const id = view.getUint32(at, true);
      const sampledAt = view.getFloat64(at + 4, true);
      const x = view.getFloat32(at + 12, true), y = view.getFloat32(at + 16, true);
      const worldHeight = view.getFloat32(at + 20, true), load = view.getFloat32(at + 24, true);
      const wood = view.getUint8(at + 28), kind = view.getUint8(at + 29);
      if (id <= previousId || !Number.isFinite(sampledAt) || sampledAt < 0 ||
          (record && (sampledAt > record.sampledAt || record.sampledAt - sampledAt > 2000)) ||
          ![x, y, worldHeight, load].every(within) || load <= 0 || wood > 1 || kind > 1 ||
          (kind === 1 && wood !== 0) || view.getUint16(at + 30, true)) return;
      previousId = id;
      effects.push({id, sampledAt, x, y, worldHeight, load, wood: Boolean(wood), kind: kind ? 'splash' : 'footstep'});
    }
    return {pose: shape.subarray(0, microduckPoseLength),
      wheels: bytes[0] ? shape.subarray(microduckPoseLength) : undefined, effects};
  },
};

// Both the local simulation and the remote timeline supply this sample.
export function applyMicroduckPresentation(robot, {rig,head,mouth,wheels},
    {bodyChanged=true,headChanged=true,revealScene}={}) {
  if(bodyChanged){robot.pose(rig);robot.rollerPose(wheels,revealScene);}
  if(headChanged)robot.setSingingHead(rig,head);
  robot.setMouth(mouth);
}

function drawMicroduckPresentation(robot, snapshot, workspace) {
  const {left, right, discrete, fraction} = snapshot;
  const {basis, from, to, rig, head, wheels} = workspace;
  const blend = Math.min(1, Math.max(0, fraction));
  const mix = (a, b, f = blend) => a + f * (b - a);
  for (let i = 0; i < 3; i++) {
    robot.group.position.setComponent(i, mix(left.pose[i], right.pose[i], Math.max(0, fraction)));
  }
  from.fromArray(left.pose, 3).normalize();
  to.fromArray(right.pose, 3).normalize();
  robot.group.quaternion.copy(from).slerp(to, blend);
  function rotation(values, k, out) {
    basis.set(values[k], values[k+1], values[k+2], 0,
      values[k+3], values[k+4], values[k+5], 0,
      values[k+6], values[k+7], values[k+8], 0, 0, 0, 0, 1);
    out.setFromRotationMatrix(basis).normalize();
  }
  function interpolateBodies(before, after, offset, output) {
    for (let i = 0; i < output.length; i += 12) {
      const k = i + offset;
      for (let axis = 0; axis < 3; axis++) output[i + axis] = mix(before[k + axis], after[k + axis]);
      rotation(before, k + 3, from);
      rotation(after, k + 3, to);
      basis.makeRotationFromQuaternion(from.slerp(to, blend));
      const elements = basis.elements;
      for (let row = 0; row < 3; row++)
        for (let col = 0; col < 3; col++) output[i + 3 + row * 3 + col] = elements[row + 4 * col];
    }
  }
  interpolateBodies(left.pose, right.pose, 7, rig);
  for (let i = 0; i < head.length; i++) head[i] = mix(left.pose[188+i], right.pose[188+i]);
  let wheelPose=discrete.wheels;
  if (left.wheels && right.wheels) {
    interpolateBodies(left.wheels, right.wheels, 0, wheels);
    wheelPose=wheels;
  }
  applyMicroduckPresentation(robot,{rig,head,mouth:mix(left.pose[187],right.pose[187]),wheels:wheelPose},
    {headChanged:head.some(angle=>angle!==0)});
  robot.group.visible = true;
}

function microduckPresentationWorkspace(T) {
  return {basis:new T.Matrix4(), from:new T.Quaternion(), to:new T.Quaternion(),
    rig:new Float32Array(15*12), head:new Float32Array(4), wheels:new Float32Array(wheelLength)};
}

export function localMicroduckPresentation(T,robot,sample) {
  const position=new T.Vector3(),rotation=new T.Quaternion(),scale=new T.Vector3();
  const pose=new Float32Array(microduckPoseLength),effects=[];
  let effectSequence=0,sampledAt;
  return {
    model:'microduck',
    draw(now,options){
      applyMicroduckPresentation(robot,sample,options);
      robot.group.updateWorldMatrix(true,false);
      robot.group.matrixWorld.decompose(position,rotation,scale);
      sampledAt=now;
    },
    capture(now){
      if(sampledAt===undefined)return;
      position.toArray(pose,0);rotation.toArray(pose,3);
      pose.set(sample.rig.subarray(0,15*12),7);
      pose[187]=sample.mouth;pose.set(sample.head,188);
      while(effects.length&&now-effects[0].sampledAt>replicaTimeout)effects.shift();
      const payload=packMicroduckPresentation(pose,sample.wheels,effects.filter(effect=>effect.sampledAt<=sampledAt));
      return {payload,sampledAt};
    },
    effect(kind,{x,y,worldHeight,wood=false},load){
      effects.push({id:++effectSequence,sampledAt:performance.now(),kind,x,y,worldHeight,wood:Boolean(wood),load});
      if(effects.length>microduckEffectLimit)effects.shift();
    },
  };
}

export const microduckPresentation={
  usesPlayerAnchor:true,
  schema:microduckPresentationSchema,
  createReplica({T,scene,periodMs,onEffect,model,id}){
    const presentation=new StatePresentation(periodMs,presentationDelay);
    const effects=new Map(),workspace=microduckPresentationWorkspace(T);
    const motion=motionStatsEnabled?new PeerMotionStats(T):undefined;
    let robot,trunk,leg,arrival,effectCursor,loading,retryAt,skatesReady,skateLoad,skateRetryAt,disposed=false;
    return {
      presentation,motion,
      get robot(){return robot;},
      get subject(){return robot?.group;},
      accept(record,now){
        effectCursor??=record.fields.effects.at(-1)?.id??0;
        presentation.accept(record,now);
        arrival=now;
        motion?.receive(record.sampledAt,now);
        for(const effect of record.fields.effects){
          if(effect.id<=effectCursor)continue;
          effects.set(effect.id,effect);
          if(effects.size>2*microduckEffectLimit)effects.delete(effects.keys().next().value);
        }
      },
      render(now){
        if(now-arrival>=replicaTimeout)return false;
        if(!robot){
          if(!loading&&now>=(retryAt??0)){
            loading=import('./microduck-model.mjs').then(({loadMicroduckModel})=>loadMicroduckModel(T)).then(loaded=>{
              if(disposed){loaded.dispose();return;}
              robot=loaded;
              if(motion){
                trunk=robot.group.getObjectByName('trunk_base');
                leg=robot.group.getObjectByName('upper_leg_left');
              }
              robot.group.visible=false;
              addSpawnedModel(scene,robot.group);
            }).catch(error=>{
              retryAt=performance.now()+10000;
              console.warn('Remote MicroDuck mesh',error);
            }).finally(()=>{loading=null;});
          }
          return;
        }
        if(presentation.latest.fields.wheels&&!skatesReady&&!skateLoad&&now>=(skateRetryAt??0)){
          const load=new AbortController();
          skateLoad=load;
          robot.prepareRollers(load.signal).then(()=>{
            if(!load.signal.aborted)skatesReady=true;
          }).catch(error=>{
            if(load.signal.aborted)return;
            skateRetryAt=performance.now()+10000;
            console.warn('Remote MicroDuck skates',error);
          }).finally(()=>{skateLoad=undefined;});
        }
        const view=presentation.at(now);
        drawMicroduckPresentation(robot,view,workspace);
        motion?.render(now,trunk??robot.group,view.sampledAt,leg);
        for(const [effectId,effect] of effects){
          if(effect.sampledAt>view.sampledAt)continue;
          effects.delete(effectId);
          if(effectId<=effectCursor)continue;
          effectCursor=effectId;
          onEffect?.(model,id,effect);
        }
      },
      dispose(){
        disposed=true;
        skateLoad?.abort();
        robot?.group.removeFromParent();
        robot?.dispose();
      },
    };
  },
};
