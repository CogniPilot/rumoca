// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {createAudioSystem} from './audio-system.mjs';
import {audioFrames} from './playback.mjs';
import {Support,Listen,replayTracks as rig} from './generated/moving-materials.mjs';

function source(system,agibot,fullCarry){
  const events=audioFrames(fullCarry);
  const emitAt={left:new T.Object3D(),right:new T.Object3D(),servo:new T.Object3D()};
  const transform=new T.Object3D();
  const signals={};
  const emitters=[];
  for(const [name,clip,mode,bus] of rig.clips){
    const priority=bus==='priority';
    if(priority&&!fullCarry)continue;
    const settings={clip,mode,priority,spatial:!priority,referenceDistance:rig.referenceDistance,maxDistance:rig.maxDistance};
    signals[name]={volume:0};
    emitters.push({name,settings,transform:emitAt[name]??transform,sample:()=>signals[name]});
  }
  let detach;
  const previous=new T.Quaternion(),current=new T.Quaternion(),elbow=new T.Quaternion();
  function clearance(link,target,carton=0){
    const m=link.elements;
    target.position.setFromMatrixPosition(link);
    return Support({agibot:Number(agibot),carton,xUp:m[2],yUp:m[6],zUp:m[10],elevation:m[14]}).gap;
  }
  return (links,span,time,scale)=>{
    const gap=clearance(links[rig.carton],transform,1),{x,y}=transform.position;
    emitAt.servo.position.setFromMatrixPosition(links[rig.shoulder]);
    current.setFromRotationMatrix(links[rig.shoulder]).invert().multiply(elbow.setFromRotationMatrix(links[rig.elbow]));
    const frame=events({x,y,gap,span,time,rotation:previous.angleTo(current),
      left:clearance(links[rig.leftFoot],emitAt.left),right:clearance(links[rig.rightFoot],emitAt.right)});
    previous.copy(current);
    if(frame.reset){
      detach?.();
      for(const signal of Object.values(signals)){signal.trigger=undefined;signal.volume=0;}
      detach=system.attach({emitters});
    }
    for(const {name,settings} of emitters){
      settings.referenceDistance=scale;
      const signal=signals[name];
      if(settings.mode==='once'){
        if(!frame[name])continue;
        signal.trigger=(signal.trigger??0)+1;
      }
      signal.volume=frame[name];
      signal.speed=frame[name+'Pitch']??1;
    }
  };
}

export function enableAudio(context,agibot){
  const system=createAudioSystem();
  const bus=context.createGain();
  bus.gain.value=rig.initialGain;
  const limiter=context.createDynamicsCompressor();
  bus.connect(limiter).connect(context.destination);
  system.setOutput(context,bus,limiter);
  let sources=[],layout='',replay=false,countPlaying,duck=false;
  const listen=speaking=>Listen({count:countPlaying,fullCarry:Number(replay),agibot:Number(agibot),speaking:Number(speaking)});
  return {
    replay(full){
      replay=full&&agibot;
      layout='';
      system.dispose();
    },
    // Use a small, stable listening area at the centre of the camera orbit.
    begin(start,count){
      const id=start+'-'+count;
      if(id===layout)return;
      layout=id;
      system.dispose();
      countPlaying=count;
      const profile=listen(false);
      sources=[];
      for(const j of [profile.west,profile.center,profile.north])if(j>=0)sources[j]=source(system,agibot,profile.perform);
      duck=false;
      bus.gain.cancelScheduledValues(context.currentTime);
      bus.gain.value=profile.gain;
    },
    write(index,links,span,time,scale){sources[index]?.(links,span,time,scale);},
    update(camera){
      system.update(camera);
      if(!replay||duck===system.priorityPlaying)return;
      duck=system.priorityPlaying;
      const {gain,fade}=listen(duck);
      bus.gain.setTargetAtTime(gain,context.currentTime,fade);
    },
    pause(value){if(value)void context.suspend();else void context.resume();},
    dispose(){system.dispose();bus.disconnect();limiter.disconnect();void context.close();}
  };
}
