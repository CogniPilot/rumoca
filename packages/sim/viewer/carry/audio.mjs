// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {createAudioSystem} from './audio-system.mjs';
import {audioFrames} from './events.mjs';

const clips={left:'left-step.mp3',right:'right-step.mp3',kick:'kick.mp3',drag:'drag.mp3',lift:'lift.mp3',
  land:'land.mp3',servo:'servo.wav',greeting:'a3-kokoro-fenrir.mp3',whistle:'a3-whistle.mp3'};

function source(system,sole,fullCarry){
  const events=audioFrames(fullCarry);
  const emitAt={left:new T.Object3D(),right:new T.Object3D(),servo:new T.Object3D()};
  const transform=new T.Object3D();
  const signals={};
  const emitters=[];
  for(const [name,clip] of Object.entries(clips)){
    const priority=name==='greeting'||name==='whistle';
    if(priority&&!fullCarry)continue;
    const mode=['servo','drag'].includes(name)?'loop':'once';
    const settings={clip,mode,priority,spatial:!priority,referenceDistance:6,maxDistance:900};
    signals[name]={volume:0};
    emitters.push({name,settings,transform:emitAt[name]??transform,sample:()=>signals[name]});
  }
  let detach;
  const previous=new T.Quaternion(),current=new T.Quaternion(),elbow=new T.Quaternion();
  function soleGap(name,foot){
    const f=foot.elements;
    emitAt[name].position.setFromMatrixPosition(foot);
    return f[14]+Math.min(sole.heel*f[2],sole.toe*f[2])-Math.abs(f[6])*sole.width-f[10]*sole.drop-sole.radius;
  }
  return (links,span,time,scale)=>{
    const m=links[30].elements;
    transform.position.setFromMatrixPosition(links[30]);
    const {x,y,z}=transform.position;
    const gap=z-Math.abs(m[2])*.16887-Math.abs(m[6])*.16228-Math.abs(m[10])*.18169;
    emitAt.servo.position.setFromMatrixPosition(links[15]);
    current.setFromRotationMatrix(links[15]).invert().multiply(elbow.setFromRotationMatrix(links[19]));
    const frame=events({x,y,gap,span,time,rotation:previous.angleTo(current),
      left:soleGap('left',links[6]),right:soleGap('right',links[12])});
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
  // Conservative sole support in each rig's ankle-roll frame.
  const sole=agibot?{heel:-.084,toe:.145,width:.051,drop:.057,radius:.015}
    :{heel:-.054,toe:.132,width:.026,drop:.025,radius:.01};
  const system=createAudioSystem();
  const bus=context.createGain();
  bus.gain.value=.7;
  const limiter=context.createDynamicsCompressor();
  bus.connect(limiter).connect(context.destination);
  system.setOutput(context,bus,limiter);
  let sources=[],layout='',replay=false,volume=0,duck=false;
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
      const cols=Math.ceil(Math.sqrt(count));
      const row=Math.floor(Math.ceil(count/cols)/2);
      const i=Math.min(count-1,row*cols+Math.floor(cols/2));
      const ids=count<4?[i]:[i-1,i,i-cols];
      sources=[];
      const perform=replay&&count===1;
      for(const j of ids)if(j>=0)sources[j]=source(system,sole,perform);
      volume=.83/Math.sqrt(ids.length);
      duck=false;
      bus.gain.cancelScheduledValues(context.currentTime);
      bus.gain.value=volume;
    },
    write(index,links,span,time,scale){sources[index]?.(links,span,time,scale);},
    update(camera){
      system.update(camera);
      if(!replay||duck===system.priorityPlaying)return;
      duck=system.priorityPlaying;
      bus.gain.setTargetAtTime(duck ? .32*volume : volume,context.currentTime,duck ? .035 : .16);
    },
    pause(value){if(value)void context.suspend();else void context.resume();},
    dispose(){system.dispose();bus.disconnect();limiter.disconnect();void context.close();}
  };
}
