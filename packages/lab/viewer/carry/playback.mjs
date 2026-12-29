// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {evaluate} from './replay-audio.mjs';

const stride=217;

// Older recordings predate the learner's termination mask. Detect large
// discontinuities conservatively there, never override the recorded mask.
function legacyJump(data,index,n,frames){
  const end=index*stride,start=end-n*stride;
  const limit=.085+3.5*1.28/frames;
  for(const j of [0,210]){
    const a=start+j,b=end+j;
    if(Math.hypot(data[a]-data[b],data[a+1]-data[b+1],data[a+2]-data[b+2])>limit)return true;
  }
  return false;
}

function segments({data,n,frames,reset}){
  const span=new Array(n*frames);
  for(let i=0;i<n;i++){
    let from=0;
    for(let to=1;to<=frames;to++){
      const index=to*n+i;
      if(to<frames && !(reset ? reset[index] : n>1 && legacyJump(data,index,n,frames)))continue;
      let left=Infinity,right=-Infinity,near=Infinity,far=-Infinity;
      for(let t=from;t<to;t++){
        const a=(t*n+i)*stride;
        for(const k of [a,a+210]){
          left=Math.min(left,data[k]);right=Math.max(right,data[k]);
          near=Math.min(near,data[k+1]);far=Math.max(far,data[k+1]);
        }
      }
      // A single stationary origin for the entire uninterrupted motion.
      const region={from,to,x:(left+right)/2,y:(near+far)/2};
      for(let t=from;t<to;t++)span[t*n+i]=region;
      from=to;
    }
  }
  return span;
}

export function decode(raw){
  if(raw.byteLength<16)throw Error('Incomplete pose sample');
  const header=new DataView(raw);
  const version=header.getUint32(0),tick=header.getUint32(4,true);
  const n=header.getUint32(8,true),frames=header.getUint32(12,true);
  const words=n*frames*stride,end=16+4*words;
  const flagged=version===0x47315032;
  if((!flagged&&version!==0x47315031)||!n||n>4096||!frames||frames>656||
     raw.byteLength!==end+(flagged?n*frames:0))throw Error('Invalid pose sample');
  const data=new Float32Array(raw,16,words);
  const reset=flagged ? new Uint8Array(raw,end) : null;
  return {n,tick,frames,data,span:segments({data,n,frames,reset})};
}

// Each training window starts from a new replay draw. Replace it only at
// that lane's loop boundary, staggering playback so the grid doesn't reset in unison.
export function playback(initial){
  const {n,frames}=initial;
  const lanes=Array(n).fill(initial);
  let pending=initial;
  const phase=i=>n===1?0:frames*((i*.61803398875+.23)%1);
  return {
    single:n===1,
    next(sample){pending=sample;},
    advance(frame,elapsed){
      if(n>1){
        for(let i=0;i<n;i++){
          if((frame+phase(i))%frames+elapsed>=frames)lanes[i]=pending;
        }
      }
      return n===1?Math.min(frames-1,frame+elapsed):(frame+elapsed)%frames;
    },
    sample(i,frame){
      const {data,span}=lanes[i];
      const time=(frame+phase(i))%frames;
      const first=Math.floor(time);
      const region=span[first*n+i];
      const {to,x,y}=region;
      const last=Math.min(first+1,to-1);
      return {data,x,y,region,seconds:time*(n===1 ? .02:1.28/frames),a:(first*n+i)*stride,b:(last*n+i)*stride,
        mix:last===first?0:time-first};
    }
  };
}

// Feed back the previous displayed pose and the model's explicit history.
export function audioFrames(fullCarry){
  let prior,frame;
  return point=>{
    const {span,time,x,y,gap,left,right,rotation}=point;
    frame=evaluate({
      clockSeconds:time,priorSeconds:prior?.time??time,sameSpan:Number(prior?.span===span),
      beginReplay:Number(!prior),fullCarry:Number(fullCarry),x,y,priorX:prior?.x??x,priorY:prior?.y??y,rotation,
      boxGap:gap,previousGap:prior?.gap??gap,leftGap:left,rightGap:right,
      leftBefore:prior?.left??left,rightBefore:prior?.right??right,
      priorSpeed:frame?.speed??0,priorDown:frame?.down??0,groundedBefore:frame?.grounded??0,
      leftWasUp:frame?.leftUp??0,rightWasUp:frame?.rightUp??0,
      leftPeakBefore:frame?.leftPeak??0,rightPeakBefore:frame?.rightPeak??0,
      raisedBefore:frame?.raised??0,firstFootBefore:frame?.firstFoot??0,whistledBefore:frame?.whistled??0,
      previousImpact:frame?.impactTime??0,previousLift:frame?.liftTime??0,
    });
    prior=point;
    frame.reset=!!frame.reset;
    return frame;
  };
}
