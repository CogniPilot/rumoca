// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


import {evaluate} from './replay-audio.mjs';

// Carry the explicit history from one displayed pose into the next. A seek,
// lane change or termination starts a new span with no incoming velocity.
export function audioFrames(fullCarry){
  let prior,result,impact,lift;
  return point=>{
    const {span,time,x,y,gap,left,right}=point;
    const elapsed=time-(prior?.time??time);
    const reset=prior?.span!==span||elapsed<=0||elapsed>.18;
    if(reset){result=null;impact=lift=null;}
    const current=evaluate({
      fullCarry:Number(fullCarry),beginReplay:Number(!prior),clockSeconds:time,
      elapsed:reset?0:elapsed,boxGap:gap,previousGap:prior?.gap??gap,
      travel:reset?0:Math.hypot(x-prior.x,y-prior.y),armSpeed:reset?0:point.rotation/elapsed,
      priorSpeed:result?.speed??0,priorDown:result?.down??0,groundedBefore:result?.grounded??0,
      impactAge:impact===null?1:time-impact,liftAge:lift===null?1:time-lift,
      leftGap:left,rightGap:right,leftBefore:prior?.left??left,rightBefore:prior?.right??right,
      leftWasUp:result?.leftUp??0,rightWasUp:result?.rightUp??0,
      leftPeakBefore:result?.leftPeak??0,rightPeakBefore:result?.rightPeak??0,
      raisedBefore:result?.raised??0,firstFootBefore:result?.firstFoot??0,whistledBefore:result?.whistled??0,
    });
    if(current.kick||current.land)impact=time;
    if(current.lift)lift=time;
    prior=point;result=current;
    return {reset,...current};
  };
}
