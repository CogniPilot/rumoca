// Each racer owns its plan, wind history and random stream. Only the host runs these controllers.
import {loadInstance} from './fmi3/instance.mjs';
import {openPolicyActor} from './live-policy-actor.mjs';
import {sailTrainingTasks} from './sail-training-tasks.mjs';
import {validateWeights} from './live-training-tasks.mjs';

export const hobieControllers=Object.freeze({vmg:'VMG autopilot',rl:'RL policy',nmpc:'Scenario NMPC',mppi:'Path integral (MPPI)'});
const task=sailTrainingTasks[0];
const wrap=a=>Math.atan2(Math.sin(a),Math.cos(a));
function normalGenerator(seed){
  const uniform=()=>((seed=(Math.imul(seed,1664525)+1013904223)>>>0)+.5)/4294967296;
  return ()=>Math.sqrt(-2*Math.log(uniform()))*Math.cos(2*Math.PI*uniform());
}

// Conditional ensemble of persistent direction shifts and log-speed gusts. The
// correlation times and stationary spreads are engineering priors for this boat.
function forecasts(direction,speed,meanDirection,meanLogSpeed,noise){
  const paths=[],rhoD=Math.exp(-1/24),rhoS=Math.exp(-1/12);
  for(let i=0;i<4;i++){
    let d=wrap(direction-meanDirection),s=Math.log(Math.max(.1,speed))-meanLogSpeed;
    const path=[];
    for(let t=0;t<15;t++){
      d=rhoD*d+.20*Math.sqrt(1-rhoD*rhoD)*noise();
      s=rhoS*s+.16*Math.sqrt(1-rhoS*rhoS)*noise();
      path.push(meanDirection+d,Math.exp(meanLogSpeed+s));
    }
    paths.push(path);
  }
  return paths;
}
export async function raceController(mode,weights){
  const rl=mode==='rl';
  const vmg=mode==='vmg';
  if(!Object.hasOwn(hobieControllers,mode))throw Error('Unknown Hobie race controller');
  const actor=rl?await openPolicyActor():null;
  const predictor=rl||vmg?null:await loadInstance('HobieRacePlanner',{});
  if(rl)weights=validateWeights(task,weights??await task.pretrained());
  const weatherNoise=normalGenerator(90119),controlNoise=normalGenerator(215609);
  let previousTime=-Infinity,nextPlan=-Infinity,meanDirection,meanLogSpeed,previousPlan,predicting=false;
  function step(model){
    const time=model.time,elapsed=time-previousTime;
    if(elapsed+1e-9<.2)return;
    previousTime=time;
    const [eastWind,northWind,reference,goal,pose,status,heel,pitch]=model.getMany([
      'windEast','windNorth','course','goal','pose','raceStatus','boat.heel','boat.pitch',
    ]);
    const direction=Math.atan2(-northWind,-eastWind),speed=Math.hypot(eastWind,northWind);
    const fromWind=wrap(reference-direction);
    const stage=status[0],range=Math.hypot(goal[0]-pose[0],goal[1]-pose[1]);
    // Through the scoring gate, steer at the departure waypoint. The VMG
    // planner normally favours faster broad reaches, which can cross wide of
    // the gate when the tangent points straight downwind.
    if((stage===2||stage===3)&&status[4]===0&&range<34
      &&model.get('race.markDeparture').every((coordinate,i)=>Math.abs(coordinate-goal[i])<.01)){
      const heading=Math.atan2(goal[1]-pose[1],goal[0]-pose[0]);
      const nearby=model.get('traffic');
      const clear=!nearby.some((active,i)=>i%9===0&&active>.5&&
        Math.hypot(nearby[i+1]-pose[0],nearby[i+2]-pose[1])<23);
      if(clear&&Math.abs(wrap(heading-direction))>1.12){
        if(!predicting){model.set('predictiveHelm',1);predicting=true;}
        model.set('predictedHeading',heading);
        previousPlan=undefined;
        nextPlan=-Infinity;
        return;
      }
    }
    // Keep automatic seamanship at starts, marks, finishes and during recovery.
    // The planners optimize the heading only on an established leg.
    const sailingLeg=!vmg&&(stage===2||stage===3||(stage===4&&range>65))&&range>42
      &&status[4]===0&&pose[4]>1.5&&Math.abs(heel)<.42&&Math.abs(pitch)<.28
      &&Math.abs(fromWind)>=1.03&&Math.abs(wrap(reference-pose[3]))<.55;
    if(predicting!==sailingLeg){
      model.set('predictiveHelm',Number(sailingLeg));
      predicting=sailingLeg;
    }
    if(!sailingLeg){previousPlan=undefined;nextPlan=-Infinity;return;}
    if(time+1e-9<nextPlan)return;
    nextPlan=time+(rl?task.dt*task.ticksPerDecision:1);
    const limit=.24;
    const towardWind=Math.min(limit,Math.max(0,Math.abs(fromWind)-1.035));
    const headingWithinLeg=heading=>{
      const side=Math.sign(fromWind),offset=side*wrap(heading-reference);
      return wrap(reference+side*Math.max(-towardWind,Math.min(limit,offset)));
    };
    if(rl){
      // The checkpoint was trained to hold a point of sail. Apply its steering
      // correction while the boat manages its own sheets, crew and stalled tacks.
      const boat={get:name=>model.get('boat.'+name)};
      const goal={pointOfSail:wrap(direction-reference)};
      const [rudder]=actor.decide(weights,task.observe(boat,goal));
      model.set('predictedHeading',headingWithinLeg(reference+.24*rudder));
      return;
    }
    const [currentEast,currentNorth]=model.getMany(['boat.currentEast','boat.currentNorth']);
    const blend=1-Math.exp(-1/40);
    meanDirection=meanDirection===undefined?direction:meanDirection+blend*wrap(direction-meanDirection);
    const logSpeed=Math.log(Math.max(.1,speed));
    meanLogSpeed=meanLogSpeed===undefined?logSpeed:meanLogSpeed+blend*(logSpeed-meanLogSpeed);
    const wind=forecasts(direction,speed,meanDirection,meanLogSpeed,weatherNoise);
    predictor.set('state',[goal[0]-pose[0],goal[1]-pose[1],pose[3],pose[7],pose[4]]);
    predictor.set('current',[currentEast,currentNorth]);
    predictor.set('forecast',wind.flat());
    predictor.set('reference',reference);
    predictor.set('fromWind',fromWind);
    predictor.set('hasPrevious',previousPlan?1:0);
    predictor.set('previous',previousPlan??[reference,reference,reference]);
    predictor.set('useMppi',mode==='mppi'?1:0);
    predictor.set('exploration',mode==='mppi'?Array.from({length:96},()=>.36*controlNoise()):new Float64Array(96));
    predictor.advance(.01);
    previousPlan=Array.from(predictor.get('plan'));
    if(!previousPlan.every(Number.isFinite))throw Error('Nonfinite predictive heading');
    model.set('predictedHeading',previousPlan[0]);
  }
  return {step,close:()=>predictor?.close()};
}
