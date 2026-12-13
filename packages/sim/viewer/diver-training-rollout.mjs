import {loadSwimPolicy,decisionSteps} from './diver-swim-policy.mjs';
import {appendDiverRig} from './diver-frame.mjs';

const profiles=[
  {label:'Forward kick',drive:1},{label:'Helicopter turn',turn:1},
  {label:'Back kick',drive:-1},{label:'Roll right',roll:.8},
  {label:'Port strafe',strafe:1},{label:'Pitch up',pitch:.75},
  {label:'Forward with torch',drive:.75,torch:true},{label:'Ascend under trim',vertical:.7},
  {label:'Back and turn',drive:-.6,turn:-.7},{label:'Starboard strafe',strafe:-1},
  {label:'Pitch down',pitch:-.75},{label:'Roll left',roll:-.8},
  {label:'Descend with torch',vertical:-.7,torch:true},{label:'Fast forward',drive:1,fast:true},
  {label:'Mixed turn and trim',drive:.55,turn:.5,roll:-.2,strafe:.4,vertical:-.3},{label:'Neutral hover'}
];
const blockCount=6,sigma=.22,stepSeconds=.01;
const yieldTurn=()=>new Promise(resolve=>setTimeout(resolve,0));

export async function createDiverRollout({request,initial,physics,publish,active,stage}){
  const maximizeThroughput=request.physics==='cuda';
  stage('Loading and compiling swim controller…');
  const experiment=await loadSwimPolicy(fetch,initial);
  let schedule=request.seed??58429;
  async function rollout(weights,phase,progress){
    const {lanes,round}=progress,probe=phase==='sizing',validation=phase!=='exploration';
    // Keep exactly the selected number of physical instances active.
    // Groups of four exploration histories may span successive batches.
    let waves=1;
    while(!probe&&(lanes*waves)%4!==0)waves++;
    const population=waves*lanes,specs=[];
    for(let pair=0;pair<Math.ceil(population/2);pair++){
      const profileIndex=validation?pair%profiles.length:(Math.max(0,round-1)*(population/2)+pair)%profiles.length;
      const command=profiles[profileIndex];
      let trialSeed=10100+53*pair;
      if(!validation){const batch=experiment.batchSeed(schedule);trialSeed=batch.trial;schedule=batch.seed;}
      const trial=experiment.trial(trialSeed);
      for(let side=0;side<2&&specs.length<population;side++)specs.push({pair,side,trial,command});
    }
    const histories=[],measurements=[],commands=[];
    for(let wave=0;wave<waves;wave++){
      const part=await batch(weights,phase,specs.slice(wave*lanes,(wave+1)*lanes),wave,waves,progress);
      if(probe||!part)return part;
      histories.push(...part.histories);measurements.push(...part.measurements);commands.push(...part.commands);
    }
    const metrics=experiment.average(measurements);
    return {histories,commands,metrics,score:metrics[0]};
  }
  async function batch(weights,phase,specs,wave,waves,{lanes,round,recordSteps,getSteps}){
    const probe=phase==='sizing',validation=phase!=='exploration';
    const actors=[],initialInputs=[];
    try{
      for(const {command,trial,side,pair} of specs){
        const flow=trial.flow;
        const {drive=0,turn=0,pitch=0,roll=0,strafe=0,vertical=0,fast=false,torch=false}=command;
        if(!active())return null;
        const index=pair*2+side,pose=[...trial.start];
        pose[0]=0;pose[1]=0;pose[2]=-18;pose[6]=0;
        initialInputs.push({initialState:pose,bedHeight:-120,currentVelocity:flow,sprint:Number(fast),
          pilot:[1,turn,pitch,drive,roll],meshCollision:1,policyMode:1,neutralTrim:1,lateralPilot:strafe,
          verticalPilot:vertical,torchEquipped:Number(torch)});
        const policy=await loadSwimPolicy(fetch,weights);
        actors.push({policy,pose,history:[],noiseSeed:trial.seed,sign:validation?0:(side?1:-1),metrics:[],nextLogTime:1,
          command:{...command,profile:command.label,pair,flow:[...flow],depth:18,index,x:pose[0],y:pose[1]}});
        if(!active())return null;
        policy.command(flow,drive,turn,pitch,roll,fast,strafe,vertical,torch);
        policy.restoreTrim(pose);
      }
      const observations=['state','mechanicalPower'];
      const rigFields=['activity','dive','gauge','upright','computer','jointAngles','jointRates','footContact',
        'lateralAngles','lateralRates','vestGas','vestLitres','axialAngles','axialRates','torchDeployment'];
      if(!probe)stage('Initializing '+lanes+' physics instances…');
      const models=await physics.reset(initialInputs,[...observations,...rigFields,'priorLog']);
      if(!active())return null;
      actors.forEach((a,i)=>{a.model=models[i];a.model.logSample=a.model.get('priorLog');});
      const commands=actors.map(actor=>actor.command);
      const phaseStart=performance.now();
      function sendFrames(){
        const frames=actors.map(({pose,model})=>appendDiverRig([pose[14],...pose,...model.get('activity')],model));
        const perBatch=blockCount*decisionSteps,localTick=Math.round(models[0].time*100);
        const tick=wave*perBatch+localTick,total=waves*perBatch;
        const wallSeconds=(performance.now()-phaseStart)/1000;
        publish('frames',{frames,commands,phase,steps:getSteps(),round,kernelMs:physics.kernelMs,
          stepsPerSecond:localTick&&wallSeconds>0?localTick*lanes/wallSeconds:0,batchSeconds:models[0].time,tick,total,
          realTime:localTick?models[0].time/((performance.now()-phaseStart)/1000):0,
          remainingSeconds:localTick?(performance.now()-phaseStart)/1000*(total-tick)/localTick:null});
      }
      sendFrames();
      let probeStart,lastFrame=performance.now(),tickDuration=0;
      for(let block=0;block<blockCount;block++){
        for(const a of actors){
          const {eps,seed:nextSeed}=a.policy.explore(a.noiseSeed,a.sign,validation?0:sigma);
          a.noiseSeed=nextSeed;a.features=a.policy.decide(a.pose,eps);a.eps=eps;a.total=[0,0,0,0,0];
        }
        for(let tick=0;tick<decisionSteps;tick++){
          if(!active())return null;
          if(probe&&tick===(maximizeThroughput?1:0))probeStart=performance.now();
          for(const a of actors)a.policy.stroke(a.model,a.pose);
          const tickStart=performance.now();
          const emit=request.physics==='cuda'||probe||(tick+1)%8===0||tickStart+tickDuration-lastFrame>=150,log=(block*decisionSteps+tick+1)%100===0;
          const outputs=emit?[...observations,...rigFields]:observations;
          await physics.advance(models,stepSeconds,log?[...outputs,'diveLog']:outputs);
          for(const a of actors){
            const [pose,power]=a.model.getMany(['state','mechanicalPower']);
            a.pose=pose;
            const measure=a.policy.measure(pose,a.model.time,18,power,a.total,tick+1);
            a.total=measure.total;a.mean=measure.mean;
            if(a.model.time+1e-7>=a.nextLogTime){
              a.model.logSample=a.model.get('diveLog');a.model.set('priorLog',a.model.logSample);a.nextLogTime++;
            }
          }
          if(probe&&probeStart!==undefined){
            const milliseconds=performance.now()-probeStart;
            const measuredSteps=tick+(maximizeThroughput?0:1);
            if(measuredSteps===5||(!maximizeThroughput&&milliseconds>=250)){
              sendFrames();return {steps:measuredSteps,milliseconds};
            }
          }
          if(!probe)recordSteps(lanes);
          tickDuration=performance.now()-tickStart;
          if(emit){sendFrames();lastFrame=performance.now();await yieldTurn();}
        }
        for(const a of actors){
          if(!a.mean.every(Number.isFinite))throw Error('Nonfinite diver rollout.');
          a.history.push({features:a.features,eps:a.eps,reward:a.mean[0]});
          if(block>=blockCount/2)a.metrics.push(a.mean);
        }
      }
      return {histories:actors.map(a=>a.history),measurements:actors.flatMap(a=>a.metrics),commands};
    }finally{for(const actor of actors)actor.policy.dispose?.();}
  }
  return {stepSeconds,stepsToUpdate:3*blockCount*decisionSteps,sigma,rollout,close:()=>experiment.dispose?.()};
}
