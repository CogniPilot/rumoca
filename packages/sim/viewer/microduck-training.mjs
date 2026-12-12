import {microduckDt,microduckModel} from './microduck-physics.mjs';
import {openMicroduck} from './microduck-runtime.mjs';
import {cpuTrainingPhysics} from './training-physics.mjs';

// Pollen's walking policy stands still for slow commands. Through the island worker it stood at
// 0.25 forward and 0.36 backward, and walked at 0.28 and 0.38, so any key or stick deflection
// asks for a walking pace. Shift doubles the command; backward stays at 0.70, which holds on the deck.
export const microduckPace=forward=>forward>0?.30:forward<0?-.45:0;
export const microduckFast=twist=>twist.map((value,i)=>i===0&&value<0?Math.max(-.70,2*value):2*value);
export const walkFeatures=([forward,lateral,turn])=>[forward/.3,lateral/.15,turn/1.4];
export function walkCommand(twist,correction){
  const bounds=[[-.4,.3],[-.15,.15],[-1.4,1.4]];
  return twist.map((value,i)=>Math.max(bounds[i][0],Math.min(bounds[i][1],value+.15*correction[i])));
}
const zeroPolicy=Array.from({length:3},()=>[0,0,0]);
export const microduckTask={
  id:'microduck',label:'MicroDuck',plant:microduckModel,dt:microduckDt,
  summary:'Train velocity corrections for the Pollen walking policy.',
  actionNames:['forward velocity','lateral velocity','turn rate'],
  featureNames:['forward command','lateral command','turn command'],
  pretrained:zeroPolicy,linear:true,ticksPerDecision:15,maxCpuLanes:4,cpuOnly:true,createCpuPlant:microduckTrainingPhysics,
  outputs:['rig','velocity','fallen'],
  scenario(draw){return {inputs:{},speed:.08+.04*draw(),twist:[.25,0,0]};},
  observe(_model,scenario){return walkFeatures(scenario.twist);},
  act(model,scenario,action){model.set('twist',walkCommand(scenario.twist,action));},
  reward(model,scenario){
    const [vx,vy]=model.get('velocity');
    return model.get('fallen')?-2:-Math.abs(vx-scenario.speed)-.6*Math.abs(vy);
  },
  pose(model){return [...model.get('rig').slice(0,3),0,0,0];},
  rigPose(model){return model.get('rig');}
};

export function createLocalTrainingPlant(){
  const sessions=[];
  return {label:'Modelica FMU on CPU',maxLanes:microduckTask.maxCpuLanes,
    async reset(requests){
      const count=requests.length;
      if(count>microduckTask.maxCpuLanes)throw Error('MicroDuck training supports up to '+microduckTask.maxCpuLanes+' lanes');
      while(sessions.length<count)sessions.push(await openMicroduck());
      return sessions.slice(0,count).map(simulation=>{
        let state=simulation.reset(),velocity=[0,0],twist=[0,0,0];
        const fields={rig:()=>state.rig,velocity:()=>velocity,fallen:()=>Number(state.fallen)};
        return {time:0,set(_key,value){twist=value;},getMany(keys){return keys.map(key=>fields[key]());},async advance(){
          if(!state.fallen){
            const next=await simulation.advance(twist);
            velocity=[(next.rig[0]-state.rig[0])/microduckDt,(next.rig[1]-state.rig[1])/microduckDt];
            state=next;
          }
          this.time+=microduckDt;
        }};
      });
    },async advance(models){for(const model of models)await model.advance();},
    close(){sessions.forEach(session=>session.close());sessions.length=0;}
  };
}

function microduckTrainingPhysics(cpuWorkers){
  const module=import.meta.url;
  const variables=Object.fromEntries([...microduckTask.outputs,'twist'].map(name=>[name,true]));
  return cpuTrainingPhysics(createLocalTrainingPlant(),cpuWorkers,()=>({setup:{module},variables}),microduckTask.outputs);
}
