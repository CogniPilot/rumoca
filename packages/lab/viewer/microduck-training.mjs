import {rollout,DuckGoal,DuckPace,DuckScore,DuckStep,DuckTwist} from './gui-charts.mjs';
import {microduckDt,microduckModel} from './microduck-physics.mjs';
import {cpuTrainingPhysics} from './training-physics.mjs';

export const microduckPace=forward=>DuckPace({forward}).pace;
function command([forward,lateral,turn],[trimX,trimY,trimYaw]=[0,0,0]){
  return DuckTwist({forward,lateral,turn,trimX,trimY,trimYaw});
}
export function microduckFast(twist){
  const {fastX,fastY,fastYaw}=command(twist);
  return [fastX,fastY,fastYaw];
}
export function walkFeatures(twist){
  const {x,y,yaw}=command(twist);
  return [x,y,yaw];
}
export function walkCommand(twist,correction){
  const {cmdX,cmdY,cmdYaw}=command(twist,correction);
  return [cmdX,cmdY,cmdYaw];
}
const zeroPolicy=Array.from({length:3},()=>[0,0,0]);
export const microduckTask={
  id:'microduck',label:'MicroDuck',plant:microduckModel,dt:microduckDt,
  summary:'Train velocity corrections for the Pollen walking policy.',
  actionNames:['forward velocity','lateral velocity','turn rate'],
  featureNames:['forward command','lateral command','turn command'],
  pretrained:zeroPolicy,linear:true,ticksPerDecision:rollout.duckSteps,maxCpuLanes:rollout.duckLanes,cpuOnly:true,createCpuPlant:microduckTrainingPhysics,
  outputs:['rig','velocity','fallen'],
  scenario(draw){
    const {speed,forward,lateral,turn}=DuckGoal({draw:draw()});
    return {inputs:{},speed,twist:[forward,lateral,turn]};
  },
  observe(_model,scenario){return walkFeatures(scenario.twist);},
  act(model,scenario,action){model.set('twist',walkCommand(scenario.twist,action));},
  reward(model,scenario){
    const [vx,vy]=model.get('velocity');
    return DuckScore({vx,vy,fallen:Number(Boolean(model.get('fallen'))),speed:scenario.speed}).reward;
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
      if(sessions.length<count){
        const {openMicroduck}=await import('./microduck-runtime.mjs');
        while(sessions.length<count)sessions.push(await openMicroduck());
      }
      return sessions.slice(0,count).map(simulation=>{
        let state=simulation.reset(),velocity=[0,0],twist=[0,0,0];
        const fields={rig:()=>state.rig,velocity:()=>velocity,fallen:()=>Number(state.fallen)};
        return {time:0,set(_key,value){twist=value;},getMany(keys){return keys.map(key=>fields[key]());},async advance(){
          if(!state.fallen){
            const next=await simulation.advance(twist);
            const {vx,vy}=DuckStep({east:next.rig[0],north:next.rig[1],priorEast:state.rig[0],priorNorth:state.rig[1],dt:microduckDt});
            velocity=[vx,vy];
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
