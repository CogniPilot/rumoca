import {cpuTrainingPhysics} from './training-physics.mjs';
import {fetchSessionIndex} from './session-index.mjs';
import {openSession} from './session-player.mjs';

import {controllerWeights} from './policy-checkpoints.mjs';
import {flightTraining} from './gui-f16-deck.mjs';
import {FlightExercise} from './generated/flight.mjs';

const {world,entity,spawn,dt,features}=flightTraining;
const outputs=['features','reward','pose'];
export const f16Task={
  ...flightTraining,cpuOnly:true,outputs,pretrained:()=>controllerWeights(flightTraining),
  createCpuPlant(workers){
    const variables=Object.fromEntries([...outputs,'correction'].map(k=>[k,true]));
    return cpuTrainingPhysics(createLocalTrainingPlant(),workers,()=>({setup:{module:import.meta.url},variables}),outputs);
  },
  scenario(draw){
    return {inputs:FlightExercise({rollDraw:draw(),pathDraw:draw(),speedDraw:draw()})};
  },
  observe(model){return model.get('features');},
  act(model,_scenario,action){model.set('correction',action);},
  reward(model){return model.get('reward');},
  pose(model){return model.get('pose');}
};

async function openExercise(){
  const index=await fetchSessionIndex();
  const entry=index.placements.find(p=>p.world===world&&p.entity===entity&&p.spawn===spawn);
  if(!entry)throw Error('Missing '+flightTraining.label+' session at '+world+' / '+spawn);
  const createPlayer=await openSession(entry,index.version);
  return ()=>{
    const player=createPlayer();
    player.fly_circuit(entry.world,'10');
    const names=player.instrument_names();
    const [yaw,pitch,bank]=['hudHeading','hudPitch','hudBank'].map(name=>names.indexOf(name));
    return {close(){player.free();},restart({bank:target,path,speed}){
      player.start_tracking(new Float64Array([target,path,speed]));
      player.key('Home',true); player.key('Home',false);
      let state=player.frame(0);
      const [east,north,up]=state;
      return {time:0,set(key,value){
        if(key!=='correction')throw Error('Unknown F-16 exercise action '+key);
        player.tracking_action(new Float64Array(value));
      },getMany(keys){
        const sample=player.tracking_sample(),v=player.instruments();
        const values={features:sample.slice(0,features),reward:sample[features],
          pose:[state[0]-east,state[1]-north,state[2]-up,(90-v[yaw])*Math.PI/180,v[pitch]*Math.PI/180,-v[bank]]};
        return keys.map(key=>values[key]);
      },advance(){
        state=player.frame(dt);
        this.time=player.time();
      }};
    }};
  };
}

export function createLocalTrainingPlant(){
  const lanes=[];
  let open;
  return {label:flightTraining.label+' · CPU',maxLanes:f16Task.maxCpuLanes,
    async reset(requests){
      if(requests.length>this.maxLanes)throw Error('Too many F-16 training lanes');
      open??=await openExercise();
      while(lanes.length<requests.length)lanes.push(open());
      return requests.map((request,i)=>lanes[i].restart(request));
    },
    advance(models){for(const model of models)model.advance();},
    close(){for(const lane of lanes)lane.close();lanes.length=0;}
  };
}
