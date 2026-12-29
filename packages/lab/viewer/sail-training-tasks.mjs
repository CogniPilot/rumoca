import {rollout,SailStart,SailLaunch,SailCourse,SailObservation,SailScore,SailTrim} from './gui-charts.mjs';

const helm=['Rudder','Mainsheet winch rate'];
const hobieTrims=['Main traveler','Jib traveler','Jib sheet','Downhaul','Outhaul','Jib halyard','Crew fore/aft','Crew port/starboard'];
const fields=['east','north','heave','heading','pitch','heel','windEast','windNorth','ve','vn','yawRate','payout'];
const crewFields=['ballastX','ballastY','ballastZ'];
const waveFields=['swellAmplitude','swellK','swellBearing','swellPhase'];
const features=['Bias','True wind speed','True wind angle sin','True wind angle cos',
  'Apparent wind speed','Apparent wind angle sin','Apparent wind angle cos',
  'Course error sin','Course error cos','Forward speed','Lateral speed','Heel sin','Yaw rate','Mainsheet payout'];

function wind(m,pointOfSail){
  return {windEast:m.get('windEast'),windNorth:m.get('windNorth'),heading:m.get('heading'),pointOfSail};
}
export function signedWindAngle(model){return SailCourse(wind(model,0)).angle;}
function sailing(m,target){
  return {...wind(m,target.pointOfSail),ve:m.get('ve'),vn:m.get('vn'),heel:m.get('heel'),yawRate:m.get('yawRate')};
}
async function loadSwellPresets(plant){
  const {loadInstance}=await import('./fmi3/instance.mjs');
  const model=await loadInstance(plant,{});
  try{
    const [amplitudes,numbers,frequencies]=model.getMany(['swellPresetAmplitudes','swellPresetWaveNumbers','swellPresetFrequencies']);
    const bearing=model.get('swellBearing');
    return rollout.seaStates.map((launchSeaState,i)=>({bearing,inputs:{launchSeaState,
      swellAmplitude:amplitudes[i],swellK:numbers[i],swellOmega:frequencies[i]}}));
  }finally{model.close();}
}
function sailingTask(id,label,plant,cat){
  return {id,label,plant,dt:rollout.dt,ticksPerDecision:rollout.sailSteps,sailing:true,waveGrid:cat,
    prepareScenarios:cat?()=>loadSwellPresets(plant):undefined,
    summary:cat?"Sail the requested point of sail across wind and swell conditions. Control the rudder, sheets, travelers, sail tension, and crew position.":"Sail the requested point of sail on either tack. Control the rudder, shared sheet winch and boom vang to make progress along the course.",
    actionNames:[...helm,...(cat?hobieTrims:['Boom vang'])],
    featureNames:features,outputs:[...fields,'trim','rudder',...(cat?[...crewFields,...waveFields]:[])],
    rigPose:model=>[...model.get('trim'),model.get('rudder'),...(cat?[...crewFields,...waveFields].map(field=>model.get(field)):[])],
    scenario(draw,presets){
      const {pointOfSail,seaIndex,...start}=SailStart({tack:draw(),course:draw(),bearing:draw(),
        breeze:draw(),launch:draw(),error:draw(),sea:presets?draw():0,presets:presets?.length??0});
      const sea=presets?.[seaIndex];
      const launch=SailLaunch({cat:Number(cat),phase:sea?draw():.5,
        waveNumber:sea?.inputs.swellK??1,bearing:sea?.bearing??0});
      return {pointOfSail,inputs:{...sea?.inputs,...start,...launch}};
    },
    observe(m,target){
      return Object.values(SailObservation({...sailing(m,target),payout:m.get('payout')}));
    },
    act(m,_target,[rudder,trim,traveler,jibCar=0,jibSheet=0,downhaul=0,outhaul=0,halyard=0,crewX=0,crewY=0]){
      m.set('rudderInput',rudder);m.set('trimInput',trim);
      const settings=SailTrim({traveler,jibCar,jibSheet,downhaul,outhaul,halyard,crewX,crewY});
      if(cat)for(const [key,value] of Object.entries(settings))m.set(key,value);
      else m.set('vangInput',settings.mainCarInput);
    },
    reward:(m,target)=>SailScore(sailing(m,target)).reward,
    pose:m=>['east','north','heave','heading','pitch','heel'].map(k=>m.get(k))
  };
}
const hobie=sailingTask('hobie16','Hobie 16','Hobie16',true);
hobie.pretrained=async()=>{
  const response=await fetch(new URL('./assets/hobie16-policy.json',import.meta.url));
  if(!response.ok)throw Error('Cannot load the Hobie 16 policy');
  return (await response.json()).weights;
};
export const sailTrainingTasks=[hobie,sailingTask('sailboat','Sloop','Sailboat',false)];
