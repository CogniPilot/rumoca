export const microduckModel='MicroduckWholeSystem';
export const microduckDt=.02;
export const microduckWalkingBatch=4;
export const microduckRecoveryWaterClearance=.15;
const indexed=(name,length)=>Array.from({length},(_,i)=>name+'['+(i+1)+']');
const bodyNames=Array.from({length:15},(_,i)=>[
  ...Array.from({length:3},(_,j)=>'bodyPosition['+(i+1)+','+(j+1)+']'),
  ...Array.from({length:9},(_,j)=>'bodyRotation['+(i+1)+','+(Math.floor(j/3)+1)+','+(j%3+1)+']')
]).flat();
const controlNames=['forwardVelocity','lateralVelocity','steeringRate',...indexed('previousPolicyAction',14),
  ...indexed('previousCommand',3),'hasPreviousPositionCommand',...indexed('previousPositionCommand',15),
  ...indexed('policyAction',14),'usePolicyController','usePolicyPosition'];
const policyJoint=[0,1,2,3,4,5,6,7,8,10,11,12,13,14];
const policyCommandOffset=48;
const flatMatrix=(name,rows,columns)=>Array.from({length:rows},(_,i)=>
  Array.from({length:columns},(_,j)=>`${name}[${i+1},${j+1}]`)).flat();

const contactForces=['plant.leftSoleContact.fz','plant.rightSoleContact.fz'];
const probeNames=flatMatrix('groundProbe',17,3);
const collisionOutputs=['groundShapes','headGroundWire','selfShapes','selfContactStatus','obstacleContactStatus'];
const obstacleNames=['obstacleBoxes','obstacleCapsules'];
const rollerOutputs=['wheelPose','wheelRate','wheelLoad','wheelProbe','wheelDimensions'];

export function bindMicroduck(model,{terrain,rollers,motionPolicy,tensor,variables,scalarNames}){
  const shapes=new Map(variables.map(({name,dimensions})=>[name,dimensions??[]]));
  // The browser reactor inventory describes the actual artifact in use.
  const dimensions=model.dimensions?name=>model.dimensions(name):name=>shapes.get(name);
  const hasNumericFall=dimensions('poseFallen')?.length===0;
  const extras=rollers?[...collisionOutputs,...rollerOutputs]:collisionOutputs;
  const collisions=terrain?extras.flatMap(name=>{
    const shape=dimensions(name);
    return shape?[[name,scalarNames(name,shape)]]:[];
  }):[];
  const obstacleInputs=terrain&&obstacleNames.every(name=>dimensions(name))?
    obstacleNames.flatMap(name=>scalarNames(name,dimensions(name))):[];
  let bind,actionBinding,observe,commands,poses,ground,direct,holdPosition,homes,clockStart,stepIndex,priorMotion='walk';
  let windBinding,obstacleBinding,obstacleValues,tofBinding,environment,gripOffset,neckRead,waterProbeInputs,waterProbeOutputs;
  const windValues=new Float64Array(3),tofValues=new Float64Array(129);
  const inputs=new Float64Array(controlNames.length);
  const directInputs=new Float64Array(17);
  const observationValues=new Float32Array(61);
  const observationTensor=tensor(observationValues);
  const flatSkateGround=rollers?new Float64Array(29):null;
  const encode=names=>JSON.stringify(names);
  function bindValues(){
    windBinding=dimensions('windENU')?model.bind_inputs(encode(indexed('windENU',3))):undefined;
    tofBinding=undefined;environment=gripOffset=neckRead=undefined;
    waterProbeInputs=waterProbeOutputs=undefined;
    const soles=dimensions('soleForce')?indexed('soleForce',2):contactForces;
    const frameNames=[...bodyNames,hasNumericFall?'poseFallen':'fallen',...(terrain?[...probeNames,...soles]:[]),
      ...collisions.flatMap(([,names])=>names)];
    if(dimensions('gripActive')){
      environment=model.bind_inputs(encode(['gripActive',...indexed('gripTarget',3),...indexed('gripVelocity',3),'waterHeight',...indexed('waterVelocity',3)]));
      gripOffset=frameNames.length;
      frameNames.push(...indexed('gripForce',3),'gripUtilization',...indexed('beakVelocity',3),'gripCapacity');
    }
    if(dimensions('waterProbeTiles')){
      waterProbeInputs=model.bind_inputs(encode(['waterProbeEnabled','waterProbeTide',...indexed('waterProbeSwell',4),
        ...indexed('waterProbeOffset',3),...flatMatrix('waterProbeOrigin',2,2),...indexed('waterProbeSpacing',2),
        ...scalarNames('waterProbeTiles',[2,4,4])]));
      waterProbeOutputs=model.bind_outputs(encode(['sampledWaterHeight','sampledWaterCovered']));
    }
    bind=model.bind_inputs(encode(controlNames));
    observe=model.bind_outputs(encode(indexed('policyObservation',61)));
    actionBinding=model.bind_inputs(encode(indexed('policyAction',14)));
    commands=model.bind_outputs(encode([...indexed('filteredCommand',3),...indexed('positionCommand',15)]));
    poses=model.bind_outputs(encode(frameNames));
    if(terrain){
      if(dimensions('groundHeight'))ground=model.bind_inputs(encode([...indexed('groundHeight',17),...(rollers?[...indexed('wheelGroundHeight',4),...flatMatrix('wheelGroundSlope',4,2)]:[])]));
      if(obstacleInputs.length)obstacleBinding=model.bind_inputs(encode(obstacleInputs));
      if(obstacleBinding!==undefined&&obstacleValues)model.write_bound(obstacleBinding,obstacleValues);
      direct=model.bind_inputs(encode([...indexed('policyPosition',15),'usePolicyController','usePolicyPosition']));
      holdPosition=model.bind_outputs(encode(indexed('commandedPosition',15)));
      homes=model.read_bound(model.bind_outputs(encode(indexed('policyJointHome',14))));
      directInputs.fill(0);directInputs[16]=1;
    }
    priorMotion='walk';
    clockStart=model.time();stepIndex=0;
    inputs.fill(0);inputs[inputs.length-2]=inputs[inputs.length-1]=1;
  }
  function frame(){
    const values=model.read_bound(poses);
    if(!values.every(Number.isFinite))throw Error('Nonfinite MicroDuck pose');
    // Both FMI adapters return an owned snapshot. Keep its views together
    // when the worker transfers this tick to the renderer or the taxi.
    const sample={rig:values.subarray(0,180),fallen:!!values[180],time:model.time()};
    if(gripOffset!==undefined)sample.grip=values.subarray(gripOffset);
    if(terrain){
      sample.fittedGround=!!model.fittedGround;
      sample.probes=values.subarray(181,232);sample.soleForces=values.subarray(232,234);
      let offset=234;
      for(const [key,names] of collisions){sample[key]=values.subarray(offset,offset+names.length);offset+=names.length;}
      if(rollers){
        sample.soleForces[0]=sample.wheelLoad[0]+sample.wheelLoad[1];
        sample.soleForces[1]=sample.wheelLoad[2]+sample.wheelLoad[3];
        sample.rollers=true;
      }
    }
    return sample;
  }
  async function infer(motion,observation){
    const policy=await motionPolicy(motion);
    observationValues.set(observation);
    const result=await policy.run({[policy.inputNames[0]]:observationTensor});
    const actions=result[policy.outputNames[0]]?.data;
    if(actions?.length!==14||!actions.every(Number.isFinite))throw Error('Invalid MicroDuck '+motion+' policy output');
    return actions;
  }
  function step(){
    // Match the scheduled policy clock at every communication boundary.
    model.advance_to(clockStart+(stepIndex+1)*microduckDt);
    stepIndex++;
  }
  async function moveDirect(motion,twist,job){
    if(motion==='hold'){
      if(priorMotion!=='hold')directInputs.set(model.read_bound(holdPosition));
    }else{
      if(motion!==priorMotion&&['stand','sit','pick'].includes(motion))inputs.fill(0,3,17);
      inputs[inputs.length-2]=0;
      model.write_bound(bind,inputs);
      const observation=model.read_bound(observe);
      observation.set(motion==='roller'?[Math.max(-.5,Math.min(.6,twist[0])),0,Math.max(-.3,Math.min(.3,twist[2]))]:twist,
        policyCommandOffset);
      if(motion==='pick')observation.fill(0,policyCommandOffset+3);
      job?.phase('Control inputs and observation', 'input');
      const actions=await infer(motion==='hang'?'stand':motion,observation);
      job?.phase('ONNX inference', 'control');
      // Pollen's simulator uses unit-scale radians relative to the standing pose.
      // The FMU still computes the servo drive, joint stops and contact response.
      for(let joint=0;joint<policyJoint.length;joint++)directInputs[policyJoint[joint]]=homes[joint]+actions[joint];
      if(motion==='hang'){
        // Seat an upward pull toward the throat by pitching the nose down.
        // Both pitch axes are local +Z and the beak points along head -Z.
        neckRead??=model.bind_outputs(encode(['jointPosition[6]','jointPosition[7]',
          ...[7,8,10].flatMap(link=>[1,2,3].map(row=>'bodyRotation['+link+','+row+',3]'))]));
        const [qNeck,qHead,nx,ny,,hx,hy,,bx,by,bz]=model.read_bound(neckRead);
        const jn=ny*bx-nx*by,jh=hy*bx-hx*by;
        const correction=(bz-Math.sin(Math.PI/6))/(jn*jn+jh*jh+.08);
        const clip=(value,limit)=>Math.max(-limit,Math.min(limit,value));
        directInputs[5]=Math.max(-Math.PI/2,Math.min(Math.PI/3,qNeck+clip(jn*correction,.24)));
        directInputs[6]=clip(qHead+clip(jh*correction,.24),Math.PI/2);
      }
      inputs.set(actions,3);
    }
    model.write_bound(direct,directInputs);
    job?.phase('Command mapping', 'control');
    step();
    job?.phase('FMI solve', 'solve');
    inputs.set(directInputs.subarray(0,15),21);
    inputs[20]=1;
  }
  try{bindValues();}catch(error){model.free();throw error;}
  return {frame,get needsGroundInputs(){return ground!==undefined;},
    get hasWaterProbe(){return waterProbeInputs!==undefined;},
    setWind(values){
      if(windBinding===undefined)return;
      windValues.set(values);
      model.write_bound(windBinding,windValues);
    },
    setWaterSnapshot(snapshot,offset){
      const values=new Float64Array([1,snapshot.tide,...snapshot.swell,...offset,
        ...snapshot.origins,...snapshot.spacing,...snapshot.tiles]);
      model.write_bound(waterProbeInputs,values);
    },
    sampleWater(){
      const [height,covered]=model.read_bound(waterProbeOutputs);
      return covered===1&&Number.isFinite(height)?height:undefined;
    },
    checkpoint(){
      if(!model.checkpoint)throw Error('This MicroDuck FMI component does not support state transfer');
      return {plant:model.checkpoint(),clockStart,stepIndex,priorMotion,inputs:inputs.slice(),directInputs:directInputs.slice()};},
    restore(saved){
      if(!Number.isFinite(saved?.clockStart)||!Number.isSafeInteger(saved.stepIndex)||saved.stepIndex<0||
        typeof saved.priorMotion!=='string'||!(saved.inputs instanceof Float64Array)||saved.inputs.length!==inputs.length||
        !(saved.directInputs instanceof Float64Array)||saved.directInputs.length!==directInputs.length)throw Error('Invalid MicroDuck control state');
      if(!model.restore)throw Error('This MicroDuck FMI component does not support state transfer');
      model.restore(saved.plant);clockStart=saved.clockStart;stepIndex=saved.stepIndex;priorMotion=saved.priorMotion;
      inputs.set(saved.inputs);directInputs.set(saved.directInputs);},
    setEnvironment(values){if(environment)model.write_bound(environment,values);},setTof({distance_mm,status,t_ns}){
    tofBinding??=model.bind_inputs(encode([...flatMatrix('lidarRange',8,8),...flatMatrix('lidarValid',8,8),'lidarTimestamp']));
    for(let i=0;i<64;i++){
      const valid=status[i]===5;
      tofValues[i]=valid?distance_mm[i]/1000:4;
      tofValues[64+i]=valid?1:0;
    }
    tofValues[128]=t_ns*1e-9;
    model.write_bound(tofBinding,tofValues);
  },reset(){model.reset();bindValues();return frame();},setObstacles(values){
    obstacleValues=values;
    if(obstacleBinding!==undefined)model.write_bound(obstacleBinding,values);
  },async advance(twist,heights,motion='walk',job){
    if(ground!==undefined){
      // A caller supplying only the 17 pad and four wheel heights describes level patches.
      if(flatSkateGround&&heights?.length===21){flatSkateGround.set(heights);heights=flatSkateGround;}
      model.write_bound(ground,heights);
    }
    if(rollers&&motion==='walk')motion='roller';
    if(terrain&&motion!=='walk'){
      await moveDirect(motion,twist,job);
      priorMotion=motion;
      return frame();
    }
    if(priorMotion==='sit'||priorMotion==='stand')inputs.fill(0,3,17);
    if(priorMotion!=='walk')inputs.fill(0,17,20);
    priorMotion='walk';
    inputs[inputs.length-2]=1;
    inputs.set(twist,0);
    model.write_bound(bind,inputs);
    const observation=model.read_bound(observe);
    job?.phase('Control inputs and observation', 'input');
    const actions=await infer('walk',observation);
    job?.phase('ONNX inference', 'control');
    inputs.set(actions,36);
    model.write_bound(actionBinding,inputs.subarray(36,50));
    const mapped=model.read_bound(commands);
    job?.phase('Command mapping', 'control');
    step();
    job?.phase('FMI solve', 'solve');
    inputs.set(actions,3);inputs.set(mapped.subarray(0,3),17);
    inputs[20]=1;inputs.set(mapped.subarray(3),21);
    return frame();
  },close:()=>model.free()};
}
