import {groundParameters} from './microduck-ground.mjs';
import {requireComponentCoSimulation} from './fmi3/co-simulation.mjs';
import {bindMicroduck} from './microduck-physics.mjs';

// Ocean owns model selection, scene geometry, and placement in the plant frame.
const assets=new URL('./microduck/',import.meta.url);
const actionFiles={pick:'alpha_ground_pick.onnx',stand:'BEST_alpha_stand.onnx',sit:'BEST_alpha_sitstand.onnx',
  kickLeft:'ball_kick_left.onnx',kickRight:'ball_kick_right.onnx',roller:'BEST_roller.onnx',crouch:'BEST_roller_crouch.onnx'};
const runtimes=new Map();
async function loadRuntime(terrain,rollers,positionServo,boardwalkRequested){
  const directory=new URL(rollers?'rollers/':terrain?'island/':'prebuilt/',assets);
  const [{loadFmuIndex,openFmuSession},{modelOptions},{wholeModelOptions,PAGE_FIXED_VALUES,scalarNames},ort,response]=await Promise.all([
    import(new URL('fmu-session.js',assets)),import(new URL('simulation-options.js',assets)),import(new URL('fmu-page-contract.js',assets)),
    import(new URL('vendor/onnxruntime-1.31.1/ort.js',assets)),fetch(new URL('manifest.json',directory),{cache:'no-cache'})
  ]);
  if(!response.ok)throw Error('MicroDuck runtime manifest could not be loaded');
  const manifest=await response.json();
  const boardwalk=boardwalkRequested?manifest.boardwalk:undefined;
  if(boardwalkRequested&&!boardwalk)throw Error('This Ocean build does not include the MicroDuck boardwalk FMU');
  const offer=boardwalk??(terrain?manifest:manifest.models.MicroduckJawLocked.fmu);
  const base=new URL(offer.index,directory);
  const vendor=new URL('vendor/onnxruntime-1.31.1/',assets);
  ort.env.wasm.numThreads=1;
  ort.env.wasm.wasmPaths={
    mjs:new URL('ort-wasm-simd-threaded.js',vendor).href,wasm:new URL('ort-wasm-simd-threaded.wasm',vendor).href
  };
  const actions=new Map();
  function motionPolicy(motion){
    if(!actions.has(motion)){
      const url=motion==='walk'?new URL('policies/velstand.onnx',assets):
        new URL('assets/microduck-policies/'+actionFiles[motion],import.meta.url);
      actions.set(motion,ort.InferenceSession.create(url.href,{executionProviders:['wasm']}));
    }
    return actions.get(motion);
  }
  const [index,,hulls]=await Promise.all([loadFmuIndex(base,offer.sha256),motionPolicy(rollers?'roller':'walk'),
    boardwalk&&fetch(new URL(boardwalk.hulls.file,directory),{integrity:boardwalk.hulls.integrity}).then(response=>{
      if(!response.ok)throw Error('MicroDuck boardwalk collision geometry could not be loaded');
      return response.json();
    })]);
  requireComponentCoSimulation(index);
  if(terrain&&!rollers){
    for(const motion of ['stand','sit']){
      void motionPolicy(motion).catch(error=>{
        actions.delete(motion);
        console.warn('MicroDuck '+motion+' policy preload:',error);
      });
    }
  }
  const {parameters}=wholeModelOptions(modelOptions('MicroduckJawLocked'));
  if(rollers){parameters['plant.leftSoleContact.k']=0;parameters['plant.rightSoleContact.k']=0;}
  const options={parameters,fixedValues:PAGE_FIXED_VALUES};
  let direct;
  function warm(){
    if(!terrain||boardwalk)return;
    const files=positionServo?offer.positionServo:offer.browser;
    if(!files&&positionServo)throw Error('MicroDuck position-servo build is missing');
    if(!files)return;
    direct??=import('./microduck-direct.mjs').then(({prepareMicroduckDirect})=>prepareMicroduckDirect(directory,files))
      .catch(error=>{
        if(positionServo){direct=undefined;throw error;}
        console.warn('MicroDuck direct runtime:',error);
      });
    return direct;
  }
  async function open(spawn){
    const create=await warm();
    if(create){
      try{return await create(options);}
      catch(error){if(positionServo)throw error;console.warn('MicroDuck direct initialization:',error);}
    }
    if(boardwalk){
      const origin={};
      if(spawn){
        const point=[spawn.site.x,spawn.site.y,spawn.top];
        for(const name of ['localOrigin','spawnSurface']){
          point.forEach((value,i)=>{origin[name+'['+(i+1)+']']=value;});
        }
      }
      const session=await openFmuSession({index,base,parameters:{...hulls,...origin}});
      session.fittedGround=true;
      return session;
    }
    const fittedGround=index.variables.some(variable=>variable.name==='plant.leftSoleContact.vertices');
    const session=await openFmuSession({index,base,...options,parameters:groundParameters(parameters,fittedGround)});
    session.fittedGround=fittedGround;
    return session;
  }
  return {open,warm,variables:index.variables,scalarNames,motionPolicy,
    tensor:values=>new ort.Tensor('float32',values,[1,61])};
}

function runtimeFor(terrain,rollers,positionServo,boardwalk=false){
  const key=(rollers?'rollers':terrain?'island':'flat')+(positionServo?'-position':'')+(boardwalk?'-boardwalk':'');
  if(!runtimes.has(key))runtimes.set(key,loadRuntime(terrain,rollers,positionServo,boardwalk).catch(error=>{runtimes.delete(key);throw error;}));
  return runtimes.get(key);
}

export async function preloadMicroduck(rollers,positionServo=false){
  await (await runtimeFor(true,rollers,positionServo)).warm();
}

export async function openMicroduck(terrain=false,rollers=false,positionServo=false,{spawn,boardwalk:requested=false}={}){
  const {open,motionPolicy,variables,scalarNames,tensor}=await runtimeFor(terrain,rollers,positionServo,
    requested&&terrain&&positionServo&&!rollers);
  const model=await open(spawn);
  return bindMicroduck(model,{terrain,rollers,motionPolicy,tensor,variables,scalarNames});
}
