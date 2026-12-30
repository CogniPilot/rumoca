import {clearWeather} from './weather-timeline.mjs';
import {adapterName} from "./frame-queue.mjs";
import controls,{Illumination,SkyStyle,skyChoices} from './gui-actions.mjs';
import {recordedBytes} from './wreck-field-bytes.mjs';

const defaultSky=skyChoices[controls.sky.initialValue];
const byWire=new Map(Object.values(skyChoices).map(choice=>[choice.wire,choice]));
export const skyModes=Object.freeze([...byWire.keys()]);
export const skyChoice=name=>skyChoices[name]??byWire.get(name)??defaultSky;

export function illumination(sky, time, sample={}) {
  const choice=skyChoice(sky);
  const {preset}=choice.needsObserver&&!sample.sun ? defaultSky : choice;
  const [sunE,sunN,sunU]=sample.sun??[0,0,0];
  const [moonE,moonN,moonU,fraction]=sample.moon??[0,0,0,0];
  const light=Illumination({preset,clock_s:time,storm:sample.stormStrength??0,
    sunE,sunN,sunU,moonE,moonN,moonU,fraction});
  const style=SkyStyle({sunUp:light.up,warm:light.warm,visibility:sample.opticalRange??0});
  return {sun:[light.east,light.north,light.up],altitudeSine:light.up,
    moon:[light.lunarEast,light.lunarNorth,light.lunarUp,light.phase],moonlight:light.moonlight,
    key:light.direct,fill:light.fill,color:style.keyColor,style};
}

// The same compiled Weather.Sample and Astronomy observer run in rumoca-lab.
const address = path => new URL('./assets/' + path, import.meta.url);
async function load(path, signal) {
  const response = await fetch(address(path), {signal});
  if (!response.ok) throw new Error('Missing Earth resource ' + path);
  return response.arrayBuffer();
}

export async function loadWeatherModel(signal, dirty=()=>{}, warning=console.warn) {
  const binary = await load('modelica-render/weather.wasm', signal);
  const {instance: {exports: model}} = await WebAssembly.instantiate(binary);
  let installed;
  function projectLights(lamps, camera) {
    if (!lamps?.length || !model.project_lamps) return;
    if (installed!==lamps) {
      const target=model.kernel_buffer(lamps.byteLength);
      new Uint8Array(model.memory.buffer,target,lamps.byteLength).set(lamps);
      if (!model.install_lamps()) throw new Error('Invalid ground light records');
      installed=lamps;
    }
    new Float32Array(model.memory.buffer,model.lamp_camera(),25).set(camera);
    const start=model.project_lamps();
    return new Uint8Array(model.memory.buffer,start,512*16*model.lamp_rows());
  }
  let pending, loading, catalog, mappedDay;
  function mapStars(utc) {
    const day=Math.floor(utc/86400);
    if (day===mappedDay) return;
    const ptr=model.catalog_map(utc);
    if (!ptr) throw new Error('Invalid Hipparcos catalog');
    const width=model.catalog_width(),height=model.catalog_height();
    const data=new Float32Array(model.memory.buffer,ptr,width*height*4).slice();
    catalog={width,height,data};
    mappedDay=day;
  }
  async function stars(utc) {
    try {
      const binary=await load('astronomy/hipparcos.bin',signal);
      const ptr=model.catalog_buffer(binary.byteLength);
      new Uint8Array(model.memory.buffer,ptr,binary.byteLength).set(new Uint8Array(binary));
      mapStars(utc);
      dirty();
    } catch (error) {
      if(!signal.aborted)warning(error.message + '. Catalog stars are unavailable.');
    }
  }
  async function planets() {
    try {
      // A host of the site refuses a file as large as the kernel, so the site publishes it in parts.
      const kernel = await recordedBytes('de440s.json', address('astronomy/'), signal);
      const pointer = model.kernel_buffer(kernel.byteLength);
      new Uint8Array(model.memory.buffer, pointer, kernel.byteLength).set(new Uint8Array(kernel));
      if (!model.install_kernel()) throw new Error('Invalid DE440s ephemeris');
      dirty();
    } catch (error) {
      if (!signal.aborted) warning(error.message + '. Planet positions are unavailable.');
    }
  }
  const observe = (sample, utc, origin, night=false, observer=[0,0]) => {
    const {east, north, kelvin, rain, snow, hail=clearWeather.hail, visibility=clearWeather.visibility, low, middle, high} = sample;
    if (night) {
      loading ??= stars(utc);
      pending ??= planets();
      if (catalog) mapStars(utc);
    }
    const inputs = new Float64Array(model.memory.buffer, model.weather_inputs(), 15);
    inputs.set([east,north,rain,snow,hail,visibility,low,middle,high,utc,origin?.latitude??0,origin?.longitude??0,observer[0],observer[1],kelvin]);
    if (model.weather_evaluate() !== 0) throw new Error('Modelica weather evaluation failed.');
    const output = new Float64Array(model.memory.buffer, model.weather_outputs(), 53);
    const [speed,bearing,snowMix,precipitationGain,cloudCover,storm,opticalRange,stormStrength] = output;
    return {
      catalog,projectLights,
      speed,bearing,snowMix,precipitationGain,cloudCover,storm:storm!==0,opticalRange,stormStrength,
      rotation:output.slice(8,17), sun:[output[17],output[18],output[19]],
      moon:output.slice(21,25), planets:output.slice(25),
    };
  };
  observe.projectLights = projectLights;
  observe.inspectWaves = (frame,body,eye,layer) => {
    if (!frame?.spacing || !model.inspect_waves) return;
    if (layer==='near' || layer==='contours') {
      if (!model.inspect_wake || frame.wake?.length!==model.wake_inputs()) return;
      const side=model.wake_side();
      new Float32Array(model.memory.buffer,model.wake_buffer(),frame.wake.length).set(frame.wake);
      const offset=model.inspect_wake(body.x,-body.z,frame.tide,Number(layer==='contours'));
      if (offset) return {
        side, points:new Float32Array(model.memory.buffer,offset,3*side*side),
        range:new Float32Array(model.memory.buffer,model.wake_range(),2),
        lines:new Float32Array(model.memory.buffer,model.wake_lines(),7*model.wake_line_count()),
      };
      return;
    }
    const side = model.wave_side(), src = frame.incident.image.data;
    const data = new Float32Array(model.memory.buffer,model.wave_buffer(),src.length + 6);
    data.set([frame.tide, frame.spacing]);
    frame.swell.toArray(data,2);
    data.set(src,6);
    const offset = model.inspect_waves(body.x,-body.z,eye.x,-eye.z,layer==='wind'?1:layer==='swell'?2:0);
    if(offset) return {side,points:new Float32Array(model.memory.buffer,offset,3*side*side)};
  };
  return observe;
}

// Both entry points use the same packed survey and tile directory as LampGrid.
// The Render pass reads the completed texture directly.
export async function surveyPipeline(device, signal) {
  const response=await fetch(address('modelica-render/LampBindings.wgsl'),{signal});
  if(!response.ok) throw Error('Ground light projection is unavailable');
  const module=device.createShaderModule({label:'Modelica ground lights',code:await response.text()});
  const [project,publish]=await Promise.all(['project_survey','publish_survey'].map(entryPoint=>
    device.createComputePipelineAsync({layout:'auto',compute:{module,entryPoint}})));
  const uniform=device.createBuffer({size:112,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
  const usage=GPUBufferUsage.STORAGE|GPUBufferUsage.COPY_DST;
  let source,records,heads,lamps,groups;
  return (encoder,bytes,view)=>{
    const count=bytes.byteLength/20;
    const length=Math.ceil(view[22]/16)*Math.ceil(view[23]/16);
    if(source!==bytes || heads.size!==(length+1)*4) {
      if(source!==bytes) {
        records?.destroy();
        records=device.createBuffer({size:bytes.byteLength,usage});
        device.queue.writeBuffer(records,0,bytes);
        source=bytes;
      }
      heads?.destroy();
      heads=device.createBuffer({size:(length+1)*4,usage});
      lamps?.destroy();
      // At most nine 16-pixel tiles along each axis for a 63.75-pixel radius.
      const rows=Math.min(4096,Math.ceil((length+81*count)/512));
      lamps=device.createTexture({size:[512,rows],format:'rgba32uint',
        usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.STORAGE_BINDING});
      const resources=[{buffer:uniform},{buffer:records},{buffer:heads},lamps.createView()];
      groups=[project,publish].map((pipeline,i)=>device.createBindGroup({
        layout:pipeline.getBindGroupLayout(0),entries:(i?[2,3]:[0,1,2,3]).map(binding=>({binding,resource:resources[binding]}))}));
    }
    device.queue.writeBuffer(uniform,0,view);
    encoder.clearBuffer(heads);
    const pass=encoder.beginComputePass({label:'Ground lights'});
    pass.setPipeline(project);
    pass.setBindGroup(0,groups[0]);
    pass.dispatchWorkgroups(Math.ceil(count/64));
    pass.setPipeline(publish);
    pass.setBindGroup(0,groups[1]);
    pass.dispatchWorkgroups(Math.ceil(length/64));
    pass.end();
    return lamps;
  };
}

function identifyGraphics(adapter) {
  const info=adapter.info??{};
  return {
    name:adapterName(adapter),
    info:Object.fromEntries(['vendor','architecture','device','description','subgroupMinSize','subgroupMaxSize',
      'isFallbackAdapter'].filter(k=>info[k]!==undefined&&info[k]!=='').map(k=>[k,info[k]])),
    limits:Object.fromEntries(Object.keys(Object.getPrototypeOf(adapter.limits))
      .filter(k=>typeof adapter.limits[k]==='number').map(k=>[k,adapter.limits[k]])),
    features:[...adapter.features].sort(),
  };
}

function webGLInfo() {
  const canvas=document.createElement('canvas');
  const gl=canvas.getContext('webgl2')??canvas.getContext('webgl');
  if(!gl)return;
  const debug=gl.getExtension('WEBGL_debug_renderer_info');
  const result={renderer:gl.getParameter(debug?.UNMASKED_RENDERER_WEBGL??gl.RENDERER),
    version:gl.getParameter(gl.VERSION),maxTextureSize:gl.getParameter(gl.MAX_TEXTURE_SIZE),
    maxRenderbufferSize:gl.getParameter(gl.MAX_RENDERBUFFER_SIZE)};
  gl.getExtension('WEBGL_lose_context')?.loseContext();
  return result;
}

async function identifySystem(adapter) {
  const hints=await navigator.userAgentData?.getHighEntropyValues?.(['architecture','bitness','model','platformVersion'])
    .catch(()=>null);
  const system=[hints?.platform??navigator.platform,hints?.platformVersion,hints?.architecture,
    hints?.bitness&&hints.bitness+'-bit',hints?.model].filter(Boolean).join(' · ');
  const graphics=adapter && identifyGraphics(adapter);
  const gl=webGLInfo();
  const simd=WebAssembly.validate(Uint8Array.of(0,97,115,109,1,0,0,0,1,5,1,96,0,1,123,3,2,1,0,10,10,1,8,0,65,0,253,15,253,98,11));
  const alternative=await navigator.gpu?.requestAdapter({powerPreference:'low-power'}).catch(()=>null);
  const low=alternative && identifyGraphics(alternative);
  return {system,threads:navigator.hardwareConcurrency,memory:navigator.deviceMemory,gl,graphics,simd,
    low:low && JSON.stringify(low)!==JSON.stringify(graphics) ? low:null,
    shared:typeof SharedArrayBuffer!=='undefined',screen:[screen.width,screen.height,devicePixelRatio]};
}

async function compareLights(device, survey, lights, view, samples, signal) {
  const cpu=[], gpu=[];
  const project=device && await surveyPipeline(device,signal);
  let target;
  async function run(compute,values) {
    signal.throwIfAborted();
    const start=performance.now();
    if(compute) {
      const encoder=device.createCommandEncoder();
      project(encoder,lights,view);
      device.queue.submit([encoder.finish()]);
    } else {
      const grid=survey.projectLights(lights,view);
      if(device){
        const rows=grid.byteLength/8192;
        target??=device.createTexture({size:[512,rows],format:'rgba32uint',
          usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST});
        device.queue.writeTexture({texture:target},grid,{bytesPerRow:8192},[512,rows]);
      }
    }
    const host=performance.now()-start;
    if(device)await device.queue.onSubmittedWorkDone();
    values.push([host,performance.now()-start]);
  }
  for(let i=0;i<=samples;i++) {
    if(device && i%2)await run(true,gpu);
    await run(false,cpu);
    if(device && !(i%2))await run(true,gpu);
  }
  target?.destroy();
  const medians=list=>[0,1].map(k=>list.slice(1).map(pair=>pair[k]).sort((a,b)=>a-b)[samples>>1]??-1);
  return [...medians(cpu),...medians(gpu)];
}

// An end-to-end survey is an independent validation exercise. Only the
// device probes above are included in the model the scheduler uses.
export async function checkLighting(signal) {
  const [{requestAdapter},{hardwareText:config}]=await Promise.all([
    import('./frame-queue.mjs'),import('./gui-launcher.mjs')]);
  const [adapter,survey,response]=await Promise.all([requestAdapter().catch(()=>null),loadWeatherModel(signal),
    fetch(new URL('./ground-lights/'+config.source+'.bin',import.meta.url),{signal})]);
  if(!response.ok)throw Error(config.unavailable);
  const lights=new Uint8Array(await response.arrayBuffer());
  const device=await adapter?.requestDevice().catch(()=>null);
  const view=new Float32Array(config.view);
  try {
    device?.pushErrorScope('validation');
    const results=[];
    for(const sun of [config.daySun,view[20]]) {
      view[20]=sun;
      const times=await compareLights(device,survey,lights,view,config.samples,signal);
      results.push({times});
    }
    const error=await device?.popErrorScope();
    if(error)throw error;
    signal.throwIfAborted();
    return results;
  } finally { device?.destroy(); }
}

export async function measureHardware(signal,report) {
  const [{requestAdapter,saveMeasurements,workerMeasurements,deviceMeasurements},{hardwareText:config},{labRuntime}]=await Promise.all([
    import('./frame-queue.mjs'),import('./gui-launcher.mjs'),import('./modelica-gltf.mjs')]);
  const adapter=await requestAdapter().catch(()=>null);
  const system=await identifySystem(adapter);
  signal.throwIfAborted();
  report(system);
  const [api,cpu]=await Promise.all([labRuntime(),workerMeasurements(signal)]);
  system.cpu=cpu;
  system.curves=api.processorCurves(cpu);
  report(system);
  const requiredFeatures=adapter?.features.has('shader-f16')?['shader-f16']:[];
  const device=await adapter?.requestDevice({requiredFeatures}).catch(()=>null);
  if(device) {
    try {
      Object.assign(system,await deviceMeasurements(device,api,signal,config.samples));
    } catch(error) {
      signal.throwIfAborted();
      system.failure=error.message;
    } finally { device.destroy(); }
  }
  signal.throwIfAborted();
  const {threads,simd,graphics}=system;
  const host={threads,platform:navigator.platform,simd,adapter:graphics?.name??'',runtime:'web'};
  const profile={host,processor:cpu,device:system.device??[]};
  const stored=saveMeasurements(profile);
  report(system);
  return {profile,stored,system};
}
