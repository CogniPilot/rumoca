// Frames handed to the GPU that it has not finished. A page that submits faster
// than the GPU draws shows its world ever later, and holds up every other page
// that shares the GPU. `ready()` says whether to submit another frame, without
// waiting; call `submitted()` after each one.
function counted({limit = 2, patience = 10000, clock = () => performance.now()}, {unfinished, drop}) {
  let waiting = [], extra = 0, progress = 0;
  return {
    ready() {
      // Frames finish in the order they were handed over.
      const now = clock(), first = waiting.findIndex(unfinished);
      const finished = waiting.splice(0, first < 0 ? waiting.length : first);
      if (finished.length) {
        for (const frame of finished) drop?.(frame);
        extra = 0;
        progress = now;
      }
      // `patience`: a frame that never reports its end must not freeze the view, so
      // one more may join after each such wait. The others stay counted: a GPU that
      // is only slow still has them all to draw.
      if (waiting.length >= limit + extra && now - progress >= patience) {
        extra++;
        progress = now;
      }
      return waiting.length < limit + extra;
    },
    add(frame) {
      if (!waiting.length) progress = clock();
      waiting.push(frame);
    },
    clear() {
      for (const frame of waiting) drop?.(frame);
      waiting = [];
      extra = 0;
    },
  };
}

/** The unfinished frames of a WebGL context. */
export function frameQueue(gl, options = {}) {
  const frames = counted(options, {
    // Every status but "not yet" ends the wait, failure included.
    unfinished: fence => gl.clientWaitSync(fence, 0, 0) === gl.TIMEOUT_EXPIRED,
    drop: fence => gl.deleteSync(fence),
  });
  // A lost context's fences never complete, and mean nothing to the restored one.
  for (const event of ['webglcontextlost', 'webglcontextrestored']) gl.canvas.addEventListener(event, frames.clear);
  return {
    ready() {
      if (gl.isContextLost()) frames.clear();
      return frames.ready();
    },
    submitted() {
      const fence = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
      // An unflushed fence might never complete.
      gl.flush();
      if (fence) frames.add(fence);
    },
    clear: frames.clear,
  };
}

/** The unfinished frames of a WebGPU queue, which reports the end of each itself. */
export function gpuFrameQueue(queue, options = {}) {
  const frames = counted(options, {unfinished: frame => !frame.ended});
  return {
    ready: frames.ready,
    submitted() {
      const frame = {ended: false}, end = () => { frame.ended = true; };
      frames.add(frame);
      queue.onSubmittedWorkDone().then(end, end);
    },
    clear: frames.clear,
  };
}

/** The unfinished frames of a renderer that numbers them, and says which it finished last. */
export function numberedFrameQueue(finished, options = {}) {
  const frames = counted(options, {unfinished: frame => frame > finished()});
  return {ready: frames.ready, submitted: frames.add, clear: frames.clear};
}

// Hybrid devices can expose only the default adapter for this origin.
export async function requestAdapter(gpu=navigator.gpu) {
  if (!gpu) return null;
  return await gpu.requestAdapter({powerPreference:'high-performance'}) ?? gpu.requestAdapter();
}

export function adapterName(adapter) {
  const info=adapter?.info??{};
  return info.description || [info.vendor,info.architecture,info.device].filter(Boolean).join(' ');
}

export async function deploymentProfile(){
  const saved=savedMeasurements();
  if (!saved || saved.host.runtime!=='web') return;
  const adapter=await requestAdapter().catch(()=>null);
  if (saved.host.adapter===adapterName(adapter) && (adapter || !saved.device.length)) return saved;
}

const measurementKey='rumoca.lab.hardware.v3';
let latest;
export function savedMeasurements() {
  try {
    const p=latest??JSON.parse(localStorage.getItem(measurementKey));
    if(p?.host?.threads===navigator.hardwareConcurrency && p.host.platform===navigator.platform &&
       Array.isArray(p.processor) && p.processor.length && Array.isArray(p.device))return p;
  } catch { /* Storage may be disabled. */ }
}
export function saveMeasurements(profile) {
  latest=profile;
  try { localStorage.setItem(measurementKey,JSON.stringify(profile)); return true; }
  catch { return false; }
}
export function resetHardware() {
  latest=undefined;
  try {
    localStorage.removeItem(measurementKey);
    localStorage.removeItem('rumoca.lab.lighting.v1');
    return true;
  } catch { return false; }
}

export function workerMeasurements(signal) {
  const worker=new Worker(new URL('./placement-worker.mjs',import.meta.url),{type:'module'});
  let abort;
  return new Promise((resolve,reject)=>{
    abort=()=>reject(signal.reason);
    signal.throwIfAborted();
    signal.addEventListener('abort',abort,{once:true});
    worker.onmessage=({data})=>data.error?reject(Error(data.error)):resolve(data.samples);
    worker.onerror=e=>reject(Error(e.message));
    worker.postMessage({calibrate:true});
  }).finally(()=>{
    worker.terminate();
    signal.removeEventListener('abort',abort);
  });
}

function deviceBuffers(device,bytes) {
  const {UNIFORM,STORAGE,COPY_SRC,COPY_DST,MAP_READ}=GPUBufferUsage;
  const buffer=(size,usage)=>device.createBuffer({size,usage});
  const settings=buffer(32,UNIFORM|COPY_DST),input=buffer(bytes,STORAGE|COPY_DST|COPY_SRC);
  const output=buffer(bytes,STORAGE|COPY_SRC),read=buffer(bytes,MAP_READ|COPY_DST);
  function copy(source,size) {
    const encoder=device.createCommandEncoder();
    encoder.copyBufferToBuffer(source,0,read,0,size);
    device.queue.submit([encoder.finish()]);
    return read.mapAsync(GPUMapMode.READ,0,size);
  }
  function configure(job,matrix) {
    device.queue.writeBuffer(settings,0,new Uint32Array(job.settings));
    if(matrix)device.queue.writeBuffer(input,0,matrix);
  }
  return {input,output,read,copy,configure,resources:[settings,input,output],
    destroy(){for(const item of [settings,input,output,read])item.destroy();}};
}

function deviceDispatch(device,buffers,signal) {
  const modules=new Map(),layouts=new Map();
  async function shader(name) {
    const url=new URL('./assets/modelica-render/compute-'+name+'.wgsl',import.meta.url);
    const source=await fetch(url,{signal});
    if(!source.ok)throw Error('Missing Modelica compute probe');
    return device.createShaderModule({code:await source.text(),label:'Compute identification '+name});
  }
  return async ({row,entry,width,x,y})=>{
    const name=row.side?'matrix-'+row.precision:'probe';
    const key=[name,entry,width].join('/');
    if(!layouts.has(key)){
      if(!modules.has(name))modules.set(name,await shader(name));
      const pipeline=await device.createComputePipelineAsync({layout:'auto',
        compute:{module:modules.get(name),entryPoint:entry,constants:{threads:width}}});
      const group=device.createBindGroup({layout:pipeline.getBindGroupLayout(0),
        entries:buffers.resources.map((buffer,binding)=>({binding,resource:{buffer}}))});
      layouts.set(key,{pipeline,group});
    }
    const {pipeline,group}=layouts.get(key);
    return ()=>{
      const encoder=device.createCommandEncoder(),pass=encoder.beginComputePass();
      pass.setPipeline(pipeline);
      pass.setBindGroup(0,group);
      pass.dispatchWorkgroups(x,y);
      pass.end();
      device.queue.submit([encoder.finish()]);
      return device.queue.onSubmittedWorkDone();
    };
  };
}

// Wall timings include submission and completion. The first run verifies all
// returned values before any samples from this layout enter the profile.
async function measureCase(index,job,run,resources) {
  const {row,outputs}=job;
  const {api,buffers,seed,samples,signal}=resources;
  const times=[];
  let error=0;
  await run();
  if(outputs) {
    const bytes=outputs*4;
    await buffers.copy(buffers.output,bytes);
    error=api.deviceError(index,new Float32Array(buffers.read.getMappedRange(0,bytes)));
    buffers.read.unmap();
    if(!Number.isFinite(error))throw Error('Incorrect '+job.entry+' result');
  } else if(row.kind==='readback') {
    const data=new Float32Array(buffers.read.getMappedRange(0,row.bytes));
    const valid=data.every((value,i)=>value===seed[i]);
    buffers.read.unmap();
    if(!valid)throw Error('Incorrect device transfer');
  }
  // Privacy clocks can coarsen two successive timestamps to the same tick.
  // Retry a bounded number of times instead of pricing a zero-duration job.
  for(let i=0;i<3*samples && times.length<2*samples;i++){
    signal.throwIfAborted();
    const start=performance.now();
    const done=run();
    const host=performance.now()-start;
    await done;
    if(row.kind==='readback')buffers.read.getMappedRange(0,row.bytes);
    const ready=performance.now()-start;
    if(ready>0)times.push(host,ready);
    if(row.kind==='readback')buffers.read.unmap();
  }
  if(times.length===2*samples)return api.deviceObservation(index,times,error);
}

export async function deviceMeasurements(device,api,signal,samples) {
  const capacity=Math.max(...api.calibration_bytes());
  const seed=Float32Array.from({length:capacity/4},(_,i)=>(i&255)/256);
  const buffers=deviceBuffers(device,capacity);
  const resources={api,buffers,seed,samples,signal};
  const dispatch=deviceDispatch(device,buffers,signal);
  const {queue,limits}=device;
  const rows=[];
  try {
    for(const [index,job] of api.deviceCases().entries()) {
      signal.throwIfAborted();
      const {row}=job;
      if(row.precision===16 && !device.features.has('shader-f16'))continue;
      if(row.threads>limits.maxComputeInvocationsPerWorkgroup || job.width>limits.maxComputeWorkgroupSizeX
        || job.x>limits.maxComputeWorkgroupsPerDimension || job.y>limits.maxComputeWorkgroupsPerDimension
        || (row.side && job.width>limits.maxComputeWorkgroupSizeY))continue;
      let run;
      if(row.kind==='upload'){
        run=()=>{
          queue.writeBuffer(buffers.input,0,seed.buffer,0,row.bytes);
          return queue.onSubmittedWorkDone();
        };
      } else if(row.kind==='readback')run=()=>buffers.copy(buffers.input,row.bytes);
      else {
        run=await dispatch(job);
        buffers.configure(job,row.side?api.matrixInput(index):null);
      }
      const measured=await measureCase(index,job,run,resources);
      if(measured)rows.push(measured);
    }
  } finally { buffers.destroy(); }
  const kernels=rows.filter(r=>r.kind==='compute').map(r=>({...r,ms:r.ready_ms,depth:r.iterations}));
  const transfers=rows.filter(r=>r.kind==='upload').flatMap(row=>{
    const back=rows.find(r=>r.kind==='readback' && r.bytes===row.bytes);
    return back?[{bytes:row.bytes,upload:row.ready_ms,readback:back.ready_ms}]:[];
  });
  return {device:rows,kernels,transfers};
}
