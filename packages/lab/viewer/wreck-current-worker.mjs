import {beginWorkerJob} from './worker-profile.mjs';
import {fieldBytes} from './wreck-field-bytes.mjs';
import {loadCellMesh} from './wreck-cell-mesh.mjs';
import {cellTracer} from './wreck-trace-cells.mjs';

const report=(stage,percent)=>self.postMessage({stage,percent});

async function loadKernel(){
  const base='./assets/wreck-flow/mesh-inspection/startup-response';
  const [wasm,xml]=await Promise.all([fetch(base+'.wasm'),fetch(base+'.xml')]);
  if(!wasm.ok||!xml.ok)throw Error('Current response FMU is unavailable');
  const {instance}=await WebAssembly.instantiate(await wasm.arrayBuffer());
  const f=instance.exports,description=await xml.text();
  f._initialize();
  function string(s){
    const bytes=new TextEncoder().encode(s+'\0'),ptr=f.malloc(bytes.length);
    new Uint8Array(f.memory.buffer,ptr,bytes.length).set(bytes);return ptr;
  }
  const token=description.match(/instantiationToken="([^"]+)"/)[1];
  const model=f.fmi3InstantiateCoSimulation(string('wreck'),string(token),0,0,0,0,0,0,0,0,0,0);
  if(!model||f.fmi3EnterInitializationMode(model,0,0,0,0,0)||f.fmi3ExitInitializationMode(model))
    throw Error('Could not initialize current response FMU');
  const ptr=f.malloc(12*8),refs=f.malloc(20),values=new Float64Array(f.memory.buffer,ptr,12);
  const names=['speed','bearing','eastResponse','northResponse','field'];
  new Uint32Array(f.memory.buffer,refs,5).set(names.map(name=>
    Number(description.match(new RegExp('name="'+name+'" valueReference="(\\d+)"'))[1])));
  return {evaluate(east,north,speed,bearing,count){
    const V=new Float32Array(3*count),curl=new Float32Array(count);
    values[0]=speed;values[1]=bearing;
    if(f.fmi3SetFloat64(model,refs,2,ptr,2))throw Error('FMU rejected the inlet');
    for(let c=0;c<count;c++){
      for(let d=0;d<6;d++){
        // A singular curl stencil has no gradient. Supply finite FMI inputs
        // and propagate the independent validity mask to the displayed scalar.
        values[d]=Number.isFinite(east[6*c+d])?east[6*c+d]:0;
        values[6+d]=Number.isFinite(north[6*c+d])?north[6*c+d]:0;
      }
      if(f.fmi3SetFloat64(model,refs+8,2,ptr,12)||f.fmi3GetFloat64(model,refs+16,1,ptr,6))
        throw Error('FMU rejected response in cell '+c);
      for(let d=0;d<3;d++)V[c*3+d]=values[d];
      curl[c]=Number.isFinite(east[6*c+3])&&Number.isFinite(north[6*c+3])?Math.hypot(values[3],values[4],values[5]):NaN;
      if(c%16384===0)report('Evaluating '+c.toLocaleString()+' / '+count.toLocaleString()+' cells',20+35*c/count);
    }
    return {V,curl};
  }};
}

async function resources(site){
  const loads=[loadKernel(),fieldBytes(site+'-east.f32.gz'),fieldBytes(site+'-north.f32.gz'),loadCellMesh(site),fieldBytes(site+'-seeds.bin.gz')];
  let done=0;
  const [kernel,e,n,mesh,bytes]=await Promise.all(loads.map(async job=>{
    const item=await job;report('Loading mesh and pressure responses ('+(++done)+'/5)',4*done);return item;
  }));
  const {cells,owner,other}=mesh,offset=new Uint32Array(cells+1);
  if(e.byteLength!==cells*24||n.byteLength!==cells*24||bytes.byteLength%16)throw Error('Incomplete pressure response');
  for(let f=0;f<owner.length;f++){offset[owner[f]]++;if(other[f])offset[other[f]]++;}
  for(let c=0;c<cells;c++)offset[c+1]+=offset[c];
  const incidence=new Uint32Array(offset[cells]),next=offset.slice();
  for(let f=0;f<owner.length;f++){
    owner[f]--;incidence[next[owner[f]]++]=f;
    if(other[f])incidence[next[other[f]-1]++]=f;
    other[f]--;
  }
  return {kernel,east:new Float32Array(e),north:new Float32Array(n),mesh,offset,incident:incidence,seeds:new DataView(bytes)};
}

function traceField({mesh,offset,incident,seeds},V){
  let seedPosition;
  const trace=cellTracer({...mesh,points:mesh.xyz,other:new Int32Array(mesh.other.buffer,mesh.other.byteOffset,mesh.other.length),
    offset,incident,V,position:()=>seedPosition});
  const parts=[];
  let bytes=0;
  const count=seeds.byteLength/16;
  for(let i=0;i<count;i++){
    if(i%64===0)report('Tracing streamlines ('+i.toLocaleString()+' / '+count.toLocaleString()+' seeds)',55+42*i/count);
    const at=16*i,c=seeds.getUint32(at,true);
    seedPosition=[4,8,12].map(d=>seeds.getFloat32(at+d,true));
    const back=trace(c,-1),forward=trace(c,1);
    const mid=Math.max(0,back.length-1),length=mid+forward.length;
    if(length<2)continue;
    const buf=new ArrayBuffer(4+10*length),out=new DataView(buf);
    out.setUint16(0,length,true);out.setUint16(2,mid,true);
    for(let j=0;j<length;j++){
      const p=j<mid?back[mid-j]:forward[j-mid];
      for(let d=0;d<3;d++)out.setInt16(4+10*j+2*d,Math.round(p[d]*1000),true);
      out.setUint32(10+10*j,j<mid?back[mid-j-1][3]:p[3],true);
    }
    parts.push(new Uint8Array(buf));bytes+=buf.byteLength;
  }
  const packed=new Uint8Array(bytes);let at=0;
  for(const part of parts){packed.set(part,at);at+=part.length;}
  return packed.buffer;
}

let cached;
self.onmessage=async({data:{site,speed,bearing}})=>{
  const job=beginWorkerJob('Recompute current');
  try{
    if(!['satil','yatush'].includes(site)||!Number.isFinite(speed)||speed<0||speed>3.5||
      !Number.isFinite(bearing)||bearing<0||bearing>=360)throw Error('Invalid current settings');
    cached??=await resources(site);
    job?.phase('Load mesh and responses', 'input');
    const {kernel,east,north,mesh}=cached;
    const {V,curl}=kernel.evaluate(east,north,speed,bearing,mesh.cells);
    job?.phase('Velocity and vorticity', 'waves');
    const traces=speed?traceField(cached,V):new ArrayBuffer(0);
    job?.phase('Trace streamlines', 'waves');
    report('Updating the 3D view',98);
    self.postMessage({V,curl,traces},[V.buffer,curl.buffer,traces]);
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
