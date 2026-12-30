// Direct reactors from Ocean Web use WASI or Emscripten. Both export the
// same FMI calls and staging buffers, with no host-side model equations.
import {coSimulationClock,requireDirectCoSimulation} from './co-simulation.mjs';

function outOfMemory(){throw new WebAssembly.RuntimeError('FMI reactor out of memory');}
const imports={
  wasi_snapshot_preview1:{
    fd_close:()=>8,fd_seek:()=>8,fd_write:()=>8,
    proc_exit(code){throw Error('FMI reactor exited '+code);}
  },
  env:{emscripten_resize_heap:outOfMemory},
  a:{a:outOfMemory}
};

// Some pinned Emscripten reactors use short symbols. Match their ABI
// by export name and function arity, independently of the model name.
const compactBindings={
  c:['__wasm_call_ctors',0],d:['buffer',0],e:['reference_buffer',0],f:['read_batch',2],
  g:['create_instance',1],h:['initialize',0],i:['set_real',2],j:['set_reals',2],
  k:['read_real',2],l:['read_integer',2],m:['advance',2]
};

function reactorExports(exports){
  if(exports.memory)return exports;
  if(!(exports.b instanceof WebAssembly.Memory))throw Error('Missing FMI reactor memory');
  const api={memory:exports.b};
  for(const [symbol,[name,arity]] of Object.entries(compactBindings)){
    const fn=exports[symbol];
    if(typeof fn!=='function'||fn.length!==arity)throw Error('Invalid FMI reactor binding '+name);
    api[name]=fn;
  }
  return api;
}

function reactor(module){
  const api=reactorExports(new WebAssembly.Instance(module,imports).exports);
  api._initialize?.();
  api.__wasm_call_ctors?.();
  return api;
}

export async function loadInstance(name,inputs,read=fetch,optionalInputs){
  const factory=await prepareInstance(name,read);
  return factory(inputs,optionalInputs);
}

// A training batch can pin one model version and share its binary across
// independent FMI instances for the whole experiment.
export async function prepareInstance(name,read=fetch,shareBinary=false){
  const url=new URL(name+'.json',import.meta.url);
  const metadata=await read(url,{cache:'no-cache'}).then(r=>r.json());
  requireDirectCoSimulation(metadata,name);
  const binary=new URL(name+'.wasm',import.meta.url);
  if(binary.protocol!=='file:')binary.searchParams.set('version',metadata.token);
  const reply=await read(binary);
  if(!reply.ok)throw Error('Cannot load '+name+' WebAssembly');
  const module=await WebAssembly.compile(await reply.arrayBuffer());
  const token=new TextEncoder().encode(metadata.token+'\0');
  if(token.length>1024)throw Error('FMI token is too long');
  // Earlier reactors own one instance per memory. Only a reactor exposing
  // instance selection can share memory between independent training lanes.
  const shared=shareBinary&&WebAssembly.Module.exports(module).some(field=>field.name==='select_instance');
  const pool=shared?reactor(module):null;
  return async (inputs,optionalInputs)=>{
    const initial={...inputs};
    for(const [key,value] of Object.entries(optionalInputs??{})){
      if(Object.hasOwn(metadata.variables,key))initial[key]=value;
    }
    return bindInstance(name,metadata,token,pool??reactor(module),initial,shared);
  };
}

function bindInstance(name,metadata,token,api,inputs,shared){
  function check(status){if(status>1)throw Error(name+' FMI status '+status);}
  new Uint8Array(api.memory.buffer,api.buffer(),token.length).set(token);
  check(api.create_instance(api.buffer()));
  const handle=shared?api.current_instance():0;
  let closed=false;
  function select(){
    if(closed)throw Error(name+' FMI instance is closed');
    if(shared)api.select_instance(handle);
  }
  function close(){if(!closed&&shared){api.release_instance(handle);closed=true;}}
  function values(count){return new Float64Array(api.memory.buffer,api.buffer(),count);}
  function set(name,value){
    select();
    const variable=metadata.variables[name];
    if(!variable)throw Error('Unknown FMI input '+name);
    if(variable[2]===1){check(api.set_real(variable[0],value));return;}
    if(value.length!==variable[2])throw Error('Wrong FMI dimensions for '+name);
    values(value.length).set(value);
    check(api.set_reals(variable[0],value.length));
  }
  try{for(const [name,value] of Object.entries(inputs))set(name,value);check(api.initialize());}
  catch(error){close();throw error;}
  const clock=coSimulationClock(name,(time,size)=>{select();return api.advance(time,size);});
  function get(name,destination){
    select();
    const [reference,kind,count]=metadata.variables[name];
    check(kind==='Int64'?api.read_integer(reference,count):api.read_real(reference,count));
    const output=values(count);
    if(destination===undefined)return count===1?output[0]:Array.from(output);
    if(destination.length!==count)throw Error('Wrong output dimensions for '+name);
    destination.set(output);
    return destination;
  }
  function getMany(names){
    select();
    if(!api.read_batch||names.length>128)return names.map(name=>get(name));
    const variables=names.map(name=>metadata.variables[name]);
    const total=variables.reduce((sum,v)=>sum+v[2],0);
    if(total>16384||variables.some(v=>v[1]!=='Float64'))return names.map(name=>get(name));
    const refs=new Uint32Array(api.memory.buffer,api.reference_buffer(),names.length);
    variables.forEach(([reference],i)=>{refs[i]=reference;});
    check(api.read_batch(names.length,total));
    const output=values(total);
    let offset=0;
    return variables.map(([, , count])=>{
      const value=count===1?output[offset]:Array.from(output.subarray(offset,offset+count));
      offset+=count;
      return value;
    });
  }
  return {set,get,getMany,close,has:name=>Object.hasOwn(metadata.variables,name),get time(){return clock.time();},advance:clock.step};
}
