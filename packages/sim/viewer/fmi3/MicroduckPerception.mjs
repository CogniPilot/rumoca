export default async function create({locateFile,wasmBinary,wasmModule}={}){
  const filename="MicroduckPerception.wasm";
  const url=new URL(locateFile?.(filename)??filename,import.meta.url);
  const imports={wasi_snapshot_preview1:{
    fd_close(){return 8;},fd_seek(){return 8;},fd_write(){return 8;},proc_exit(code){throw Error('FMI reactor exited '+code);}
  }};
  async function loadBytes(){
    if(wasmBinary)return wasmBinary;
    if(url.protocol==='file:')return (await import('node:fs/promises')).readFile(url);
    const response=await fetch(url);
    if(!response.ok)throw Error('Could not load '+url);
    return response.arrayBuffer();
  }
  const instance=wasmModule?await WebAssembly.instantiate(wasmModule,imports):
    (await WebAssembly.instantiate(await loadBytes(),imports)).instance;
  const e=instance.exports;e._initialize?.();
  const api={get HEAPF64(){return new Float64Array(e.memory.buffer);},get HEAPU32(){return new Uint32Array(e.memory.buffer);},
    ccall(name,_type,argTypes,args){
      if(name!=='create_instance'||argTypes[0]!=='string')throw Error('Unexpected FMI binding '+name);
      const text=new TextEncoder().encode(args[0]+'\0');
      if(text.length>1024)throw Error('FMI token is too long');
      new Uint8Array(e.memory.buffer,e.buffer(),text.length).set(text);
      return e.create_instance(e.buffer());
    }};
  for(const name of ["current_instance","select_instance","release_instance","create_instance","initialize","set_real","set_reals","read_real","read_integer","advance","buffer","reference_buffer","read_batch"])api['_'+name]=e[name];
  return api;
}
