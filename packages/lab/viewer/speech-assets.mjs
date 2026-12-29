// A fixed-size destination keeps peak memory below the cost of holding
// all shards and a second, fully concatenated copy on the browser heap.
export function parts(manifest,backend){
  const entry=manifest?.[backend];
  if(!Number.isSafeInteger(entry?.length) || entry.length<=0 || entry.length>512*1024*1024 ||
     !Array.isArray(entry.chunks) || !entry.chunks.length || entry.chunks.length>64 ||
     !entry.chunks.every(name=>typeof name==='string' && /^[a-f0-9]{64}\.bin$/.test(name))){
    throw Error('Invalid speech data for '+backend);
  }
  return entry;
}

export async function speechWeights(manifest,backend,read){
  const {length,chunks}=parts(manifest,backend);
  const result=new Uint8Array(length);
  let offset=0;
  for(const name of chunks){
    const chunk=await read(name);
    if(!chunk.byteLength || offset+chunk.byteLength>length)throw Error('Invalid speech part length');
    const digest=await crypto.subtle.digest('SHA-256',chunk);
    const hex=Array.from(new Uint8Array(digest),n=>n.toString(16).padStart(2,'0')).join('');
    if(hex+'.bin'!==name)throw Error('Damaged speech part');
    result.set(new Uint8Array(chunk),offset);
    offset+=chunk.byteLength;
  }
  if(offset!==length)throw Error('Incomplete speech weights');
  return result.buffer;
}
