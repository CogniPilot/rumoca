async function load(file){
  const response=await fetch(new URL('./assets/wreck-flow/mesh-inspection/'+file,import.meta.url));
  if(!response.ok)throw Error('Could not load '+file);
  return response.arrayBuffer();
}
// A file too large for a host of the site is published in parts, listed in order with their digests.
async function join(file,parts){
  const {sha256Hex}=await import('./vendor/sha256.mjs');
  return new Blob(await Promise.all(parts.map(async part=>{
    const bytes=await load(part.file);
    if(await sha256Hex(bytes)!==part.sha256)throw Error(part.file+' is not the part of '+file+' its record lists');
    return bytes;
  }))).arrayBuffer();
}
export async function fieldBytes(file,parts){
  const bytes=new Uint8Array(await (parts?join(file,parts):load(file)));
  if(bytes[0]!==31||bytes[1]!==139)return bytes.buffer;
  return new Response(new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
}
