async function load(file,folder,signal){
  const response=await fetch(new URL(folder+file),{signal});
  if(!response.ok)throw Error('Could not load '+file);
  return response.arrayBuffer();
}
// A file too large for a host of the site is published in parts, listed in order with their digests.
async function join(file,parts,folder,signal){
  const {sha256Hex}=await import('./vendor/sha256.mjs');
  return new Blob(await Promise.all(parts.map(async part=>{
    const bytes=await load(part.file,folder,signal);
    if(await sha256Hex(bytes)!==part.sha256)throw Error(part.file+' is not the part of '+file+' its record lists');
    return bytes;
  }))).arrayBuffer();
}
// The file that the record `name` names, whole or joined from the parts the record lists. `folder` is
// the address of the folder that holds them.
export async function recordedBytes(name,folder,signal){
  const {file,fileParts}=JSON.parse(new TextDecoder().decode(await load(name,folder,signal)));
  return fileParts?join(file,fileParts,folder,signal):load(file,folder,signal);
}
const wreck=new URL('./assets/wreck-flow/mesh-inspection/',import.meta.url);
export async function fieldBytes(file,parts){
  const bytes=new Uint8Array(await (parts?join(file,parts,wreck):load(file,wreck)));
  if(bytes[0]!==31||bytes[1]!==139)return bytes.buffer;
  return new Response(new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
}
