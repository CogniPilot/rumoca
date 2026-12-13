export async function fieldBytes(file){
  const response=await fetch(new URL('./assets/wreck-flow/mesh-inspection/'+file,import.meta.url));
  if(!response.ok)throw Error('Could not load '+file);
  const bytes=new Uint8Array(await response.arrayBuffer());
  if(bytes[0]!==31||bytes[1]!==139)return bytes.buffer;
  return new Response(new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
}
