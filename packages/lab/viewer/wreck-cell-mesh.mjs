export async function loadCellMesh(site){
  const response=await fetch('./assets/wreck-flow/mesh-inspection/'+site+'-face-deltas.bin.gz');
  if(!response.ok)throw Error('Section mesh unavailable');
  const raw=await response.blob();
  const magic=new Uint8Array(await raw.slice(0,2).arrayBuffer());
  const b=magic[0]===31&&magic[1]===139?await new Response(raw.stream().pipeThrough(new DecompressionStream('gzip'))).arrayBuffer():await raw.arrayBuffer();
  const [np,nf,nk,nc]=new Uint32Array(b,0,4);
  if(b.byteLength!==4*(5+3*np+3*nf+nk))throw Error('Incomplete section mesh');
  let word=4;
  function take(type,n){const a=new type(b,4*word,n);word+=n;return a;}
  const mesh={xyz:take(Float32Array,3*np),first:take(Uint32Array,nf+1),owner:take(Uint32Array,nf),
    other:take(Uint32Array,nf),corner:take(Uint32Array,nk),cells:nc};
  for(const a of [mesh.first,mesh.owner,mesh.other,mesh.corner])for(let i=1;i<a.length;i++)a[i]+=a[i-1];
  return mesh;
}
