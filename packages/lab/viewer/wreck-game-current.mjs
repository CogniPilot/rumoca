import {fieldBytes} from './wreck-field-bytes.mjs';

const assets=new URL('./assets/wreck-flow/mesh-inspection/',import.meta.url);
async function verified(file,checksum,parts){
  const bytes=await fieldBytes(file,parts);
  const hash=await (await import('./vendor/sha256.mjs')).sha256Hex(bytes);
  if(hash!==checksum)throw Error('Wreck current checksum mismatch for '+file);
  return bytes;
}

// Find the first mesh face east of the sample. Its west-side cell owns the point.
// A zero owner denotes a solid or dry interval. Survey and game coordinates are ENU.
export function wreckPatch(meta,geometry,velocity){
  const [version,cells,count,ny,nz]=new Uint32Array(geometry,0,5);
  if(version!==1||cells!==meta.cells||velocity.length!==6*cells)throw Error('Wreck field dimensions disagree');
  const faces=new Float32Array(geometry,20,count*10);
  const offsets=new Uint32Array(geometry,20+faces.byteLength,ny*nz+1);
  const ids=new Uint32Array(geometry,20+faces.byteLength+offsets.byteLength);
  if(offsets.at(-1)!==ids.length)throw Error('Incomplete wreck face index');
  const prefix=new Float32Array(ids.length);
  for(let b=0;b<ny*nz;b++){
    let right=-Infinity;
    for(let i=offsets[b];i<offsets[b+1];i++){
      const a=10*ids[i],c=faces[a+6];
      right=Math.max(right,Number.isNaN(c)?faces[a]:Math.max(faces[a],faces[a+3],c));
      prefix[i]=right;
    }
  }
  const {origin,lo,hi,pitch}=meta;
  function locate(x,y,z){
    if(x<lo[0]||x>=hi[0]||y<lo[1]||y>=hi[1]||z<lo[2]||z>=hi[2])return -1;
    const bin=Math.floor((z-lo[2])/pitch)*ny+Math.floor((y-lo[1])/pitch);
    let i=offsets[bin],end=offsets[bin+1],upper=end;
    while(i<upper){const m=(i+upper)>>>1;if(prefix[m]<x)i=m+1;else upper=m;}
    let best=Infinity,cell=0;
    for(;i<end;i++){
      const a=10*ids[i],ax=faces[a],ay=faces[a+1],az=faces[a+2],cx=faces[a+6];
      let hit=ax;
      if(Number.isNaN(cx)){
        if(ax>best)break;
        if(y<ay||y>=faces[a+4]||z<az||z>=faces[a+5])continue;
      }else{
        const bx=faces[a+3],by=faces[a+4]-ay,bz=faces[a+5]-az,cy=faces[a+7]-ay,cz=faces[a+8]-az;
        if(Math.min(ax,bx,cx)>best)break;
        const det=by*cz-bz*cy,u=((y-ay)*cz-(z-az)*cy)/det,v=(by*(z-az)-bz*(y-ay))/det;
        if(!Number.isFinite(u)||u<0||v<0||u+v>1)continue;
        hit=ax+u*(bx-ax)+v*(cx-ax);
      }
      if(hit>=x&&hit<best){best=hit;cell=faces[a+9];}
    }
    return cell;
  }
  function weight(p,out){
    const x=p[0]-origin[0],y=p[1]-origin[1],z=p[2]-origin[2],cell=locate(x,y,z);
    if(cell<0)return 0;
    for(let d=0;d<3;d++)out[d]=cell?velocity[6*(cell-1)+3+d]*.001:0;
    // Join the two independently solved volumes over one metre at open boundaries.
    return Math.min(1,x-lo[0],hi[0]-x,y-lo[1],hi[1]-y,hi[2]-z);
  }
  return {meta,locate,weight};
}
export async function withWrecks(harbor,sites){
  const patches=await Promise.all(sites.map(async site=>{
    const r=await fetch(new URL(site+'-game.json',assets));
    if(!r.ok)throw Error('Missing wreck current for '+site);
    const meta=await r.json();
    if(meta.site!==site||meta.harborField!==harbor.key||!harbor.incident.every((v,i)=>v===meta.incident[i]))throw Error('Incompatible wreck current for '+site);
    const [geo,vel]=await Promise.all([verified(meta.file,meta.locatorSha256,meta.fileParts),verified(meta.velocityFile,meta.velocitySha256)]);
    return wreckPatch(meta,geo,new Int16Array(vel));
  }));
  const coarse=new Float64Array(3);
  return {...harbor,patches,sample(p,out){
    for(const patch of patches){
      const w=patch.weight(p,out);
      if(w>0){
        if(w<1){harbor.sample(p,coarse);for(let i=0;i<3;i++)out[i]=w*out[i]+(1-w)*coarse[i];}
        return true;
      }
    }
    return harbor.sample(p,out);
  }};
}
