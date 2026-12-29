import {beginWorkerJob} from './worker-profile.mjs';
import {loadCellMesh} from './wreck-cell-mesh.mjs';
let mesh;
export function section(mesh,normal,height){
  const {xyz,first,owner,other,corner,dist}=mesh;
  for(let p=0;p<dist.length;p++)dist[p]=normal[0]*xyz[3*p]+normal[1]*xyz[3*p+1]+normal[2]*xyz[3*p+2]-height;
  const loops=new Map();
  function edge(cell,a,b){
    if(!cell)return;
    let points=loops.get(cell);
    if(!points){points=[];loops.set(cell,points);}
    points.push(...a,...b);
  }
  for(let f=0;f<owner.length;f++){
    const start=first[f],end=first[f+1];
    let lo=Infinity,hi=-Infinity;
    for(let j=start;j<end;j++){const d=dist[corner[j]];lo=Math.min(lo,d);hi=Math.max(hi,d);}
    if(lo>0||hi<=0)continue;
    // Use the same face-centre triangulation as the streamline face tracer.
    const mid=[0,0,0],n=end-start;
    for(let j=start;j<end;j++)for(let d=0;d<3;d++)mid[d]+=xyz[3*corner[j]+d]/n;
    const dm=normal[0]*mid[0]+normal[1]*mid[1]+normal[2]*mid[2]-height;
    for(let j=start;j<end;j++){
      const a=corner[j],b=corner[j+1===end?start:j+1],ds=[dm,dist[a],dist[b]];
      const pts=[mid,xyz.subarray(3*a,3*a+3),xyz.subarray(3*b,3*b+3)],hits=[];
      for(let k=0;k<3;k++){
        const l=(k+1)%3;
        if((ds[k]>0)===(ds[l]>0))continue;
        const t=ds[k]/(ds[k]-ds[l]);hits.push([0,1,2].map(d=>pts[k][d]+t*(pts[l][d]-pts[k][d])));
      }
      if(hits.length===2){edge(owner[f],...hits);edge(other[f],...hits);}
    }
  }
  const pos=[],ids=[];
  for(const [cell,points] of loops){
    const mid=[0,0,0];
    for(let i=0;i<points.length;i++)mid[i%3]+=points[i]/(points.length/3);
    for(let i=0;i<points.length;i+=6){
      pos.push(...mid,...points.slice(i,i+6));ids.push(cell-1);
    }
  }
  return {positions:Float32Array.from(pos),ids:Uint32Array.from(ids)};
}
self.onmessage=async({data})=>{
  const job=beginWorkerJob('Cut mesh section');
  try{
    mesh??=loadCellMesh(data.site).then(m=>({...m,dist:new Float64Array(m.xyz.length/3)}));
    const field=await mesh;job?.phase('Load cell mesh', 'input');
    const {positions,ids}=section(field,data.normal,data.height);
    job?.phase('Intersect cells', 'solve');
    self.postMessage({positions,ids,key:data.key},[positions.buffer,ids.buffer]);
  }catch(error){mesh=null;self.postMessage({error:error.message,key:data.key});}finally{job?.finish();}
};
