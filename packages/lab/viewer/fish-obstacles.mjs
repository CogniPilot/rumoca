// Query the active terrain and wreck BVHs at Modelica sweep samples.
import {caveSurface} from './abyss-cave.mjs';
import {wreckSites} from './red-sea-sites.mjs';
import {collisionSurface} from './wreck-contact.mjs';
import {sweepAdvance,sweepAxis,sweepBisect,sweepBracket,sweepEarlier,sweepFloor,
  sweepGrid,sweepPatch,sweepPath,sweepProbe,sweepSearch,sweepVisible} from './generated/scene-projections.mjs';

export function fishObstacles(floor,bed,signal){
  const cave=caveSurface(bed);
  const scans=[{site:{east:0,north:0},z:0,mesh:collisionSurface(cave)}];
  for(const site of wreckSites){
    const url=new URL('./assets/red-sea/'+site.id+'/collision.json',import.meta.url);
    url.search=new URL(import.meta.url).search;
    fetch(url,{signal}).then(r=>{if(!r.ok)throw Error(r.status);return r.json();}).then(data=>{
      if(!signal.aborted)scans.push({site,z:bed.height(site.east,site.north)-site.burial,mesh:collisionSurface(data)});
    }).catch(error=>{if(!signal.aborted)console.warn(site.name+' fish collision',error);});
  }
  let reef;
  function sweep(x,y,z,endX,endY,endZ,r=.1,includeGround=true){
    const {dx,dy,dz,length,segments,bisections,iterations,step:h}=sweepPath(x,y,z,endX,endY,endZ);
    let best=reef?.sweep(x,y,z,endX,endY,endZ,r)??null;
    function groundGap(t){
      const {east,north,base}=sweepProbe(x,y,z,dx,dy,dz,r,t);
      return base-floor(east,north);
    }
    for(let i=0;includeGround&&i<=segments;i++){
      let {lo,hi}=sweepBracket(i,segments);
      const gap=groundGap(hi);
      if(gap>0)continue;
      for(let j=0;j<bisections;j++){
        ({start:lo,finish:hi}=sweepBisect(lo,hi,groundGap((lo+hi)*.5)));
      }
      const {east,north}=sweepProbe(x,y,z,dx,dy,dz,r,lo);
      const contact=sweepFloor(floor(east-h,north),floor(east+h,north),
        floor(east,north-h),floor(east,north+h),h,i,gap);
      if(!best||sweepEarlier(lo,contact.penetration,best.fraction,best.penetration).replace)
        best={fraction:lo,...contact};
      break;
    }
    for(const {site,z:base,mesh} of scans){
      const axes=[sweepAxis(x,site.east,dx,r),sweepAxis(y,site.north,dy,r),sweepAxis(z,base,dz,r)];
      const {lo,hi}=mesh.bounds;
      if(axes.some((a,i)=>a.lo>hi[i]||a.hi<lo[i]))continue;
      let t=0;
      const end=best?.fraction??1;
      for(let j=0;j<iterations&&t<=end;j++){
        const p=sweepProbe(axes[0].p,axes[1].p,axes[2].p,dx,dy,dz,0,t);
        const hit=mesh.nearest([p.east,p.north,p.base],sweepSearch(r,end,t,length).reach);
        if(!hit)break;
        const step=sweepAdvance(hit.distance,r,dx,dy,dz,...hit.normal,length,t);
        if(step.hit){
          const {nx,ny,nz,penetration}=step;
          best={fraction:t,nx,ny,nz,penetration};break;
        }
        if(step.stationary)break;
        t=step.next;
      }
    }
    return best;
  }
  // The diver's indexed skin queries the same wreck/cave BVHs as fish. Keep
  // the seabed and island shelf as separate exact triangulated height fields.
  sweep.triangles=(box,offset,dt,visit)=>{
    for(const {site,z,mesh} of scans){
      const origin=[site.east,site.north,z],lo=origin.map((v,k)=>box[k]-v),hi=origin.map((v,k)=>box[k+3]-v);
      mesh.overlapping(lo,hi,f=>visit([f.a,f.b,f.c].map(p=>p.map((v,k)=>v+origin[k]))));
    }
    function grid(x0,y0,dx,dy,height,xmin=-Infinity,xmax=Infinity,ymin=-Infinity,ymax=Infinity,island=false){
      const {start:i0,finish:i1}=sweepGrid(box[0],box[3],x0,dx,xmin,xmax);
      const {start:j0,finish:j1}=sweepGrid(box[1],box[4],y0,dy,ymin,ymax);
      for(let i=i0;i<=i1;i++)for(let j=j0;j<=j1;j++){
        const {x0:x,y0:y,x1,y1}=sweepPatch(x0,y0,dx,dy,i,j);
        const a=[x,y,height(x,y)],b=[x1,y,height(x1,y)],c=[x,y1,height(x,y1)],d=[x1,y1,height(x1,y1)];
        if(!sweepVisible(box[2],a[2],b[2],c[2],d[2]).active)continue;
        if(island){visit([a,b,c],undefined,true);visit([c,b,d],undefined,true);}
        else{visit([a,b,d],undefined,true);visit([a,d,c],undefined,true);}
      }
    }
    grid(bed.min??0,bed.min??0,bed.step??2,bed.step??2,(x,y)=>bed.height(x,y));
    const shelf=bed.shelf;
    if(shelf){
      const [x,y]=shelf.center,dx=shelf.width/shelf.columns,dy=shelf.height/shelf.rows;
      grid(x-shelf.width/2,y-shelf.height/2,dx,dy,(east,north)=>shelf.vertex(east-x,north-y),0,shelf.columns-1,0,shelf.rows-1,true);
    }
    reef?.triangles?.(box,visit);
  };
  sweep.setReef=value=>{reef=value;};
  return sweep;
}
