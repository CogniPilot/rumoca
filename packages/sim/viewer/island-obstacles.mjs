import {roomBounds,fireplaceSites,chimney,houseSlabs,stairs,upstairs,gallery,attic,atticSlabs,atticStairs,mainRoofSections,roofPitch,roofRidge} from './station-layout.mjs';
import {rampSolids} from './island-boardwalk.mjs';
// Modified by Rumoca for footbridge joints and guard contacts.
export const islandObstacleSlots=6;

// Serialize the same deck sections and posts used by the harbor scene.
// The FMU owns broad-phase tests, contact witnesses and forces.
export function boardwalkSolids(layout,sections,posts){
  // Straight runs can share a single solid between supports. Shorter
  // chords keep the rounded corners close to the visible plank ends.
  const ramp=layout.beachRamp;
  const solids=ramp?rampSolids(ramp.patches):[];
  for(let i=0;i<sections.length;){
    const first=sections[i];
    let next=i+1;
    while(ramp&&next<sections.length){
      const a=first[1],b=sections[(next+1)%sections.length][1];
      const straight=a[0]===b[0]||a[1]===b[1];
      if(Math.hypot(a[0]-b[0],a[1]-b[1])>(straight?8:1.15))break;
      next++;
    }
    solids.push([...first.flat(),...sections[next%sections.length].flat(),.05]);
    i=next;
  }
  const spur=layout.helipadSpurBounds;
  if(spur){
    const [west,east,south,north]=spur,z=layout.deckHeight;
    solids.push([west,south,z,east,south,z,west,north,z,east,north,z,.05]);
  }
  for(const [x,y,z,hx,hy,hz,yaw] of posts){
    const c=Math.cos(yaw),s=Math.sin(yaw);
    const top=[[-hx,-hy],[hx,-hy],[-hx,hy],[hx,hy]].flatMap(([u,v])=>[x+c*u-s*v,y+s*u+c*v,z+hz]);
    solids.push([...top,2*hz]);
  }
  if(layout.station)solids.push(...stationSolids(layout.station));
  return solids;
}

export function islandSolidWire(solids){
  const edges=[[0,1],[1,3],[3,2],[2,0]];
  return solids.flatMap(solid=>{
    const thickness=solid[12];
    const top=Array.from({length:4},(_,i)=>solid.slice(3*i,3*i+3));
    const bottom=top.map(([x,y,z])=>[x,y,z-thickness]);
    return [
      ...edges.flatMap(([a,b])=>[...top[a],...top[b],...bottom[a],...bottom[b]]),
      ...top.flatMap((point,i)=>[...point,...bottom[i]]),
    ];
  });
}

function obstacleBounds(row,capsule){
  if(capsule){
    const [ax,ay,az,bx,by,bz,r]=row;
    return [Math.min(ax,bx)-r,Math.min(ay,by)-r,Math.min(az,bz)-r,
      Math.max(ax,bx)+r,Math.max(ay,by)+r,Math.max(az,bz)+r];
  }
  const [x,y,z,hx,hy,hz,yaw]=row,c=Math.abs(Math.cos(yaw)),s=Math.abs(Math.sin(yaw));
  const dx=c*hx+s*hy,dy=s*hx+c*hy;
  return [x-dx,y-dy,z-hz,x+dx,y+dy,z+hz];
}

// The scene sends a few nearby static shapes in the actor's reference frame.
// The FMU owns all body contacts and loads.
export function islandObstacleInput({boxes=[],caps=[]}={},origin){
  const lists=[boxes,caps].map((shapes,kind)=>shapes.map(row=>({row,bounds:obstacleBounds(row,kind===1)})));
  const worldOffset=[origin.x,origin.y,origin.z];
  const values=new Float64Array(2*islandObstacleSlots*7);
  const cellLength=.35;
  const nearby=[[],[]];
  let previousCell,hadModels=false;
  return (position,modelCapsules)=>{
    const cell=[position.x,position.y,position.z].map(value=>Math.floor(value/cellLength));
    const moved=worldOffset[0]!==origin.x||worldOffset[1]!==origin.y||worldOffset[2]!==origin.z;
    if(moved){worldOffset[0]=origin.x;worldOffset[1]=origin.y;worldOffset[2]=origin.z;}
    const changed=!previousCell?.every((value,index)=>value===cell[index]);
    if(!changed&&!moved&&!hadModels&&!modelCapsules?.length)return;
    previousCell=cell;hadModels=Boolean(modelCapsules?.length);
    // Moving contacts can arrive at every solver tick. Only rescan the
    // static ropes and timbers on entry into a different world cell.
    if(changed){
      const centre=cell.map(value=>(value+.5)*cellLength);
      lists.forEach((shapes,kind)=>{
        const local=nearby[kind];
        local.length=0;
        for(const {row,bounds} of shapes){
          const distanceSquared=centre.reduce((sum,value,axis)=>
            sum+Math.max(0,bounds[axis]-value,value-bounds[axis+3])**2,0);
          if(distanceSquared<.8**2)local.push({row,distanceSquared});
        }
      });
    }
    values.fill(0);
    nearby.forEach((local,kind)=>{
      const candidates=local.slice();
      if(kind===1&&modelCapsules?.length){
        // Rank against the receiver itself. A coarse static cache cell can be
        // wider than an entire robot and would select limbs on the far side.
        for(let i=0;i<modelCapsules.length;i+=7){
          const row=modelCapsules.slice(i,i+7);
          const dx=row[3]-row[0],dy=row[4]-row[1],dz=row[5]-row[2];
          const x=position.x-row[0],y=position.y-row[1],z=position.z-row[2];
          const t=Math.max(0,Math.min(1,(dx*x+dy*y+dz*z)/(dx*dx+dy*dy+dz*dz||1)));
          const gap=Math.max(0,Math.hypot(x-dx*t,y-dy*t,z-dz*t)-row[6]);
          candidates.push({row,distanceSquared:gap*gap});
        }
      }
      candidates.sort((a,b)=>a.distanceSquared-b.distanceSquared);
      candidates.slice(0,islandObstacleSlots).forEach(({row},index)=>{
        const offset=(kind*islandObstacleSlots+index)*7;
        values.set(row,offset);
        for(let axis=0;axis<3;axis++){
          values[offset+axis]-=worldOffset[axis];
          if(kind===1)values[offset+axis+3]-=worldOffset[axis];
        }
      });
    });
    return values;
  };
}

export const curbHeight=.085,curbThickness=.045;
const ropeLevels=[.24,.61,1.02],ropeRadius=.018;

// Split the southern deck edge exactly at the footbridge jambs. Both
// adjoining runs share the corner instead of rounding it to a plank.
function edgeRun(points,spur){
  if(!spur)return [...points,points[0]];
  const [west,east,,north]=spur;
  const inDoor=([x,y])=>x>west&&x<east&&Math.abs(y-north)<.3;
  const start=points.findIndex(inDoor);
  if(start===-1)return [...points,points[0]];
  const run=points.slice(start).concat(points.slice(0,start)).filter(p=>!inDoor(p));
  const jamb=([x,,z])=>[x<=west?west:east,north,z];
  return [jamb(run[0]),...run,jamb(run.at(-1))];
}

function kickboard(a,b){
  const dx=b[0]-a[0],dy=b[1]-a[1];
  return [(a[0]+b[0])/2,(a[1]+b[1])/2,(a[2]+b[2]+curbHeight)/2,
    Math.hypot(dx,dy)/2+.003,curbThickness/2,(curbHeight+Math.abs(a[2]-b[2]))/2,Math.atan2(dy,dx)];
}

function ropeSpan(ropes,a,b){
  const length=Math.hypot(b[0]-a[0],b[1]-a[1]),sag=.038*length*length;
  for(const height of ropeLevels){
    let prev=[a[0],a[1],a[2]+height];
    for(let i=1;i<=8;i++){
      const t=i/8,next=a.map((x,k)=>x+t*(b[k]-x));
      next[2]+=height-4*sag*t*(1-t);
      ropes.push([...prev,...next,ropeRadius]);
      prev=next;
    }
  }
}

export function boardwalkGuards({sections,deckHeight,ramp},spur,roof,ground){
  const boards=[],posts=[],ropes=[],timbers=[];
  function post([x,y,z]){
    const bottom=Math.min(z-.12,ground(x,y)-.1),top=z+1.11;
    posts.push([x,y,(bottom+top)/2,.05,.05,(top-bottom)/2,0]);
  }
  function run(points,guard=true,joined=false){
    const lengths=[0];
    for(let i=1;i<points.length;i++){
      const a=points[i-1],b=points[i];
      if(!joined)boards.push(kickboard(a,b));
      lengths.push(lengths[i-1]+Math.hypot(b[0]-a[0],b[1]-a[1]));
    }
    if(!guard)return;
    const total=lengths.at(-1),bays=Math.ceil(total/1.55);
    let last=points[0],i=1;
    if(!joined)post(last);
    for(let bay=1;bay<=bays;bay++){
      const distance=total*(bay/bays);
      while(lengths[i]<distance)i++;
      const t=(distance-lengths[i-1])/(lengths[i]-lengths[i-1]);
      const next=points[i-1].map((v,k)=>v+t*(points[i][k]-v));
      if(bay<bays||points[0]!==points.at(-1))post(next);
      if(joined){
        const dx=next[0]-last[0],dy=next[1]-last[1];
        const trim=.05/Math.max(Math.abs(dx),Math.abs(dy));
        const end=t=>last.map((v,k)=>v+t*(next[k]-v));
        timbers.push([end(trim),end(1-trim)]);
      }
      ropeSpan(ropes,last,next);
      last=next;
    }
  }
  const porch=ramp?.station?.porch;
  const entrance=porch?[porch.west,porch.east,0,porch.front]:spur;
  run(edgeRun(sections.map(section=>section[0]),entrance));
  const outer=edgeRun(sections.map(section=>section[1]),spur);
  if(ramp){
    let start=0;
    for(const [first,last] of ramp.exits.map(rails=>rails.map(([p])=>
      outer.findIndex(q=>p[0]===q[0]&&p[1]===q[1]))).sort((a,b)=>a[0]-b[0])){
      run(outer.slice(start,first+1));
      start=last;
    }
    run(outer.slice(start));
    for(const rail of ramp.exits.flat())for(let i=1;i<rail.length;i++){
      run([rail[i-1],rail[i]],true,true);
    }
  }else run(outer);
  if(spur){
    const [w,e,s,n]=spur;
    for(const x of [w,e]){
      // The top post already belongs to the loop. Keep the approach to
      // the landing pad open, with only a toe board on the pad itself.
      const a=[x,s,deckHeight],b=[x,n,deckHeight];
      post(a);
      boards.push(kickboard(a,b));ropeSpan(ropes,a,b);
    }
    if(roof){
      const {x,y,width,length,height:z}=roof,l=x-width/2,r=x+width/2,lower=y-length/2;
      run([[w,s,z],[l,s,z],[l,lower,z],[r,lower,z],[r,s,z],[e,s,z]],false);
    }
  }
  const walls=ramp?.station?stationWalls(ramp.station):[];
  const curbs=timbers.map(([a,b])=>[...a.slice(0,2),a[2]+curbHeight/2,
    ...b.slice(0,2),b[2]+curbHeight/2,curbHeight/2]);
  return {boards,posts,ropes,ramp,sections,walls,timbers,curbs};
}

// The walking solver accepts one tangent plane per contact shape. Index
// the rails once so each link only tests nearby pieces of rope and posts.
export function guardSampler({posts,ropes,boards,walls=[],curbs=[]}){
  const cells=new Map();
  const spans=[...ropes,...curbs];
  for(const [x,y,z,hx,,hz] of posts)spans.push([x,y,z-hz,x,y,z+hz,hx]);
  for(const [x,y,z,hx,hy,hz,yaw] of boards){
    const dx=hx*Math.cos(yaw),dy=hx*Math.sin(yaw);
    spans.push([x-dx,y-dy,z+hz-hy,x+dx,y+dy,z+hz-hy,hy]);
  }
  for(const row of spans){
    const [x,y,,u,v]=row;
    for(let i=Math.floor(Math.min(x,u)-.4);i<=Math.floor(Math.max(x,u)+.4);i++){
      for(let j=Math.floor(Math.min(y,v)-.4);j<=Math.floor(Math.max(y,v)+.4);j++){
        const key=i+65536*j;
        if(!cells.has(key))cells.set(key,[]);
        cells.get(key).push(row);
      }
    }
  }
  return (x,y,z,groundGap,normal)=>{
    const nearby=cells.get(Math.floor(x)+65536*Math.floor(y));
    let gap=Math.min(.32,groundGap),hit=false;
    for(const [cx,cy,cz,w,d,h,yaw] of walls){
      const dx=x-cx,dy=y-cy,dz=z-cz;
      if(Math.abs(dx)>w+d+gap||Math.abs(dy)>w+d+gap)continue;
      const cos=Math.cos(yaw),sin=Math.sin(yaw);
      const u=cos*dx+sin*dy,v=cos*dy-sin*dx;
      const a=Math.abs(u)-w,b=Math.abs(v)-d,c=Math.abs(dz)-h;
      const distance=Math.max(a,b,c);
      if(distance>=gap)continue;
      normal[0]=normal[1]=normal[2]=0;
      if(distance===a){normal[0]=cos*Math.sign(u);normal[1]=sin*Math.sign(u);}
      else if(distance===b){normal[0]=-sin*Math.sign(v);normal[1]=cos*Math.sign(v);}
      else normal[2]=Math.sign(dz);
      gap=distance;hit=true;
    }
    for(const [a,b,c,u,v,w,r] of nearby??[]){
      const dx=u-a,dy=v-b,dz=w-c;
      const t=Math.min(1,Math.max(0,((x-a)*dx+(y-b)*dy+(z-c)*dz)/(dx*dx+dy*dy+dz*dz)));
      const nx=x-a-dx*t,ny=y-b-dy*t,nz=z-c-dz*t;
      const length=Math.sqrt(nx*nx+ny*ny+nz*nz);
      if(length<1e-7||length-r>=gap)continue;
      normal[0]=nx/length;normal[1]=ny/length;normal[2]=nz/length;
      gap=length-r;hit=true;
    }
    if(hit)return gap;
  };
}

function stationWalls(station){
  const {porch:{west,east,back},deck,columns}=station;
  const cx=(west+east)/2;
  const walls=roomBounds(station);
  for(const {x,y,angle} of fireplaceSites(station.north-back)){
    walls.push([cx+x,back+y,deck+.58,.66,.32,.58,angle],
      [cx+x,back+y,deck+(1.16+chimney.top)/2,chimney.width/2,chimney.depth/2,(chimney.top-1.16)/2,angle]);
  }
  for(const dx of columns)walls.push([cx+dx,back-1.52,deck+1.34,.085,.085,1.34,0]);
  for(const side of [-1,1])walls.push([cx+side*3.02,back-1.52,deck+.48,1.9,.055,.48,0]);
  return walls;
}

function stationSolids(station){
  const {porch:{west,east,back,front},north,deck,footing,tower:[x,y],radius,columns}=station;
  const rows=[],cx=(west+east)/2,ridge=(back+north)/2;
  function slab(w,e,s,n,a,b,d){
    rows.push([w,s,deck+a,e,s,deck+a,w,n,deck+b,e,n,deck+b,d]);
  }
  slab(west-.2,east+.2,front,north+.17,0,0,deck-footing);
  for(const [u,v,z,w,d,h,angle] of roomBounds(station)){
    const c=Math.cos(angle),s=Math.sin(angle);
    const corners=[[-w,-d],[w,-d],[-w,d],[w,d]].flatMap(([a,b])=>[u+c*a-s*b,v+s*a+c*b,z+h]);
    rows.push([...corners,2*h]);
  }
  for(const [a,b,c,d] of houseSlabs(north-back))slab(cx+a,cx+b,back+c,back+d,upstairs,upstairs,.18);
  slab(cx+stairs.x-stairs.half,cx+stairs.x+stairs.half,back+stairs.start,back+stairs.end,0,upstairs,.17);
  for(const [a,b,c,d] of atticSlabs(north-back))slab(cx+a,cx+b,back+c,back+d,attic,attic,.16);
  const {half,start,end}=atticStairs;
  rows.push([cx+start,ridge-half,deck+upstairs,cx+end,ridge-half,deck+attic,
    cx+start,ridge+half,deck+upstairs,cx+end,ridge+half,deck+attic,.17]);
  const roofHeight=y=>roofRidge+.075*Math.hypot(1,roofPitch)-roofPitch*Math.abs(y+back-ridge);
  for(const [a,b,c,d] of mainRoofSections(north-back))slab(cx+a,cx+b,back+c,back+d,roofHeight(c),roofHeight(d),.18);
  slab(west-.38,east+.38,back-2.04,back,2.77,3.21,.18);
  slab(cx-1,cx+1,back-.25,ridge,7.26,7.99,1.65);
  for(const site of fireplaceSites(north-back)){
    const u=cx+site.x,v=back+site.y;
    const w=(site.angle===0?chimney.width:chimney.depth)/2,d=(site.angle===0?chimney.depth:chimney.width)/2;
    slab(u-w,u+w,v-d,v+d,chimney.top,chimney.top,chimney.top);
  }
  for(const dx of columns)slab(cx+dx-.08,cx+dx+.08,back-1.6,back-1.44,2.68,2.68,2.68);
  slab(x+2,west,y-1,y+1,2.75,2.75,.36);
  // Split each circular footprint into a centre strip and two tapered sides.
  function tier(r,top,h){
    const t=r*(Math.SQRT2-1);
    slab(x-r,x+r,y-t,y+t,top,top,h);
    for(const side of [-1,1]){
      const strip=(v,w)=>[x-w,y+v,deck+top,x+w,y+v,deck+top];
      const edge=strip(side*r,t),centre=strip(side*t,r);
      rows.push(side>0?[...centre,...edge,h]:[...edge,...centre,h]);
    }
  }
  tier(radius+.33,0,deck-footing);
  tier(2.32,gallery,.24);
  tier(1.54,13.3,13.3-gallery);
  return rows;
}
