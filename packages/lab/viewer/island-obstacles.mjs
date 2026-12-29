import {
  keeperFixture,keeperFlight,keeperPlate,keeperShell,keeperTier,keeperUpright,
  railBay,railBoxBounds,railCapsule,railCapsuleBounds,railCell,railClearance,railCurb,railEdge,railGuard,
  railLayout,railNearby,railPoint,railPost,railRelative,railRope,railSolid,railWall,walkingRoof,
  walkwayChord,walkwayDoor,walkwayPlank,
} from './generated/scene-projections.mjs';
import {roomBounds,fireplaceSites,wallPacket} from './station-layout.mjs';
import {islandIndex,rampSolids} from './island-boardwalk.mjs';
const layout=railLayout();
export const {slots:islandObstacleSlots,curbHeight,curbThickness}=layout;
const {depth:deckDepth}=walkwayChord(0,0,0,0);

function boxTop(row){
  const points=[];
  for(const [i,j] of [[-1,-1],[1,-1],[-1,1],[1,1]]){
    const {east,north,height,depth}=walkwayPlank(...row,i,j);
    points.push(east,north,height);
    if(i===1&&j===1)points.push(depth);
  }
  return points;
}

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
      if(!walkwayChord(a[0],a[1],b[0],b[1]).span)break;
      next++;
    }
    solids.push([...first.flat(),...sections[next%sections.length].flat(),deckDepth]);
    i=next;
  }
  const spur=layout.helipadSpurBounds;
  if(spur){
    const [west,east,south,north]=spur,z=layout.deckHeight;
    solids.push([west,south,z,east,south,z,west,north,z,east,north,z,deckDepth]);
  }
  for(const post of posts)solids.push(boxTop(post));
  if(layout.station)solids.push(...stationSolids(layout.station));
  return solids;
}

export function islandSolidWire(solids){
  const edges=[[0,1],[1,3],[3,2],[2,0]];
  return solids.flatMap(solid=>{
    const thickness=solid[12];
    const top=Array.from({length:4},(_,i)=>solid.slice(3*i,3*i+3));
    const bottom=top.map(([x,y,z])=>[x,y,railSolid(z,thickness).bottom]);
    return [
      ...edges.flatMap(([a,b])=>[...top[a],...top[b],...bottom[a],...bottom[b]]),
      ...top.flatMap((point,i)=>[...point,...bottom[i]]),
    ];
  });
}

// Static geometry is cached by survey cell. Moving capsules are ranked on every solver tick.
export function islandObstacleInput({boxes=[],caps=[]}={},origin){
  const lists=[boxes,caps].map((shapes,kind)=>shapes.map(row=>({
    row,bounds:kind?railCapsuleBounds(...row):railBoxBounds(...row),
  })));
  const values=new Float64Array(2*islandObstacleSlots*7),nearby=[[],[]];
  let cell,offset,hadModels=false;
  return (position,modelCapsules)=>{
    const {x,y,z}=position,next=railCell(x,y,z);
    const moved=!offset||offset.x!==origin.x||offset.y!==origin.y||offset.z!==origin.z;
    const changed=!cell||cell.x!==next.x||cell.y!==next.y||cell.z!==next.z;
    if(!changed&&!moved&&!hadModels&&!modelCapsules?.length)return;
    if(moved)offset={x:origin.x,y:origin.y,z:origin.z};
    hadModels=Boolean(modelCapsules?.length);
    if(changed){
      cell=next;
      lists.forEach((shapes,kind)=>{
        const local=nearby[kind];
        local.length=0;
        for(const {row,bounds:b} of shapes){
          const hit=railNearby(cell.x,cell.y,cell.z,b.x0,b.y0,b.z0,b.x1,b.y1,b.z1);
          if(hit.visible)local.push({row,distanceSquared:hit.distanceSquared});
        }
      });
    }
    values.fill(0);
    nearby.forEach((local,kind)=>{
      const candidates=local.slice();
      if(kind===1&&modelCapsules?.length){
        for(let i=0;i<modelCapsules.length;i+=7){
          const row=modelCapsules.slice(i,i+7);
          const {distanceSquared}=railCapsule(x,y,z,...row,layout.limit);
          candidates.push({row,distanceSquared});
        }
      }
      candidates.sort((a,b)=>a.distanceSquared-b.distanceSquared);
      candidates.slice(0,islandObstacleSlots).forEach(({row},index)=>{
        const {x,y,z,u,v,w}=railRelative(kind,offset.x,offset.y,offset.z,...row);
        values.set([x,y,z,u,v,w,row[6]],(kind*islandObstacleSlots+index)*7);
      });
    });
    return values;
  };
}

// Split the southern deck edge exactly at the footbridge jambs. Both
// adjoining runs share the corner instead of rounding it to a plank.
function edgeRun(points,spur){
  if(!spur)return [...points,points[0]];
  const [west,east,,north]=spur;
  const inDoor=([x,y])=>walkwayDoor(x,y,west,east,north).open;
  const start=points.findIndex(inDoor);
  if(start===-1)return [...points,points[0]];
  const run=points.slice(start).concat(points.slice(0,start)).filter(p=>!inDoor(p));
  const jamb=([x,y,z])=>[walkwayDoor(x,y,west,east,north).jamb,north,z];
  return [jamb(run[0]),...run,jamb(run.at(-1))];
}

function kickboard({x,y,z,hx,hy,hz,yaw}){
  return [x,y,z,hx,hy,hz,yaw];
}

function ropeSpan(ropes,a,b){
  for(let level=0;level<layout.levels;level++){
    let p=railRope(...a,...b,level,0);
    for(let i=1;i<=layout.segments;i++){
      const q=railRope(...a,...b,level,i);
      ropes.push([p.x,p.y,p.z,q.x,q.y,q.z,q.radius]);
      p=q;
    }
  }
}

export function boardwalkGuards({sections,deckHeight,ramp},spur,roof,ground){
  const boards=[],posts=[],ropes=[],timbers=[];
  function post([x,y,z]){
    const {center,width,half}=railPost(z,ground(x,y));
    posts.push([x,y,center,width,width,half,0]);
  }
  function run(points,guard=true,joined=false){
    const lengths=[0];
    for(let i=1;i<points.length;i++){
      const edge=railEdge(...points[i-1],...points[i]);
      if(!joined)boards.push(kickboard(edge));
      lengths.push(lengths[i-1]+edge.length);
    }
    if(!guard)return;
    const total=lengths.at(-1),bays=railBay(total,0).count;
    let last=points[0],i=1;
    if(!joined)post(last);
    for(let bay=1;bay<=bays;bay++){
      const {distance}=railBay(total,bay);
      while(lengths[i]<distance)i++;
      const {x,y,z}=railPoint(distance,lengths[i-1],lengths[i],...points[i-1],...points[i]);
      const next=[x,y,z];
      if(bay<bays||points[0]!==points.at(-1))post(next);
      if(joined){
        const {px,py,pz,qx,qy,qz}=railEdge(...last,...next);
        timbers.push([[px,py,pz],[qx,qy,qz]]);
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
      boards.push(kickboard(railEdge(...a,...b)));ropeSpan(ropes,a,b);
    }
    if(roof){
      const {x,y,width,length,height:z}=roof;
      const {west:l,east:r,south:lower}=walkingRoof(x,y,width,length);
      run([[w,s,z],[l,s,z],[l,lower,z],[r,lower,z],[r,s,z],[e,s,z]],false);
    }
  }
  const walls=ramp?.station?stationWalls(ramp.station):[];
  const curbs=timbers.map(([[x,y,z],[u,v,w]])=>{
    const {pz,qz,radius}=railCurb(z,w);
    return [x,y,pz,u,v,qz,radius];
  });
  return {boards,posts,ropes,ramp,sections,walls,timbers,curbs};
}

// The walking solver accepts one tangent plane per contact shape. Index
// the rails once so each link only tests nearby pieces of rope and posts.
export function guardSampler({posts,ropes,boards,walls=[],curbs=[]}){
  const spans=[...ropes,...curbs];
  function span(row,post){
    const {ax,ay,az,bx,by,bz,radius}=railGuard(post,...row);
    spans.push([ax,ay,az,bx,by,bz,radius]);
  }
  for(const row of posts)span(row,1);
  for(const row of boards)span(row,0);
  const nearby=islandIndex(spans,row=>[row[0],row[1],row[3],row[4]]);
  return (x,y,z,groundGap,normal)=>{
    let gap=railClearance(groundGap).limit,hit;
    for(const wall of walls){
      const face=railWall(x,y,z,...wall,gap);
      if(face.hit){hit=face;gap=face.gap;}
    }
    for(const row of nearby(x,y)){
      const face=railCapsule(x,y,z,...row,gap);
      if(face.hit){hit=face;gap=face.gap;}
    }
    if(!hit)return;
    normal[0]=hit.nx;normal[1]=hit.ny;normal[2]=hit.nz;
    return gap;
  };
}

function stationWalls(station){
  const {porch:{west,east,back},deck,columns}=station;
  const walls=roomBounds(station);
  function fixture(kind,x,y=0,angle=0){
    walls.push(wallPacket(keeperFixture(west,east,back,deck,kind,x,y,angle)));
  }
  for(const {x,y,angle} of fireplaceSites(station.north-back)){
    fixture(0,x,y,angle);
    fixture(1,x,y,angle);
  }
  for(const dx of columns)fixture(2,dx);
  for(const side of [-1,1])fixture(3,side);
  return walls;
}

function stationSolids(station){
  const {porch:{west,east,back,front},north,deck,footing,tower,radius,columns}=station;
  const rows=[],base=[west,east,back,north,deck];
  function slab({x0,x1,y0,y1,z0,z1,thickness}){
    rows.push([x0,y0,z0,x1,y0,z0,x0,y1,z1,x1,y1,z1,thickness]);
  }
  function shell(index){slab(keeperShell(...base,front,footing,...tower,index));}
  shell(0);
  for(const row of roomBounds(station))rows.push(boxTop(row));
  for(const level of [0,1]){
    for(let i=0;i<4;i++)slab(keeperPlate(...base,level,i));
    const {x0,x1,y0,y1,z00,z10,z01,z11,thickness}=keeperFlight(...base,level);
    rows.push([x0,y0,z00,x1,y0,z10,x0,y1,z01,x1,y1,z11,thickness]);
  }
  for(let i=0;i<5;i++)slab(keeperPlate(...base,2,i));
  shell(1);
  shell(2);
  for(const {x,y,angle} of fireplaceSites(north-back))slab(keeperUpright(west,east,back,deck,0,x,y,angle));
  for(const dx of columns)slab(keeperUpright(west,east,back,deck,1,dx,0,0));
  shell(3);
  for(const level of [0,1,2])for(const side of [0,-1,1]){
    const {x00,x10,x01,x11,y0,y1,z,thickness}=keeperTier(...tower,deck,footing,radius,level,side);
    rows.push([x00,y0,z,x10,y0,z,x01,y1,z,x11,y1,z,thickness]);
  }
  return rows;
}
