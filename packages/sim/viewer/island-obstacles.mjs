export const islandObstacleSlots=6;

// Blender exports the dimensions of the same boxes it adds to the mesh.
export function boardwalkObstacleBoxes(shell){
  let boxes=[];
  shell.traverse(({userData})=>{
    if(userData.postBoxes)boxes=JSON.parse(userData.postBoxes);
  });
  return boxes;
}

// Serialize the same deck sections and posts used by the harbor scene.
// The FMU owns broad-phase tests, contact witnesses and forces.
export function boardwalkSolids(layout,sections,posts){
  const solids=sections.map(([a,b],i)=>[...a,...b,...sections[(i+1)%sections.length].flat(),.05]);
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
  let previousCell,hadModels=false;
  return (position,modelCapsules)=>{
    const cell=[position.x,position.y,position.z].map(value=>Math.floor(value/cellLength));
    const moved=worldOffset[0]!==origin.x||worldOffset[1]!==origin.y||worldOffset[2]!==origin.z;
    if(moved){worldOffset[0]=origin.x;worldOffset[1]=origin.y;worldOffset[2]=origin.z;}
    if(!moved&&!hadModels&&!modelCapsules?.length&&previousCell?.every((value,index)=>value===cell[index]))return;
    previousCell=cell;hadModels=Boolean(modelCapsules?.length);
    const centre=cell.map(value=>(value+.5)*cellLength);
    values.fill(0);
    lists.forEach((shapes,kind)=>{
      const candidates=[];
      for(const {row,bounds} of shapes){
        const distanceSquared=centre.reduce((sum,value,axis)=>
          sum+Math.max(0,bounds[axis]-value,value-bounds[axis+3])**2,0);
        if(distanceSquared<.8**2)candidates.push({row,distanceSquared});
      }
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

// A low curb along the deck's edges keeps a walker on the boardwalk where the hillside beside it is too steep
// to stand on. It is left open where an edge meets more deck (where the helipad spur joins), or ground within
// minDrop of the deck and no steeper than maxGrade degrees, where a walker can step off and keep walking.
// ground(x, y, slope) fills slope with the ground's gradient. Rows are obstacle boxes
// [x, y, z, half length, half thickness, half height, yaw], in pieces of at most maxSegments edge segments.
// 14 cm stops the MicroDuck's body; an 8 cm curb was stepped over.
export const curbHeight=.14,curbThickness=.04;
export function boardwalkCurbs({centerline,sections,heightAt},ground,{minDrop=.12,maxGrade=10,maxSegments=5,rectangles=[]}={}){
  const boxes=[],slope=new Float64Array(2),steepest=Math.tan(maxGrade*Math.PI/180);
  // edges: points on the deck edge with an outward unit direction; closed: the last point joins the first.
  function curbAlong(edges,closed){
    const count=edges.length;
    const curbed=edges.map(({x,y,z,ux,uy})=>{
      const ox=x+ux*.15,oy=y+uy*.15;
      if(heightAt(ox,oy)!=null)return false;
      const height=ground(ox,oy,slope);
      return z-height>=minDrop||Math.hypot(slope[0],slope[1])>steepest;
    });
    const at=i=>{const {x,y,z,ux,uy}=edges[i];return {x:x-ux*curbThickness/2,y:y-uy*curbThickness/2,z};};
    const piece=(a,b)=>{
      const p=at(a),q=at(b),dx=q.x-p.x,dy=q.y-p.y;
      return [(p.x+q.x)/2,(p.y+q.y)/2,(p.z+q.z)/2+curbHeight/2,Math.hypot(dx,dy)/2,curbThickness/2,
        curbHeight/2+Math.abs(q.z-p.z)/2,Math.atan2(dy,dx)];
    };
    let run=[];
    const flush=()=>{
      for(let k=0;k+1<run.length;k+=maxSegments)boxes.push(piece(run[k],run[Math.min(k+maxSegments,run.length-1)]));
      run=[];
    };
    // A closed edge starts where the curb is open, so a run across the seam stays one run.
    const start=closed?Math.max(0,curbed.indexOf(false)):0;
    for(let step=0;step<(closed?count+1:count);step++){
      const i=(start+step)%count;
      if(curbed[i])run.push(i);else flush();
    }
    flush();
  }
  for(const side of [0,1])curbAlong(sections.map((section,i)=>{
    const [cx,cy]=centerline[i],[x,y,z]=section[side],length=Math.hypot(x-cx,y-cy);
    return {x,y,z,ux:(x-cx)/length,uy:(y-cy)/length};
  }),true);
  // Rectangular decks (the helipad spur and roof): each side, sampled about every 20 cm.
  for(const {west,east,south,north,z} of rectangles){
    const sides=[[west,south,east,south,0,-1],[east,south,east,north,1,0],[east,north,west,north,0,1],[west,north,west,south,-1,0]];
    for(const [x0,y0,x1,y1,ux,uy] of sides){
      const n=Math.max(1,Math.round(Math.hypot(x1-x0,y1-y0)/.2));
      curbAlong(Array.from({length:n+1},(_,k)=>({x:x0+(x1-x0)*k/n,y:y0+(y1-y0)*k/n,z,ux,uy})),false);
    }
  }
  return boxes;
}
// The helipad spur and the helipad roof it leads to are rectangles of deck; their free sides take the curb too.
export function boardwalkRectangles({helipadSpurBounds,deckHeight},roof){
  const rectangles=[];
  if(helipadSpurBounds){
    const [west,east,south,north]=helipadSpurBounds;
    rectangles.push({west,east,south,north,z:deckHeight});
  }
  if(roof)rectangles.push({west:roof.x-roof.width/2,east:roof.x+roof.width/2,south:roof.y-roof.length/2,north:roof.y+roof.length/2,z:roof.height});
  return rectangles;
}
