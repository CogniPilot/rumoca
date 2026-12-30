import {
  railIndex,walkingSection,walkwayAccess,walkwayAnchor,walkwayColumns,walkwayExit,walkwayFlight,
  walkwayFooting,walkwayPatch,
  walkwayPath,walkwayPlan,walkwayRamp,walkwayStair,
} from './generated/scene-projections.mjs';

// Keep the surveyed order within each cell, so shared edges and tied
// contact planes resolve exactly as they do in a full scan.
export function islandIndex(rows,bounds){
  const cells=new Map(),empty=[];
  for(const row of rows){
    const {i0,i1,j0,j1}=railIndex(...bounds(row));
    for(let i=i0;i<=i1;i++){
      if(!cells.has(i))cells.set(i,new Map());
      const column=cells.get(i);
      for(let j=j0;j<=j1;j++){
        if(!column.has(j))column.set(j,[]);
        column.get(j).push(row);
      }
    }
  }
  return (x,y)=>{
    const {i,j}=railIndex(x,y,x,y);
    return cells.get(i)?.get(j)??empty;
  };
}

function nearest(points,x,y){
  let best=Infinity,index=0;
  points.forEach(([u,v],i)=>{
    const {distance}=walkwayAnchor(x,y,u,v);
    if(distance<best){best=distance;index=i;}
  });
  return index;
}

export function surveyBoardwalk(layout,ground){
  if(layout.beachRamp)return layout;
  const z=layout.deckHeight,edge=layout.helipadSpurBounds[3];
  const plan=walkwayPlan(layout.halfWidth,edge);
  const points=[],normals=[],outer=[];
  for(let piece=0;piece<plan.pieces;piece++){
    const {count}=walkwayPath(plan.south,piece,0);
    for(let i=0;i<count;i++){
      const {x,y,nx,ny}=walkwayPath(plan.south,piece,i);
      points.push([x,y,z]);
      normals.push([nx,ny]);
      const {bx,by}=walkingSection(x,y,nx,ny,plan.half);
      outer.push([bx,by,z]);
    }
  }
  const ramp=beachRamp(outer,ground,edge,plan);
  const porch={west:plan.left,east:plan.right,front:plan.front,back:plan.back};
  const station={porch,north:plan.rear,tower:[plan.towerX,plan.towerY],radius:plan.radius,deck:z,
    columns:walkwayColumns.offsets};
  let footing=walkwayFooting(z,z,plan.depth);
  for(let x=plan.x0;x<=plan.x1;x+=plan.step){
    for(let y=plan.y0;y<=plan.y1;y+=plan.step)footing=walkwayFooting(footing.bed,ground(x,y),plan.depth);
  }
  station.footing=footing.base;
  ramp.patches.push({x0:porch.west,x1:porch.east,y0:porch.front,y1:porch.back,
    sw:z,se:z,nw:z,ne:z,alongX:true});
  const exits=[ramp.rails];
  for(let n=0;n<plan.exitCount;n++){
    const {x,y}=walkwayExit(n,plan.south,plan.half);
    const middle=nearest(outer,x,y),[dx,dy]=normals[middle];
    const a=outer[middle-plan.exitOffset],b=outer[middle+plan.exitOffset];
    const tread=(left,right,i)=>walkwayStair(a[0],a[1],b[0],b[1],dx,dy,z,left,right,i);
    const {endAX,endAY,endBX,endBY}=tread(0,0,0);
    const left=ground(endAX,endAY),right=ground(endBX,endBY);
    const {count,bottom}=tread(left,right,0);
    exits.push([[a,[endAX,endAY,bottom]],[b,[endBX,endBY,bottom]]]);
    for(let i=0;i<count;i++){
      const {x0,x1,y0,y1,height,along}=tread(left,right,i);
      ramp.patches.push({x0,x1,y0,y1,sw:height,se:height,nw:height,ne:height,alongX:!!along,step:true});
    }
  }
  return {...layout,centerline:JSON.stringify(points),deckNormals:JSON.stringify(normals),
    halfWidth:plan.half,station,beachRamp:{patches:ramp.patches,exits,station}};
}

function beachRamp(outer,ground,edge,plan){
  const a=outer[nearest(outer,plan.entryX,edge)],b=outer[nearest(outer,plan.exitX,edge)];
  const [west,north,high]=a,east=b[0];
  const {panels,finish,beach,landing}=walkwayRamp(west,east,north);
  const low=ground(finish,beach),top=ground(finish,landing);
  const patches=[],left=[a],right=[b];
  for(let i=0;i<panels;i++){
    const {ax,ay,az,bx,by,bz,along,...patch}=walkwayAccess(west,east,north,high,low,top,i);
    patches.push({...patch,alongX:!!along});
    left.push([ax,ay,az]);
    right.push([bx,by,bz]);
  }
  return {patches,rails:[left,right]};
}

export function rampHeight(p,x,y,slope){
  const {height,gx,gy}=walkwayPatch(x,y,p.x0,p.x1,p.y0,p.y1,p.sw,p.se,p.nw,p.ne);
  if(slope){slope[0]=gx;slope[1]=gy;}
  return height;
}

export function rampSolids(patches){
  const rows=[];
  for(const p of patches){
    const point=(i,a,b)=>walkwayFlight(p.x0,p.x1,p.y0,p.y1,p.sw,p.se,p.nw,p.ne,+p.alongX,p.step?1:0,i,a,b);
    const {count,depth}=point(0,0,0);
    for(let i=0;i<count;i++){
      const row=[];
      for(const [a,b] of [[0,0],[1,0],[0,1],[1,1]]){
        const {x,y}=point(i,a,b);
        row.push(x,y,rampHeight(p,x,y));
      }
      rows.push([...row,depth]);
    }
  }
  return rows;
}
