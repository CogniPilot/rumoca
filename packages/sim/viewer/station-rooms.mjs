import {stairs,spiral,upstairs,eave,gallery,houseSlabs,attic,atticSlabs,atticStairs,wallThickness} from './station-layout.mjs';

function floorInsideWalls(sections,depth){
  const edge=5-wallThickness;
  return sections.map(([a,b,c,d])=>[
    Math.max(a,-edge),Math.min(b,edge),Math.max(c,wallThickness),Math.min(d,depth-wallThickness)
  ]);
}

export function keeperShell({box,rod,drum},m,depth,windows){
  // Cut openings between the window jambs. Carry the panelling and
  // baseboards through to the returns, leaving the two doors clear.
  function wall(x,y,angle,length,z0,z1,openings,cornerReturn=0){
    const c=Math.cos(angle),s=Math.sin(angle);
    const block=(mat,a,b,lo,hi,v=wallThickness/2,d=wallThickness)=>{
      if(b-a<.001||hi-lo<.001)return;
      const u=(a+b)/2;
      box(mat,x+u*c-v*s,y+u*s+v*c,(lo+hi)/2,b-a,d,hi-lo,0,0,angle);
    };
    function panel(a,b,l,h){
      block(m.stone,a,b,l,h);
      // The front and back masonry own the exterior corners. Keep the
      // paneling and trim behind the adjoining walls.
      a=Math.max(a,-length/2+cornerReturn);
      b=Math.min(b,length/2-cornerReturn);
      block(z0?m.sage:m.plaster,a,b,l,h,.225,.014);
      if(l===z0)block(m.oak,a,b,l,l+.13,.25,.052);
      if(h===z1)block(m.trim,a,b,h-.09,h,.25,.06);
      for(let u=a+.135;u<b-.01;u+=.135)block(m.seam,u,u+.005,l,h,.233,.004);
    }
    let last=-length/2;
    for(const [u,hw,l,h] of openings){
      const a=u-hw,b=u+hw;
      const hasSill=l>z0;
      panel(last,a,z0,z1);panel(a,b,z0,hasSill?l-.06:l);panel(a,b,h,z1);
      for(const k of [a,b])block(m.oak,k-.038,k+.038,l,h,.233,.095);
      block(m.oak,a-.06,b+.06,h,h+.082,.234,.104);
      if(hasSill)block(m.oak,a-.085,b+.085,l-.06,l,.16,.32);
      last=b;
    }
    panel(last,length/2,z0,z1);
  }
  for(const upper of [false,true]){
    const z=upper?4.22:1.55,b=upper?upstairs:0,t=upper?eave:upstairs;
    const panes=xs=>xs.map(x=>[x,.514,z-.71,z+.71]);
    const four=panes(windows);
    wall(0,0,0,10,b,t,upper?four:[...panes([-3.65]),[0,.65,0,2.31],...panes([3.65])],wallThickness);
    wall(0,depth,Math.PI,10,b,t,four,wallThickness);
    const side=panes([1.5-depth/2,depth/2-1.5]);
    const sideLength=depth-2*wallThickness;
    wall(5,depth/2,Math.PI/2,sideLength,b,t,side);
    wall(-5,depth/2,-Math.PI/2,sideLength,b,t,upper?side:[[depth/2-2.2,.76,0,2.37]]);
  }
  const upstairsFloor=floorInsideWalls(houseSlabs(depth),depth);
  for(const [west,east,south,north] of upstairsFloor){
    // Keep the joists and ceiling behind the masonry on every elevation.
    box(m.oak,(west+east)/2,(south+north)/2,upstairs-.087,east-west,north-south,.16);
    box(m.plaster,(west+east)/2,(south+north)/2,upstairs-.176,east-west,north-south,.022);
  }
  box(m.oak,0,wallThickness/2,-.02,1.30,wallThickness,.04);
  for(const z of [0,upstairs]){
    const sections=z?upstairsFloor:floorInsideWalls([[-5,5,0,depth]],depth);
    for(const [west,east,south,north] of sections){
      const count=Math.ceil((north-south)/.17),size=(north-south)/count;
      for(let i=0;i<count;i++)box(m.planks,(west+east)/2,south+(i+.5)*size,z-.007,east-west,size,.014);
    }
    for(let i=-5;i<=5;i++){
      const x=i*.86;
      if(z&&x>atticStairs.start-.06&&x<atticStairs.end+.06){
        const depthSide=depth/2-atticStairs.half-wallThickness;
        for(const side of [-1,1])
          box(m.oak,x,depth/2+side*(atticStairs.half+depthSide/2),attic-.21,.115,depthSide,.115);
        continue;
      }
      if(!z&&Math.abs(x-stairs.x)<stairs.half+.08)continue;
      box(m.oak,x,depth/2,z?5.28:upstairs-.23,.115,depth-.4,.115);
    }
  }
  const {x,half,count,start,end}=stairs;
  const step=(end-start)/count;
  for(let i=0;i<count;i++){
    const y=start+i*step,z=(i+1)*upstairs/count;
    box(m.oak,x,y+step/2,z-.091,2*half,step,.182);
    box(m.planks,x,y+step/2-.014,z-.019,2*half+.014,step+.04,.038);
    box(m.runner,x,y+step/2-.012,z+.002,.82,step+.042,.009);
    box(m.runner,x,y-.006,z-.096,.82,.015,.164);
    for(const u of [x-half,x+half]){
      drum(m.oak,u,y,z+.43,.024,.022,.86,10);
      if(i%5===0){
        drum(m.oak,u,y,z+.47,.054,.054,.99,12);
        drum(m.brass,u,y,z+.95,.065,.046,.065,12);
      }
    }
  }
  for(const u of [x-half,x+half]){
    rod(m.oak,[u,start,.98],[u,end,upstairs+.98],.048);
    rod(m.oak,[u,start,.04],[u,end,upstairs+.04],.08);
    for(let i=0;i<22;i++)drum(m.oak,u,start+i*.161,upstairs+.47,.023,.023,.94,10);
    box(m.oak,u,(start+end)/2,upstairs+.94,.086,end-start,.071);
  }
  for(let i=0;i<9;i++)drum(m.oak,x-half+i*.15,start,upstairs+.46,.025,.025,.92,10);
  box(m.oak,x,start,upstairs+.94,2*half,.08,.065);
}

export function keeperAttic({box,drum,rod},m,depth){
  for(const [a,b,c,d] of floorInsideWalls(atticSlabs(depth),depth))
    box(m.oak,(a+b)/2,(c+d)/2,attic-.08,b-a,d-c,.16);
  const {half,start,end,count}=atticStairs, y=depth/2, rise=attic-upstairs;
  const run=(end-start)/count;
  const stringerLength=Math.hypot(end-start,rise), pitch=-Math.atan2(rise,end-start);
  for(const side of [-1,1])
    box(m.oak,(start+end)/2,y+side*(half-.08),(attic+upstairs)/2-.14,stringerLength,.10,.24,0,pitch);
  for(let i=0;i<count;i++){
    const x=start+i*run,z=upstairs+rise*(i+1)/count;
    box(m.planks,x+run/2,y,z-.045,run,2*half,.09);
    for(const side of [-1,1]){
      const edge=y+side*(half-.035);
      drum(m.oak,x+run/2,edge,z+.44,.022,.022,.88,10);
    }
  }
  for(const side of [-1,1]){
    const edge=y+side*(half-.035),guard=y+side*(half+.035);
    rod(m.oak,[start,edge,upstairs+.88],[end,edge,attic+.88],.037);
    for(let i=0;i<=count;i++)drum(m.oak,start+i*run,guard,attic+.44,.022,.022,.88,10);
    rod(m.oak,[start,guard,attic+.88],[end,guard,attic+.88],.037);
  }
  for(let i=0;i<=6;i++)drum(m.oak,start-.035,y-half+i*half/3,attic+.44,.022,.022,.88,10);
  box(m.oak,start-.035,y,attic+.88,.074,2*half+.085,.07);
}

export function spiralStair({rod,drum,sector},m,x,y){
  const {count,start,turn,outer}=spiral;
  const step=2*Math.PI/turn;
  const polar=(a,z,r=outer)=>[x+r*Math.cos(a),y+r*Math.sin(a),z];
  drum(m.iron,x,y,gallery/2,.15,.12,gallery);
  for(let i=0;i<count;i++){
    const z=gallery*(i+1)/count,a=start+i*step;
    sector(m.iron,x,y,z-.065,.105,outer-.009,a+.004,step-.007,.045);
    sector(m.planks,x,y,z-.02,.155,outer,a,step,.02);
    rod(m.brass,polar(a,z),polar(a,z+.86),.018);
    rod(m.oak,polar(a,z+.86),polar(a+step,z+.86+gallery/count),.036);
    if(i%5===0)drum(m.brass,x,y,z,.17,.17,.065,24);
  }
  // A through opening for the final flight and head clearance.
  const opening=14*step;
  sector(m.iron,x,y,gallery-.19,outer+.025,2.4,0,Math.PI*2,.19);
  sector(m.iron,x,y,gallery-.19,.12,outer+.03,start,Math.PI*2-opening,.19);
  drum(m.brass,x,y,gallery+.47,.24,.17,.94,24);
}
