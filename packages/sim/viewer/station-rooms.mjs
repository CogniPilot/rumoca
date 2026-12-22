import {stairs,spiral,upstairs,gallery,houseSlabs} from './station-layout.mjs';

export function keeperShell({box,rod,drum},m,depth,windows){
  // Cut openings between the window jambs. Carry the panelling and
  // baseboards through to the returns, leaving the two doors clear.
  function wall(x,y,angle,length,z0,z1,openings){
    const c=Math.cos(angle),s=Math.sin(angle);
    const block=(mat,a,b,lo,hi,v=.11,d=.22)=>{
      if(b-a<.001||hi-lo<.001)return;
      const u=(a+b)/2;
      box(mat,x+u*c-v*s,y+u*s+v*c,(lo+hi)/2,b-a,d,hi-lo,0,0,angle);
    };
    function panel(a,b,l,h){
      block(m.stone,a,b,l,h);
      block(z0?m.sage:m.plaster,a,b,l,h,.225,.014);
      if(l===z0)block(m.oak,a,b,l,l+.13,.25,.052);
      if(h===z1)block(m.trim,a,b,h-.09,h,.25,.06);
      for(let u=a+.135;u<b-.01;u+=.135)block(m.seam,u,u+.005,l,h,.233,.004);
    }
    let last=-length/2;
    for(const [u,hw,l,h] of openings){
      const a=u-hw,b=u+hw;
      panel(last,a,z0,z1);panel(a,b,z0,l);panel(a,b,h,z1);
      for(const k of [a,b])block(m.oak,k-.038,k+.038,l,h,.233,.095);
      block(m.oak,a-.06,b+.06,h,h+.082,.234,.104);
      if(l>z0)block(m.oak,a-.085,b+.085,l-.06,l,.2,.29);
      last=b;
    }
    panel(last,length/2,z0,z1);
  }
  for(const upper of [false,true]){
    const z=upper?4.22:1.55,b=upper?upstairs:0,t=upper?5.6:upstairs;
    const panes=xs=>xs.map(x=>[x,.514,z-.71,z+.71]);
    const four=panes(windows);
    wall(0,0,0,10,b,t,upper?four:[...panes([-3.65]),[0,.65,0,2.31],...panes([3.65])]);
    wall(0,depth,Math.PI,10,b,t,four);
    const side=panes([1.5-depth/2,depth/2-1.5]);
    wall(5,depth/2,Math.PI/2,depth,b,t,side);
    wall(-5,depth/2,-Math.PI/2,depth,b,t,upper?side:[[depth/2-2.2,.76,0,2.37]]);
  }
  for(const [a,b,c,d] of houseSlabs(depth)){
    box(m.oak,(a+b)/2,(c+d)/2,upstairs-.087,b-a,d-c,.16);
    box(m.plaster,(a+b)/2,(c+d)/2,upstairs-.176,b-a,d-c,.022);
  }
  for(const z of [0,upstairs]){
    for(let i=0;i<32;i++){
      const y=.22+(i+.5)*(depth-.44)/32,dy=(depth-.44)/32;
      const boards=(a,b)=>box(m.planks,(a+b)/2,y,z-.003,b-a,dy-.003,.014);
      if(z&&y>stairs.start&&y<stairs.end){
        boards(-4.8,stairs.x-stairs.half);boards(stairs.x+stairs.half,4.8);
      }else boards(-4.8,4.8);
    }
    for(let i=-5;i<=5;i++){
      const x=i*.86;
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

export function spiralStair({rod,drum,sector},m,x,y){
  const {count,start,turn,outer}=spiral;
  const step=2*Math.PI/turn;
  const polar=(a,z,r=outer)=>[x+r*Math.cos(a),y+r*Math.sin(a),z];
  drum(m.iron,x,y,gallery/2,.15,.12,gallery);
  for(let i=0;i<count;i++){
    const z=gallery*(i+1)/count,a=start+i*step;
    sector(m.iron,x,y,z-.065,.105,outer,a,step+.008,.054);
    sector(m.planks,x,y,z-.018,.155,outer,a,step,.02);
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
