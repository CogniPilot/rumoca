import {chimney,fireplaceSites,roofPitch,roofRidge} from './station-layout.mjs';

export function chimneyBrick(T){
  const canvas=document.createElement('canvas');
  canvas.width=384;canvas.height=256;
  const ctx=canvas.getContext('2d');
  let seed=179;
  const random=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296);
  ctx.fillStyle='#928575';
  ctx.fillRect(0,0,384,256);
  for(let row=0;row<8;row++)for(let col=0;col<4;col++){
    const x=96*col-(row%2)*48,y=32*row;
    const tone=Math.round(34*random());
    ctx.fillStyle=`rgb(${130+tone} ${69+tone} ${49+tone})`;
    for(const left of [x,x+384]){
      ctx.beginPath();ctx.roundRect(left+1.7,y+1.5,92.8,28.8,1.7);ctx.fill();
    }
  }
  const pixels=ctx.getImageData(0,0,384,256);
  for(let i=0;i<pixels.data.length;i+=4){
    const grain=(random()-.5)*21;
    for(let k=0;k<3;k++)pixels.data[i+k]+=grain;
  }
  ctx.putImageData(pixels,0,0);
  const map=new T.CanvasTexture(canvas);
  map.wrapS=map.wrapT=T.RepeatWrapping;map.anisotropy=8;map.colorSpace=T.SRGBColorSpace;
  return new T.MeshStandardMaterial({map,roughness:.94});
}

export function firedClay(T){
  const canvas=document.createElement('canvas');
  canvas.width=256;canvas.height=128;
  const ctx=canvas.getContext('2d'),pixels=ctx.createImageData(canvas.width,canvas.height);
  for(let y=0;y<canvas.height;y++)for(let x=0;x<canvas.width;x++){
    const angle=2*Math.PI*x/canvas.width;
    const streak=Math.sin(5*angle)+.6*Math.sin(11*angle+.02*y)+.4*Math.cos(19*angle);
    // Soot collects inside the rolled rim and washes down in short streaks.
    const smoke=Math.max(0,1-y/(31+6*streak));
    const noise=Math.sin(x*78.233+y*37.719)*43758.5453;
    const grain=9*(noise-Math.floor(noise)-.5)+3*streak;
    const offset=(y*canvas.width+x)*4;
    pixels.data[offset]=175+grain-103*smoke;
    pixels.data[offset+1]=103+grain-48*smoke;
    pixels.data[offset+2]=74+grain-29*smoke;
    pixels.data[offset+3]=255;
  }
  ctx.putImageData(pixels,0,0);
  const map=new T.CanvasTexture(canvas);
  map.wrapS=T.RepeatWrapping;map.anisotropy=8;map.colorSpace=T.SRGBColorSpace;
  return new T.MeshStandardMaterial({map,roughness:.96});
}

function hearth({box,rod},m,{x,y,angle}){
  const c=Math.cos(angle),s=Math.sin(angle);
  const point=(u,v,z)=>[x+c*u-s*v,y+s*u+c*v,z];
  const block=(mat,u,v,z,w,d,h)=>box(mat,...point(u,v,z),w,d,h,0,0,angle);
  block(m.coping,0,.17,.045,1.46,.96,.09);
  block(m.soot,0,-.225,.44,.84,.15,.70);
  for(const side of [-1,1]){
    block(m.chimneyBrick,side*.53,0,.44,.22,.62,.70);
    block(m.soot,side*.415,.02,.44,.01,.34,.70);
    for(const v of [-.035,.2])rod(m.soot,point(side*.28,v,.09),point(side*.28,v,.18),.023);
    rod(m.soot,point(side*.28,-.08,.17),point(side*.28,.24,.17),.027);
  }
  for(let i=-2;i<=2;i++)rod(m.soot,point(i*.13,-.065,.19),point(i*.13,.24,.21),.019);
  rod(m.soot,point(-.34,.19,.19),point(.34,.19,.19),.025);
  rod(m.oak,point(-.285,-.025,.254),point(.26,.07,.263),.065);
  rod(m.soot,point(-.24,.125,.262),point(.29,.155,.259),.057);
  block(m.chimneyBrick,0,0,.94,1.28,.62,.30);
  block(m.coping,0,.015,1.125,1.37,.68,.07);
}

// Lay the apron on each roof plane, folding it across the ridge where necessary.
function roofApron({box},m,{x,y,angle},ridgeY){
  const transverse=angle===0?chimney.width:chimney.depth;
  const along=angle===0?chimney.depth:chimney.width;
  const south=y-along/2-.13,north=y+along/2+.13;
  const height=n=>roofRidge-roofPitch*Math.abs(n-ridgeY);
  for(const [a,b,sign] of [[south,Math.min(north,ridgeY),1],[Math.max(south,ridgeY),north,-1]]){
    if(b<=a)continue;
    const mid=(a+b)/2;
    box(m.flashing,x,mid,height(mid)+.115,transverse+.26,(b-a)*Math.hypot(1,roofPitch),.03,sign*Math.atan(roofPitch));
  }
}

function stack(tools,m,site,ridgeY){
  const {x,y,angle}=site,{width,depth,shoulder,crown,top}=chimney;
  const block=(mat,bottom,upper,w,d)=>tools.box(mat,x,y,(bottom+upper)/2,w,d,upper-bottom,0,0,angle);
  block(m.chimneyBrick,1.16,shoulder,width,depth);
  roofApron(tools,m,site,ridgeY);
  block(m.chimneyBrick,shoulder,shoulder+.075,width+.055,depth+.055);
  block(m.chimneyBrick,shoulder+.075,shoulder+.15,width+.11,depth+.11);
  block(m.coping,shoulder+.15,crown,width+.17,depth+.17);
  // A flared foot, tapered barrel and rolled lip, with an inward-facing liner.
  const h=top-crown;
  tools.turned(m.clay,x,y,crown,[[.234,0],[.234,.044],[.194,.076],[.186,.13],
    [.162,.33],[.163,h-.09],[.19,h-.075],[.199,h-.05],[.196,h-.019],
    [.18,h],[.146,h],[.133,h-.017],[.132,h-.055]]);
  tools.turned(m.soot,x,y,crown,[[.132,h-.055],[.13,.018],[0,.018]]);
}

export function keeperFireplaces(tools,m,depth){
  for(const site of fireplaceSites(depth)){
    hearth(tools,m,site);
    stack(tools,m,site,depth/2);
  }
}
