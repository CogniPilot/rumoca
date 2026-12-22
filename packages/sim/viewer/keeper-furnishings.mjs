import {upstairs} from './station-layout.mjs';

function painted(T,draw){
  const canvas=document.createElement('canvas');
  canvas.width=768;canvas.height=512;
  const c=canvas.getContext('2d');
  let seed=234;
  const rand=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296);
  draw(c,rand);
  const img=c.getImageData(0,0,768,512);
  for(let i=0;i<img.data.length;i+=4){
    const v=(rand()-.5)*27;
    for(let k=0;k<3;k++)img.data[i+k]+=v;
  }
  c.putImageData(img,0,0);
  const map=new T.CanvasTexture(canvas);
  map.colorSpace=T.SRGBColorSpace;map.anisotropy=8;
  return new T.MeshStandardMaterial({map,roughness:.8});
}

function rug(c){
  const palette=['#221e27','#c69450','#632221','#ddbf8a','#28494a','#85322e'];
  for(const [i,p] of [0,6,12,31,37,47].entries()){
    c.fillStyle=palette[i];c.fillRect(p,p,768-2*p,512-2*p);
  }
  function flower(x,y,r,n){
    c.save();c.translate(x,y);
    for(let j=0;j<4;j++){
      c.fillStyle=palette[(n+j)%6];
      c.beginPath();
      for(let i=0;i<32;i++){
        const d=r*(i%2?.73:1);
        c.lineTo(d*Math.cos(i*Math.PI/16),d*Math.sin(i*Math.PI/16));
      }
      c.fill();r*=.63;c.rotate(.2);
    }
    c.restore();
  }
  for(let i=0;i<26;i++)for(const y of [21,491])flower(22+i*29,y,12,3);
  for(let i=1;i<16;i++)for(const x of [21,747])flower(x,21+i*29,12,3);
  for(let i=-8;i<=8;i++)for(let j=-5;j<=5;j++)flower(384+39*i,256+j*37,(i+j)%2?9:19,(i+j)%2?1:4);
  flower(384,256,166,3);flower(384,256,42,1);
}
function seascape(c,rand){
  const sky=c.createLinearGradient(0,0,0,512);
  ['#36596d','#f9daaa','#879790','#123344'].forEach((v,i)=>sky.addColorStop([0,.53,.54,1][i],v));
  c.fillStyle=sky;c.fillRect(0,0,768,512);
  for(let i=0;i<1550;i++){
    c.fillStyle=rand()<.5?'#ffffdd36':'#26455935';
    c.fillRect(rand()*768,275+rand()*236,rand()*80,rand()*6);
  }
  c.fillStyle='#281c16';c.fillRect(385,40,6,321);
  for(const [x,y] of [[193,263],[547,273]]){
    c.fillStyle=x<380?'#f2dba8':'#bc925d';c.beginPath();
    c.moveTo(384,x<380?57:105);c.lineTo(x,y);c.lineTo(384,310);c.fill();
  }
  c.fillStyle='#251a1a';c.beginPath();c.moveTo(178,318);c.lineTo(604,329);
  c.lineTo(539,381);c.lineTo(240,381);c.fill();
}

export function interiorFinishes(T,finish){
  const planks=painted(T,(c,rand)=>{
    c.fillStyle='#a4683e';c.fillRect(0,0,768,512);
    for(let i=0;i<890;i++){
      c.fillStyle=rand()<.5?'#53271432':'#ecbf8533';
      c.fillRect(rand()*850-210,rand()*512,rand()*475,.3+rand()*4);
    }
  });
  const shade=finish(0xf8d59d);
  shade.emissive.setHex(0xff9c41);shade.emissiveIntensity=.48;
  return {planks,runner:painted(T,rug),painting:painted(T,seascape),
    plaster:finish(0xf3e3c4),sage:finish(0x8fa69e),seam:finish(0xb1a089),
    cotton:finish(0xf2e7d0),blue:finish(0x375867),shade,
    pane:new T.MeshStandardMaterial({color:0xb3d6e0,transparent:true,opacity:.17,depthWrite:false,roughness:.2})};
}

export function decorate(T,group,{box,drum,rod,cushion},m,tx,ty){
  const {oak,planks,brass,blue,trim,iron,shade,cotton,runner,green,brick}=m;
  function lamp(x,y,z){
    drum(brass,x,y,z+.028,.137,.085,.056);
    drum(brass,x,y,z+.2,.02,.017,.38);
    drum(shade,x,y,z+.46,.183,.109,.224,24);
    drum(brass,x,y,z+.58,.034,.013,.058);
    const light=new T.PointLight(0xffc27b,2.65,4.8,1.7);
    light.position.set(x,y,z+.43);group.add(light);
  }
  function frame(x,y,z,w){
    box(oak,x,y,z,w,.074,w*.72);
    box(brass,x,y-.039,z,w-.068,.015,w*.72-.064);
    box(trim,x,y-.049,z,w-.09,.01,w*.72-.09);
    box(m.painting,x,y-.057,z,w-.154,.012,w*.72-.154);
  }
  function table(x,y,z,w,d,h){
    box(planks,x,y,z+h-.036,w,d,.072);
    box(oak,x,y,z+h-.11,w-.09,d-.09,.1);
    for(const a of [-1,1])for(const b of [-1,1]){
      const u=x+a*(w/2-.085),v=y+b*(d/2-.085);
      drum(oak,u,v,z+h/2,.035,.054,h-.052,12);
      drum(brass,u,v,z+.04,.041,.041,.07,12);
    }
  }
  function logbook(x,y,z){
    for(const sign of [-1,1]){
      box(green,x+sign*.13,y,z+.012,.271,.34,.022);
      box(cotton,x+sign*.127,y,z+.043,.25,.322,.041,0,-sign*.09);
      for(let i=0;i<13;i++)box(iron,x+sign*.128,y+.128-i*.021,z+.064,.15+.057*Math.sin(i),.003,.002,0,-sign*.09);
    }
    drum(trim,x+.4,y+.1,z+.065,.052,.055,.13);
    drum(oak,x+.4,y+.1,z+.132,.047,.047,.003);
    rod(brass,[x-.38,y-.09,z+.006],[x-.29,y+.12,z+.006],.007);
  }
  // The sitting room and the keeper's journal face the north windows.
  box(runner,-2.36,3.67,.016,3.87,2.49,.022);
  box(oak,-2.55,4.69,.25,2.66,.86,.19);
  cushion(blue,-2.55,4.97,.63,2.58,.29,.81);
  for(let i=-1;i<=1;i++){
    cushion(cotton,-2.55+i*.768,4.59,.443,.75,.68,.23);
    cushion(cotton,-2.55+i*.768,4.88,.765,.751,.26,.56,-.14);
  }
  for(const a of [-1,1]){
    cushion(blue,-2.55+a*1.23,4.61,.49,.22,.84,.49);
    cushion(a<0?brick:blue,-2.55+a*.9,4.57,.779,.46,.183,.43,-.32,.16*a);
    for(const y of [4.38,4.91])drum(oak,-2.55+a*1.16,y,.12,.045,.063,.24);
  }
  table(-2.46,3.32,0,1.55,.73,.499);
  logbook(-2.43,3.32,.5);
  table(-.7,4.71,0,.69,.69,.7);lamp(-.7,4.71,.7);
  frame(-2.44,5.26,1.66,1.12);
  table(.72,4.86,0,1.71,.69,.78);logbook(.72,4.8,.78);
  table(.63,4.09,0,.47,.48,.45);box(oak,.63,3.87,.71,.47,.05,.59);
  for(const x of [-3.63,-1.23,1.23,3.63]){
    for(const z of [0,upstairs])for(const side of [-1,1]){
      for(let i=0;i<5;i++)drum(blue,x+side*(.52+i*.043),5.18+.03*(i%2),z+1.48,.053,.036,1.8,9);
    }
  }
  box(iron,-2.13,.46,.47,1.16,.46,.94);
  box(oak,-2.13,.48,1.02,1.39,.57,.105);
  box(brick,-2.13,.702,.36,.77,.033,.67);
  for(let i=0;i<5;i++)rod(iron,[-2.49+i*.17,.74,.04],[-2.49+i*.17,.74,.48],.017);
  // Turned bedposts, quilt, bedside cabinet and brass pulls.
  const z=upstairs;
  box(runner,-2.05,2.63,z+.016,4.05,3.73,.021);
  table(-2.56,3.85,z,1.83,2.28,.38);
  cushion(cotton,-2.56,3.82,z+.51,1.79,2.23,.29);
  cushion(blue,-2.56,3.53,z+.645,1.82,1.64,.15);
  box(runner,-2.56,3.4,z+.727,1.67,1.12,.02);
  box(oak,-2.56,5.04,z+.78,1.88,.098,.87);
  for(const a of [-1,1]){
    cushion(cotton,-2.56+a*.438,4.65,z+.784,.81,.504,.22,.24);
    for(const b of [2.71,5.04]){
      drum(oak,-2.56+a*.914,b,z+.72,.055,.068,1.44);
      drum(brass,-2.56+a*.914,b,z+1.48,.085,.042,.101);
    }
  }
  box(planks,-1.02,4.65,z+.359,.82,.65,.718);
  for(let i=0;i<3;i++){
    box(oak,-1.02,4.31,z+.13+i*.23,.77,.052,.19);
    box(brass,-1.02,4.261,z+.13+i*.23,.12,.048,.036);
  }
  lamp(-1.02,4.65,z+.72);frame(-2.44,5.26,z+1.85,1.09);
  // Brass fittings and a reading light in the base of the tower.
  table(tx,ty-1.76,0,1.29,.53,.756);
  lamp(tx-.42,ty-1.76,.76);logbook(tx+.12,ty-1.76,.76);
  for(const h of [3.2,6.7,9.63]){
    const light=new T.PointLight(0xffca86,3.1,4.7,1.7);
    light.position.set(tx-.68,ty,h);group.add(light);
    drum(shade,tx-.68,ty,h,.083,.086,.18);
    rod(brass,[tx,ty,h+.145],[tx-.68,ty,h+.145],.029);
  }
}
