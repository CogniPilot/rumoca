import display from './coastal.json' with {type:'json'};
import * as T from './vendor/three.module.mjs';
import {coastalSurf} from './coastal-surf.mjs';
import {programs} from './generated/coastal-view.mjs';

function sky(scene) {
  const material=new T.ShaderMaterial({
    ...programs.sky,side:T.BackSide,depthWrite:false,depthTest:false,
  });
  const sphere=new T.Mesh(new T.SphereGeometry(1,24,12),material);
  sphere.frustumCulled=false;
  sphere.renderOrder=-10;
  scene.add(sphere);
}

function roadSign(scene,{x,z,height,heading,label,detail}) {
  const plate=document.createElement('canvas');
  plate.width=768;
  plate.height=320;
  const ctx=plate.getContext('2d');
  ctx.fillStyle='#145044';
  ctx.fillRect(0,0,768,320);
  ctx.strokeStyle='#e7e6cb';
  ctx.lineWidth=8;
  ctx.strokeRect(23,23,722,274);
  ctx.fillStyle='#fbf4df';
  ctx.textAlign='center';
  ctx.font='bold 60px sans-serif';
  ctx.fillText(label,384,127);
  ctx.font='44px sans-serif';
  ctx.fillText(detail,384,224);
  const map=new T.CanvasTexture(plate);
  map.colorSpace=T.SRGBColorSpace;
  map.anisotropy=4;
  const group=new T.Group();
  group.position.set(x,height,z);
  group.rotation.y=heading;
  const face=new T.Mesh(new T.PlaneGeometry(4.35,1.81),new T.MeshBasicMaterial({map,side:T.DoubleSide}));
  face.position.y=3.18;
  group.add(face);
  for(const side of [-1,1]){
    const post=new T.Mesh(new T.BoxGeometry(.085,3.3,.085),new T.MeshStandardMaterial({color:0x777d80}));
    post.position.set(side*1.38,1.65,-.06);
    group.add(post);
  }
  scene.add(group);
}

export function coastalScenery(scene,{layout,signs,shore}) {
  sky(scene);
  scene.add(new T.HemisphereLight(0xcac7ff,0xb0858a,1.5));
  const sun=new T.DirectionalLight(0xffba89,2.25);
  sun.position.set(160,64,-230);
  scene.add(sun);
  for(const sign of signs)roadSign(scene,sign);
  const surf=coastalSurf(scene,layout,shore);
  const uniforms={...surf.coast,sunDirection:{value:sun.position.clone().normalize()}};
  return {...surf,ground:()=>new T.ShaderMaterial({...programs.ground,vertexColors:true,uniforms})};
}

export function drawRoute(canvas,paths) {
  const ctx=canvas.getContext('2d');
  const px=x=>display.mapOriginX+x*display.pixelsPerEast;
  const pz=z=>display.mapOriginY+z*display.pixelsPerNorth;
  return (east,z,heading)=>{
    ctx.fillStyle='#'+display.style.water;
    ctx.fillRect(0,0,canvas.width,canvas.height);
    ctx.lineWidth=2.5;
    for(const [i,path] of paths.entries()) {
      ctx.strokeStyle='#'+(i===0?display.routeColor:display.sideRoadColor);
      ctx.beginPath();
      for(const [j,[x,y]] of path.points.entries())ctx[j?'lineTo':'moveTo'](px(x),pz(y));
      ctx.stroke();
    }
    ctx.fillStyle='#'+display.style.position;
    ctx.font='12px system-ui';
    for(const {label,east,north} of Object.values(display.landmarks)) {
      const x=Math.max(3,Math.min(px(east),canvas.width-ctx.measureText(label).width-3));
      ctx.fillText(label,x,pz(-north));
    }
    ctx.save();
    ctx.translate(px(east),pz(z));
    ctx.rotate(heading);
    ctx.beginPath();
    ctx.moveTo(0,-7);
    ctx.lineTo(4,5);
    ctx.lineTo(-4,5);
    ctx.closePath();
    ctx.fill();
    ctx.restore();
  };
}
