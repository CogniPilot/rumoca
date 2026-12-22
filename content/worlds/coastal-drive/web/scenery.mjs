import * as T from './vendor/three.module.mjs';
import {terrainHeight} from './terrain.mjs';

function sky(scene) {
  const material=new T.ShaderMaterial({
    side:T.BackSide,depthWrite:false,depthTest:false,
    vertexShader:`varying vec3 ray;
    void main(){
      ray=position;
      vec4 clip=projectionMatrix*vec4(mat3(viewMatrix)*position,1.);
      gl_Position=clip.xyww;
    }`,
    fragmentShader:`varying vec3 ray;
    void main(){
      vec3 d=normalize(ray);
      float up=smoothstep(-.04,.62,d.y);
      float sunset=pow(max(0.,dot(d,normalize(vec3(.57,.12,-.81)))),5.);
      vec3 horizon=mix(vec3(.64,.43,.55),vec3(.96,.59,.37),sunset);
      vec3 col=mix(horizon,vec3(.22,.25,.53),up);
      gl_FragColor=vec4(col,1.);
      #include <colorspace_fragment>
    }`
  });
  const sphere=new T.Mesh(new T.SphereGeometry(1,24,12),material);
  sphere.frustumCulled=false;
  sphere.renderOrder=-10;
  scene.add(sphere);
}

function water(scene,level) {
  const time={value:0};
  const material=new T.ShaderMaterial({
    uniforms:{time},
    vertexShader:`varying vec2 worldXZ;
    void main(){
      worldXZ=(modelMatrix*vec4(position,1.)).xz;
      gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);
    }`,
    fragmentShader:`uniform float time; varying vec2 worldXZ;
    void main(){
      float swell=sin(worldXZ.x*.33-worldXZ.y*.16+time*.95);
      float ripple=sin(worldXZ.x*.78+worldXZ.y*.37-time*1.4);
      vec3 col=mix(vec3(.066,.19,.25),vec3(.21,.37,.43),.49+.2*swell+.08*ripple);
      gl_FragColor=vec4(col,1.);
      #include <colorspace_fragment>
    }`
  });
  const mesh=new T.Mesh(new T.PlaneGeometry(720,2370),material);
  mesh.rotation.x=-Math.PI/2;
  mesh.position.set(467,level,-832);
  scene.add(mesh);
  return time;
}

function roadSign(scene,layout,{x,z,heading,label,detail}) {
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
  group.position.set(x,terrainHeight(layout,x,-z),z);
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

export function coastalScenery(scene,{layout,signs}) {
  sky(scene);
  scene.add(new T.HemisphereLight(0xcac7ff,0xb0858a,1.5));
  const sun=new T.DirectionalLight(0xffba89,2.25);
  sun.position.set(160,64,-230);
  scene.add(sun);
  for(const sign of signs)roadSign(scene,layout,sign);
  return water(scene,layout.seaLevel);
}

export function coastalVehicle(scene) {
  const body=new T.Group();
  const paint=new T.MeshStandardMaterial({color:0x9d5840,roughness:.33,metalness:.47});
  const dark=new T.MeshStandardMaterial({color:0x202130,roughness:.56});
  const silver=new T.MeshStandardMaterial({color:0x7e8a91,roughness:.4,metalness:.75});
  const screen=new T.MeshStandardMaterial({color:0x283d51,metalness:.52,roughness:.24});
  const lamp=new T.MeshBasicMaterial({color:0xffdfad}),tail=new T.MeshBasicMaterial({color:0xd42e38});
  const box=(size,where,material)=>{
    const mesh=new T.Mesh(new T.BoxGeometry(...size),material);
    mesh.position.set(...where);
    body.add(mesh);
  };
  box([1.99,.53,4.73],[0,.23,0],paint);
  box([1.87,.61,2.55],[0,.77,.46],screen);
  box([1.95,.095,2.67],[0,1.095,.46],paint);
  box([1.98,.18,.23],[0,.07,2.34],dark);
  box([1.98,.18,.23],[0,.07,-2.34],silver);
  for(const side of [-1,1]) {
    box([.25,.13,.05],[side*.72,.33,-2.38],lamp);
    box([.25,.13,.05],[side*.72,.34,2.38],tail);
    box([.062,.51,2.55],[side*.93,.78,.46],screen);
    box([.08,.6,.09],[side*.94,.78,.56],paint);
  }
  scene.add(body);
  const tireGeometry=new T.CylinderGeometry(.407,.407,.29,24).rotateZ(Math.PI/2);
  const hubGeometry=new T.CylinderGeometry(.22,.22,.295,12).rotateZ(Math.PI/2);
  const wheels=Array.from({length:4},()=>{
    const group=new T.Group();
    const tire=new T.Mesh(tireGeometry,dark),hub=new T.Mesh(hubGeometry,silver);
    group.add(tire,hub);
    scene.add(group);
    return group;
  });
  return {
    body,
    update(values) {
      const [east,north,up,heading,pitch,roll]=values;
      body.position.set(east,up,-north);
      body.rotation.set(pitch,-heading,-roll,'YXZ');
      for(const [i,wheel] of wheels.entries()){
        const k=7+3*i;
        wheel.position.set(values[k],values[k+2],-values[k+1]);
        wheel.rotation.set(values[21+i],-heading-(i<2?values[19+i]:0),-roll,'YXZ');
      }
    }
  };
}

export function drawRoute(canvas,paths) {
  const ctx=canvas.getContext('2d');
  const px=x=>25+(x+225)*.37,pz=z=>canvas.height-11-(65-z)*.142;
  return (east,z,heading)=>{
    ctx.fillStyle='#171f2a';
    ctx.fillRect(0,0,canvas.width,canvas.height);
    ctx.lineWidth=2.5;
    for(const [i,path] of paths.entries()) {
      ctx.strokeStyle=i===0?'#e4b582':'#7ea69c';
      ctx.beginPath();
      for(const [j,[x,y]] of path.points.entries())ctx[j?'lineTo':'moveTo'](px(x),pz(y));
      ctx.stroke();
    }
    ctx.fillStyle='#f9f0e2';
    ctx.font='12px system-ui';
    ctx.fillText('Downtown',px(30),pz(11));
    ctx.fillText('Pine Ridge',px(-205),pz(-600));
    ctx.fillText('South Beach',px(-80),pz(-1520));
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
