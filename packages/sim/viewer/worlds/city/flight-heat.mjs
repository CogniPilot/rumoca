import * as T from '../../vendor/three.module.mjs';

// Copy only the neighbourhood of the plume. Sample the displayed colour
// directly so refraction doesn't tone-map the runway or sky a second time.
const fragmentShader = `
#include <common>
#include <logdepthbuf_pars_fragment>
uniform sampler2D backdrop;
uniform vec2 corner, extent;
uniform vec3 eye;
uniform float power, clock;
varying vec3 local;
vec2 eddy(vec2 cell) {
  vec3 p = fract(cell.xyx * vec3(.1031,.1030,.0973));
  p += dot(p,p.yzx + 33.33);
  return fract((p.xx + p.yz) * p.zy) - .5;
}
vec2 flow(vec2 p) {
  vec2 a = floor(p), f = smoothstep(0.,1.,fract(p));
  return mix(mix(eddy(a),eddy(a+vec2(1.,0.)),f.x),
             mix(eddy(a+vec2(0.,1.)),eddy(a+1.),f.x),f.y);
}
void main() {
  #include <logdepthbuf_fragment>
  vec3 ray = normalize(local-eye);
  float t = -dot(eye.yz,ray.yz)/max(.00001,dot(ray.yz,ray.yz));
  vec3 p = eye + ray * max(0.,t);
  float d = clamp(.5-p.x,0.,1.);
  float mask = 1.-smoothstep(.03,.18+.30*d,length(p.yz));
  mask *= smoothstep(0.,.09,d)*(1.-smoothstep(.4,1.,d));
  vec2 pos = gl_FragCoord.xy-corner;
  vec2 edge = min(pos,extent-pos);
  mask *= smoothstep(1.,10.,min(edge.x,edge.y));
  if(mask<.001)discard;
  vec2 q = gl_FragCoord.xy*.058 + vec2(d*15.-clock*12.,-clock*4.);
  vec2 shift = flow(q)+.52*flow(q*2.4+clock*3.);
  vec2 uv = (pos+vec2(4.,9.)*shift*mask*power)/extent;
  gl_FragColor = vec4(texture2D(backdrop,uv).rgb,1.);
}`;

export function mountJetHeat(body, signal) {
  const corner = new T.Vector2(), extent = new T.Vector2(), screen = new T.Vector2();
  const center = new T.Vector3(), eye = new T.Vector3();
  const uniforms = {backdrop:{value:null}, corner:{value:corner}, extent:{value:extent},
    eye:{value:eye}, power:{value:0}, clock:{value:0}};
  const mesh = new T.Mesh(new T.BoxGeometry(), new T.ShaderMaterial({
    uniforms, fragmentShader, transparent:true, depthWrite:false, toneMapped:false,
    vertexShader:`
      #include <common>
      #include <logdepthbuf_pars_vertex>
      varying vec3 local;
      void main(){
        local=position;
        gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);
        #include <logdepthbuf_vertex>
      }`,
  }));
  mesh.name='Jet refraction';
  mesh.visible=false;
  mesh.renderOrder=12;
  mesh.frustumCulled=true;
  body.add(mesh);
  mesh.onBeforeRender=(renderer,scene,camera)=>{
    renderer.getDrawingBufferSize(screen);
    const w=Math.min(512,screen.x), h=Math.min(384,screen.y);
    if(w!==extent.x || h!==extent.y){
      uniforms.backdrop.value?.dispose();
      extent.set(w,h);
      const texture = new T.FramebufferTexture(w,h);
      texture.minFilter=texture.magFilter=T.LinearFilter;
      uniforms.backdrop.value=texture;
    }
    mesh.getWorldPosition(center).project(camera);
    corner.set(Math.round((1+center.x)*screen.x/2-w/2),Math.round((1+center.y)*screen.y/2-h/2));
    corner.x=T.MathUtils.clamp(corner.x,0,screen.x-w);
    corner.y=T.MathUtils.clamp(corner.y,0,screen.y-h);
    renderer.copyFramebufferToTexture(corner,uniforms.backdrop.value);
  };
  signal.addEventListener('abort',()=>{
    mesh.removeFromParent();
    uniforms.backdrop.value?.dispose();
    mesh.geometry.dispose();
    mesh.material.dispose();
  },{once:true});
  const reduced=matchMedia('(prefers-reduced-motion: reduce)');
  const saved=new T.Quaternion();
  return (camera,time,intensity,webgl)=>{
    const distance=body.getWorldPosition(center).distanceTo(camera.position);
    const power=intensity*(1-T.MathUtils.smoothstep(distance,30,115));
    mesh.visible=webgl && distance>6 && power>.01;
    if(mesh.visible){
      const length=5+12*power;
      mesh.scale.set(length,4,4);
      mesh.position.set(-7.43-length/2,-.10,0);
      mesh.worldToLocal(eye.copy(camera.position));
      uniforms.power.value=power;
      uniforms.clock.value=time;
    }
    const amount=.0017*power*power*(distance<6?.28:1);
    if(reduced.matches || amount<.00001)return;
    saved.copy(camera.quaternion);
    camera.rotateX(amount*(.62*Math.sin(68*time)+.38*Math.sin(97*time)));
    camera.rotateY(amount*(.42*Math.sin(57*time)+.25*Math.sin(81*time)));
    return ()=>camera.quaternion.copy(saved);
  };
}
