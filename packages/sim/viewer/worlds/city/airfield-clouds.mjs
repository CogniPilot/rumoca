import * as T from '../../vendor/three.module.mjs';

// Kilometres, east/north/up. Integrate from the actual eye through the slab
// in either direction. Cache radiance and opacity for free look and water.
const integrate = `
uniform highp sampler3D vaporField;
uniform vec3 sunDir, eye;
uniform float rain, detail;
uniform vec2 cloudTravel;
varying vec2 coord;
float vapor(vec3 p) {
  vec3 f=fract(p);
  return texture(vaporField,(floor(p)+f*f*(3.-2.*f)+.5)/64.).r;
}
float density(vec3 p, bool shadow, float stride) {
  float h=(p.z-1.05)/1.25;
  if (h<=0. || h>=1.) return 0.;
  vec3 q=vec3((p.xy-cloudTravel*.001)*.85,4.15+h*1.37);
  q.x+=.27*h;
  float mass=.54*vapor(q)+.28*vapor(q*2.08+13.2)+.18*vapor(q.zxy*4.14-9.4);
  float edge=.521+.19*h*h+.15*(1.-smoothstep(0.,.16,h))-.14*rain;
  if (!shadow && abs(mass-edge)<.18 && stride<.28) {
    mass+=.1*(vapor(q*8.9)-.5)*(1.-smoothstep(.08,.28,stride));
    if(stride<.13)mass+=.05*(vapor(q*18.4)-.5)*(1.-smoothstep(.04,.13,stride));
    if(detail>1.5 && stride<.06)mass+=.025*(vapor(q*37.2)-.5)*(1.-smoothstep(.02,.06,stride));
  }
  return smoothstep(edge-.055,edge+.075,mass)*smoothstep(.0,.06,h)*(1.-smoothstep(.88,1.,h));
}
void main(){
  float a=(coord.x-.5)*6.2831853, b=(coord.y-.5)*3.14159265;
  vec3 d=vec3(cos(a)*cos(b),sin(a)*cos(b),sin(b));
  vec2 t=(vec2(1.05,2.3)-eye.z)/d.z;
  float start=max(0.,min(t.x,t.y)), end=min(18.,max(t.x,t.y));
  if(end<=start){gl_FragColor=vec4(0.);return;}
  int steps=detail<.5?12:detail<1.5?22:32;
  if(end-start>6.)steps+=16;
  float through=1.,forward=pow(max(dot(d,sunDir),0.),12.);
  float day=smoothstep(-.12,.18,sunDir.z);
  vec3 direct=mix(vec3(1.,.48,.21),vec3(.88,.85,.82),smoothstep(.02,.48,sunDir.z));
  vec3 light=vec3(0.);
  for(int i=0;i<48;i++){
    if(i>=steps||through<.008)break;
    float u=float(i)/float(steps), v=float(i+1)/float(steps);
    float near=mix(start,end,u*(.55+.45*u)),far=mix(start,end,v*(.55+.45*v));
    vec3 p=eye+d*(.5*(near+far));
    float mass=density(p,false,far-near);
    if(mass<.001)continue;
    float shade=density(p+sunDir*.115,true,0.)+.75*density(p+sunDir*.32,true,0.);
    if(detail>.5)shade+=.48*density(p+sunDir*.61,true,0.);
    float sun=exp(-1.7*shade-.45*mass);
    vec3 diffuse=vec3(.11,.142,.20)+vec3(.26,.29,.35)*smoothstep(1.,2.25,p.z);
    vec3 radiance=diffuse+direct*sun*(1.+forward*1.55);
    radiance=mix(radiance,vec3(.58,.69,.81),smoothstep(4.,18.,near)*.88);
    float opacity=1.-exp(-mass*(far-near)*7.);
    light+=through*opacity*radiance;
    through*=1.-opacity;
  }
  gl_FragColor=vec4(light*(.012+day*(.82-rain*.45)),1.-through);
}`;

export const cloudLookup = `
uniform sampler2D skyBanks, priorBanks;
uniform vec3 bankShift, priorShift;
uniform float bankBlend;
vec4 sampleBanks(sampler2D panorama, vec3 d) {
  vec2 uv=vec2(atan(d.y,d.x)/6.2831853,asin(clamp(d.z,-1.,1.))/3.14159265)+.5;
  vec2 r=vec2(.65)*(1.-smoothstep(.08,.35,abs(d.z)))/vec2(textureSize(panorama,0));
  return .25*(textureLod(panorama,uv+r,0.)+textureLod(panorama,uv-r,0.)+
    textureLod(panorama,uv+vec2(r.x,-r.y),0.)+textureLod(panorama,uv+vec2(-r.x,r.y),0.));
}
vec4 banks(vec3 d) {
  // Reproject both captures to a representative scattering distance.
  // Each shift is the eye displacement relative to the moving cloud field.
  float h=cameraPosition.y*.001;
  float reach=clamp(max(0.,max(1.25-h,h-2.05))/max(.035,abs(d.z))+.38,.38,18.);
  vec3 point=d*reach;
  vec4 current=sampleBanks(skyBanks,normalize(point+bankShift));
  if(bankBlend>=1.)return current;
  return mix(sampleBanks(priorBanks,normalize(point+priorShift)),current,bankBlend);
}`;

export function cloudLayer(scene, renderer, uniforms, signal) {
  let cache = new T.WebGLRenderTarget(1,1,{type:T.HalfFloatType,depthBuffer:false});
  cache.texture.wrapS = T.RepeatWrapping;
  let displayed = cache.clone(), prior = cache.clone();
  uniforms.priorBanks = {value:prior.texture};
  uniforms.bankBlend = {value:1};
  uniforms.bankShift = {value:new T.Vector3()};
  uniforms.priorShift = {value:new T.Vector3()};
  uniforms.skyBanks = {value:cache.texture};
  uniforms.eye = {value:new T.Vector3()};
  uniforms.detail = {value:1};
  uniforms.rain = {value:0};
  const pass = new T.Scene(), lens = new T.OrthographicCamera(-1,1,1,-1,0,1);
  const quad = new T.Mesh(new T.PlaneGeometry(2,2),new T.ShaderMaterial({
    uniforms, depthTest:false, depthWrite:false, fragmentShader:integrate,
    vertexShader:'varying vec2 coord; void main(){coord=uv;gl_Position=vec4(position.xy,0.,1.);}',
  }));
  pass.add(quad);
  const layer = new T.Mesh(new T.SphereGeometry(15500,48,24),new T.ShaderMaterial({
    uniforms, side:T.BackSide, transparent:true, depthWrite:false,
    vertexShader:`varying vec3 path;
      void main(){path=position;gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}`,
    fragmentShader:`
      #include <common>
      #include <logdepthbuf_pars_fragment>
      ${cloudLookup}
      varying vec3 path;
      void main(){
        vec3 ray=normalize(path);
        vec4 cloud=banks(vec3(ray.x,-ray.z,ray.y));
        if(cloud.a<.001)discard;
        vec2 hit=(vec2(1050.,2300.)-cameraPosition.y)/(ray.y+1e-7);
        float entry=max(35.,min(hit.x,hit.y));
        #ifdef USE_LOGDEPTHBUF
          gl_FragDepth=log2(1.+entry*abs((viewMatrix*vec4(ray,0.)).z))*logDepthBufFC*.5;
        #endif
        gl_FragColor=vec4(cloud.rgb/cloud.a,cloud.a);
        #include <tonemapping_fragment>
        #include <colorspace_fragment>
      }`,
  }));
  layer.renderOrder=-2;
  layer.layers.enable(9);
  scene.add(layer);
  signal.addEventListener('abort',()=>{
    layer.removeFromParent();
    cache.dispose();
    displayed.dispose();
    prior.dispose();
    for(const mesh of [quad,layer]){mesh.geometry.dispose();mesh.material.dispose();}
  },{once:true});
  // Spread panorama refreshes over frames. Keep the sun, camera and wind
  // fixed for a complete sweep so adjacent strips agree at their edges.
  const travel=uniforms.cloudTravel.value.clone();
  quad.material.uniforms={...uniforms,cloudTravel:{value:travel},sunDir:{value:new T.Vector3()}};
  const origin=new T.Vector3(), oldOrigin=new T.Vector3(), current=new T.Vector3();
  const target=new T.Vector3();
  let last=-Infinity, previous, strip=0, blendStart=0, blendDuration=.1, lastDraw=0;
  return (camera,time,key,quality,rain,paused)=>{
    layer.position.copy(camera.position);
    const detail = quality==='high'?2:quality==='low'?0:1;
    const width=[640,1152,1536][detail];
    const wind=uniforms.cloudTravel.value;
    target.set(camera.position.x-wind.x,-camera.position.z-wind.y,camera.position.y).multiplyScalar(.001);
    // The worker may publish multiple steps in one frame. Smooth only the
    // translation used to look up the sky, keeping head rotations immediate.
    const now=performance.now()*.001;
    const dt=now-lastDraw;
    lastDraw=now;
    if(!previous || time<last || target.distanceToSquared(current)>.04)current.copy(target);
    else if(!paused)current.lerp(target,1-Math.exp(-dt/.035));
    uniforms.bankShift.value.subVectors(current,origin);
    uniforms.priorShift.value.subVectors(current,oldOrigin);
    if(!paused)uniforms.bankBlend.value=T.MathUtils.smoothstep(now,blendStart,blendStart+blendDuration);
    const eye=uniforms.eye.value;
    const distance=Math.hypot(camera.position.x-eye.x*1000,camera.position.z+eye.y*1000,camera.position.y-eye.z*1000);
    const reset=displayed.width!==width || previous!==key || time<last || distance>1000;
    const strips=detail===2?10:8;
    if(!reset && (paused || (!strip && time-last<(distance<1?.75:.12))))return;
    if(reset || !strip){
      previous=key;
      last=time;
      eye.set(camera.position.x,-camera.position.z,camera.position.y).multiplyScalar(.001);
      uniforms.detail.value=detail;
      uniforms.rain.value=rain;
      travel.copy(uniforms.cloudTravel.value);
      quad.material.uniforms.sunDir.value.copy(uniforms.sunDir.value);
    }
    cache.setSize(width,width/2);
    cache.scissorTest=!reset;
    // A separately rounded width can leave a stale column at a strip edge.
    const left=Math.floor(strip*width/strips);
    const right=Math.floor((strip+1)*width/strips);
    cache.scissor.set(left,0,right-left,width/2);
    const original=renderer.getRenderTarget();
    renderer.setRenderTarget(cache);
    try {renderer.render(pass,lens);}
    finally {renderer.setRenderTarget(original);}
    strip=reset?0:(strip+1)%strips;
    if(!strip){
      [prior,displayed,cache]=[displayed,cache,prior];
      oldOrigin.copy(origin);
      origin.copy(eye);
      origin.x-=travel.x*.001;
      origin.y-=travel.y*.001;
      blendDuration=Math.max(.02,Math.min(.24,(time-last)*.8));
      blendStart=reset?now-blendDuration:now;
      uniforms.bankBlend.value=reset?1:0;
      uniforms.bankShift.value.subVectors(current,origin);
      uniforms.priorShift.value.subVectors(current,oldOrigin);
      uniforms.priorBanks.value=reset?displayed.texture:prior.texture;
      uniforms.skyBanks.value=displayed.texture;
    }
  };
}
