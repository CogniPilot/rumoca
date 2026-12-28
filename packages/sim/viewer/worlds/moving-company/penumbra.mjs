// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';

// Project the secondary mesh into the floor along the key light. From the
// receiver side the closest surface wins. Storing height bands separately
// keeps the shoe contact sharp while the head shadow grows softer.
const vertexShader=`
uniform vec2 slope;
varying float elevation;
void main(){
  vec4 p = vec4(position,1.);
  #ifdef USE_INSTANCING
    p = instanceMatrix * p;
  #endif
  p = modelMatrix * p;
  elevation = p.y;
  p.xz -= slope*p.y;
  gl_Position = projectionMatrix * viewMatrix * p;
}`;
const fragmentShader=`
varying float elevation;
void main(){
  float foot = smoothstep(.004,.075,elevation);
  float low = smoothstep(.08,.47,elevation);
  float high = smoothstep(.5,1.48,elevation);
  gl_FragColor = vec4(1.-foot,foot-low,low-high,high);
}`;

export const areaLighting=`
uniform vec3 region;
uniform sampler2D elevationMask;
float occlusion(vec2 p){
  vec2 uv=(p-region.xy)*region.z+.5;
  vec2 delta=abs(uv-.5);
  if (max(delta.x,delta.y)>.5 || region.z==0.) return 0.;
  vec2 dims=vec2(textureSize(elevationMask,0));
  float perMeter=dims.x*region.z;
  float d=max(max(fwidth(p.x),fwidth(p.y))*perMeter,1.);
  vec4 lod=log2(max(vec4(d),vec4(.008,.019,.034,.049)*perMeter));
  vec4 result=vec4(0.);
  // Sub-texel offsets soften the box filter of the mip chain.
  for(int i=0;i<4;i++){
    vec2 dir=vec2((i&1)==0?-.38:.38,i<2?-.38:.38)/dims;
    result.r+=textureLod(elevationMask,uv+dir*exp2(lod.x),lod.x).r;
    result.g+=textureLod(elevationMask,uv+dir*exp2(lod.y),lod.y).g;
    result.b+=textureLod(elevationMask,uv+dir*exp2(lod.z),lod.z).b;
    result.a+=textureLod(elevationMask,uv+dir*exp2(lod.w),lod.w).a;
  }
  float ambient=textureLod(elevationMask,uv,log2(max(d,.086*perMeter))).r;
  float energy=dot(result,vec4(.56,.42,.41,.39))*.25;
  return min(energy,.45)+.23*ambient;
}
`;

export function floorShadows(scene,renderer,sun,batch){
  const size=batch?1024:2048;
  const texture=new T.WebGLRenderTarget(size,size,{
    minFilter:T.LinearMipmapLinearFilter,generateMipmaps:true,
  });
  const camera=new T.OrthographicCamera(-1,1,1,-1,.01,16);
  camera.layers.set(1);
  camera.up.set(0,0,1);
  const region={value:new T.Vector3()};
  const slope={value:new T.Vector2()};
  const depth=new T.ShaderMaterial({vertexShader,fragmentShader,uniforms:{slope},side:T.DoubleSide});
  const clear=new T.Color();
  const light=new T.Vector3();
  let dirty=true;
  function update(){
    const radius=sun.shadow.camera.right;
    if(batch && radius>48) {
      region.value.z=0;
      return false;
    }
    if(!batch && !dirty)return true;
    dirty=false;
    const {x,z}=sun.target.position;
    light.subVectors(sun.position,sun.target.position);
    slope.value.set(light.x/light.y,light.z/light.y);
    region.value.set(x,z,.5/radius);
    Object.assign(camera,{left:-radius,right:radius,top:radius,bottom:-radius});
    camera.position.set(x,-4,z);
    camera.lookAt(x,0,z);
    camera.updateProjectionMatrix();
    const background=scene.background;
    const material=scene.overrideMaterial;
    const alpha=renderer.getClearAlpha();
    renderer.getClearColor(clear);
    scene.background=null;
    scene.overrideMaterial=depth;
    renderer.setClearColor(0,0);
    renderer.setRenderTarget(texture);
    renderer.render(scene,camera);
    renderer.setRenderTarget(null);
    renderer.setClearColor(clear,alpha);
    scene.overrideMaterial=material;
    scene.background=background;
    return true;
  }
  return {uniforms:{region,elevationMask:{value:texture.texture}},update,invalidate(){dirty=true;}};
}
