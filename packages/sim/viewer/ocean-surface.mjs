import {createOceanSky,skyLookupGLSL,skyNoiseGLSL} from './ocean-sky.mjs';
import {pierWater} from './ocean-pier.mjs';
import {breakingSurfaceGLSL} from './beach-swash.mjs';

const facetNoise=`
// Irregular microfacet normals only. These do not move the waterline.
vec2 facetSeed(vec2 cell){
  vec3 v=fract(cell.xyx*vec3(.1031,.1030,.0973));
  v+=dot(v,v.yzx+33.33);
  return fract((v.xx+v.yz)*v.zy)-.5;
}
// Blend overlapping radial footprints on a triangular lattice. Normalize
// the variance so cell centers and edges reflect the same amount of light.
vec2 facetNoise(vec2 p){
  vec2 i=floor(p+dot(p,vec2(.3660254)));
  vec2 a=p-i+dot(i,vec2(.21132487));
  vec2 o=a.x>a.y?vec2(1.,0.):vec2(0.,1.);
  vec2 b=a-o+.21132487,c=a-.57735027;
  vec3 w=max(vec3(0.),.5-vec3(dot(a,a),dot(b,b),dot(c,c)));
  w=normalize(w*w);
  return w.x*facetSeed(i)+w.y*facetSeed(i+o)+w.z*facetSeed(i+1.);
}
`;
const ripples=`${facetNoise}
vec2 windFacets(vec2 p,float speed){
  // Local gusts change roughness. Advect with a common wind so gradients
  // in gust speed cannot stretch the texture as the session progresses.
  vec2 q=(p-.025*referenceWind*vec2(tm,0.))*vec2(1.,.44);
  float pixel=max(length(dFdx(q)),length(dFdy(q)));
  q+=.085*facetNoise(2.1*q);
  vec2 slope=vec2(0.);
  float scale=4.2,weight=1.;
  for(int i=0;i<4;i++){
    float visible=1.-smoothstep(.24,.95,scale*pixel);
    slope+=weight*visible*facetNoise(q*scale);
    weight*=.68;
    q=mat2(.8,.6,-.6,.8)*q;
    scale*=2.13;
  }
  return vec2(.076,.047)*slope*smoothstep(.4,8.,speed);
}
`;

// Trace successive elevations in the cached radiance map, shared by the sky,
// specular reflections and Snell's window. The higher samples see more sun.
function cloudField(T){
  const bytes=new Uint8Array(64**3);
  let seed=7919;
  for(let i=0;i<bytes.length;i++){
    seed=(Math.imul(seed,1664525)+1013904223)>>>0;
    bytes[i]=seed>>>24;
  }
  const texture=new T.Data3DTexture(bytes,64,64,64);
  texture.format=T.RedFormat;
  texture.wrapS=texture.wrapT=texture.wrapR=T.RepeatWrapping;
  texture.minFilter=texture.magFilter=T.LinearFilter;
  texture.needsUpdate=true;
  return texture;
}

const clouds=`
uniform float oceanDetail;
uniform highp sampler3D vaporField;
float vaporNoise(vec3 q){
  vec3 f=fract(q);
  return texture(vaporField,(floor(q)+f*f*(3.-2.*f)+.5)/64.).r;
}
// A lower condensation layer, rising lobes and a thinning top. Sample
// toward the sun inside the same volume to shadow each bank's underside.
float cloudMass(vec3 p,float h,bool shadow){
  vec3 q=p*vec3(1.52,1.52,2.85);
  q.xy+=vec2(.35,-.24)*h;
  float moisture=.54*vaporNoise(q)+.28*vaporNoise(q*2.08+13.2)+.18*vaporNoise(q.zxy*4.14-9.4);
  float edge=.627+.21*h*h+.13*(1.-smoothstep(.0,.16,h));
  if(!shadow&&abs(moisture-edge)<.16){
    moisture+=.078*(vaporNoise(q*8.9)-.5);
    if(oceanDetail>1.5)moisture+=.045*(vaporNoise(q*18.4)-.5);
    if(oceanDetail>2.5)moisture+=.024*(vaporNoise(q*37.2)-.5);
  }
  return smoothstep(edge-.047,edge+.064,moisture);
}
vec4 fairWeather(vec3 d,vec3 clearSky,vec3 vapor,float daylight){
  if(d.z<.018)return vec4(clearSky,1.);
  float mu=max(0.,dot(d,sunDir)),through=1.;
  float forward=pow(mu,11.);
  vec3 light=vec3(0.);
  // A thin layer of stretched ice cloud above the cumulus. Use the same
  // advection for the visible sky and the reflections in glass and water.
  if(oceanDetail>1.5){
    vec2 high=d.xy/(d.z+.075)-cloudTravel*.00034;
    high=mat2(.81,.58,-.58,.81)*high;
    high.y+=.12*noise2(high*2.3)+.08*sin(high.x*2.);
    float veil=cloud(high*vec2(1.6,8.))*.62+cloud(high*.76)*.38;
    clearSky=mix(clearSky,vapor*(.83+forward),.38*smoothstep(.48,.78,veil)*smoothstep(.025,.28,d.z));
  }
  int count=oceanDetail<1.5?6:oceanDetail<2.5?14:32;
  // Intersect a curved layer to compress the cloud bases into the haze.
  const float radius=260.;
  const float base=2.*radius+1.,top=1.42*(2.*radius+1.42);
  float muR=radius*d.z;
  float lower=base/(sqrt(muR*muR+base)+muR);
  float upper=top/(sqrt(muR*muR+top)+muR);
  float ds=(upper-lower)/float(count);
  for(int i=0;i<32;i++){
    if(i>=count||through<.009)break;
    float path=lower+(float(i)+.5)*ds;
    float h=clamp((path*(2.*muR+path)-base)/(top-base),0.,1.);
    vec3 p=vec3(d.xy*path-cloudTravel*.001,4.15+.36*h);
    float density=cloudMass(p,h,false);
    if(density<.002)continue;
    float shade=cloudMass(p+.055*sunDir,h+.131*sunDir.z,true);
    if(oceanDetail>1.5)shade+=.76*cloudMass(p+.142*sunDir,h+.338*sunDir.z,true);
    if(oceanDetail>2.5)shade+=.48*cloudMass(p+.264*sunDir,h+.629*sunDir.z,true);
    float sun=exp(-1.55*shade-.32*density);
    vec3 radiance=vec3(.225,.296,.412)+h*vec3(.49,.48,.40);
    radiance+=vec3(1.21,1.16,1.08)*sun*(1.+1.4*forward);
    float opacity=1.-exp(-density*ds*18.);
    light+=through*opacity*radiance*vapor;
    through*=1.-opacity;
  }
  float visibility=exp(-.095*lower)*smoothstep(.018,.094,d.z);
  return vec4(mix(clearSky,light+through*clearSky,visibility),mix(1.,through,visibility));
}
`;

const foam=`
float lace(vec2 point,float strength){
  vec2 uv=point*.37;
  vec4 grain=texture2D(foamTexture,uv);
  float network=texture2D(swimmerFoam,1.4*uv+.08*grain.gb).r;
  float fill=.38*grain.b+.62*network;
  float patches=smoothstep(.38,.68,fill+.26*strength);
  return strength*(.19+.81*patches);
}
float breakers(float depth,float crest,float windSpeed,vec2 point){
  float phase=swell.y+dot(point-swellCenter,swell.zw);
  float elapsed=atan(cos(phase),sin(phase));
  float action=smoothstep(.0,.32,swell.x);
  float wash=smoothstep(.06,.76,elapsed)*(1.-smoothstep(.88,2.70,elapsed));
  float band=1.-smoothstep(.035,.42+.52*action,depth);
  float residue=band*wash*(.45+.22*action+.1*smoothstep(1.,8.,windSpeed));
  return lace(point-.18*sin(phase)*vec2(.5,.86),residue);
}
`;

// First-order refraction at the measured swell plus the local wind sea.
// Project the same moving pattern into the water column and onto the bed.
const waveLight=`
uniform sampler2D whitecapMap;
uniform vec3 whitecapBounds;
uniform vec4 swell;
uniform vec2 swellCenter;
vec2 lightEntry(vec2 entry,float depthBelow){
  vec2 uv=foamPatchUV(entry-whitecapBounds.xy);
  float weight=whitecapBounds.z*(1.-smoothstep(.36,.49,length(uv-.5)));
  vec2 slope=swell.x*swell.zw*cos(swell.y+dot(entry-swellCenter,swell.zw));
  slope+=weight*(textureLod(whitecapMap,uv,1.).ba-vec2(128./255.));
  return entry-.25*min(depthBelow,6.)*slope;
}
`;

// Keep the sun map in the vertex stage. The full optical path already uses
// all 16 guaranteed fragment samplers. The dense near-field water grid
// interpolates the penumbra between vertices.
const sunShadow=`
varying float directSun;
#if OCEAN_DETAIL >= 2
#include <packing>
uniform sampler2D harborDepth;
uniform mat4 harborLight;
uniform float shadowTexel;
float sunVisibility(vec3 point){
  if(shadowTexel<=0.)return 1.;
  vec3 q=(harborLight*vec4(point,1.)).xyz;
  float edge=min(min(q.x,1.-q.x),min(q.y,1.-q.y));
  if(edge<=.002||q.z<=0.||q.z>=1.)return 1.;
  float visibility=0.;
  for(int i=-1;i<=1;++i)for(int j=-1;j<=1;++j){
    vec2 uv=q.xy+1.45*shadowTexel*vec2(float(i),float(j));
    visibility+=step(q.z-.00025,unpackRGBAToDepth(texture2D(harborDepth,uv)));
  }
  return mix(1.,visibility/9.,smoothstep(.002,.085,edge));
}
#endif
`;

function receiveSun(T,water,sun){
  const U=water.material.uniforms;
  U.harborDepth={value:null};
  U.harborLight={value:sun?.shadow.matrix??new T.Matrix4()};
  U.shadowTexel={value:0};
  water.onBeforeRender=()=>{
    const map=sun?.castShadow&&sun.shadow.map;
    U.harborDepth.value=map?.texture??null;
    U.shadowTexel.value=map?1/map.width:0;
  };
}

// Nested square grids. Keep the FFT, bow field and all surface probes
// in world coordinates, independent of the tessellation of this mesh.
function waterMesh(T,segments,horizon){
  const n=segments/2,row=segments+1;
  const positions=[],levels=[],indices=[],grid=new Int32Array(row*row);
  const step=segments>=192?1/16:segments>=96?1/8:1/4;
  for(let cell=step;;cell*=2){
    const extent=n*cell,last=extent>=550;
    const radius=last?n+1:n,side=2*radius+1;
    const vertices=last?new Int32Array(side*side):grid;
    const edge=i=>Math.abs(i)>n?Math.sign(i)*horizon:i*cell;
    for(let y=-radius;y<=radius;y++)for(let x=-radius;x<=radius;x++){
      const distance=Math.max(Math.abs(x),Math.abs(y));
      if(cell>step&&distance<n/2)continue;
      const k=(y+radius)*side+x+radius;
      vertices[k]=positions.length/3;
      positions.push(edge(x),edge(y),0);
      levels.push(cell,last?0:extent);
      if(x===-radius||y===-radius)continue;
      if(cell>step&&x>-n/2&&x<=n/2&&y>-n/2&&y<=n/2)continue;
      const a=vertices[k-side-1],b=vertices[k-side],c=vertices[k],d=vertices[k-1];
      indices.push(a,b,c,a,c,d);
    }
    if(last)break;
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  geometry.setAttribute('waterLevel',new T.Float32BufferAttribute(levels,2));
  geometry.setIndex(indices);
  return geometry;
}

// Anchor vertices to the world, then move odd samples onto the next
// coarser lattice before the shared edge. Both sides evaluate identical
// wave heights there, including when crossing a cell in reverse.
const meshMorph=`
 attribute vec2 waterLevel;
 vec2 waterVertex(vec2 point,vec2 center){
   float stepSize=waterLevel.x,extent=waterLevel.y;
   vec2 world=floor(center/stepSize)*stepSize+point;
   vec2 offset=world-center;
   if(extent==0.)return world;
   float radius=max(abs(offset.x),abs(offset.y));
   float blend=smoothstep(.70*extent,extent-2.*stepSize,radius);
   return world-blend*mod(world,2.*stepSize);
 }`;

const waterOpticsGLSL=`
 const float waterIOR=1.333;
 float dielectricFresnel(float cosine,float eta){
   float transmitted=1.-(1.-cosine*cosine)/(eta*eta);
   if(transmitted<=0.)return 1.;
   float t=sqrt(transmitted);
   float s=(cosine-eta*t)/(cosine+eta*t);
   float p=(eta*cosine-t)/(eta*cosine+t);
   return .5*(s*s+p*p);
 }
 // GGX distribution with height-correlated Smith visibility. The
 // unresolved slopes contribute to the lobe instead of flickering.
 float sunReflection(vec3 n,vec3 eye,float slopeVariance){
   float nl=dot(n,sunDir),nv=dot(n,eye);
   if(sunDir.z<=0.)return 0.;
   // A grazing pixel spans both visible and masked facets. Use a smooth
   // projected area and its visible fraction at both ends of the light ray.
   vec2 cosine=vec2(nl,nv);
   vec2 width=sqrt(cosine*cosine+.5*slopeVariance);
   vec2 visible=.5+.5*cosine/width;
   nl=.5*(nl+width.x);
   nv=.5*(nv+width.y);
   vec3 h=normalize(sunDir+eye);
   float nh=max(0.,dot(n,h)),vh=clamp(dot(eye,h),0.,1.);
   float f=dielectricFresnel(vh,waterIOR);
   float q=1.+(slopeVariance-1.)*nh*nh;
   float d=slopeVariance/(3.14159265*q*q);
   float v=.5/(nl*sqrt(slopeVariance+(1.-slopeVariance)*nv*nv)
                   +nv*sqrt(slopeVariance+(1.-slopeVariance)*nl*nl));
   return f*d*v*nl*visible.x*visible.y;
 }
`;

export const oceanSurface={createOceanSky,skyLookupGLSL,skyNoiseGLSL,waterOpticsGLSL,pierWater,breakingSurfaceGLSL,waterMesh,meshMorph,sunShadow,receiveSun,facetNoise,ripples,clouds,cloudField,foam,waveLight};

// Landlocked water uses the same sky radiance, wind facets and dielectric optics
// on the surveyed surface, with its own wind and no open-ocean displacement.
export function boundedOcean(T, scene, renderer, sun, profile, signal) {
  const direction = new T.Vector3(...sun).normalize();
  const U = {
    sunDir: {value:direction}, moonDir: {value:direction.clone().negate()},
    storm: {value:0}, tm: {value:0},
    cloudTravel: {value:new T.Vector2()}, lightning: {value:new T.Vector2()},
    referenceWind: {value:profile.wind},
  };
  const sky = createOceanSky(T, scene, U, {clouds, cloudField, radius:400, yUp:true});
  U.oceanDetail.value = 2;
  const primed = new WeakSet();
  signal.addEventListener('abort', sky.dispose, {once:true});

  function apply(root) {
    root.traverse(mesh => {
      const material = mesh.material;
      if (!material?.isMeshStandardMaterial || material.name !== 'Water' || primed.has(material)) return;
      primed.add(material);
      material.onBeforeCompile = shader => {
        Object.assign(shader.uniforms, U);
        shader.vertexShader = 'varying vec3 oceanPosition;\n' + shader.vertexShader.replace(
          '#include <worldpos_vertex>',
          '#include <worldpos_vertex>\noceanPosition = (modelMatrix * vec4(transformed, 1.)).xyz;');
        shader.fragmentShader = `varying vec3 oceanPosition;
uniform float referenceWind;
${skyLookupGLSL}
${ripples}
${waterOpticsGLSL}
` + shader.fragmentShader.replace('#include <opaque_fragment>', `
vec3 waterWorldNormal = inverseTransformDirection(normal, viewMatrix);
vec2 slopes = windFacets(vec2(oceanPosition.x, -oceanPosition.z), referenceWind);
vec3 waterNormal = normalize(vec3(waterWorldNormal.x - slopes.x, -waterWorldNormal.z - slopes.y, waterWorldNormal.y));
vec3 waterToEye = normalize(cameraPosition - oceanPosition);
vec3 waterEye = vec3(waterToEye.x, -waterToEye.z, waterToEye.y);
vec3 waterReflected = reflect(-waterEye, waterNormal);
vec3 skyDirection = normalize(vec3(waterReflected.xy, max(.015, waterReflected.z)));
float fresnel = dielectricFresnel(clamp(dot(waterEye, waterNormal), .018, 1.), waterIOR);
vec3 reflected = skyColor(skyDirection);
float sunGlint = sunReflection(waterNormal, waterEye, .029);
outgoingLight = mix(outgoingLight, reflected, fresnel) + vec3(.64, .58, .45) * sunGlint;
#include <opaque_fragment>`);
      };
      material.customProgramCacheKey = () => 'bounded-ocean-surface';
      material.needsUpdate = true;
    });
  }

  return {
    apply,
    setWeather(wind, sun, detail) {
      U.referenceWind.value = wind;
      U.oceanDetail.value = detail;
      U.sunDir.value.set(sun.x, -sun.z, sun.y);
      U.moonDir.value.copy(U.sunDir.value).negate();
    },
    draw(camera, time) {
      sky.dome.position.copy(camera.position);
      U.tm.value = time;
      U.cloudTravel.value.set(2.5 * time, .6 * time);
      sky.updateSky(renderer,time,'bounded-water/' + U.sunDir.value.z.toFixed(2) + '/' + U.oceanDetail.value);
    },
  };
}
