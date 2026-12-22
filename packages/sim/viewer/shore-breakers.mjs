import {spillingWhitecaps} from './spilling-whitecaps.mjs';
import {fitSwash,washVertex,washFragment} from './beach-swash.mjs';
import {rockSurf} from './rock-surf.mjs';
import {motion} from './shore-motion.mjs';

// Interpolate the Blender control strip once. Adjacent texels store the
// displacement and the unit tangent through the returning face of the curl.
const stations=motion[0].length-1;
const samples=stations*4+1;
function crossSection(row,t){
  const i=Math.floor(t),u=t-i;
  return [0,1].map(axis=>{
    const at=j=>row[Math.max(0,Math.min(stations,j))][axis];
    const a=at(i-1),b=at(i),c=at(i+1),d=at(i+2);
    return b+.5*u*(c-a+u*(2*a-5*b+4*c-d+u*(3*(b-c)+d-a)));
  });
}

function motionTexture(T){
  const data=new Uint16Array(samples*motion.length*4);
  for(const [j,row] of motion.entries()){
    // Extend the jet only while the tip projects past the returning face.
    // Form the tangents afterwards so the light turns with the overhang.
    const overhang=Math.max(0,row[8][0]-row[12][0]);
    const points=Array.from({length:samples},(_,i)=>{
      const [x,z]=crossSection(row,i/4);
      const jet=Math.max(0,1-((i/(samples-1)-.49)/.235)**2)**2;
      const thickness=jet*overhang*Math.sin((.52-i/(samples-1))*16);
      return [x+.61*overhang*jet,z+.11*thickness];
    });
    for(const [i,[x,z]] of points.entries()){
      const [a,b]=points[Math.max(0,i-1)],[c,d]=points[Math.min(samples-1,i+1)];
      const length=Math.max(.0001,Math.hypot(c-a,d-b));
      data.set([x,z,(c-a)/length,(d-b)/length].map(T.DataUtils.toHalfFloat),4*(j*samples+i));
    }
  }
  const map=new T.DataTexture(data,samples,motion.length,T.RGBAFormat,T.HalfFloatType);
  map.magFilter=map.minFilter=T.LinearFilter;
  map.needsUpdate=true;
  return map;
}

// Find the first depth-limited breaking line from the island centre.
// Stop at the inner beach before a ray can reach the opposite headland.
export function breakingLine(terrain,tide,amplitude,count){
  const line=[],level=tide-Math.min(3,Math.max(.19,2*Math.abs(amplitude)/.8));
  for(let i=0;i<count;i++){
    const a=i*2*Math.PI/count,x=Math.cos(a),y=Math.sin(a);
    let lo=0,hi=80;
    if(y<-.5&&x<.15){
      for(let d=22;d<80;d+=1){
        if(terrain.height(d*x,d*y)<=level){hi=d;break;}
        lo=d;
      }
    }
    for(let j=0;j<16;j++){
      const r=(lo+hi)/2;
      if(terrain.height(r*x,r*y)>level)lo=r;
      else hi=r;
    }
    line.push([terrain.center[0]+lo*x,terrain.center[1]+lo*y]);
  }
  return line;
}

function ribbon(T,segments,steps,instanced=false){
  const mesh=instanced?new T.InstancedBufferGeometry():new T.BufferGeometry(),indices=[],points=[];
  for(let i=0;i<=segments;i++)for(let j=0;j<=steps;j++){
    points.push(j/steps,i/segments,0);
  }
  for(let i=0;i<segments;i++)for(let j=0;j<steps;j++){
    const k=i*(steps+1)+j,l=k+steps+1;
    indices.push(k,l,k+1,l,l+1,k+1);
  }
  mesh.setAttribute('position',new T.Float32BufferAttribute(points,3));
  if(!instanced)mesh.setAttribute('shore',new T.BufferAttribute(new Float32Array(points.length/3*4),4));
  mesh.setIndex(indices);
  return mesh;
}

// Average over a metre of beach before taking the tangent. Otherwise
// each change of survey triangle fans the advancing strip into a corner.
function crestPath(line){
  const n=line.length,r=Math.ceil(n/90);
  return line.map((_,i)=>{
    let x=0,y=0;
    for(let j=1-r;j<r;j++){
      const [a,b]=line[(i+n+j)%n],weight=(r-Math.abs(j))/(r*r);
      x+=a*weight;y+=b*weight;
    }
    return [x,y];
  });
}

function fitRibbon(mesh,line,steps,widths,[cx,cy]){
  const attr=mesh.attributes.shore,n=line.length,stride=Math.ceil(n/170);
  for(let i=0;i<=n;i++){
    const [x,y]=line[i%n],[a,b]=line[(i+n-stride)%n],[c,d]=line[(i+stride)%n];
    const length=Math.max(.001,Math.hypot(c-a,d-b));
    const nx=(b-d)/length,ny=(c-a)/length;
    const alignment=((cx-x)*nx+(cy-y)*ny)/Math.hypot(cx-x,cy-y);
    const span=Math.max(.18,widths[i]*alignment);
    for(let j=0;j<=steps;j++)attr.setXYZW(i*(steps+1)+j,x,y,nx*span,ny*span);
  }
  attr.needsUpdate=true;
}

const vertex=`
  attribute vec4 shore;
  uniform sampler2D breakerMotion;
  varying vec3 point,sectionNormal;
  varying vec4 surf;
  varying vec2 flow;
  void main(){
    vec2 p=shore.xy,inward=normalize(shore.zw);
    vec4 packet=shorePacket(p,inward);
    float progress=packet.x,strength=packet.y,ragged=packet.z,facing=packet.w;
    if(progress<=-1.65||progress>=1.85){
      point=vec3(p,tide);
      surf=vec4(0.);
      flow=vec2(0.);
      sectionNormal=vec3(0.,0.,1.);
      gl_Position=projectionMatrix*viewMatrix*vec4(point,1.);
      gl_PointSize=1.;
      return;
    }
    float size=breakerSize(packet)*harborGain(p);
    float frame=clamp((progress+1.2)*.375,0.,1.);
    // Hold the overturning phase while the crest advances towards the sand.
    frame+=.062*(smoothstep(.12,.29,frame)-2.*smoothstep(.29,.62,frame)+smoothstep(.62,.88,frame));
    float weight=smoothstep(0.,.21,frame)*(1.-smoothstep(.78,1.,frame));
    weight*=mix(.30,1.,strength)*mix(.48,1.,facing);
    float strike=smoothstep(.39,.56,frame)*(1.-smoothstep(.58,.75,frame));
    float run=shoreRun(progress,length(shore.zw));
    float u=position.x;
    #ifdef DROPS
    float age=fract(position.y+2.25*progress);
    u=.46+.08*position.z;
    #endif
    vec2 texel=vec2(1./${samples}.,1./${motion.length}.);
    vec4 pose=texture2D(breakerMotion,mix(.5*texel,1.-.5*texel,vec2(u,frame)));
    float lip=smoothstep(.18,.38,u)*(1.-smoothstep(.58,.76,u));
    float x=pose.x;
    float z=pose.y;
    #ifdef DROPS
    float velocity=.76+2.1*position.z;
    x+=age*(.54+position.x*.96)+.10*ragged;
    z+=age*(velocity-3.8*age)+.10*ragged;
    #else
    float chop=sin(dot(p,vec2(14.1,-9.7))+2.9*tm+ragged);
    z+=lip*(.10*ragged+.07*chop)*strike;
    x+=lip*(.12*ragged+.07*chop)*strike;
    #endif
    vec2 xy=p+inward*(run+size*x);
    #ifdef DROPS
    xy+=vec2(-inward.y,inward.x)*.21*(position.z-.5);
    #endif
    // The jet leaves the crest. Carry the launch height across the hollow
    // until impact, then let the spent sheet conform to the water again.
    vec2 launch=lipOrigin(xy,p+inward*run,lip,frame);
    float lift=breakerRise(launch);
    float base=heightAt(launch)+windSeaHeight(launch)+lift;
    float impact=smoothstep(.43,.55,frame)*(1.-smoothstep(.56,.69,frame));
    point=vec3(xy,base+size*(z-.24*impact*lip));
    sectionNormal=vec3(-inward*pose.w,pose.z);
    surf=vec4(u,frame,z,weight);
    // Follow the material around the fold. World-space planar projection
    // stretches into stripes where the jet turns vertical.
    flow=vec2(193.*position.y+.07*ragged,
              u*1.07-.67*frame+.13*ragged-.84*(point.z-tide));
    #ifdef DROPS
    if(insidePier(point))surf.w=0.;
    gl_Position=projectionMatrix*viewMatrix*vec4(point,1.);
    surf.w*=smoothstep(.31,.44,frame)*(1.-smoothstep(.58,.76,frame))
      *smoothstep(0.,.11,age)*(1.-smoothstep(.41,.85,age));
    gl_PointSize=clamp(mix(53.,9.,position.z)*min(1.,size*5.)/max(.3,gl_Position.w),1.,16.);
    #else
    joinWater(point,lift,u,weight);
    #endif
  }`;

const sprayFragment=`
  uniform vec3 sunDir;
  uniform float storm,under;
  varying vec4 surf;
  void main(){
    float day=smoothstep(-.12,.22,sunDir.z)*(1.-.48*storm);
    float fade=1.-smoothstep(.04,.49,length(gl_PointCoord-.5));
    gl_FragColor=vec4(vec3(.84,.92,.94)*(.1+.90*day),.66*surf.w*fade*(1.-under));
    #include <tonemapping_fragment>
    #include <colorspace_fragment>
  }`;

// Close both ends inside the incident water. Depth testing selects the
// visible side of the fold even when looking along a breaking crest.
const foldVertex=`
  varying vec3 wp;
  varying float breakingLift;
  void joinWater(vec3 point,float lift,float u,float weight){
    float seam=smoothstep(.02,.23,u)*(1.-smoothstep(.79,.98,u));
    wp=point;
    wp.z=pierHeight(wp,tide,bearing,tm);
    wp.z-=.065*(1.-seam)+.04*(1.-smoothstep(0.,.10,weight));
    breakingLift=lift;
    #ifdef VERTEX_SLOPE
    resolvedSlope=surfaceSlope(wp.xy);
    #endif
    #if OCEAN_DETAIL >= 2
    directSun=sunVisibility(wp);
    #else
    directSun=1.;
    #endif
    gl_Position=projectionMatrix*viewMatrix*vec4(wp,1.);
  }`;

function crestMaterials(T,ocean,uniforms){
  const {water}=ocean;
  const folds=[];
  function material(shape,drops,extra={}){
    const settings={uniforms:{...uniforms,...extra},side:T.DoubleSide};
    if(!drops){
      const fold=new T.ShaderMaterial({...settings,vertexShader:ocean.breakerShader+foldVertex+shape,
        fragmentShader:water.material.fragmentShader,blending:water.material.blending,
        blendSrcAlpha:water.material.blendSrcAlpha});
      folds.push({fold,windSea:!!extra.lattice});
      return fold;
    }
    return new T.ShaderMaterial({...settings,vertexShader:ocean.heightShader+shape,
      fragmentShader:sprayFragment,defines:{DROPS:1},transparent:true,depthWrite:false});
  }
  let previous;
  function syncQuality(){
    if(previous===water.material.defines)return;
    previous=water.material.defines;
    for(const {fold,windSea} of folds){
      fold.defines={...previous,ROLLING_SURFACE:1};
      if(windSea)fold.defines.WIND_SEA=1;
      fold.needsUpdate=true;
    }
  }
  return {material,syncQuality};
}

function droplets(T,count,instanced=false){
  const mesh=instanced?new T.InstancedBufferGeometry():new T.BufferGeometry(),seeds=new Float32Array(3*count);
  let seed=4318;
  for(let i=0;i<seeds.length;i++){
    seed=(1664525*seed+1013904223)>>>0;
    seeds[i]=seed/4294967296;
  }
  mesh.setAttribute('position',new T.BufferAttribute(seeds,3));
  if(!instanced)mesh.setAttribute('shore',new T.BufferAttribute(new Float32Array(4*count),4));
  return mesh;
}

export function shoreBreakers(T,terrain,ocean){
  const {water,heightShader}=ocean;
  const control=ocean.U.surfControl??={value:new T.Vector4()};
  const shoreWind=ocean.U.shoreWind??={value:0};
  const shoreLine=ocean.U.shoreLine??={value:null};
  const rocks=terrain.rocks?.length?rockSurf(T,terrain,ocean):null;
  const map=motionTexture(T);
  const uniforms={...ocean.U,breakerMotion:{value:map},beachCenter:{value:new T.Vector2(...terrain.center)}};
  const {material,syncQuality}=crestMaterials(T,ocean,uniforms);
  const mesh=new T.Mesh(new T.BufferGeometry(),material(vertex,false));
  mesh.renderOrder=water.renderOrder+1;
  mesh.name='Shore break';
  mesh.frustumCulled=false;
  mesh.visible=false;
  // The shader uses world coordinates. Parenting excludes the lip from
  // the water's own reflection and transmission captures.
  const spray=new T.Points(new T.BufferGeometry(),material(vertex,true));
  spray.visible=false;
  spray.frustumCulled=false;
  spray.renderOrder=1;
  const wash=new T.Mesh(new T.BufferGeometry(),new T.ShaderMaterial({
    uniforms,vertexShader:heightShader+washVertex,fragmentShader:washFragment,
    transparent:true,depthWrite:false,side:T.DoubleSide,forceSinglePass:true
  }));
  wash.name='Beach swash';
  wash.visible=false;
  wash.frustumCulled=false;
  water.add(mesh,spray,wash);
  const caps=spillingWhitecaps(T,ocean,uniforms,material,ribbon(T,21,14,true),droplets(T,164,true));
  let tier,lastTide,amplitude,enabled=true,sprayEnabled=true;
  function setEffects(profile){
    syncQuality();
    enabled=profile.breakers;
    sprayEnabled=profile.spray;
  }
  function update(camera,detail){
    syncQuality();
    const {swell,tide,referenceWind}=uniforms;
    // Independently generated wind waves also shoal when the swell is flat.
    const wind=Math.min(1,Math.max(0,(referenceWind.value-3.4)/9.46));
    shoreWind.value=.24*wind*wind;
    const a=Math.hypot(swell.value.x,shoreWind.value);
    const [x,y]=terrain.center;
    mesh.visible=enabled&&Math.hypot(camera.position.x-x,camera.position.y-y,camera.position.z)<135;
    control.value.set(x,y,Number(mesh.visible),Number(enabled&&detail>=2));
    caps.update(camera.position,enabled?detail:0,sprayEnabled);
    wash.visible=mesh.visible;
    spray.visible=mesh.visible&&sprayEnabled&&detail>1;
    rocks?.update(mesh.visible,sprayEnabled?detail:1,camera.position);
    if(!mesh.visible)return;
    // At grazing angles the silhouette needs more samples along the crest.
    const segments=detail===3?1200:240*detail,steps=detail===3?stations*1.5:stations;
    const drops=detail===3?15:9,washSteps=8+4*detail;
    if(detail!==tier){
      spray.geometry.dispose();
      spray.geometry=droplets(T,detail>1?(segments+1)*drops:0);
      mesh.geometry.dispose();
      mesh.geometry=ribbon(T,segments,steps);
      wash.geometry.dispose();
      wash.geometry=ribbon(T,segments,washSteps);
      tier=detail;
      lastTide=undefined;
    }
    if(lastTide!==undefined&&Math.abs(tide.value-lastTide)<.005&&Math.abs(amplitude-a)<.002)return;
    amplitude=a;lastTide=tide.value;
    const line=crestPath(breakingLine(terrain,lastTide,a,segments));
    const widths=fitSwash(wash.geometry,line,terrain,lastTide,washSteps);
    fitRibbon(mesh.geometry,line,steps,widths,terrain.center);
    // Index the exact same transects by angle on the main water grid.
    if(shoreLine.value?.image.width!==segments){
      shoreLine.value?.dispose();
      const texture=new T.DataTexture(new Uint16Array(segments*4),segments,1,T.RGBAFormat,T.HalfFloatType);
      texture.wrapS=T.RepeatWrapping;
      texture.magFilter=texture.minFilter=T.LinearFilter;
      shoreLine.value=texture;
    }
    const data=shoreLine.value.image.data,shore=mesh.geometry.attributes.shore;
    for(let i=0;i<segments;i++){
      const k=i*(steps+1);
      data[4*i]=T.DataUtils.toHalfFloat(shore.getX(k)-x);
      data[4*i+1]=T.DataUtils.toHalfFloat(shore.getY(k)-y);
      data[4*i+2]=T.DataUtils.toHalfFloat(shore.getZ(k));
      data[4*i+3]=T.DataUtils.toHalfFloat(shore.getW(k));
    }
    shoreLine.value.needsUpdate=true;
    if(detail>1)fitRibbon(spray.geometry,line,drops-1,widths,terrain.center);
  }
  function dispose(){
    caps.dispose();
    rocks?.dispose();
    water.remove(mesh,spray,wash);
    map.dispose();
    control.value.set(0,0,0,0);
    shoreLine.value?.dispose();shoreLine.value=null;
    for(const obj of [mesh,spray,wash]){
      obj.geometry.dispose();
      obj.material.dispose();
    }
  }
  return {update,dispose,setEffects};
}
