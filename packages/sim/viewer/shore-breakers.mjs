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
    const points=Array.from({length:samples},(_,i)=>crossSection(row,i/4));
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
// This island has a single sand apron. Trace the actual triangulated bed.
export function breakingLine(terrain,tide,amplitude,count){
  const line=[],level=tide-Math.min(3,Math.max(.19,2*Math.abs(amplitude)/.8));
  for(let i=0;i<count;i++){
    const a=i*2*Math.PI/count,x=Math.cos(a),y=Math.sin(a);
    let lo=0,hi=80;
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
  // Paint each strip along the entire coastline. The hollow sits behind
  // the lip, even when looking down the length of a transparent breaker.
  const tip=steps/2;
  for(let row=0;row<steps;row++)for(let i=0;i<segments;i++){
    const j=row<steps-tip?steps-row-1:row-(steps-tip);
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

function fitRibbon(mesh,line,steps){
  const attr=mesh.attributes.shore,n=line.length,stride=Math.ceil(n/170);
  for(let i=0;i<=n;i++){
    const [x,y]=line[i%n],[a,b]=line[(i+n-stride)%n],[c,d]=line[(i+stride)%n];
    const length=Math.max(.001,Math.hypot(c-a,d-b));
    for(let j=0;j<=steps;j++)attr.setXYZW(i*(steps+1)+j,x,y,(b-d)/length,(c-a)/length);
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
    vec2 p=shore.xy,inward=shore.zw;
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
    float beat=smoothstep(.04,.32,swell.x);
    float size=breakerSize(packet);
    float frame=clamp((progress+1.2)*.375,0.,1.);
    float weight=smoothstep(0.,.21,frame)*(1.-smoothstep(.78,1.,frame));
    weight*=mix(.09,1.,strength)*mix(.48,1.,facing);
    float strike=smoothstep(.39,.56,frame);
    float run=shoreRun(progress,beat);
    float u=position.x;
    #ifdef DROPS
    float age=fract(position.y+1.55*progress);
    u=.46+.08*position.z;
    #endif
    vec2 texel=vec2(1./${samples}.,1./${motion.length}.);
    vec4 pose=texture2D(breakerMotion,mix(.5*texel,1.-.5*texel,vec2(u,frame)));
    float lip=smoothstep(.16,.41,u)*(1.-smoothstep(.52,.78,u));
    float x=pose.x;
    float z=pose.y;
    #ifdef DROPS
    float velocity=.45+2.65*position.z;
    x+=age*(.73+position.x*1.3)+.13*ragged;
    z+=age*(velocity-3.4*age)+.14*ragged;
    #else
    // Short swash has a wider, lower face and only a slight turn at the top.
    float spill=(1.-beat)*.39;
    x=mix(x,5.*(u-.45),spill);
    z+=lip*ragged*.085*strike;
    x+=lip*ragged*.048*strike;
    #endif
    vec2 xy=p+inward*(run+size*x);
    #ifdef DROPS
    xy+=vec2(-inward.y,inward.x)*.21*(position.z-.5);
    #endif
    float base=heightAt(xy)+shortWaveHeight(xy);
    point=vec3(xy,base+.62*size*z);
    sectionNormal=vec3(-inward*pose.w,pose.z);
    surf=vec4(u,frame,z,weight);
    // Follow the material around the fold. World-space planar projection
    // stretches into stripes where the jet turns vertical.
    flow=vec2(56.*position.y,u*1.34-.48*frame);
    gl_Position=projectionMatrix*viewMatrix*vec4(point,1.);
    #ifdef DROPS
    surf.w*=smoothstep(.34,.51,frame)*(1.-smoothstep(.58,.76,frame))
      *smoothstep(0.,.11,age)*(1.-smoothstep(.41,.85,age));
    gl_PointSize=clamp((5.+position.y*18.)*min(1.,size*5.)/max(.3,gl_Position.w),1.,12.);
    #endif
  }`;

const fragment=`
  uniform sampler2D foamTexture,swimmerFoam;
  uniform vec3 sunDir;
  uniform float storm,under;
  varying vec3 point,sectionNormal;
  varying vec4 surf;
  varying vec2 flow;
  void main(){
    float day=smoothstep(-.12,.22,sunDir.z)*(1.-.48*storm);
    #ifdef DROPS
    float fade=1.-smoothstep(.04,.49,length(gl_PointCoord-.5));
    gl_FragColor=vec4(vec3(.84,.92,.94)*(.1+.90*day),.66*surf.w*fade*(1.-under));
    #else
    float u=surf.x,frame=surf.y;
    float spill=smoothstep(.39,.56,frame);
    float wash=smoothstep(.55,.77,frame);
    float lip=smoothstep(.19,.45,u)*(1.-smoothstep(.54,.81,u));
    vec3 grain=texture2D(foamTexture,flow).rgb-.5;
    vec2 uv=flow+.105*grain.rb;
    float bubbles=texture2D(swimmerFoam,uv).r;
    float lace=texture2D(swimmerFoam,uv*3.+.13*grain.gb).r;
    float foam=.43*bubbles+.31*lace+.26*grain.b;
    float froth=smoothstep(.23,.62,foam+lip*(.035+.38*spill)+.065*wash);
    vec3 eye=normalize(cameraPosition-point);
    vec3 n=normalize(sectionNormal+vec3(grain.rb,.0)*(.21+.33*froth));
    n=faceforward(n,-eye,n);
    float sky=pow(1.-abs(dot(n,eye)),4.);
    float glint=pow(max(0.,dot(n,normalize(eye+sunDir))),105.);
    float light=.63+.34*max(0.,dot(n,sunDir));
    float back=smoothstep(.48,.58,u)*(1.-smoothstep(.70,.86,u))*(1.-spill);
    vec3 body=mix(vec3(.068,.155,.165),vec3(.145,.32,.32),clamp(surf.z,0.,1.));
    body=mix(body,vec3(.39,.54,.64),sky*.72)*(1.-.51*back);
    vec3 color=mix(body+vec3(.81,.90,1.)*glint,vec3(.90,.95,.94)*light*(.76+.55*foam),froth);
    float edge=smoothstep(.01,.27,u)*(1.-smoothstep(.72,1.,u));
    float cover=mix(smoothstep(.0,.45,surf.z),.12,spill);
    float opacity=mix(cover*(.43+.18*sky),1.,froth);
    #ifdef WIND_SEA
    float fringe=smoothstep(.08,.42,u)*(1.-smoothstep(.59,.96,u));
    float flecks=texture2D(swimmerFoam,flow*vec2(6.,2.3)+.27*grain.rg).r;
    float coverage=smoothstep(.20,.63,.78*foam+.36*fringe+.085*wash+.20*grain.r+.29*flecks);
    // Let patches of green show through the thinner, draining foam.
    float holes=smoothstep(.18,.55,foam+.41*flecks+.21*fringe);
    edge*=.54+.46*holes;
    opacity=mix(.38+.20*sky,.96,coverage)*(1.-smoothstep(.73,.97,u));
    color=mix(vec3(.017,.135,.15)*(.74+.6*foam),vec3(.92,.99,1.)*(.64+.43*foam+.40*flecks),coverage);
    #endif
    gl_FragColor=vec4(color*(.10+.90*day),edge*opacity*surf.w*(1.-under));
    #endif
    #include <tonemapping_fragment>
    #include <colorspace_fragment>
  }`;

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
  const shoreLine=ocean.U.shoreLine??={value:null};
  const rocks=terrain.rocks?.length?rockSurf(T,terrain,ocean):null;
  const map=motionTexture(T);
  const uniforms={...ocean.U,breakerMotion:{value:map},beachCenter:{value:new T.Vector2(...terrain.center)}};
  const material=new T.ShaderMaterial({uniforms,vertexShader:heightShader+vertex,fragmentShader:fragment,
    side:T.DoubleSide,transparent:true,depthWrite:false,forceSinglePass:true});
  const mesh=new T.Mesh(new T.BufferGeometry(),material);
  mesh.name='Shore break';
  mesh.frustumCulled=false;
  mesh.visible=false;
  // The shader uses world coordinates. Parenting excludes the lip from
  // the water's own reflection and transmission captures.
  const spray=new T.Points(new T.BufferGeometry(),new T.ShaderMaterial({
    uniforms,vertexShader:heightShader+vertex,fragmentShader:fragment,defines:{DROPS:1},
    transparent:true,depthWrite:false
  }));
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
  // Use the same strip topology and lip draw order for open-water crests.
  const caps=spillingWhitecaps(T,ocean,uniforms,fragment,ribbon(T,21,14,true),droplets(T,164,true));
  let tier,lastTide,amplitude,enabled=true,sprayEnabled=true;
  function setEffects(profile){
    enabled=profile.breakers;
    sprayEnabled=profile.spray;
  }
  function update(camera,detail){
    const {swell,tide}=uniforms,a=swell.value.x;
    const [x,y]=terrain.center;
    mesh.visible=enabled&&Math.hypot(camera.position.x-x,camera.position.y-y,camera.position.z)<135;
    control.value.set(x,y,Number(mesh.visible),Number(enabled&&detail>=2));
    caps.update(camera.position,enabled?detail:0,sprayEnabled);
    wash.visible=mesh.visible;
    spray.visible=mesh.visible&&sprayEnabled&&detail>1;
    rocks?.update(mesh.visible,sprayEnabled?detail:1,camera.position);
    if(!mesh.visible)return;
    const segments=240*detail,steps=detail===3?2*stations:stations;
    const drops=detail===3?24:9,washSteps=8+4*detail;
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
    fitRibbon(mesh.geometry,line,steps);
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
    fitSwash(wash.geometry,line,terrain,lastTide,washSteps);
    if(detail>1)fitRibbon(spray.geometry,line,drops-1);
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
