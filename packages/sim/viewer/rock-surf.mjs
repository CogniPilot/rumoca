import {waterStreaks} from './water-spray.mjs';

const steps=16, count=2*steps, tau=2*Math.PI;
const clamp=x=>Math.max(0,Math.min(1,x));

// Intersect the transformed unit sphere with a horizontal water plane.
// The center of that ellipse moves sideways on a tilted boulder.
function boulder(T,pose,[east,north]){
  const m=pose.elements,row=i=>new T.Vector3(m[i],m[i+4],m[i+8]);
  const X=row(0),Y=row(1),Z=row(2),h=Z.length();
  Z.normalize();
  const a=new T.Vector3().crossVectors(Z,Math.abs(Z.x)<.9?new T.Vector3(1,0,0):new T.Vector3(0,1,0)).normalize();
  const b=new T.Vector3().crossVectors(Z,a);
  return {x:east+m[12],y:north+m[13],z:m[14],h,sx:X.dot(Z),sy:Y.dot(Z),
    ax:X.dot(a),ay:Y.dot(a),bx:X.dot(b),by:Y.dot(b),
    foam:new Float32Array(count),level:0,rise:0,carry:0};
}

const vertex=`
  attribute vec2 froth;
  varying vec2 flow,cover;
  void main(){
    vec2 p=position.xy;
    float z=heightAt(p)+shortWaveHeight(p);
    cover=froth;
    float lift=.009+.046*froth.y*(1.-froth.x);
    flow=p*.74-.16*tm*swell.zw+vec2(.14*froth.x,0.);
    gl_Position=projectionMatrix*viewMatrix*vec4(p,z+lift,1.);
  }`;
const fragment=`
  uniform sampler2D foamTexture,swimmerFoam;
  uniform vec3 sunDir;
  uniform float storm,under;
  varying vec2 flow,cover;
  void main(){
    vec2 grain=texture2D(foamTexture,flow).rb-.5;
    float cells=texture2D(swimmerFoam,flow+.19*grain).r;
    float lace=texture2D(swimmerFoam,flow*3.+.17*grain).r;
    float fill=.68*cells+.45*lace+.15*grain.x;
    float foam=smoothstep(.08,.53,fill+.38*cover.y-.52*cover.x);
    float alpha=(1.-under)*cover.y*foam*(1.-smoothstep(.58,1.,cover.x));
    float day=smoothstep(-.12,.22,sunDir.z)*(1.-.48*storm);
    gl_FragColor=vec4(vec3(.87,.95,.96)*(.1+.9*day)*(.74+.53*fill),alpha);
    #include <tonemapping_fragment>
    #include <colorspace_fragment>
  }`;

function foamStrip(T,ocean,capacity){
  const geo=new T.BufferGeometry(),indices=[];
  for(let j=0;j<capacity;j++)for(let i=0;i<count;i++){
    const k=2*(j*count+i),l=2*(j*count+(i+1)%count);
    indices.push(k,k+1,l,l,k+1,l+1);
  }
  for(const [key,n] of [['position',3],['froth',2]]){
    const values=new Float32Array(2*capacity*count*n);
    geo.setAttribute(key,new T.BufferAttribute(values,n).setUsage(T.DynamicDrawUsage));
  }
  geo.setIndex(indices);
  const mesh=new T.Mesh(geo,new T.ShaderMaterial({uniforms:ocean.U,transparent:true,depthWrite:false,
    vertexShader:ocean.heightShader+vertex,fragmentShader:fragment}));
  mesh.name='Boulder wash';
  mesh.frustumCulled=false;
  mesh.visible=false;
  return mesh;
}

// Advect bubbles from the impact face down both sides. Iterate from the
// lee towards the source so each segment receives the previous frame.
function wash(rock,dt,source,speed,radius){
  const f=rock.foam,decay=Math.exp(-dt*.89);
  const travel=speed*dt*count/(tau*Math.max(.18,radius));
  for(let i=steps;i>0;i--){
    const sourceIndex=Math.max(0,i-travel),a=Math.floor(sourceIndex),mix=sourceIndex-a;
    f[i]=decay*(f[a]+mix*(f[a+1]-f[a]));
    if(i<steps){
      const b=(count-a)%count;
      f[count-i]=decay*(f[b]+mix*(f[count-a-1]-f[b]));
    }
  }
  f[0]=Math.max(source,f[0]*Math.exp(-dt*2.25));
}

function writeStrip({position,froth},start,r,x,y,angle,scale,wet){
  for(let i=0;i<count;i++){
    const a=angle+tau*i/count,u=scale*Math.cos(a),v=scale*Math.sin(a);
    const dx=r.ax*u+r.bx*v,dy=r.ay*u+r.by*v;
    const foam=wet*r.foam[i],k=start+2*i;
    const spread=1+(.1+.49*foam)/Math.max(.09,Math.hypot(dx,dy));
    position.setXYZ(k,x+.83*dx,y+.83*dy,0);
    position.setXYZ(k+1,x+spread*dx,y+spread*dy,0);
    froth.setXY(k,0,foam);
    froth.setXY(k+1,1,foam);
  }
}

function splash(drops,wind,n,x,y,level,time,dt,angle,r,scale,energy){
  const speed=Math.sqrt(2*9.81*energy);
  for(let i=0;i<n;i++){
    const a=angle+(Math.random()-.5)*1.76;
    const dx=r.ax*Math.cos(a)+r.bx*Math.sin(a),dy=r.ay*Math.cos(a)+r.by*Math.sin(a);
    const out=speed*(.13+.52*Math.random())/Math.max(.1,Math.hypot(dx,dy));
    const radius=.005+.021*Math.random()**2,drift=radius*5;
    drops.emit(x+scale*dx,y+scale*dy,level+.024,time-dt*(i+Math.random())/n,
      dx*out+wind.x*drift,dy*out+wind.y*drift,speed*(.42+.95*Math.random()),radius,level,.032);
  }
}

export function rockSurf(T,terrain,ocean){
  const rocks=terrain.rocks.map(pose=>boulder(T,pose,terrain.center));
  const {water,U,sampleSurface,sampleWind}=ocean,wind=new T.Vector2();
  const mesh=foamStrip(T,ocean,rocks.length),geo=mesh.geometry;
  water.add(mesh);
  const drops=waterStreaks(T,water,'Rock spray',768,true,{sunDir:U.sunDir,storm:U.storm});
  let previous;
  function update(visible,detail,eye){
    const time=U.tm.value,dt=time-previous;
    if(!visible||dt<0||dt>.3){
      previous=undefined;mesh.visible=false;drops.clear();
      if(!visible)return;
    }
    if(detail<2)drops.clear();
    if(dt===0)return;
    const step=previous===undefined?0:dt;
    previous=time;
    const tide=U.tide.value,s=U.swell.value,origin=U.swellCenter.value;
    let active=0;
    for(const r of rocks){
      if(!step){r.foam.fill(0);r.carry=r.rise=0;}
      const angle=Math.atan2(-s.z*r.bx-s.w*r.by,-s.z*r.ax-s.w*r.ay);
      const dx=r.ax*Math.cos(angle)+r.bx*Math.sin(angle),dy=r.ay*Math.cos(angle)+r.by*Math.sin(angle);
      const level=sampleSurface(r.x+dx,r.y+dy,true);
      r.rise=step?r.rise+(1-Math.exp(-step*12))*((level-r.level)/step-r.rise):0;
      r.level=level;
      const z=(level-r.z)/r.h;
      if(Math.abs(z)>=1){r.foam.fill(0);continue;}
      const x=r.x+r.sx*z,y=r.y+r.sy*z,scale=Math.sqrt(1-z*z);
      const px=x+scale*dx,py=y+scale*dy;
      const depth=level-terrain.height(px-terrain.center[0],py-terrain.center[1]);
      const wet=clamp(depth/.11)*clamp((1-Math.abs(z))*r.h/.11);
      const phase=s.y+(px-origin.x)*s.z+(py-origin.y)*s.w;
      const swash=clamp((Math.sin(phase)-.35)/.65);
      // A small ripple or a high but stationary waterline cannot launch a jet.
      const head=level-tide+.18*r.rise;
      const energy=clamp((head-.085)*3.7)*clamp((r.rise-.12)*3.5)*wet;
      const radius=Math.hypot(dx,dy)*scale;
      wash(r,step,clamp(wet*.82*swash+energy),1.65+energy*2,radius);
      if(wet<=0)continue;
      writeStrip(geo.attributes,active++*2*count,r,x,y,angle,scale,wet);
      if(detail<2||energy<=0)continue;
      const rate=clamp(1.4-Math.hypot(px-eye.x,py-eye.y,level-eye.z)/24);
      r.carry+=step*energy*rate*Math.min(1,radius*1.7)*(detail===3?1660:640);
      const n=Math.floor(r.carry);
      r.carry-=n;
      if(n>0)splash(drops,sampleWind(px,py,wind),n,x,y,level,time,step,angle,r,scale,energy*.68);
    }
    mesh.visible=active>0;
    geo.setDrawRange(0,6*count*active);
    geo.attributes.position.needsUpdate=geo.attributes.froth.needsUpdate=true;
    if(detail>1)drops.draw(time);
  }
  function dispose(){mesh.removeFromParent();geo.dispose();mesh.material.dispose();drops.dispose();}
  return {update,dispose};
}
