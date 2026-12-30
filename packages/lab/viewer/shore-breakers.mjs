import {CoastalStages} from './generated/earth-materials.mjs';
import {
  coastLayout,coastFrame,coastRibbon,coastSurveyRay,coastSurveyPoint,coastSmooth,coastTransect,
  swashSample,swashBracket,volumeVariate
} from './generated/scene-projections.mjs';
import {fitSwash} from './beach-swash.mjs';
import {rockSurf} from './rock-surf.mjs';
import {motionTexture, stations} from './breaker-motion.mjs';

const layout=coastLayout();

// Reuse the swash bracket with the depths exchanged for the seaward search.
function narrow(terrain,x,y,level,lo,hi,d){
  const {u,v}=coastSurveyPoint(x,y,d,0,0);
  return swashBracket(lo,hi,d,level,terrain.height(u,v));
}

export function breakingLine(terrain,tide,amplitude,count){
  const line=[],[cx,cy]=terrain.center;
  for(let i=0;i<count;i++){
    const {x,y,level,first,limit,iterations}=coastSurveyRay(tide,amplitude,i,count);
    let lo=0,hi=limit;
    for(let d=first;d<limit;d++){
      const b=narrow(terrain,x,y,level,lo,hi,d);
      lo=b.lower;hi=b.upper;
      if(b.above)break;
    }
    for(let j=0;j<iterations;j++){
      const b=narrow(terrain,x,y,level,lo,hi,swashSample(lo,hi,0,1).mid);
      lo=b.lower;hi=b.upper;
    }
    const {east,north}=coastSurveyPoint(x,y,lo,cx,cy);
    line.push([east,north]);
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

function crestPath(line,radius){
  const weights=[];
  for(let j=1-radius;j<radius;j++)weights.push(coastSmooth(j,radius).weight);
  return line.map((_,i)=>{
    let x=0,y=0;
    for(let j=0;j<weights.length;j++){
      const [a,b]=line[(i+line.length+j+1-radius)%line.length];
      x+=a*weights[j];y+=b*weights[j];
    }
    return [x,y];
  });
}

function fitRibbon(T,mesh,spray,line,{steps,drops,stride},widths,[cx,cy],texture){
  const shore=mesh.attributes.shore,jet=spray.attributes.shore,n=line.length;
  for(let i=0;i<=n;i++){
    const [x,y]=line[i%n],[a,b]=line[(i+n-stride)%n],[c,d]=line[(i+stride)%n];
    const {dx,dy}=coastTransect(x,y,cx,cy,a,b,c,d,widths[i]);
    const k=i*(steps+1);
    for(let j=0;j<=steps;j++)shore.setXYZW(k+j,x,y,dx,dy);
    for(let j=0;j<drops;j++)jet.setXYZW(i*drops+j,x,y,dx,dy);
    // Send the same rounded transects to the main water grid, omitting the wrap vertex.
    if(i===n)continue;
    texture[4*i]=T.DataUtils.toHalfFloat(shore.getX(k)-cx);
    texture[4*i+1]=T.DataUtils.toHalfFloat(shore.getY(k)-cy);
    texture[4*i+2]=T.DataUtils.toHalfFloat(shore.getZ(k));
    texture[4*i+3]=T.DataUtils.toHalfFloat(shore.getW(k));
  }
  shore.needsUpdate=jet.needsUpdate=true;
}

const {breaker:vertex,spray:sprayFragment,fold:foldVertex}=CoastalStages;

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
  let {seed}=layout;
  for(let i=0;i<seeds.length;i++){
    const {nextSeed,value}=volumeVariate(seed,0);
    seed=nextSeed;
    seeds[i]=value;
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
  const lattice=new T.Vector2();
  function layer(geometry,drops,windSea=false){
    const shader=windSea?material(CoastalStages.spill,drops,{lattice:{value:lattice}}):material(vertex,drops);
    const obj=drops?new T.Points(geometry,shader):new T.Mesh(geometry,shader);
    obj.renderOrder=drops?1:water.renderOrder+1;
    obj.frustumCulled=obj.visible=false;
    return obj;
  }
  const mesh=layer(new T.BufferGeometry(),false),spray=layer(new T.BufferGeometry(),true);
  mesh.name='Shore break';
  const caps=layer(ribbon(T,layout.columns,layout.rows,true),false,true);
  const spindrift=layer(droplets(T,layout.drops,true),true,true);
  caps.name='Spilling whitecaps';
  spindrift.name='Whitecap spray';
  const wash=new T.Mesh(new T.BufferGeometry(),new T.ShaderMaterial({
    uniforms,vertexShader:heightShader+CoastalStages.washVertex,fragmentShader:CoastalStages.washFragment,
    transparent:true,depthWrite:false,side:T.DoubleSide,forceSinglePass:true
  }));
  wash.name='Beach swash';
  wash.visible=false;
  wash.frustumCulled=false;
  // Parenting excludes all crests from the water's reflection and transmission captures.
  const layers=[mesh,spray,wash,caps,spindrift];
  water.add(...layers);
  let config,tier=-1,lastTide=0,amplitude=0,enabled=true,sprayEnabled=true;
  function setEffects(profile){
    syncQuality();
    enabled=profile.breakers;
    sprayEnabled=profile.spray;
  }
  function update(camera,detail){
    syncQuality();
    const {swell,tide,referenceWind}=uniforms;
    const [x,y]=terrain.center,eye=camera.position;
    const frame=coastFrame(+enabled,+sprayEnabled,detail,eye.x,eye.y,eye.z,x,y,tide.value,
      swell.value.x,referenceWind.value,tier,lastTide,amplitude);
    shoreWind.value=frame.shoreWind;
    control.value.set(x,y,frame.beach,frame.windSea);
    mesh.visible=wash.visible=!!frame.beach;
    spray.visible=!!frame.shoreSpray;
    caps.visible=!!frame.caps;
    spindrift.visible=!!frame.spindrift;
    if(caps.visible){
      lattice.set(frame.columns,frame.rows);
      caps.geometry.instanceCount=spindrift.geometry.instanceCount=frame.instances;
    }
    rocks?.update(mesh.visible,frame.rockDetail,eye);
    if(!frame.survey)return;
    if(frame.rebuild){
      config=coastRibbon(detail,stations);
      spray.geometry.dispose();
      spray.geometry=droplets(T,config.particles);
      mesh.geometry.dispose();
      mesh.geometry=ribbon(T,config.segments,config.steps);
      wash.geometry.dispose();
      wash.geometry=ribbon(T,config.segments,config.washSteps);
      tier=detail;
    }
    amplitude=frame.amplitude;
    lastTide=tide.value;
    const {segments,washSteps,radius}=config;
    const line=crestPath(breakingLine(terrain,lastTide,amplitude,segments),radius);
    const widths=fitSwash(wash.geometry,line,terrain,lastTide,washSteps);
    if(shoreLine.value?.image.width!==segments){
      shoreLine.value?.dispose();
      const texture=new T.DataTexture(new Uint16Array(segments*4),segments,1,T.RGBAFormat,T.HalfFloatType);
      texture.wrapS=T.RepeatWrapping;
      texture.magFilter=texture.minFilter=T.LinearFilter;
      shoreLine.value=texture;
    }
    fitRibbon(T,mesh.geometry,spray.geometry,line,config,widths,terrain.center,shoreLine.value.image.data);
    shoreLine.value.needsUpdate=true;
  }
  function dispose(){
    rocks?.dispose();
    water.remove(...layers);
    map.dispose();
    control.value.set(0,0,0,0);
    shoreLine.value?.dispose();shoreLine.value=null;
    for(const obj of layers){
      obj.geometry.dispose();
      obj.material.dispose();
    }
  }
  return {update,dispose,setEffects};
}
