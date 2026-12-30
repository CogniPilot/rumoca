import {BubbleVertexStage,BubbleFragmentStage,SiltVertexStage,SiltFragmentStage}
  from './generated/earth-materials.mjs';
import {particleLayout,siltSeed,siltFrame,siltCoordinate,
  propellerSpin,bubbleJet,bubbleOutlet,bubbleWet,bubbleSeed,bubbleStep}
  from './generated/scene-projections.mjs';
import {currentVelocities} from './physics-view.mjs';

export function waterParticleLighting(T){
  const uniforms={ambientLight:{value:1}};
  const lamps=['left','right'].map(side=>{
    const position=new T.Vector3(),aim=new T.Vector3(),beam=new T.Vector2();
    uniforms[side+'Position']={value:position};
    uniforms[side+'Aim']={value:aim};
    uniforms[side+'Beam']={value:beam};
    return {position,aim,beam};
  });
  const bubbles={limit:particleLayout({},0).bubbles,propellerSpin,bubbleJet,bubbleOutlet,bubbleWet,bubbleSeed,bubbleStep};
  return {uniforms,bubbles,bubbleVertex:BubbleVertexStage,bubbleFragment:BubbleFragmentStage,update(lights,ambient){
    uniforms.ambientLight.value=ambient;
    for(let i=0;i<lamps.length;i++){
      const light=lights?.[i],{position,aim,beam}=lamps[i];
      beam.set(light?.angle??0,light?.distance??0);
      if(!light)continue;
      light.getWorldPosition(position);
      light.target.getWorldPosition(aim);
    }
  }};
}

// Neutral suspended particles sample the same mean-current field as the sub.
// Wrapping the fixed pool at the far edges keeps the water still in world
// coordinates as the camera pans, without allocating particles during a dive.
export function marineSnow(T,scene,mobile,lighting){
  const {batch,blocks,count,radius,span}=particleLayout({},Number(mobile));
  const position=new Float32Array(count*3),velocity=new Float32Array(count*3);
  const grain=new Float32Array(count),query=new Float64Array(batch*3);
  const probes=Array.from({length:blocks},(_,i)=>{
    const start=i*batch*3,end=start+query.length;
    return {points:position.subarray(start,end),flow:velocity.subarray(start,end)};
  });
  for(let i=0;i<count;i++){
    grain[i]=Math.random();
    for(let j=0;j<3;j++)position[3*i+j]=siltSeed(Math.random(),span);
  }
  const geometry=new T.BufferGeometry();
  const coordinates=new T.BufferAttribute(position,3).setUsage(T.DynamicDrawUsage);
  geometry.setAttribute('position',coordinates);
  geometry.setAttribute('grain',new T.BufferAttribute(grain,1));
  const material=new T.ShaderMaterial({
    transparent:true,depthWrite:false,
    uniforms:{surface:{value:0},pixels:{value:1},time:{value:0},...lighting.uniforms},
    vertexShader:SiltVertexStage,fragmentShader:SiltFragmentStage
  });
  const cloud=new T.Points(geometry,material);
  cloud.name='Suspended sediment';cloud.frustumCulled=false;cloud.visible=false;
  scene.add(cloud);
  const frame={nextBlock:0,nextSample:0};
  const center=new T.Vector3(),uniforms=material.uniforms;
  function sample({points,flow},probe,environment,ambient){
    if(probe&&environment?.every(Number.isFinite)){
      query.set(points);
      currentVelocities(probe,query,environment,flow);
    }else{
      for(let i=0;i<flow.length;i+=3){
        flow[i]=ambient[0];flow[i+1]=ambient[1];flow[i+2]=ambient[2]??0;
      }
    }
  }
  return {
    update(time,eye,surface,pixels,probe,environment,ambient){
      siltFrame(frame,time,uniforms.time.value,Number(cloud.visible),eye.x,eye.y,eye.z,
        center.x,center.y,center.z,surface,radius,blocks,frame.nextBlock,frame.nextSample);
      cloud.visible=!!frame.visible;
      if(!cloud.visible)return;
      center.copy(eye);
      const {dt}=frame;
      for(let i=0;i<position.length;i+=3){
        position[i]=siltCoordinate(position[i],velocity[i],dt,eye.x,radius,span);
        position[i+1]=siltCoordinate(position[i+1],velocity[i+1],dt,eye.y,radius,span);
        position[i+2]=siltCoordinate(position[i+2],velocity[i+2],dt,eye.z,radius,span);
      }
      coordinates.needsUpdate=true;
      for(let i=0;i<frame.samples;i++){
        sample(probes[frame.first+i],probe,environment,ambient);
      }
      uniforms.surface.value=surface;uniforms.pixels.value=pixels;uniforms.time.value=time;
    },
    dispose(){scene.remove(cloud);geometry.dispose();material.dispose();}
  };
}
