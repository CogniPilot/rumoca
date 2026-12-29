import * as T from './vendor/three.module.mjs';
import {openFmuSession} from './fmu-session.mjs';
import {actorInstance,angleNames} from './actor-instance.mjs';

export function releaseActor(root){
  const resources=new Set();
  root.traverse(node=>{
    if(!node.isMesh)return;
    resources.add(node.geometry);
    resources.add(node.material);
    if(node.skeleton)resources.add(node.skeleton);
    for(const value of Object.values(node.material))if(value?.isTexture)resources.add(value);
  });
  for(const resource of resources)resource.dispose();
}

// A separate simulation instance lets the player try a pose without moving the world actor.
export function portraitViewer(index,base,loader,canvas,signal){
  const renderer=new T.WebGLRenderer({canvas,antialias:true});
  renderer.setPixelRatio(Math.min(devicePixelRatio,2));
  const scene=new T.Scene(),camera=new T.PerspectiveCamera(34,1,.05,15);
  scene.background=new T.Color(0xc9d4d5);
  scene.add(new T.HemisphereLight(0xfff8eb,0x958979,2.3));
  const key=new T.DirectionalLight(0xffffff,2);
  key.position.set(3,5,2);
  scene.add(key);
  let generation=0,actor,previous=0,azimuth=.25,pose=1;
  const dialog=canvas.closest('dialog');
  function discard(){
    if(!actor)return;
    scene.remove(actor.visual.root);
    releaseActor(actor.visual.root);
    actor.sim.free();
    actor=undefined;
  }
  canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove=e=>{if(canvas.hasPointerCapture(e.pointerId))azimuth+=e.movementX*.012;};
  function frame(now){
    if(!dialog.open || !actor)return;
    const dt=Math.min(.06,Math.max(.001,(now-previous)/1000));
    previous=now;
    actor.sim.step(dt);
    const values=actor.sim.read_bound(actor.read);
    actor.visual.update({r:[0,0,0],q:[1,0,0,0]},values.slice(28,32),dt,values.subarray(0,28));
    const h=actor.visual.root.userData.stature;
    const width=canvas.clientWidth,height=canvas.clientHeight;
    if(canvas.width!==Math.round(width*renderer.getPixelRatio()) || canvas.height!==Math.round(height*renderer.getPixelRatio()))
      renderer.setSize(width,height,false);
    camera.aspect=width/height;camera.updateProjectionMatrix();
    const distance=h*1.98;
    camera.position.set(distance*Math.cos(azimuth),h*.61,distance*Math.sin(azimuth));
    camera.lookAt(0,h*.53,0);
    renderer.render(scene,camera);
  }
  renderer.setAnimationLoop(frame);
  function setPose(value){
    pose=value;
    actor?.sim.set_inputs(JSON.stringify([['previewPose',pose]]));
  }
  async function update(config){
    const ticket=++generation;
    const sim=await openFmuSession({index,base});
    let visual;
    try{
      sim.set_inputs(JSON.stringify([...Object.entries(config).map(([k,v])=>['appearance.'+k,v]),['previewPose',pose]]));
      sim.step(.02);
      visual=await actorInstance(sim,loader);
      if(ticket!==generation || !dialog.open){releaseActor(visual.root);sim.free();return;}
      discard();
      sim.set_inputs(JSON.stringify([['previewPose',pose]]));
      const read=sim.bind_outputs(JSON.stringify([...angleNames,'time','previewWalk','previewSit','previewHike']));
      actor={visual,sim,read};scene.add(visual.root);previous=performance.now();
    }catch(error){if(visual)releaseActor(visual.root);sim.free();throw error;}
  }
  dialog.addEventListener('close',()=>{generation++;discard();});
  const dispose=()=>{generation++;discard();renderer.setAnimationLoop(null);renderer.dispose();};
  if(signal)signal.addEventListener('abort',dispose,{once:true});
  else window.addEventListener('pagehide',dispose,{once:true});
  return {update,setPose};
}
