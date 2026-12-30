// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {buildAsset} from './training-asset.mjs';
import {renderInstances} from './render-instances.mjs';
import {lights} from './training-studio.mjs';

// Locally registered rigs use GLB bind transforms and parent-before-child
// joint offsets. A free rigid body needs only one link.
const unit=new T.Vector3(1,1,1),axes=new T.Matrix4().makeRotationX(Math.PI/2);

function articulate(template,nominal,{links:names,parents:parent,axes:hinges}){
  const directions=names.map((_,i)=>new T.Vector3(...(hinges?.[i]??[0,1,0])).normalize());
  const rest=names.map(name=>{
    const node=template.getObjectByName(name);
    node.updateMatrix();
    return node.matrix.clone();
  });
  const offset=rest.map((m,i)=>i?rest[parent[i]].clone().invert().multiply(m):m);
  const joints=names.map(()=>new T.Matrix4()),p=new T.Vector3(),q=new T.Quaternion();
  const rotation=new T.Matrix4();
  return (a,x,y)=>{
    q.set(a[4],a[5],a[6],a[3]).normalize();
    p.set(x+a[0],y+a[1],a[2]);
    joints[0].compose(p,q,unit).multiply(axes);
    for(let i=1;i<joints.length;i++){
      rotation.makeRotationAxis(directions[i],a[6+i]-nominal[6+i]);
      joints[i].multiplyMatrices(joints[parent[i]],offset[i]).multiply(rotation);
    }
    return joints;
  };
}

function cameraRig(canvas,camera,height,onChange){
  let angle,pitch,distance;
  const aim=new T.Vector3(0,0,height*.52);
  function point(){
    const r=distance*Math.cos(pitch);
    camera.position.set(Math.cos(angle)*r,Math.sin(angle)*r,distance*Math.sin(pitch)).add(aim);
    camera.lookAt(aim);
  }
  camera.up.set(0,0,1);
  canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove=e=>{
    if(!canvas.hasPointerCapture(e.pointerId))return;
    angle-=e.movementX*.007;
    pitch=T.MathUtils.clamp(pitch+e.movementY*.007,.04,1.53);
    onChange();
  };
  canvas.onwheel=e=>{
    e.preventDefault();
    distance=T.MathUtils.clamp(distance*Math.exp(e.deltaY*.001),height*.6,camera.far*.75);
    onChange();
  };
  return {
    position(x=0,y=0){aim.set(x,y,height*.52);point();},
    fit(cols,spacing){
      angle=cols===1?-.82:cols<=4?-1.32:-1.38;
      pitch=cols===1?.25:cols<=4?.60:1.08;
      const extent=cols*spacing;
      distance=cols===1?height*2.88:extent*Math.max(cols<=4?1.49:1.82,1.83/camera.aspect);
    },
  };
}

export async function create({worlds,q0,rig},mesh){
  const {links:names,height}=rig,stride=q0.length+1;
  const canvas=document.querySelector('canvas'),scene=new T.Scene();
  const camera=new T.PerspectiveCamera(44,1,.01,Math.max(220,rig.spacing*Math.ceil(Math.sqrt(worlds))*6));
  const renderer=new T.WebGLRenderer({canvas,antialias:true,alpha:false});
  renderer.setPixelRatio(Math.min(1.7,devicePixelRatio));
  renderer.shadowMap.enabled=true;
  renderer.shadowMap.type=T.PCFSoftShadowMap;
  const studio=lights(scene,renderer);
  const {scene:template}=await new GLTFLoader().loadAsync(mesh);
  const asset=await buildAsset(template,names,undefined,height);
  let actor=renderInstances(asset,worlds,scene);
  const pose=articulate(template,q0,rig);
  let count,cols,spacing,lane=0,last=null,dirty=true;
  const orbit=cameraRig(canvas,camera,height,()=>{dirty=true;});
  function view(mode,index){
    count=mode==='single'?1:mode==='all'?worlds:Math.min(worlds,16);
    cols=Math.ceil(Math.sqrt(count));
    spacing=rig.spacing;
    lane=count===1?index:0;
    orbit.fit(cols,spacing);
    studio.fit(Math.max(1,cols*spacing/4));
    dirty=true;
  }
  function resize(){
    const {clientWidth:w,clientHeight:h}=canvas;
    renderer.setSize(w,h,false);camera.aspect=w/h;camera.setViewOffset(w,h,0,Math.min(51,h*.08),w,h);
    if(cols)orbit.fit(cols,spacing);
    dirty=true;
  }
  resize();
  new ResizeObserver(resize).observe(canvas);
  const point=new T.Vector3();
  return {
    view,
    setWorlds(n){
      if(n===worlds)return;
      actor.dispose();
      worlds=n;
      actor=renderInstances(asset,worlds,scene);
      camera.far=Math.max(220,rig.spacing*Math.ceil(Math.sqrt(n))*6);
      camera.updateProjectionMatrix();
      last=null;
      dirty=true;
    },
    draw(frame=last){
      if(frame===last&&!dirty)return;
      last=frame;dirty=false;
      actor.begin();
      const scale=canvas.clientHeight*height*camera.projectionMatrix.elements[5]*.5;
      const focus=lane*stride;
      if(count===1&&frame)orbit.position(frame[focus],frame[focus+1]);
      else orbit.position();
      for(let i=0;i<count;i++){
        const k=(i+lane)*stride;
        const x=(i%cols-(cols-1)/2)*spacing,y=((Math.ceil(count/cols)-1)/2-Math.floor(i/cols))*spacing;
        const links=pose(frame?frame.subarray(k,k+stride):q0,x,y);
        point.setFromMatrixPosition(links[0]);
        actor.write(scale/camera.position.distanceTo(point),links[0],links);
      }
      actor.end();
      studio.render(camera);
    },
  };
}
