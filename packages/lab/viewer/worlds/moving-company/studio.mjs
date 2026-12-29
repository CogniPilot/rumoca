// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {loadModel} from '../../library-model.mjs';
import {modelAssetUrl} from '../../worlds.mjs';
import {buildRoom} from './room.mjs';
import {Overview,Robot,Stairs,Head,Hand,Lift,Grip,Handle,Box,Lens,Orbit,Viewport}
  from '../../generated/moving-materials.mjs';
import {count,variation,title} from './variations.mjs';
import {paper} from './printing.mjs';

const canvas = document.querySelector('canvas');
const status = document.querySelector('output');
const params = new URLSearchParams(location.search);
document.body.classList.toggle('clean', params.get('clean') === '1');

const views={overview:Overview,robot:Robot,stairs:Stairs,head:Head,hand:Hand,lift:Lift,grip:Grip,handle:Handle,box:Box};

function bindControls(renderer,camera,layout,room,draw,replay) {
  const [approachE,approachN]=layout.approach,[pickupE,pickupN]=layout.pickup;
  const [west,south,east,north]=layout.bounds;
  const lens={approachE,approachN,pickupE,pickupN,west,south,east,north,turns:layout.turns,
    height:layout.cartonSize[2],heading:layout.yaw,...room.parcel.position};
  const buttons=[...document.querySelectorAll('[data-view]')], target=new T.Vector3();
  let distance,yaw,pitch;
  function update() {
    const {radius,polar}=Lens({distance,pitch,aspect:camera.aspect,batch:0});
    camera.position.setFromSphericalCoords(radius,polar,yaw).add(target);
    camera.lookAt(target);
    draw();
  }
  function choose(name) {
    const view=views[name](lens);
    target.set(view.x,view.y,view.z);
    ({yaw,pitch,distance}=view);
    for(const b of buttons)b.setAttribute('aria-pressed',String(b.dataset.view===name));
    update();
  }
  function size() {
    const width=canvas.clientWidth,height=canvas.clientHeight;
    const view=Viewport({width,height,pixelRatio:window.devicePixelRatio,batch:0,
      inset:Number(replay&&!document.body.classList.contains('clean')),
      header:document.querySelector('header').getBoundingClientRect().bottom,
      footer:document.querySelector('nav').getBoundingClientRect().top});
    renderer.setPixelRatio(view.ratio);
    renderer.setSize(width,height,false);
    camera.aspect=view.aspect;
    if(replay)camera.setViewOffset(width,height,0,view.offset,width,height);
    camera.updateProjectionMatrix();
  }
  size();
  choose(Object.hasOwn(views,params.get('view'))?params.get('view'):'overview');
  window.addEventListener('resize',()=>{size();update();});
  for(const b of buttons)b.onclick=()=>choose(b.dataset.view);
  const orbit=(dx,dy,wheel)=>Orbit({dx,dy,wheel,distance,yaw,pitch,pan:0,batch:0,
    viewportHeight:canvas.clientHeight,hitRange:0});
  canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove=e=>{
    if(!canvas.hasPointerCapture(e.pointerId))return;
    ({nextYaw:yaw,nextPitch:pitch}=orbit(e.movementX,e.movementY,0));
    update();
  };
  canvas.onwheel=e=>{e.preventDefault();distance=orbit(0,0,e.deltaY).nextDistance;update();};
  function hide() {
    document.body.classList.toggle('clean');
    if(replay){size();update();}
  }
  const fullscreen=()=>document.fullscreenElement?document.exitFullscreen():document.documentElement.requestFullscreen();
  document.querySelector('#hide').onclick=canvas.ondblclick=hide;
  document.querySelector('#fullscreen').onclick=fullscreen;
  const measures=document.querySelector('#measures');
  measures.onclick=()=>{
    const box=document.querySelector('#dimensions');
    box.hidden=!box.hidden;
    measures.setAttribute('aria-pressed',String(!box.hidden));
    box.textContent=layout.steps.length+' steps · '+room.first.riseMm+' mm rise · '+room.first.runMm+' mm tread · '+layout.cartonMass+' kg carton';
  };
  window.onkeydown=e=>{
    if(e.ctrlKey||e.metaKey||e.altKey||e.repeat)return;
    const key=e.key.toLowerCase();
    if(key==='h')hide();
    if(key==='f')fullscreen();
    if(key==='d')measures.click();
    buttons[Number(key)-1]?.click();
  };
}

async function openStudio() {
  const renderer=new T.WebGLRenderer({canvas,antialias:false,alpha:false});
  renderer.shadowMap.enabled=true;
  const camera=new T.PerspectiveCamera(34,1,.025,120);
  const scene=new T.Scene();
  const address=modelAssetUrl('Entities.AgibotA3Ultra.Plant','A3Training.glb');
  const course=fetch('./moving-company.json').then(r=>r.json());
  const [layout,robot,stock]=await Promise.all([course,loadModel(address),course.then(data=>paper(data.cartonSizes,params.get('style')!=='white'))]);
  const optional=params.get('agibotWristCameras')==='1';
  const asset=robot.scene;
  if(['all','group','inspect'].includes(params.get('view'))){
    const {fleet}=await import('./fleet.mjs');
    fleet({scene,renderer,camera,layout,canvas,stock,asset,optional,params});
  }else{
    const replay=params.get('view')==='lift';
    const index=replay?0:Number(params.get('lane'));
    const lane=Number.isInteger(index)&&index>=0&&index<count?index:0;
    const data=variation(layout,lane);
    const room=buildRoom(scene,renderer,data,asset,stock,optional);
    const nav=document.querySelector('nav');
    const b=document.createElement('button');
    b.textContent='All '+count.toLocaleString('en-US');
    b.id='all';
    b.onclick=()=>{params.set('view','all');location.search=params};
    nav.prepend(b);
    document.querySelector('header span').textContent='Moving Company · '+title(data)+' · '+data.n+' steps';
    const draw=()=>room.draw(camera);
    if(replay){
      asset.visible=false;
      const {liftReplay}=await import('./lift-replay.mjs');
      await liftReplay({nav,scene,renderer,room,draw});
    }
    bindControls(renderer,camera,data,room,draw,replay);
  }
  status.hidden=true;
}
openStudio().catch(error=>{
  document.body.classList.remove('clean');
  status.textContent='Could not open the scene. '+error.message;
  console.error(error);
});
