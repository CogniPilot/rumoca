// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {loadModel} from '../../library-model.mjs';
import {modelAssetUrl} from '../../worlds.mjs';
import {buildRoom} from './room.mjs';
import {controls} from './controls.mjs';
import {variation,title} from './variations.mjs';
import {paper} from './printing.mjs';

const canvas = document.querySelector('canvas');
const status = document.querySelector('output');
const params = new URLSearchParams(location.search);
document.body.classList.toggle('clean', params.get('clean') === '1');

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
  const count=4096;
  if(['all','group','inspect'].includes(params.get('view'))){
    const {fleet}=await import('./fleet.mjs');
    fleet({scene,renderer,camera,layout,canvas,stock,asset,optional,count,params});
  }else{
    const replay=params.get('view')==='lift';
    const index=replay?0:Number(params.get('lane'));
    const lane=Number.isInteger(index)&&index>=0&&index<count?index:0;
    const data=variation(layout,lane);
    const room=buildRoom(scene,renderer,data,asset,stock,optional);
    const nav=document.querySelector('nav');
    const b=document.createElement('button');
    b.textContent='All 4,096';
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
    controls(camera,canvas,data,params,draw,()=>{
      renderer.setPixelRatio(Math.min(2,Math.max(1.5,window.devicePixelRatio)));
      renderer.setSize(canvas.clientWidth,canvas.clientHeight,false);
    });
  }
  status.hidden=true;
}
openStudio().catch(error=>{
  document.body.classList.remove('clean');
  status.textContent='Could not open the scene. '+error.message;
  console.error(error);
});
