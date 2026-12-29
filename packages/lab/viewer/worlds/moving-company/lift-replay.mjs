// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {guardedFrame} from '../../frame-errors.mjs';

// Read the exported ECS samples directly. Each capsule position is in ENU metres.
export function liftSamples(text) {
  const [header,...body]=text.trim().split(/\r?\n/);
  const names=header.replaceAll('"','').split(',');
  const probes=Array.from({length:24},(_,i)=>'hands['+(1+Math.floor(i/3))+'].position['+(1+i%3)+']');
  const columns=['time','height','supported',...probes].map(key=>names.indexOf(key));
  if(columns.includes(-1))throw Error('Missing contact measurements in the lift recording.');
  const samples=[];
  for(const line of body){
    const cells=line.split(',');
    const row=columns.map(i=>cells[i]?.trim()?Number(cells[i]):NaN);
    if(!row.every(Number.isFinite)||row[0]<(samples.at(-1)?.[0]??0))throw Error('Invalid lift recording.');
    if(row[0]===samples.at(-1)?.[0])samples.pop();
    samples.push(row);
  }
  if(samples[0]?.[0]!==0||samples.at(-1)[0]<1)throw Error('Incomplete lift recording.');
  return samples;
}

function probes(scene){
  const shape=new T.CapsuleGeometry(.007,.02,6,12);
  shape.rotateX(Math.PI/2);
  const material=new T.MeshStandardMaterial({color:0xff832e,roughness:.4});
  const dots=new T.InstancedMesh(shape,material,8);
  dots.layers.enable(1);
  dots.castShadow=true;
  dots.frustumCulled=false;
  scene.add(dots);
  const pose=new T.Matrix4();
  return row=>{
    for(let i=0;i<8;i++){
      const j=3+3*i;
      dots.setMatrixAt(i,pose.makeTranslation(row[j],row[j+2],-row[j+1]));
    }
    dots.instanceMatrix.needsUpdate=true;
  };
}

function playback(nav){
  document.querySelector('header span').textContent='10 kg carton · Contact replay';
  nav.classList.add('lift-controls');
  nav.setAttribute('aria-label','Recorded contact test');
  nav.innerHTML=`
    <div class="lift-row"><strong>Prescribed fingertips</strong><span>Physics replay · No policy</span></div>
    <div class="lift-metrics"><span>Time <b></b></span><span>Lift <b></b></span><span>Support <b></b></span></div>
    <div class="lift-row"><button id="play-lift">Pause</button>
      <input type="range" min="0" max="1" step="0.0005" value="0" aria-label="Simulation time">
      <select aria-label="Playback speed"><option value="0.25">¼×</option><option value="0.5">½×</option><option value="1">1×</option></select>
    </div>
    <div class="lift-row"><button data-view="lift">Carton</button><button data-view="grip">Handhold</button>
      <a href="./moving-company.html?view=group">World preview ↗</a></div>`;
  return {toggle:nav.querySelector('#play-lift'),slider:nav.querySelector('input'),
    speed:nav.querySelector('select'),metrics:nav.querySelectorAll('b')};
}

export async function liftReplay({nav,scene,renderer,room,draw}){
  const response=await fetch(new URL('./lift.csv',import.meta.url));
  if(!response.ok)throw Error('The recorded contact test is unavailable.');
  const rows=liftSamples(await response.text());
  const {toggle,slider,speed,metrics}=playback(nav);
  const {mesh,i}=room.parcel;
  const pose=new T.Matrix4();
  mesh.getMatrixAt(i,pose);
  const y0=pose.elements[13],move=probes(scene);
  const update=time=>{
    let lo=0,hi=rows.length;
    while(hi-lo>1){
      const m=Math.floor((hi+lo)/2);
      if(rows[m][0]<=time)lo=m;
      else hi=m;
    }
    const row=rows[lo];
    pose.elements[13]=y0+row[1];
    mesh.setMatrixAt(i,pose);
    mesh.instanceMatrix.needsUpdate=true;
    mesh.boundingSphere=null;
    room.shade.value=Math.exp(-Math.max(0,row[1])*50);
    move(row);
    renderer.shadowMap.needsUpdate=true;
    slider.value=row[0];
    metrics[0].textContent=row[0].toFixed(3)+' s';
    metrics[1].textContent=(1000*row[1]).toFixed(1)+' mm';
    metrics[2].textContent=row[2].toFixed(2)+' N';
    draw();
  };
  let frame,previous,elapsed=0;
  function tick(now){
    if(previous!==undefined)elapsed+=Math.min(100,now-previous)*.001*Number(speed.value);
    previous=now;
    update(Math.min(1,elapsed));
    if(elapsed>=1)pause();
    else frame=requestAnimationFrame(tickFrame);
  }
  const tickFrame=guardedFrame(tick);
  function pause(){
    cancelAnimationFrame(frame);
    frame=previous=undefined;
    toggle.textContent=elapsed>=1?'Replay':'Play';
  }
  function play(){
    if(elapsed>=1)elapsed=0;
    toggle.textContent='Pause';
    frame=requestAnimationFrame(tickFrame);
  }
  toggle.onclick=()=>frame===undefined?play():pause();
  slider.oninput=()=>{elapsed=Number(slider.value);pause();update(elapsed);};
  play();
}
