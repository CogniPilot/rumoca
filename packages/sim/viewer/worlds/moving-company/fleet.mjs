// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {guardedFrame} from '../../frame-errors.mjs';
import {renderInstances} from '../../render-instances.mjs';
import {variation,title} from './variations.mjs';
import {tileFloor} from './floor.mjs';
import {lightStudio} from './surfaces.mjs';
import {coat,finishSpec,robotFinish} from './finishes.mjs';
import {cartons} from './carton.mjs';

const columns=64, pitchX=11, pitchZ=10;
function cellsFor(layout,count) {
  return Array.from({length:count},(_,id)=>{
    const data=variation(layout,id,columns);
    const [a,b,c,d]=data.bounds;
    const cx=(id%columns-(columns-1)/2)*pitchX;
    const cz=(Math.floor(id/columns)-(Math.ceil(count/columns)-1)/2)*pitchZ;
    const x=cx-(a+c)/2, z=cz+(b+d)/2;
    return {id,cx,cz,x,z,data,pose:new T.Matrix4().makeTranslation(x+data.approach[0],0,z)};
  });
}

function scenery(scene,cells,stock) {
  const board=new T.MeshStandardMaterial({color:0xf6f6f5,roughness:.56,envMapIntensity:.43});
  coat(board,stock);
  const chunks=new Map(), matrix=new T.Matrix4();
  for (const cell of cells) {
    const key=Math.floor(cell.id%columns/8)+Math.floor(cell.id/columns/8)*columns;
    if(!chunks.has(key))chunks.set(key,[]);
    chunks.get(key).push(cell);
  }
  const parcels=cartons(scene,stock,cells.length);
  for (const chunk of chunks.values()) {
    const count=chunk.reduce((n,c)=>n+c.data.solids.length,0);
    const geo=new T.BoxGeometry();
    const spec=new T.InstancedBufferAttribute(new Float32Array(4*count),4);
    geo.setAttribute('finishRow',spec);
    const stairs=new T.InstancedMesh(geo,board,count);
    stairs.castShadow=stairs.receiveShadow=true;
    stairs.layers.enable(1);
    let i=0;
    for (const {data,x,z} of chunk) {
      for (const [j,[a,b,h,dx,dy,dz]] of data.solids.entries()) {
        spec.setXYZW(i,...finishSpec(stock,data,j));
        stairs.setMatrixAt(i++,matrix.makeScale(2*dx,2*dz,2*dy).setPosition(x+a,h,z-b));
      }
      parcels.add(data,x,z);
    }
    scene.add(stairs);
  }
}

function shadows(renderer,sun,center,distance,aspect) {
  const radius=Math.min(540,Math.max(6,distance*Math.max(.88,aspect*.52)));
  const step=radius/1024;
  sun.target.position.copy(center).divideScalar(step).round().multiplyScalar(step);
  sun.position.set(-.6,1,-.49).normalize().multiplyScalar(2*radius).add(sun.target.position);
  Object.assign(sun.shadow.camera,{left:-radius,right:radius,bottom:-radius,top:radius,near:.1,far:4*radius});
  sun.shadow.camera.updateProjectionMatrix();
  sun.shadow.normalBias=Math.min(.02,.002+step*.7);
  sun.shadow.bias=-.00012;
  renderer.shadowMap.needsUpdate=true;
}

export function fleet({scene,renderer,camera,layout,canvas,stock,asset,optional,count,params}) {
  const cells=cellsFor(layout,count);
  const robots=renderInstances(asset,count,scene,{articulated:false,optional,castShadow:false,
    finish:material=>robotFinish(material,stock.enamel)});
  const reflected=renderInstances(asset,count,scene,{articulated:false,optional,layer:1,firstLevel:1});
  const sun=lightStudio(scene,renderer,true);
  scenery(scene,cells,stock);
  const draw=tileFloor(scene,renderer,cells[0].data,sun,stock,[pitchX,pitchZ]);
  scene.background=new T.Color(0xf6f8fb);
  camera.far=5000;
  camera.near=.16;
  const center=new T.Vector3();
  const frustum=new T.Frustum(), sphere=new T.Sphere(new T.Vector3(),7);
  const matrix=new T.Matrix4();
  let yaw=-.2,pitch=1,distance,scheduled=false;
  let selection=cells[Number(params.get('lane')??2080)]??cells[0];
  function render() {
    scheduled=false;
    camera.position.setFromSphericalCoords(distance,Math.PI/2-pitch,yaw).add(center);
    camera.lookAt(center);
    camera.updateMatrixWorld();
    frustum.setFromProjectionMatrix(matrix.multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse));
    const scale=canvas.height*.87*camera.projectionMatrix.elements[5];
    robots.begin();
    reflected.begin();
    let visible=0;
    for (const {cx,cz,pose} of cells) {
      sphere.center.set(cx,1,cz);
      if(!frustum.intersectsSphere(sphere))continue;
      const depth=sphere.center.setFromMatrixPosition(pose).setY(.87).applyMatrix4(camera.matrixWorldInverse).z;
      if(depth>=0)continue;
      robots.write(-scale/depth,pose);
      reflected.write(-scale/depth*.64,pose);
      visible++;
    }
    canvas.dataset.lod=robots.end().join(',');
    canvas.dataset.secondary=reflected.end().join(',');
    canvas.dataset.worlds=String(visible);
    shadows(renderer,sun,center,distance,camera.aspect);
    draw(camera);
  }
  const renderFrame=guardedFrame(render);
  function enqueue(){
    if(!scheduled)requestAnimationFrame(renderFrame);
    scheduled=true;
  }
  const nav=document.querySelector('nav');
  nav.replaceChildren();
  function button(id,label,action){
    const b=document.createElement('button');
    b.id=id;
    b.textContent=label;
    b.onclick=action;
    nav.appendChild(b);
  }
  function choose(id){
    for(const b of nav.children)b.setAttribute('aria-pressed',String(b.id===id));
    if(id==='all'){
      center.set(0,0,0);
      pitch=1.13;
      yaw=-.10;
      const w=columns*pitchX,h=Math.ceil(count/columns)*pitchZ;
      distance=Math.max((w+.1*h)/camera.aspect,h+.1*w)*1.78+.25*h;
    }else{
      const {cx,cz,x,z,data}=selection;
      const robot=id==='inspect';
      pitch=robot?.19:.6;
      yaw=robot?1.01:-.56;
      distance=robot?4.2:41;
      center.set(robot?x+data.approach[0]:cx,.84,robot?z:cz);
    }
    render();
  }
  button('all','All '+count.toLocaleString('en-US'),()=>choose('all'));
  button('group','Group',()=>choose('group'));
  button('inspect','Robot',()=>choose('inspect'));
  button('one','Single world',()=>{
    params.set('view','overview');
    params.set('lane',String(selection.id));
    location.search=params;
  });
  const heading=document.querySelector('header span');
  heading.textContent='Moving Company · '+count.toLocaleString('en-US')+' worlds · Preview';
  document.querySelector('#measures').hidden=true;
  document.querySelector('#hide').onclick=()=>document.body.classList.toggle('clean');
  document.querySelector('#fullscreen').onclick=()=>document.fullscreenElement ? document.exitFullscreen() : document.documentElement.requestFullscreen();
  window.onkeydown=e=>{
    if(e.key==='h') document.querySelector('#hide').click();
    if(e.key==='f') document.querySelector('#fullscreen').click();
    if(e.key==='Escape')choose('all');
  };
  const ray=new T.Raycaster(), ground=new T.Plane(new T.Vector3(0,1,0),0);
  function point(e) {
    ray.setFromCamera(new T.Vector2(2*e.clientX/canvas.clientWidth-1,1-2*e.clientY/canvas.clientHeight),camera);
    return ray.ray.intersectPlane(ground,new T.Vector3());
  }
  canvas.onwheel=e=>{
    e.preventDefault();
    const hit=point(e);
    const next=Math.max(1.25,Math.min(4000,distance*Math.exp(.001*e.deltaY)));
    if(hit&&distance>13&&hit.distanceTo(center)<2*distance)center.lerp(hit,1-next/distance);
    distance=next;
    enqueue();
  };
  canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove=e=>{
    if (!canvas.hasPointerCapture(e.pointerId)) return;
    if (e.buttons===2||e.shiftKey) {
      center.x-=(Math.cos(yaw)*e.movementX +Math.sin(yaw)*e.movementY)*distance/canvas.clientHeight;
      center.z-=(Math.cos(yaw)*e.movementY -Math.sin(yaw)*e.movementX)*distance/canvas.clientHeight;
    } else {
      yaw-=e.movementX*.006;
      pitch=Math.min(1.56,Math.max(.06,pitch+e.movementY*.005));
    }
    enqueue();
  };
  canvas.oncontextmenu=e=>e.preventDefault();
  canvas.ondblclick=e=>{
    const p=point(e);
    if(!p)return;
    const col=Math.floor(p.x/pitchX+columns/2);
    const row=Math.floor(p.z/pitchZ+Math.ceil(count/columns)/2);
    if(col<0 || col>=columns || !cells[col+row*columns])return;
    selection=cells[col+row*columns];
    heading.textContent='World '+(selection.id+1)+' · '+title(selection.data)+' · '+selection.data.n+' steps';
    choose('group');
  };
  function size(){
    renderer.setPixelRatio(Math.min(1.5,Math.max(1.2,devicePixelRatio)));
    renderer.setSize(canvas.clientWidth,canvas.clientHeight,false);
    camera.aspect=canvas.clientWidth/canvas.clientHeight;
    camera.updateProjectionMatrix();
  }
  size();
  window.addEventListener('resize',()=>{size();enqueue()});
  choose(['group','inspect'].includes(params.get('view'))?params.get('view'):'all');
}
