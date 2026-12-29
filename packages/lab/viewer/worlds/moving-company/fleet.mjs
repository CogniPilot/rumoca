// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {guardedFrame} from '../../frame-errors.mjs';
import {renderInstances} from '../../render-instances.mjs';
import {count,grid,variation,title} from './variations.mjs';
import {tileFloor} from './floor.mjs';
import {lightStudio} from './surfaces.mjs';
import {coat,robotFinish,tread} from './finishes.mjs';
import {cartons} from './carton.mjs';
import {Cell,Pick,Lens,Orbit,Viewport,FleetView} from '../../generated/moving-materials.mjs';

function cellsFor(layout) {
  return Array.from({length:count},(_,id)=>{
    const data=variation(layout,id);
    const [west,south,east,north]=data.bounds;
    const cell=Cell({...grid,id,west,south,east,north,approachE:data.approach[0]});
    return {id,...cell,data,pose:new T.Matrix4().makeTranslation(cell.robotX,0,cell.z)};
  });
}

function scenery(scene,cells,stock) {
  const board=new T.MeshStandardMaterial({color:0xf6f6f5,roughness:.56,envMapIntensity:.43});
  coat(board,stock);
  const chunks=new Map(), matrix=new T.Matrix4();
  for (const cell of cells) {
    const key=cell.chunk;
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
      for (const [j,[a,b,h]] of data.solids.entries()) {
        const {width,height,depth,finishRow}=tread(stock,data,j);
        spec.setXYZW(i,...finishRow);
        stairs.setMatrixAt(i++,matrix.makeScale(width,height,depth).setPosition(x+a,h,z-b));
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

export function fleet({scene,renderer,camera,layout,canvas,stock,asset,optional,params}) {
  const cells=cellsFor(layout);
  const robots=renderInstances(asset,count,scene,{articulated:false,optional,castShadow:false,
    finish:material=>robotFinish(material,stock.enamel)});
  const reflected=renderInstances(asset,count,scene,{articulated:false,optional,layer:1,firstLevel:1});
  const sun=lightStudio(scene,renderer,true);
  scenery(scene,cells,stock);
  const draw=tileFloor(scene,renderer,cells[0].data,sun,stock,[grid.pitchX,grid.pitchZ]);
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
    const {radius,polar}=Lens({distance,pitch,aspect:camera.aspect,batch:1});
    camera.position.setFromSphericalCoords(radius,polar,yaw).add(center);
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
    const {cx,cz,robotX,z}=selection;
    const view=FleetView({allCells:Number(id==='all'),inspect:Number(id==='inspect'),centerX:cx,centerZ:cz,
      robotX,robotZ:z,width:grid.width,depth:grid.depth,aspect:camera.aspect});
    center.set(view.x,view.y,view.z);
    ({yaw,pitch,distance}=view);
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
  const orbit=(dx,dy,wheel,pan=0,hitRange=0)=>Orbit({dx,dy,wheel,distance,yaw,pitch,pan,batch:1,
    viewportHeight:canvas.clientHeight,hitRange});
  canvas.onwheel=e=>{
    e.preventDefault();
    const hit=point(e), change=orbit(0,0,e.deltaY,0,hit?.distanceTo(center));
    if(hit)center.lerp(hit,change.focus);
    distance=change.nextDistance;
    enqueue();
  };
  canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove=e=>{
    if(!canvas.hasPointerCapture(e.pointerId))return;
    const change=orbit(e.movementX,e.movementY,0,Number(e.buttons===2||e.shiftKey));
    center.x+=change.shiftX;
    center.z+=change.shiftZ;
    yaw=change.nextYaw;
    pitch=change.nextPitch;
    enqueue();
  };
  canvas.oncontextmenu=e=>e.preventDefault();
  canvas.ondblclick=e=>{
    const p=point(e);
    if(!p)return;
    const {id}=Pick({...grid,count,x:p.x,z:p.z});
    if(!cells[id])return;
    selection=cells[id];
    heading.textContent='World '+(selection.id+1)+' · '+title(selection.data)+' · '+selection.data.n+' steps';
    choose('group');
  };
  function size(){
    const width=canvas.clientWidth,height=canvas.clientHeight;
    const view=Viewport({width,height,pixelRatio:devicePixelRatio,batch:1,inset:0,header:0,footer:0});
    renderer.setPixelRatio(view.ratio);
    renderer.setSize(width,height,false);
    camera.aspect=view.aspect;
    camera.updateProjectionMatrix();
  }
  size();
  window.addEventListener('resize',()=>{size();enqueue()});
  choose(['group','inspect'].includes(params.get('view'))?params.get('view'):'all');
}
