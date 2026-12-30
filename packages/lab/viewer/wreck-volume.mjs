import {harborBed} from './harbor-sites.mjs';
import * as materials from './generated/earth-materials.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import T from './vendor/three-browser.mjs';
import {loadWreckHull,hullMaterials,wreckRenderer} from './wreck-hull.mjs';
import {wreckSites,releaseWreck} from './red-sea-sites.mjs';
import {createTracers,fieldBytes,readTraces} from './wreck-volume-traces.mjs';
import {sectionLayer} from './wreck-volume-section.mjs';
import {wreckRoutes} from './generated/scene-projections.mjs';
import {cabinTour} from './wreck-tour.mjs';
import {installOrbit} from './onrt-orbit.mjs';
import {guardedFrame,showPageError} from './frame-errors.mjs';
import {mountWorkerTimingPanel} from './worker-timing-panel.mjs';

const timing=mountWorkerTimingPanel('Wreck current',{place:button=>document.querySelector('#meshLink').before(button),side:'left'});

const el=id=>document.getElementById(id);
const canvas=el('volume'),status=el('status'),focus=el('focus'),mode=el('mode');
const siteSelect=el('site'),query=new URLSearchParams(location.search);
const site=wreckSites.find(s=>s.id===query.get('wreck'))??wreckSites.find(s=>s.id==='yatush');
for(const s of wreckSites)siteSelect.add(new Option(s.name,s.id));
siteSelect.value=site.id;
const isYatush=site.id==='yatush',route=wreckRoutes[site.id],passage=route.slice(1,-1);
siteSelect.onchange=()=>{query.set('wreck',siteSelect.value);location.search=query.toString();};
document.querySelector('h1').textContent=site.name+' 3D startup flow';
document.title=site.name+' 3D flow · Rumoca Lab';
canvas.setAttribute('aria-label','Orbit '+site.name+' and inspect its currents');
el('method').textContent=(isYatush?'Hull-fitted mesh. ':'Graded harbor grid. ')+
  'Initial pressure projection for a steady inlet. Transient wake and gust development are outside this field.';
if(!isYatush)el('meshLink').href='./wreck-mesh.html?region=door&from=satil';
const scene=new T.Scene(),camera=new T.PerspectiveCamera(40,1,.035,250);
scene.background=new T.Color(0x0d2632);
camera.up.set(0,0,1);
const renderer=new T.WebGLRenderer({canvas,antialias:true});
renderer.setPixelRatio(Math.min(1.5,devicePixelRatio));
renderer.localClippingEnabled=true;
const renderWreck=wreckRenderer(renderer);
scene.add(new T.HemisphereLight(0xe1f3ff,0x6f8d91,2));
const light=new T.DirectionalLight(0xfff3de,2.4);
light.position.set(-3,-5,9);scene.add(light);
let wallMaterials=new Set();
const arrows=new T.LineSegments(new T.BufferGeometry(),new T.LineBasicMaterial({vertexColors:true}));
scene.add(arrows);
const tracers=createTracers(scene);
let paths=[],curl,extraError='';
const section=sectionLayer(scene,schedule,site.id);
const cabinHalf=new T.Vector3(2.3,2.3,1.6);
let bedMesh,routeRegion,tour,touring=false,playing=false,travel=0,domain,spinRange=[.001,1];
const doorway=new T.Vector3(...(isYatush?[-.4284,-.6427,3.4202]:[-3.6,0,3.4])),hull=new T.Vector3(0,0,site.height*.37);
const origin=()=>focus.value==='door'?doorway:hull;
// Either loop's failure stops both.
let stopped=false;
const stop=error=>{stopped=true;cancelAnimationFrame(frame);showPageError(error);};
const refreshFrame=guardedFrame(refresh,stop),animationFrame=guardedFrame(advance,stop);
let distance=site.halfLength*3.6,yaw=-1.06,pitch=.46,data,wreck,wallError='',scheduled=false,visibleCells=[];
const offset=new T.Vector3(),target=new T.Vector3();
function draw(){timing.draw(drawScene);}
function drawScene(){
  if(touring){tour.pose(camera,travel);renderWreck(scene,camera,wreck,el('transparency').valueAsNumber/100);return;}
  target.copy(origin()).add(offset);
  const r=distance*Math.cos(pitch);
  camera.position.set(r*Math.cos(yaw),r*Math.sin(yaw),distance*Math.sin(pitch)).add(target);
  camera.lookAt(target);renderWreck(scene,camera,wreck,el('transparency').valueAsNumber/100);
}
function exitTour(){
  touring=false;playing=false;el('tourControls').hidden=true;el('tour').textContent='Sub fly-through';
  camera.fov=40;camera.updateProjectionMatrix();
}
function tourUI(){
  el('travel').value=Math.round(1000*travel/tour.length);
  el('tourDistance').textContent=travel.toFixed(2)+' / '+tour.length.toFixed(2)+' m';
  el('playTour').textContent=playing?'Pause fly-through':travel>=tour.length?'Replay fly-through':'Resume fly-through';
}
function enterTour(){
  focus.value='door';mode.value='volume';touring=true;playing=true;travel=0;
  camera.fov=72;camera.updateProjectionMatrix();
  el('tour').textContent='Exit fly-through';el('tourControls').hidden=false;
  tourUI();schedule();animate();draw();
}
el('tour').onclick=()=>{if(touring){reset();schedule();}else enterTour();};
el('playTour').onclick=()=>{if(travel>=tour.length)travel=0;playing=!playing;tourUI();animate();draw();};
el('travel').oninput=()=>{travel=el('travel').valueAsNumber*tour.length/1000;playing=false;tourUI();draw();};
function reset(){exitTour();distance=focus.value==='door'?4.5:site.halfLength*3.6;yaw=-1.06;pitch=.46;offset.set(0,0,0);draw();}
installOrbit(canvas,camera,offset,()=>distance,(dx,dy)=>{
  yaw+=dx*.006;pitch=T.MathUtils.clamp(pitch+dy*.005,-1.5,1.5);
},factor=>{distance=T.MathUtils.clamp(distance*factor,.16,site.halfLength*10);},draw);
new ResizeObserver(()=>{
  const w=canvas.clientWidth,h=canvas.clientHeight;
  if(w&&h){renderer.setSize(w,h,false);camera.aspect=w/h;camera.updateProjectionMatrix();draw();}
}).observe(canvas.parentElement);

const colors=[0x56a6f0,0x51e0ba,0xf8d86a,0xff784f].map(c=>new T.Color(c));
function cellPriority(cell){
  let bits=Math.imul(cell^(cell>>>16),0x45d9f3b);
  bits=Math.imul(bits^(bits>>>16),0x45d9f3b);
  return (bits^(bits>>>16))>>>0;
}
const spinColors=[0x294683,0x997ac2,0xf4ab72,0xff574d].map(c=>new T.Color(c));
let colorQuantity='speed',rangeKey='',revision=0,speedScale=.5;
function updateSpinRange(cells){
  if(!curl||colorQuantity!=='curl')return;
  const values=[];
  for(const cell of cells)if(curl[cell]>0&&Number.isFinite(curl[cell]))values.push(curl[cell]);
  if(!values.length){spinRange=[0,0];return;}
  values.sort((a,b)=>a-b);
  spinRange=[values[Math.floor(.05*(values.length-1))],values[Math.floor(.95*(values.length-1))]];
}
function paintCell(cell,color){
  const i=cell*6,spin=colorQuantity==='curl';
  const value=spin?curl?.[cell]:Math.hypot(data[i+3],data[i+4],data[i+5])/1000;
  if(!Number.isFinite(value))return color.setHex(0x78898f);
  const ramp=spin?spinColors:colors,mix=spin?
    (spinRange[1]>spinRange[0]&&value>0?3*T.MathUtils.clamp(Math.log(value/spinRange[0])/Math.log(spinRange[1]/spinRange[0]),0,1):0):
    Math.min(3,3*value/speedScale),k=Math.min(2,Math.floor(mix));
  return color.copy(ramp[k]).lerp(ramp[k+1],mix-k);
}
const normal=new T.Vector3(),plane=new T.Plane();
function refresh(){
  scheduled=false;
  const cut=mode.value!=='volume',near=focus.value==='door';
  colorQuantity=el('quantity').value;
  el('plane').hidden=!cut;
  const angle=el('azimuth').valueAsNumber*Math.PI/180,tilt=el('elevation').valueAsNumber*Math.PI/180;
  const depth=el('depth').valueAsNumber;
  normal.set(Math.cos(tilt)*Math.sin(angle),Math.cos(tilt)*Math.cos(angle),Math.sin(tilt));
  const planeOffset=normal.dot(origin())+depth;
  plane.setComponents(-normal.x,-normal.y,-normal.z,planeOffset);
  const wallPlanes=cut?[plane]:[];
  for(const m of wallMaterials)m.clippingPlanes=wallPlanes;
  if(bedMesh)bedMesh.material.clippingPlanes=wallPlanes;
  el('azimuthValue').textContent=el('azimuth').value+'°';
  el('elevationValue').textContent=el('elevation').value+'°';
  el('depthValue').textContent=depth.toFixed(2)+' m';
  if(wreck)wreck.visible=el('wall').checked;
  if(!data){draw();return;}
  // Choose an actual solved cell in each display bin. Stable priorities avoid
  // favouring a row or refinement level in the mesh's traversal order.
  const centre=touring?routeRegion.center:doorway;
  const extent=touring?routeRegion.half:cabinHalf;
  const spacing=Number(el('density').value)*(near?.22:1);
  const representatives=new Map();
  for(let i=0;i<data.length;i+=6){
    const x=data[i]/1000,y=data[i+1]/1000,z=data[i+2]/1000;
    if(near&&(Math.abs(x-centre.x)>extent.x||Math.abs(y-centre.y)>extent.y||Math.abs(z-centre.z)>extent.z))continue;
    const side=normal.x*x+normal.y*y+normal.z*z-planeOffset;
    if(mode.value==='cut'&&side>0||mode.value==='slice'&&Math.abs(side)>Math.max(.035,.45*spacing))continue;
    const key=Math.floor((x+20)/spacing)+1024*(Math.floor((y+10)/spacing)+1024*Math.floor((z+2)/spacing));
    const previous=representatives.get(key);
    if(previous===undefined||cellPriority(i/6)<cellPriority(previous/6))representatives.set(key,i);
  }
  // Adjacent display bins can contain nearly coincident cells. Enforce a
  // physical separation across bin boundaries before building the arrows.
  const accepted=new Map();
  const ranked=[...representatives.entries()].sort((a,b)=>cellPriority(a[1]/6)-cellPriority(b[1]/6));
  for(const [key,i] of ranked){
    let close=false;
    for(let dz=-1;dz<=1&&!close;dz++)for(let dy=-1;dy<=1&&!close;dy++)for(let dx=-1;dx<=1&&!close;dx++){
      const j=accepted.get(key+dx+1024*(dy+1024*dz));
      if(j!==undefined)close=(data[i]-data[j])**2+(data[i+1]-data[j+1])**2+(data[i+2]-data[j+2])**2<(920*spacing)**2;
    }
    if(!close)accepted.set(key,i);
  }
  const slice=section.set(normal.toArray(),planeOffset,mode.value==='slice');
  const sliceMode=mode.value==='slice',sectionStatus=el('sectionStatus');
  sectionStatus.hidden=!sliceMode;
  if(sliceMode)sectionStatus.textContent=slice?.error||(!slice?'Loading fitted cell cross-section…':slice.ids.length?'Filled wet-cell cross-section':'Plane is outside the water volume');
  const scaleKey=[mode.value,near,touring,...(cut?[...normal.toArray(),planeOffset]:[])].join('/');
  if(colorQuantity==='curl'&&rangeKey!==scaleKey&&(!sliceMode||slice?.ids)){
    const cells=sliceMode?new Set(slice.ids):null;
    function* regionCells(){
      for(const cell of cells??dataCells()){
        const i=cell*6,x=data[i]/1000,y=data[i+1]/1000,z=data[i+2]/1000;
        if(near&&(Math.abs(x-centre.x)>extent.x||Math.abs(y-centre.y)>extent.y||Math.abs(z-centre.z)>extent.z))continue;
        if(!sliceMode&&cut&&normal.x*x+normal.y*y+normal.z*z>planeOffset)continue;
        yield cell;
      }
    }
    function* dataCells(){for(let i=0;i<data.length/6;i++)yield i;}
    updateSpinRange(regionCells());rangeKey=scaleKey;
  }
  const pos=[],rgb=[],color=new T.Color(),tip=new T.Vector3(),base=new T.Vector3();
  const dir=new T.Vector3(),wing=new T.Vector3(),end=new T.Vector3();
  const segment=(a,b)=>{pos.push(a.x,a.y,a.z,b.x,b.y,b.z);for(let v=0;v<2;v++)rgb.push(color.r,color.g,color.b);};
  visibleCells=[];
  for(const i of accepted.values()){
    dir.set(data[i+3],data[i+4],data[i+5]).multiplyScalar(.001);
    const speed=dir.length();
    if(!speed)continue;
    dir.divideScalar(speed);
    paintCell(i/6,color);
    const length=spacing*(.24+.52*Math.min(1,speed/speedScale));
    base.set(data[i]/1000,data[i+1]/1000,data[i+2]/1000).addScaledVector(dir,-length/2);
    tip.copy(base).addScaledVector(dir,length);
    wing.set(0,0,1);
    if(Math.abs(dir.z)>.9)wing.set(0,1,0);
    wing.cross(dir).normalize();
    segment(base,tip);
    for(const sign of [-1,1]){
      end.copy(tip).addScaledVector(dir,-.28*length).addScaledVector(wing,sign*.15*length);
      segment(tip,end);
    }
    visibleCells.push(i);
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(pos,3));
  geometry.setAttribute('color',new T.Float32BufferAttribute(rgb,3));
  arrows.geometry.dispose();arrows.geometry=geometry;
  arrows.visible=el('arrows').checked;
  const clip=cut?[plane.clone()]:[];
  if(mode.value==='slice'){
    clip[0].constant+=Math.max(.035,.45*spacing);
    const lower=plane.clone().negate();lower.constant+=Math.max(.035,.45*spacing);clip.push(lower);
  }
  const regionPlanes=[];
  if(near){
    for(const axis of ['x','y','z'])for(const sign of [-1,1]){
      const n=new T.Vector3();n[axis]=sign;
      regionPlanes.push(new T.Plane(n,extent[axis]-sign*centre[axis]));
    }
  }
  clip.push(...regionPlanes);
  section.paint(slice,[revision,colorQuantity,...spinRange].join('/'),paintCell,regionPlanes);
  const pathCount=tracers.setPaths(paths,{near,planes:clip,budget:Number(el('lineCount').value),
    paint:paintCell,showLines:el('streams').checked,showParticles:el('particles').checked});
  const spin=el('quantity').value==='curl';
  el('legendTitle').textContent=spin?'Vorticity magnitude':'Water speed';
  el('low').textContent=spin?'≤'+spinRange[0].toPrecision(2):'0';
  el('upper').textContent=spin?'≥'+spinRange[1].toPrecision(2)+' s⁻¹':'≥'+speedScale.toPrecision(2)+' m/s';el('curlNote').hidden=!spin;
  el('ramp').classList.toggle('spin',spin);
  status.textContent=(data.length/6).toLocaleString('en-US')+' solved cells · '+visibleCells.length.toLocaleString('en-US')+' arrows available · '+pathCount+' flow paths.'+wallError+extraError;
  animate();
  draw();
}
function schedule(){if(!scheduled&&!stopped){scheduled=true;requestAnimationFrame(refreshFrame);}}
let frame=0,last=0;
function animate(){
  if(stopped||frame||document.hidden||!(touring&&playing)&&!(el('particles').checked&&paths.length))return;
  frame=requestAnimationFrame(animationFrame);
}
function advance(now){
  frame=0;
  if(now-last>=32){
    const seconds=last?Math.min(.15,(now-last)*.001):0;last=now;
    const moving=touring&&playing;
    if(moving){travel=Math.min(tour.length,travel+seconds*.30);if(travel>=tour.length)playing=false;tourUI();}
    if(tracers.update(seconds*Number(el('rate').value))||moving)draw();
  }
  animate();
}
document.addEventListener('visibilitychange',()=>{last=0;animate();});
for(const id of ['quantity','arrows','streams','particles','mode','density','lineCount','azimuth','elevation','depth'])el(id).oninput=schedule;
el('mode').addEventListener('change',()=>{if(touring)reset();});
el('transparency').oninput=()=>{
  const value=el('transparency').valueAsNumber;el('opacityValue').textContent=value+'%';
  draw();
};
el('bed').onchange=()=>{if(bedMesh)bedMesh.visible=el('bed').checked;draw();};
el('wall').onchange=()=>{if(wreck)wreck.visible=el('wall').checked;draw();};
el('reset').onclick=reset;
focus.onchange=()=>{
  const near=focus.value==='door';
  mode.value=near?'cut':'volume';el('depth').value=near?'.4':'0';
  el('azimuth').value='0';el('elevation').value='90';reset();schedule();
};
const raycaster=new T.Raycaster();
let start;
canvas.addEventListener('pointerdown',e=>{start=[e.clientX,e.clientY];});
canvas.addEventListener('pointerup',e=>{
  if(!arrows.visible||!data||!start||e.button!==0||Math.hypot(e.clientX-start[0],e.clientY-start[1])>4)return;
  const bounds=canvas.getBoundingClientRect();
  raycaster.setFromCamera({x:2*(e.clientX-bounds.left)/bounds.width-1,y:1-2*(e.clientY-bounds.top)/bounds.height},camera);
  raycaster.params.Line.threshold=Math.max(.005,distance/bounds.height*4);
  const hit=raycaster.intersectObject(arrows)[0];
  if(!hit)return;
  const i=visibleCells[Math.floor(hit.index/6)],v=Array.from(data.slice(i+3,i+6),n=>n/1000);
  el('probe').textContent='Cell '+(i/6+1)+' · '+Math.hypot(...v).toFixed(3)+' m/s · E '+v[0].toFixed(3)+' · N '+v[1].toFixed(3)+' · Up '+v[2].toFixed(3)+' m/s · |curl| '+(Number.isFinite(curl?.[i/6])?curl[i/6].toFixed(3)+' s⁻¹':'unavailable');
});
async function loadVolume(){
  const json=async url=>{const r=await fetch(url);if(!r.ok)throw Error('Unavailable '+url);return r.json();};
  const [unpacked,metadata,bake]=await Promise.all([fieldBytes(site.id+'-velocity.i16.gz'),
    json('./assets/wreck-flow/mesh-inspection/'+site.id+'-domain.json'),
    json('./assets/wreck-flow/mesh-inspection/'+site.id+'-game.json')]);
  domain=metadata;tour=cabinTour(route);
  const [east,north,up]=bake.incident;
  el('speed').value=Math.hypot(east,north,up);
  el('bearing').value=(360+Math.atan2(east,north)*180/Math.PI)%360;
  el('speed').oninput();
  applied=el('speedValue').textContent+' toward '+el('bearingValue').textContent;
  currentStatus.textContent='Showing the baked game current at '+applied+'.';
  const bounds=new T.Box3().setFromPoints(route.map(p=>new T.Vector3(...p))).expandByScalar(.85);
  routeRegion={center:bounds.getCenter(new T.Vector3()),half:bounds.getSize(new T.Vector3()).multiplyScalar(.5)};
  el('tour').disabled=false;
  if(unpacked.byteLength!==domain.cells*12)throw Error('Incomplete wreck velocity volume.');
  data=new Int16Array(unpacked);if(query.get("tour")==="cabin")enterTour();schedule();
  const layers=await Promise.allSettled([
    fieldBytes(site.id+'-bed.f32.gz').then(b=>{
      const g=new T.BufferGeometry();g.setAttribute('position',new T.BufferAttribute(new Float32Array(b),3));
      g.computeVertexNormals();
      const offset=new T.Vector3(site.east,site.north,harborBed.height(site.east,site.north)-site.burial);
      bedMesh=new T.Mesh(g,wreckSeabedMaterial(T,schedule,materials,offset));
      bedMesh.visible=el('bed').checked;scene.add(bedMesh);schedule();
    }),
    fieldBytes(site.id+'-streamlines.bin.gz').then(b=>{paths=readTraces(b,data,passage);schedule();}),
    fieldBytes(site.id+'-curl.f32.gz').then(b=>{
      if(b.byteLength!==4*data.length/6)throw Error('Incomplete vorticity field.');
      curl=new Float32Array(b);el('quantity').options[1].disabled=false;if(query.get('color')==='curl')el('quantity').value='curl';schedule();
    }),
  ]);
  extraError=layers.filter(layer=>layer.status==='rejected').map(layer=>' '+layer.reason.message).join('');
  schedule();
}
const compute=el('compute'),progress=el('progress'),currentStatus=el('computeStatus');
let currentWorker,applied='the recorded current';
for(const id of ['speed','bearing'])el(id).oninput=()=>{
  el('speedValue').textContent=el('speed').valueAsNumber.toFixed(3)+' m/s';
  el('bearingValue').textContent=el('bearing').value+'° true';
};
compute.onclick=()=>{
  const started=performance.now(),speed=el('speed').valueAsNumber,bearing=el('bearing').valueAsNumber;
  compute.disabled=true;progress.hidden=false;progress.removeAttribute('value');
  currentStatus.textContent='Preparing flow for '+site.name+'…';
  function fail(message){
    currentWorker?.terminate();currentWorker=null;compute.disabled=false;progress.hidden=true;
    currentStatus.textContent='Recompute failed. '+message+' Showing '+applied+'.';
  }
  try{
    currentWorker??=createProfiledWorker(new URL('./wreck-current-worker.mjs',import.meta.url),"Wreck current");
    currentWorker.onerror=e=>fail(e.message);
    currentWorker.onmessage=({data:result})=>{
      if(result.error){fail(result.error);return;}
      if(result.stage){progress.value=result.percent;currentStatus.textContent=result.stage;return;}
      try{
        if(result.V.length!==domain.cells*3||result.curl.length!==domain.cells)throw Error('Incomplete field');
        const next=new Float32Array(data);
        for(let c=0;c<domain.cells;c++)for(let d=0;d<3;d++)next[6*c+3+d]=1000*result.V[3*c+d];
        const nextPaths=readTraces(result.traces,next,passage);
        data=next;paths=nextPaths;curl=result.curl;rangeKey='';revision++;speedScale=Math.max(.05,speed*2.25);
        el('quantity').options[1].disabled=false;el('probe').textContent='Click or tap an arrow to read its east, north and up velocity.';
        applied=speed.toFixed(2)+' m/s toward '+bearing+'° true';
        refresh();progress.value=100;
        currentStatus.textContent='Showing '+applied+'. Recomputed in '+((performance.now()-started)/1000).toFixed(1)+' s.';
        compute.disabled=false;
      }catch(error){fail(error.message);}
    };
    currentWorker.postMessage({site:site.id,speed,bearing});
  }catch(error){fail(error.message);}
};
window.addEventListener('pagehide',()=>{currentWorker?.terminate();currentWorker=null;compute.disabled=!data;progress.hidden=true;});
let hullRequest=0;
async function showHull(){
  const request=++hullRequest;
  try{
    const next=await loadWreckHull(site.id,el('hullSurface').value);
    if(request!==hullRequest){releaseWreck(next);return;}
    if(wreck){scene.remove(wreck);releaseWreck(wreck);}
    wreck=next;wallMaterials=hullMaterials(wreck);
    wreck.visible=el('wall').checked;scene.add(wreck);wallError='';schedule();
  }catch(error){
    if(request===hullRequest){wallError=' Hull surface unavailable. '+error.message;schedule();}
  }
}
el('hullSurface').onchange=showHull;
if(query.get('focus')==='door'){focus.value='door';focus.onchange();}
if(query.get('view')==='cut'){mode.value='cut';el('azimuth').value='0';el('elevation').value='0';el('depth').value='-1.75';}
if(query.get('view')==='slice'){mode.value='slice';el('depth').value='0';el('streams').checked=false;el('particles').checked=false;}
void showHull();
loadVolume().then(()=>{compute.disabled=!data;}).catch(error=>{
  status.dataset.error='true';status.textContent=error.message;
});
