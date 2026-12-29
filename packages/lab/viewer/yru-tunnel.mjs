import T from './vendor/three-browser.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {loadInstance} from './fmi3/instance.mjs';
import {createPaperView} from './yru-paper.mjs';
import {installTunnelControls} from './yru-tunnel-controls.mjs';
import {installTwistVanes} from './yru-vanes.mjs';
import {roomView} from './yru-room.mjs';
import {installOrbit} from './onrt-orbit.mjs';
import {createAerodynamicsView,createAerodynamicsSlice} from './aerodynamics-view.mjs';
import {mountWorkerTimingPanel} from './worker-timing-panel.mjs';

const timing=mountWorkerTimingPanel('Wind tunnel',{place:button=>document.querySelector('aside h1').after(button)});

const el=id=>document.getElementById(id),canvas=el('canvas');
const renderer=new T.WebGLRenderer({canvas,antialias:true});
renderer.setPixelRatio(Math.min(devicePixelRatio,1.5));
renderer.setClearColor(0x678390);
renderer.toneMapping=T.ACESFilmicToneMapping;
renderer.toneMappingExposure=1.1;
renderer.shadowMap.enabled=true;
renderer.shadowMap.type=T.PCFSoftShadowMap;
const scene=new T.Scene(),body=new T.Group(),facility=new T.Group(),camera=new T.PerspectiveCamera(43,1,.025,70);
body.rotation.x=-Math.PI/2;
scene.add(body,facility,new T.HemisphereLight(0xe4ebf8,0x5d5448,1.65));
const key=new T.DirectionalLight(0xffeee0,2.45);
key.position.set(3.6,5.4,3.5);
key.castShadow=true;
key.shadow.mapSize.set(1024,1024);
Object.assign(key.shadow.camera,{left:-5,right:5,top:5,bottom:-5,near:.05,far:15});
key.shadow.bias=-.00013;
key.shadow.normalBias=.008;
scene.add(key);
const rig=new T.Group(),rotors=[];facility.add(rig);
const legacyRig=[],fixture=new T.Group();rig.add(fixture);
const groups={roof:[],stations:[],vanes:[],'approach-wall':[]};
async function loadFacility(){
  const {scene:model}=await new GLTFLoader().loadAsync('./assets/yru-tunnel/yru-tunnel.glb');
  model.traverse(mesh=>{
    if(!mesh.isMesh)return;
    const {tunnelGroup,castsShadow}=mesh.userData;
    groups[tunnelGroup]?.push(mesh);
    mesh.receiveShadow=true;mesh.castShadow=Boolean(castsShadow);
    for(const field of ['map','roughnessMap','normalMap'])if(mesh.material[field]){
      mesh.material[field].anisotropy=Math.min(8,renderer.capabilities.getMaxAnisotropy());
    }
  });
  rig.rotation.y=0;
  facility.add(model);
  const parts=[];
  model.traverse(mesh=>{if(mesh.isMesh)parts.push(mesh);});
  for(const hub of parts.filter(mesh=>mesh.name.startsWith('Fan_rotor_hub'))){
    const pivot=new T.Group();
    new T.Box3().setFromObject(hub).getCenter(pivot.position);
    facility.add(pivot);pivot.attach(hub);rotors.push(pivot);
  }
  for(const mesh of parts){
    if(mesh.userData.tunnelGroup==='sails'||/^(Genoa|Mainsail)_(section|PVC)_/.test(mesh.name))legacyRig.push(mesh);
    if(mesh.name.startsWith('Pitched_yellow_fan_blade')){
      const center=new T.Box3().setFromObject(mesh).getCenter(new T.Vector3());
      const nearest=rotors.reduce((a,b)=>a.position.distanceToSquared(center)<b.position.distanceToSquared(center)?a:b);
      nearest.attach(mesh);
    }
    if(['sails','stations','fixture'].includes(mesh.userData.tunnelGroup))fixture.attach(mesh);
  }
  fixture.scale.z=-1;
  rig.rotation.y=(Number(el('rig-yaw').value)-19)*Math.PI/180;
  el('facility-status').hidden=true;visibility();
}

const vanes=installTwistVanes(facility,el,()=>{visibility();paper.recompute();});
const room=roomView(facility,el,draw,vanes.settings);
const paper=createPaperView(T,el,rig,facility,draw,vanes.settings);
const center=new T.Vector3(),offset=new T.Vector3();
const views={
  experiment:{center:[-.12,1.58,0],theta:.38,phi:1.41,distance:5.8},
  tubing:{center:[-.16,.47,.02],theta:1.12,phi:1.28,distance:2.8},
  jet:{center:[-.8,1.36,0],theta:1.08,phi:1.38,distance:12},
  vanes:{center:[-3.82,1.56,0],theta:1.47,phi:1.52,distance:9},
  fans:{center:[-21.65,1.48,-.85],theta:-1.23,phi:1.40,distance:9.7},
  conditioner:{center:[-17.85,1.63,0],theta:-.45,phi:1.28,distance:8.3},
  plan:{center:[-11.2,1.05,0],theta:.04,phi:.22,distance:34.5},
  flow:{center:[-.8,4,0],theta:.75,phi:1.28,distance:16.2},
  cfd:{center:[.45,1.5,0],theta:.7,phi:1.10,distance:7.2},
};
const aero=createAerodynamicsView(T);
const section=createAerodynamicsSlice(T);
body.add(aero.group,section.mesh);aero.group.visible=false;
let orbit=new T.Spherical();
function draw(){timing.draw(drawScene);}
function drawScene(){
  const width=canvas.clientWidth,height=canvas.clientHeight;
  renderer.setSize(width,height,false);
  camera.aspect=width/height;camera.updateProjectionMatrix();
  camera.position.setFromSpherical(orbit).add(center).add(offset);
  camera.lookAt(center.clone().add(offset));
  renderer.render(scene,camera);
}
function setView(){
  const flow=el('view').value==='flow';
  const view=views[flow&&el('flow-method').value==='cfd'?'cfd':el('view').value];
  facility.visible=!flow;aero.group.visible=flow;el('flow-controls').hidden=!flow;el('facility-controls').hidden=flow;
  if(!flow)section.mesh.visible=false;
  renderer.setClearColor(flow?0x102630:0x678390);
  center.fromArray(view.center);offset.set(0,0,0);orbit.set(view.distance,view.phi,view.theta);
  visibility();
}
function visibility(){
  const choice=el('view').value;
  for(const mesh of groups.roof)mesh.visible=el('roof').checked&&!['conditioner','plan'].includes(choice);
  for(const mesh of groups.stations)mesh.visible=el('stations').checked;
  for(const mesh of legacyRig)mesh.visible=choice==='tubing'&&mesh.name.includes('_PVC_')&&el('stations').checked;
  paper.view(choice);
  for(const mesh of groups.vanes)mesh.visible=false;
  vanes.update();
  for(const mesh of groups['approach-wall'])mesh.visible=choice!=='conditioner';
  el('pressure-facility-details').hidden=!['experiment','tubing'].includes(choice);
  el('fans-details').hidden=choice!=='fans';
  el('conditioner-details').hidden=choice!=='conditioner';
  el('roof-control').hidden=['conditioner','plan'].includes(choice);
  el('vane-control').hidden=false;el('operating-controls').hidden=choice==='flow';
  draw();
}
installOrbit(canvas,camera,offset,()=>orbit.radius,(dx,dy)=>{
  orbit.theta+=dx*.007;orbit.phi=T.MathUtils.clamp(orbit.phi-dy*.007,.06,1.54);
},ratio=>{orbit.radius=T.MathUtils.clamp(orbit.radius*ratio,1.8,52);},draw);
el('view').addEventListener('change',setView);
for(const id of ['roof','stations','vanes'])el(id).addEventListener('change',visibility);
el('vanes').addEventListener('change',paper.recompute);
const query=new URLSearchParams(location.search);
if(Object.hasOwn(views,query.get('view'))&&query.get('view')!=='cfd')el('view').value=query.get('view');
if([...el('flow-method').options].some(option=>option.value===query.get('method')))el('flow-method').value=query.get('method');
if([...el('slice-field').options].some(option=>option.value===query.get('slice')))el('slice-field').value=query.get('slice');
if(el('view').value==='vanes')el('vanes').checked=true;
el('view').addEventListener('change',()=>{if(el('view').value==='vanes'){el('vanes').checked=true;visibility();paper.recompute();}});
window.addEventListener('resize',draw);setView();
installTunnelControls({el,rig,rotors,draw,visibility,loadInstance,onOperatingPoint:paper.operatingPoint,onRpm:room}).catch(error=>{
  el('operating-error').textContent='Tunnel operating point unavailable · '+error.message;
});
loadFacility().catch(error=>{el('facility-status').textContent=`Could not load tunnel model. ${error.message}`;});

async function showComparison(){
  const reply=await fetch('./assets/yru-tunnel/hobie-methods.json');
  if(!reply.ok)return;
  const rows=await reply.json(),choice=el('case'),results=el('results');
  if(!Array.isArray(rows)||!rows.length)return;
  const labels={'upwind-port':'Upwind port','upwind-starboard':'Upwind starboard','beam-reach':'Beam reach','broad-reach':'Broad reach'};
  const names={legacy:'Panel','steady-vlm':'Steady VLM','unsteady-vlm':'UVLM'};
  choice.replaceChildren(...[...new Set(rows.map(row=>row.case))].map(name=>new Option(labels[name]??name,name)));
  function render(){
    results.replaceChildren(...['legacy','steady-vlm','unsteady-vlm'].flatMap(method=>
      rows.filter(row=>row.case===choice.value&&row.method===method).map(row=>{
        const tr=document.createElement('tr');
        const sum=values=>values.reduce((a,b)=>a+b,0).toFixed(1);
        for(const value of [names[row.method],sum(row.sailDriveN),sum(row.sailSideN),row.stepMs.mean.toFixed(2)])
          tr.insertCell().textContent=value;
        return tr;
      })));
  }
  choice.addEventListener('change',render);render();el('comparison').hidden=false;
}
showComparison().catch(error=>console.warn('Hobie benchmark table:',error));

function decodeReplay(frame){
  const panels=[],wake=[];
  for(const sail of frame.sails){
    const rowWidth=4,point=index=>sail.slice(3*index,3*index+3);
    for(let row=0;row<sail.length/12-1;row++)for(let column=0;column<3;column++){
      const i=row*rowWidth+column;
      const points=[point(i),point(i+1),point(i+5),point(i+4)];
      const cell=panels.length;
      panels.push({points,value:frame.pressureJump?.[cell]??
        frame.circulation?.[frame.method===3?Math.floor(cell/3):cell]??0});
    }
  }
  if(frame.method===1||frame.method===3){
    const windSpeed=Math.hypot(...frame.air),downstream=frame.air.map(v=>10*v/windSpeed);
    const vortices=frame.method===3?frame.sections.map((points,i)=>({points,value:frame.circulation[i]})):panels;
    for(const {points,value} of vortices){
      if(Math.abs(value)<.001)continue;
      const lerp=(a,b)=>a.map((v,i)=>.75*v+.25*b[i]);
      const root=lerp(points[0],points[1]),tip=lerp(points[3],points[2]);
      const end=p=>p.map((v,i)=>v+downstream[i]);
      wake.push({value,points:[end(root),root,tip,end(tip)],close:false});
    }
  }
  if(frame.wake)for(let offset=0;offset<frame.wake.length;offset+=13){
    const value=frame.wake[offset];
    if(Math.abs(value)<.001)continue;
    const points=Array.from({length:4},(_,i)=>frame.wake.slice(offset+1+3*i,offset+4+3*i));
    wake.push({value,points});
  }
  return {panels,wake};
}

async function prepareFlow(){
  const reply=await fetch('./assets/yru-tunnel/hobie-flow.json');
  if(!reply.ok)throw Error('Could not load Hobie flow replay');
  const {cases,sampleSeconds}=await reply.json();
  try{
    const lifting=await fetch('./assets/yru-tunnel/hobie-lifting-line.json');
    if(lifting.ok)for(const [name,frames] of Object.entries(await lifting.json()))cases[name]['lifting-line']=frames;
  }catch(error){console.warn('Lifting-line replay:',error);}
  const frame=el('flow-frame'),method=el('flow-method'),run=el('flow-case'),play=el('flow-play');
  const labels={'upwind-port':'Upwind port','upwind-starboard':'Upwind starboard','beam-reach':'Beam reach','broad-reach':'Broad reach'};
  run.replaceChildren(...Object.keys(cases).map(key=>new Option(labels[key]??key,key)));
  let playback=0,cfdRequest=null,volumeRequest=null,renderCount=0;
  const frames=()=>cases[run.value][method.value];
  async function render(){
    const generation=++renderCount;
    const isCfd=method.value==='cfd';
    el('pressure-comparison').hidden=!isCfd||el('view').value!=='flow';
    el('flow-field-label').hidden=!isCfd;
    if(!isCfd)el('volume-controls').hidden=true;
    section.mesh.visible=false;
    el('flow-legend').textContent=isCfd
      ?'CFD uses reconstructed rigid AC33 sails. Surface colors show Cp. Turbulent kinetic energy is a modeled RANS field.'
      :method.value==='legacy'
        ?'Panel colors show signed aerodynamic pressure difference across each cloth cell, in Pa.'
        :'Lattice runs use Hobie geometry. Blue and orange indicate negative and positive circulation.';
    run.disabled=isCfd;
    if(isCfd){
      frame.disabled=play.disabled=true;
      el('flow-caption').textContent='Loading OpenFOAM pressure and streamlines…';
      try{
        cfdRequest??=fetch('./assets/yru-tunnel/rigid-openfoam.json').then(reply=>{
          if(!reply.ok)throw Error('Could not load the rigid-sail RANS data');return reply.json();
        });
        volumeRequest??=fetch('./assets/yru-tunnel/openfoam-volume.json')
          .then(reply=>reply.ok?reply.json():null).catch(()=>null);
        const [result,volume]=await Promise.all([cfdRequest,volumeRequest]);
        if(generation!==renderCount)return;
        const energy=el('flow-field').value==='tke';
        const sampled=volume?.iteration===result.iteration&&volume.solution===result.solution?volume:null;
        el('volume-controls').hidden=!sampled;
        const useSlot=sampled&&el('flow-seeds').value==='slot';
        const level=el('slice-height').valueAsNumber,field=el('slice-field').value;
        const showSlice=sampled&&field!=='off'&&el('view').value==='flow';
        const selected=useSlot?{...result,tracks:sampled.slotTracks}:result;
        el('slice-height-label').hidden=el('slice-legend').hidden=!showSlice;
        if(showSlice){
          const {z0,dz}=sampled.grid;
          el('slice-height-value').value=`${(z0+level*dz).toFixed(2)} m above tunnel floor`;
          el('slice-legend').textContent=field==='pressure'?'Blue to orange · Cp −0.5 to +0.5':
            `Blue to orange · ${(.65*sampled.inletSpeed).toFixed(1)} to ${(1.35*sampled.inletSpeed).toFixed(1)} m/s`;
          if(useSlot){
            const height=z0+level*dz;
            const nearest=sampled.slotLevels.reduce((a,b)=>Math.abs(a-height)<Math.abs(b-height)?a:b);
            selected.tracks=selected.tracks.filter(track=>Math.abs(track[2]-nearest)<.1);
          }
          section.update(sampled,level,field);
        }
        aero.refresh(decodeCfd(selected,energy),{showWake:el('flow-wake').checked,showMesh:el('flow-mesh').checked,surfaceScale:1.5,wakeScale:energy?.32:2});
        el('flow-caption').textContent=`OpenFOAM steady RANS · iteration ${result.iteration} · ${selected.tracks.length} ${useSlot?'slot':'inlet'} streamlines`;
        document.dispatchEvent(new CustomEvent('sail-cfd-data',{detail:result}));
        draw();
      }catch(error){if(generation===renderCount)el('flow-caption').textContent=error.message;}
      return;
    }
    const sequence=frames();
    frame.max=(sequence?.length??1)-1;
    const index=Number(frame.value);
    play.disabled=frame.disabled=(sequence?.length??0)<2;
    if(!sequence){
      aero.refresh({panels:[],wake:[]});
      el('flow-caption').textContent='A lifting-line replay is not loaded.';
      draw();return;
    }
    const state=sequence[index];
    aero.refresh(decodeReplay(state),{showWake:el('flow-wake').checked,showMesh:el('flow-mesh').checked,
      surfaceScale:method.value==='legacy'?32.5:3});
    const drive=state.drive.reduce((a,b)=>a+b,0).toFixed(1);
    const time=(index*sampleSeconds).toFixed(2);
    const description={legacy:state.pressureJump?'Panel pressure difference':'Panel replay without pressure samples','lifting-line':'Coupled lifting lines at a fixed Hobie snapshot',
      'steady-vlm':'Bound circulation and straight horseshoe legs',
      'unsteady-vlm':'Convected vortex rings from the FMU'}[method.value];
    el('flow-caption').textContent=`${description} · ${time} s into replay · ${drive} N drive`;
    draw();
  }
  function stop(){if(playback)clearInterval(playback);playback=0;play.textContent='Play';}
  method.addEventListener('change',()=>{stop();frame.value='0';setView();render();});
  run.addEventListener('change',()=>{stop();frame.value='0';render();});
  for(const control of [frame,el('flow-wake'),el('flow-mesh'),el('slice-height')])control.addEventListener('input',render);
  el('flow-field').addEventListener('change',render);
  for(const control of [el('flow-seeds'),el('slice-field')])control.addEventListener('change',render);
  el('view').addEventListener('change',()=>{if(el('view').value!=='flow')stop();render();});
  play.addEventListener('click',()=>{
    if(playback){stop();return;}
    play.textContent='Pause';
    playback=setInterval(()=>{frame.value=(Number(frame.value)+1)%frames().length;render();},sampleSeconds*1000);
  });
  render();
}
prepareFlow().catch(error=>{el('flow-caption').textContent=error.message;});

function decodeCfd({wall,tracks,inletSpeed},energy){
  const panels=[],wake=[];
  let start=0;
  for(const [index,end] of wall.offsets.entries()){
    const points=wall.indices.slice(start,end).map(i=>wall.vertices.slice(3*i,3*i+3));
    panels.push({points,value:wall.coefficient[index]});
    start=end;
  }
  for(const track of tracks)for(let i=0;i<track.length-5;i+=5){
    const value=energy?track[i+4]:track[i+3]-inletSpeed;
    wake.push({points:[track.slice(i,i+3),track.slice(i+5,i+8)],value,close:false});
  }
  return {panels,wake};
}
