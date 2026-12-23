import * as T from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {loadFmuIndex,openFmuSession} from './fmu-session.mjs';
import {cityInteriors} from './city-interiors.mjs';
import {cityTreeWind} from './city-tree-wind.mjs';
import {streamTiles} from './world-tile-streaming.mjs';
import {shoreEast} from './terrain.mjs';
import {coastalScenery,drawRoute} from './scenery.mjs';
import {loadLinkedVisual} from './linked-visual.mjs';
import {renderedLayout, renderedScene} from './rendered.mjs';
import {assetAddress, launchAssets} from './asset-pack-catalog.mjs';
import {mountAudioEffects, telemetryAudio} from './model-audio.mjs';
import {coastalGround} from './coastal-ground.mjs';
import {mountModelExplorer} from './model-explorer.mjs';
import {spawnChoices, spawnedModels} from './spawned-models.mjs';
import {lampState, mountLightsMenu} from './vehicle-lights.mjs';
import {bindTrafficLights, setStreetlights} from './street-lighting.mjs';

const canvas=document.querySelector('#scene'),readout=document.querySelector('#drive-state');
const renderer=new T.WebGLRenderer({canvas,antialias:true});
renderer.setPixelRatio(Math.min(devicePixelRatio,1.6));
renderer.toneMapping=T.ACESFilmicToneMapping;
renderer.toneMappingExposure=1.18;
const camera=new T.PerspectiveCamera(56,1,.12,1500),scene=new T.Scene();
scene.fog=new T.FogExp2(0xd8a6a7,.00165);
const loader=new GLTFLoader();
const world=new URL('.',import.meta.url);

function dispose(root) {
  const resources=new Set();
  root.traverse(node=>{
    if(!node.isMesh)return;
    resources.add(node.geometry);
    for(const material of [node.material,node.customDepthMaterial].filter(Boolean)) {
      resources.add(material);
      for(const value of Object.values(material))if(value?.isTexture)resources.add(value);
      if(material.uniforms?.roomMap?.value)resources.add(material.uniforms.roomMap.value);
    }
  });
  root.removeFromParent();
  for(const item of resources)item.dispose();
}

async function fetchScene(file,signal) {
  const address=new URL(file,world);
  const response=await fetch(address,{signal});
  if(!response.ok)throw Error('Scene asset unavailable: '+file);
  const {scene:object}=await loader.parseAsync(await response.arrayBuffer(),new URL('.',address).href);
  if(signal?.aborted){dispose(object);throw signal.reason;}
  return object;
}

async function fetchJSON(url) {
  const result=await fetch(url);
  if(!result.ok)throw Error('Missing coastal preview asset: '+url.pathname);
  return result.json();
}

function controls() {
  const pressed=new Set(),valid=['KeyW','KeyA','KeyS','KeyD','ShiftLeft','ShiftRight','KeyR',
    'ArrowUp','ArrowDown','ArrowLeft','ArrowRight'];
  let reverse=false;
  addEventListener('keydown',event=>{
    if(!valid.includes(event.code) || event.target.closest?.('dialog, input, select, textarea, [contenteditable]')) return;
    event.preventDefault();
    if(event.code==='KeyR'&&!event.repeat)reverse=!reverse;
    pressed.add(event.code);
  });
  addEventListener('keyup',event=>pressed.delete(event.code));
  addEventListener('blur',()=>pressed.clear());
  const on=(a,b)=>Number(pressed.has(a)||pressed.has(b));
  return values=>{
    values[0]=on('KeyW','ArrowUp');
    values[1]=on('KeyS','ArrowDown');
    values[2]=on('KeyD','ArrowRight')-on('KeyA','ArrowLeft');
    values[3]=on('ShiftLeft','ShiftRight');
    values[4]=Number(reverse);
  };
}

async function start() {
  const assets=await launchAssets(location.href,new URL('pack.json',world).href,fetchJSON,{world:'coastal-drive',entity:'defender-110'});
  const base=new URL('.',assets.runtime);
  const [map,description,roads,createVisual,metadata]=await Promise.all([
    fetchJSON(assets.map),fetchJSON(assets.runtime),fetchScene(assets.roads),
    assets.visual && loadLinkedVisual(assets.visual),
    assets.metadata && fetchJSON(assets.metadata),
  ]);
  const index=await loadFmuIndex(new URL(description.index,base),description.sha256);
  if(assets.builtFrom && (!index.builtFrom ||
    assets.builtFrom.rumocaCommit!==index.builtFrom.rumocaCommit ||
    assets.builtFrom.librarySha256!==index.builtFrom.librarySha256))
    throw Error('The selected runtime was built against a different Rumoca library than this world.');
  if(index.modelName!==assets.model)throw Error('The entity runtime does not match its asset pack');
  const sim=await openFmuSession({index,base,instanceName:'coastal-drive'});
  const inputs=new Float64Array(5),input=sim.bind_inputs('["drive","brake","steering","boost","reverseRequest"]');
  const layout = renderedLayout(index.variables);
  const signalOutputs = map.signalOutputs ?? [];
  const signalOffsets = new Map(signalOutputs.map(({output}, i) => [output, layout.names.length + 4 + i]));
  const definitions = (metadata?.audio ?? []).filter(source =>
    index.variables.some(variable => variable.name === source.output && variable.causality === 'output'
      && !variable.dimensions?.length));
  const outputNames = [...layout.names, 'attitude[1]', 'speed', 'braking', 'gear', ...signalOffsets.keys()];
  const audioChannels = new Map();
  for (const {output} of definitions) {
    if (!outputNames.includes(output)) outputNames.push(output);
    audioChannels.set(output, outputNames.indexOf(output));
  }
  const output = sim.bind_outputs(JSON.stringify(outputNames));
  let values = sim.read_bound(output);
  const steer = controls(), vehicle = renderedScene(scene, layout, {visuals: [createVisual]});
  const driveState = values => ({
    east: values[layout.offsets.pose],
    north: values[layout.offsets.pose + 1],
    heading: values[layout.names.length],
    speed: values[layout.names.length + 1],
    braking: values[layout.names.length + 2],
    gear: values[layout.names.length + 3],
  });
  const lightMode = mountLightsMenu(document.querySelector('.drive-controls'));
  const lifetime = new AbortController();
  const audio = mountAudioEffects(lifetime.signal);
  audio.attach(telemetryAudio(definitions, file => assetAddress(file, assets.metadata), vehicle.body(0),
    name => values[audioChannels.get(name)]));
  const mute = document.querySelector('#mute-sound');
  mute.addEventListener('click', () => {
    const muted = mute.getAttribute('aria-pressed') !== 'true';
    mute.setAttribute('aria-pressed', String(muted));
    audio.setMuted(muted);
  }, {signal: lifetime.signal});
  const spawned = spawnedModels(scene, {
    clock: sim.time,
    occupied: () => [[vehicle.body(0).position.x, -vehicle.body(0).position.z]],
    focus: () => { viewingSurf = false; showMode(); },
    redraw: () => {},
    signal: lifetime.signal, audio,
  });
  function focusDriver() { spawned.deselect(); viewingSurf = false; showMode(); }
  scene.add(roads);
  const surf=coastalScenery(scene,map);
  let downtownTile;
  const tiles=streamTiles(map.tiles,{
    async load(tile,level,signal) {
      const terrain=await fetchScene(new URL(tile[level],assets.map),signal);
      try {
        terrain.traverse(node=>{
          if(node.isMesh&&node.material.name==='Coastal ground')coastalGround(node.material,surf.coast);
        });
        if(tile.detail&&level==='near'){
          const downtown=await fetchScene(new URL(tile.detail,assets.map),signal);
          cityInteriors(downtown);
          setStreetlights(downtown, assets.streetlights);
          const updateTraffic = bindTrafficLights(downtown, signalOutputs);
          const wind = cityTreeWind(downtown);
          terrain.userData.updateDowntown = (now, values) => {
            wind(now);
            updateTraffic(output => values[signalOffsets.get(output)]);
          };
          terrain.add(downtown);
        }
        return terrain;
      }catch(error){dispose(terrain);throw error;}
    },
    mount(payload) {
      if (payload.userData.updateDowntown) downtownTile = payload;
      scene.add(payload);
    },
    release(payload) {
      if (downtownTile === payload) downtownTile = undefined;
      dispose(payload);
    }
  });
  function resize(){
    renderer.setSize(innerWidth,innerHeight,false);
    camera.aspect=innerWidth/innerHeight;
    camera.updateProjectionMatrix();
  }
  resize();
  addEventListener('resize',resize);
  addEventListener('pagehide',()=>{lifetime.abort();renderer.setAnimationLoop(null);tiles.close();surf.dispose();sim.free();renderer.dispose();},{once:true});
  document.querySelector('#reset').onclick=()=>location.reload();
  const nav=drawRoute(document.querySelector('#map'),map.paths);
  const forward=new T.Vector3(),eye=new T.Vector3(),look=new T.Vector3();
  let previous=performance.now(),accumulator=0,ticks=0,lastStatus='';
  const beach=document.querySelector('#beach-view');
  const beachNorth=1432,beachEast=shoreEast(map.shore,beachNorth);
  let viewingSurf=new URL(location.href).searchParams.get('view')==='beach';
  function showMode(){
    beach.textContent=viewingSurf?'Return to the drive':'View the surf';
    beach.setAttribute('aria-pressed',String(viewingSurf));
    ticks=0;
  }
  beach.onclick=()=>{viewingSurf=!viewingSurf;showMode();};
  showMode();
  mountModelExplorer(document.body, [
    {label: 'Coastal Drive', focus: focusDriver, properties: [{label: 'Entities', read: () => 1 + spawned.count}]},
    {label: assets.name ?? 'Driver', depth: 1, focus: focusDriver},
  ], {add: { list: () => spawnChoices('coastal-drive', new URL('pack.json', world)), spawn: spawned.spawn }});
  const step=.02, neutral = new Float64Array(inputs.length);
  renderer.setAnimationLoop(now=>{
    if(ticks===0||ticks%6===0) {
      const {east,north,heading,speed}=spawned.active() ?? driveState(sim.read_bound(output));
      const ahead=Math.min(240,Math.max(70,Math.abs(speed)*5));
      if(viewingSurf)tiles.update(beachEast,-beachNorth,beachEast+45,-beachNorth-60);
      else tiles.update(east,-north,east+Math.sin(heading)*ahead,-north-Math.cos(heading)*ahead);
    }
    const ready=tiles.stats().near>0,dt=Math.min(.075,(now-previous)/1000);
    previous=now;
    if(ready&&!viewingSurf)accumulator+=dt;
    while (accumulator >= step) {
      steer(inputs);
      sim.write_bound(input, spawned.controlled ? neutral : inputs);
      sim.step(step);
      spawned.step(step, inputs);
      accumulator -= step;
    }
    values=sim.read_bound(output);
    const drive = driveState(values);
    vehicle.update(values);
    vehicle.lights(0, lampState(lightMode(), true, drive.braking, drive.gear));
    spawned.update(lightMode(), true);
    const active = spawned.active();
    const {east,north,heading,speed}=active ?? drive;
    const position = active?.body.position ?? vehicle.body(0).position;
    forward.set(Math.sin(heading),0,-Math.cos(heading));
    eye.copy(position).addScaledVector(forward,-10-Math.min(7,Math.abs(speed)*.22));
    eye.y=position.y+4.8;
    camera.position.lerp(eye,ticks===0?1:Math.min(1,dt*7));
    look.copy(position).addScaledVector(forward,12);
    look.y+=1.25;
    if(viewingSurf){
      eye.set(beachEast-1,map.layout.seaLevel+2.95,-beachNorth+9);
      look.set(beachEast+28,map.layout.seaLevel+.08,-beachNorth-35);
      camera.position.copy(eye);
    }
    camera.lookAt(look);
    surf.update(camera,now/1000);
    downtownTile?.userData.updateDowntown(now / 1000, values);
    renderer.render(scene,camera);
    audio.update(camera, ready && !viewingSurf);
    if(ticks%10===0){
      nav(east,-north,heading);
      const place=north<85?'Downtown':east<-75?'Pine Ridge':north<740?'Coast Highway':'South Beach';
      const {near,far,loading}=tiles.stats();
      const status=viewingSurf?'South Beach':ready?place+' · '+Math.round(Math.abs(speed)*3.6)+' km/h · '+near+'/'+far+' tiles'+(loading?' · Loading…':'')
        :'Loading downtown…';
      if(status!==lastStatus){readout.textContent=status;lastStatus=status;}
    }
    ticks++;
  });
}
start().catch(error=>{readout.textContent=error.message;console.error(error);});
