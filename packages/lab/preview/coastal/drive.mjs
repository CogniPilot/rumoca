import * as T from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {loadFmuIndex,openFmuSession} from './fmu-session.mjs';
import {cityInteriors} from './city-interiors.mjs';
import {cityTreeWind} from './city-tree-wind.mjs';
import {streamTiles} from './world-tile-streaming.mjs';
import {shoreEast} from './coastal-surf.mjs';
import {driverControls} from './keyboard-sticks.mjs';
import display from './coastal.json' with {type:'json'};
import {coastalScenery,drawRoute} from './scenery.mjs';
import {loadLinkedVisual} from './linked-visual.mjs';
import {renderedLayout, renderedScene, renderPrefix} from './rendered.mjs';
import {assetAddress, launchAssets} from './asset-pack-catalog.mjs';
import {mountAudioEffects, telemetryAudio} from './model-audio.mjs';
import {mountModelExplorer} from './model-explorer.mjs';
import {spawnChoices, spawnedModels} from './spawned-models.mjs';
import {lampState, mountLightsMenu} from './vehicle-lights.mjs';
import {bindTrafficLights, setStreetlights} from './street-lighting.mjs';

function mountDisplay() {
  const controls=document.querySelector('.drive-controls'),rows=new Map();
  const tags={title:'h1',status:'output',viewport:'canvas',map:'canvas',button:'button',toggle:'button',link:'a',bindings:'p'};
  const fields={};
  for(const widget of display.widgets.toSorted((a,b)=>a.row-b.row)) {
    const {id,role,label,href,row}=widget;
    const element=document.createElement(tags[role]);
    element.id=id;
    fields[id]=element;
    if(role==='viewport' || role==='map'){
      element.setAttribute('aria-label',label);
      if(role==='viewport')document.body.prepend(element);
      else {
        element.width=display.style.width;
        element.height=display.style.height;
        document.querySelector('#route').append(element);
      }
      continue;
    }
    if(role==='title')document.title=label+' · Rumoca Lab';
    element.textContent=label;
    if(role==='link')Object.assign(element,{className:'switch-world',href});
    if(role==='button'||role==='toggle')element.type='button';
    if(role==='toggle'){
      element.setActive=active=>{
        element.textContent=active?widget.activeLabel:label;
        element.setAttribute('aria-pressed',String(active));
      };
      element.setActive(false);
    }
    if(role==='title'||role==='bindings'||role==='status')controls.append(element);
    else {
      if(!rows.has(row)){
        const line=document.createElement('div');
        controls.append(line);
        rows.set(row,line);
      }
      rows.get(row).append(element);
    }
  }
  return fields;
}

const ui=mountDisplay(),canvas=ui.scene,readout=ui['drive-state'],loadingMessage=readout.textContent;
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

function listenForInput(driver,pressed,signal) {
  const editable='dialog, input, select, textarea, [contenteditable]';
  addEventListener('keydown',event=>{
    const active=driver();
    if(event.defaultPrevented || !active.codes.has(event.code) || event.target.closest?.(editable))return;
    event.preventDefault();
    if(!event.repeat)active.toggle(event.code);
    pressed.add(event.code);
  },{signal});
  addEventListener('keyup',event=>pressed.delete(event.code),{signal});
  addEventListener('focusin',event=>{if(event.target.closest?.(editable))pressed.clear();},{signal});
  addEventListener('blur',()=>pressed.clear(),{signal});
}

async function start() {
  const assets=await launchAssets(location.href,new URL('pack.json',world).href,fetchJSON,display.defaults);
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
  const pressed=new Set(),held=(...codes)=>Number(codes.some(code=>pressed.has(code)));
  const profile=metadata?.driver ?? (await fetchJSON(new URL(display.defaults.metadata,world))).driver;
  const driver=driverControls(profile,held);
  ui['driver-keys'].textContent=driver.hint;
  const sim=await openFmuSession({index,base,instanceName:'coastal-drive'});
  const input=sim.bind_inputs(JSON.stringify(driver.names));
  const layout = renderedLayout(index.variables,renderPrefix(index.variables));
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
  const vehicle = renderedScene(scene, layout, {visuals: [createVisual]});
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
  const mute=ui['mute-sound'];
  mute.addEventListener('click', () => {
    const muted = mute.getAttribute('aria-pressed') !== 'true';
    mute.setActive(muted);
    audio.setMuted(muted);
  }, {signal: lifetime.signal});
  const spawned = spawnedModels(scene, {
    clock: sim.time, pressed: held,
    occupied: () => [[vehicle.body(0).position.x, -vehicle.body(0).position.z]],
    focus: (_body,active) => {
      pressed.clear();
      ui['driver-keys'].textContent=(active??driver).hint;
      viewingSurf = false;
      showMode();
    },
    redraw: () => {},
    signal: lifetime.signal, audio,
  });
  const activeDriver=()=>spawned.driver??driver;
  listenForInput(activeDriver,pressed,lifetime.signal);
  function focusDriver() {
    spawned.deselect();
    pressed.clear();
    ui['driver-keys'].textContent=driver.hint;
    viewingSurf=false;
    showMode();
  }
  scene.add(roads);
  const surf=coastalScenery(scene,map);
  let downtownTile;
  const tiles=streamTiles(map.tiles,{
    async load(tile,level,signal) {
      const terrain=await fetchScene(new URL(tile[level],assets.map),signal);
      try {
        terrain.traverse(node=>{
          if(node.isMesh&&node.material.name==='Coastal ground'){
            node.material.dispose();
            node.material=surf.ground();
          }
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
  addEventListener('resize',resize,{signal:lifetime.signal});
  addEventListener('pagehide',()=>{lifetime.abort();renderer.setAnimationLoop(null);tiles.close();surf.dispose();sim.free();renderer.dispose();},{once:true});
  ui.reset.onclick=()=>location.reload();
  const nav=drawRoute(ui.map,map.paths);
  const forward=new T.Vector3(),eye=new T.Vector3(),look=new T.Vector3();
  let previous=performance.now(),accumulator=0,ticks=0,lastStatus='';
  const beach=ui['beach-view'];
  const beachNorth=display.lookoutNorth,beachEast=shoreEast(map.shore,beachNorth);
  let viewingSurf=new URL(location.href).searchParams.get('view')==='beach';
  function showMode(){
    beach.setActive(viewingSurf);
    ticks=0;
  }
  beach.onclick=()=>{viewingSurf=!viewingSurf;showMode();};
  showMode();
  mountModelExplorer(document.body, [
    {label: ui.title.textContent, focus: focusDriver, properties: [{label: 'Entities', read: () => 1 + spawned.count}]},
    {label: assets.name ?? 'Driver', depth: 1, focus: focusDriver},
  ], {add: { list: () => spawnChoices(display.defaults.world, new URL('pack.json', world)), spawn: spawned.spawn }});
  const step=.02;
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
      const inputs=activeDriver().sample();
      sim.write_bound(input, spawned.controlled ? driver.neutral : inputs);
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
      const {town,pine,coast}=display.landmarks;
      const place=north<display.downtownEnd?town.label:east<display.exitEast?pine.label
        :north<display.beachStart?display.highway:coast.label;
      const {near,far,loading}=tiles.stats();
      const detail=[place,activeDriver().format('speed',Math.abs(speed)),activeDriver().activeLabel,
        near+'/'+far+' '+display.tilesLabel,loading&&display.loadingLabel];
      const status=viewingSurf?coast.label:ready?detail.filter(Boolean).join(' · '):loadingMessage;
      if(status!==lastStatus){readout.textContent=status;lastStatus=status;}
    }
    ticks++;
  });
}
start().catch(error=>{readout.textContent=error.message;console.error(error);});
