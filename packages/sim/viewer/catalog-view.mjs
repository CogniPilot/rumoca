import * as T from './vendor/three.module.mjs';
import {glbForward} from './linked-visual.mjs';
import {loadModel} from './library-model.mjs';
import {modelAssetUrl} from './worlds.mjs';
import {placementSelection,worldId} from './catalog-placements.mjs';

const sim=new URL('./',import.meta.url);

async function json(url,signal){
  const response=await fetch(url,{signal});
  if(!response.ok)throw Error('Cannot load '+url.pathname);
  return response.json();
}

function assetRoot(model){
  return model.preview?.simFolder
    ?new URL(model.preview.simFolder+'/',sim)
    :modelAssetUrl(model.id,'./');
}

function files(model){
  const p=model.preview??{};
  if(p.asset||p.exampleAsset)return [new URL('assets/'+(p.asset??p.exampleAsset),sim)];
  if(p.simAsset)return [new URL(p.simAsset,sim)];
  const path=p.scene??model.visualization?.glb??(model.key+'.glb');
  const layer=p.simFolder?null:model.resources.find(file=>file.name===path);
  return [...(layer?[path]:[]),...(p.layers??[])].map(file=>new URL(file,assetRoot(model)));
}

async function loadGroup(model,signal){
  const group=new T.Group();
  group.name=model.name;
  const paths=files(model);
  if(!paths.length && model.kind==='Entities')throw Error('No visual asset for '+model.name);
  const parts=await Promise.all(paths.map(path=>loadModel(path,undefined,{signal})));
  for(const part of parts)group.add(part.scene);
  return group;
}

function separation(tile,[x,y]){
  const dx=Math.max(tile.minX-x,0,x-tile.maxX), z=-y;
  return Math.hypot(dx,Math.max(tile.minZ-z,0,z-tile.maxZ));
}

async function localScenery(model,point,group,signal){
  const p=model.preview??{};
  if(!p.tiles)return;
  const root=assetRoot(model);
  const map=await json(new URL(p.tiles,root),signal);
  const nearby=map.tiles.map(tile=>({tile,d:separation(tile,point.positionENU)}))
    .filter(({d})=>d<1200).sort((a,b)=>a.d-b.d);
  if(!nearby.length)throw Error('Missing scenery at '+point.label);
  // Limit concurrent decodes on mobile.
  for(let i=0;i<nearby.length;i+=3){
    const batch=nearby.slice(i,i+3);
    const meshes=await Promise.all(batch.map(({tile,d})=>
      loadModel(new URL(d<460?tile.near:tile.far,root),undefined,{signal})));
    for(const mesh of meshes)group.add(mesh.scene);
  }
  const count = map.tiles.reduce((n,tile) => n + (tile.obstacles?.length ?? 0), 0);
  const solids = new Float64Array(7 * count);
  let offset = 0;
  for (const tile of map.tiles) {
    for (const row of tile.obstacles ?? []) {
      if (row.length !== 7) throw Error('Invalid scenery box');
      solids.set(row,offset);
      offset += 7;
    }
  }
  return solids;
}

function meshCount(object) {
  let n = 0;
  object.traverse(node => { if (node.isMesh) n++; });
  return n;
}

export async function addCatalogWorld(scene, world, point, signal) {
  const scenery = await loadGroup(world, signal);
  const solids = await localScenery(world, point, scenery, signal);
  const terrain = world.preview ?? {};
  const [east, north] = point.positionENU;
  if(terrain.ground==='water'||Number.isFinite(terrain.waterHeight)){
    const water=new T.Mesh(new T.PlaneGeometry(6000,6000),new T.MeshStandardMaterial({color:0x22617c,roughness:.35,side:T.DoubleSide}));
    water.material.name='Water';
    water.rotation.x=-Math.PI/2;
    water.position.set(east,terrain.waterHeight??0,-north);
    scenery.add(water);
  }
  scene.background=new T.Color(0x9ec4de);
  scene.fog=new T.Fog(scene.background,500,4500);
  const key=new T.DirectionalLight(0xfff9ed,2.1);
  key.position.set(5,8,4);
  const ambient = new T.HemisphereLight(0xe5efff,0x777261,1.5);
  scene.add(key,ambient,scenery);
  return {world, point, solids, key, ambient, worldId: worldId(world), grid: terrain.ground === 'grid',
    worldMeshes: meshCount(scenery)};
}

export async function addCatalogEntity(scene, entity, world, point, signal) {
  const body = entity ? await loadGroup(entity, signal) : new T.Group();
  const p = entity?.preview ?? {};
  const [east, north, up] = point.positionENU;
  const {ground, waterHeight} = world.preview ?? {};
  const afloat = (ground === 'water' || Number.isFinite(waterHeight)) && up <= (waterHeight ?? 0);
  const lift = afloat ? p.lift : p.groundLift ?? p.lift;
  body.position.set(east, up + (point.surfaceOffset ?? 0) + (lift ?? 0), -north);
  body.rotation.y = Math.PI/2 - (point.heading ?? Math.PI/2);
  for (const mesh of body.children) {
    mesh.rotation.y = p.yaw ?? (entity?.visualization?.links?.length ? glbForward : 0);
    if (p.zUp) mesh.rotation.x = -Math.PI/2;
    mesh.scale.setScalar(p.scale ?? 1);
  }
  scene.add(body);
  const distance=p.distance??9;
  const views=[{
    id:'follow',label:'Orbit',mode:'orbit',frame:'root',anchor:'root',
    forward:[1,0,0],up:[0,0,1],offset:[0,0,p.height??.7],
    near:Math.min(.08,distance*.018),fovDegrees:48,
    orbit:{levelHorizon:true,angle:point.orbitAngle ?? 2.48,tilt:point.orbitTilt ?? .28,distance,minDistance:Math.max(.035,distance*.15),maxDistance:900}
  }];
  const orbit = views[0];
  const seat = entity?.cameras?.find(v => v.mode === 'firstPerson' && v.frame === 'root' && v.anchor === 'root');
  views.push(seat ?? {...orbit, id:'onboard', label:'On board', mode:'firstPerson', lockPosition:true,
    offset:[0,0,entity?.key === 'Actor' ? 1.61 : Math.max(.07,p.height ?? .7)]});
  views.push({...orbit, id:'overview', label:'Overview',
    orbit:{...orbit.orbit,angle:Math.PI,tilt:1.35,distance:Math.max(distance * 5,10)}});
  const wardrobe = p.wardrobeScene == null ? undefined : body.children[0];
  return {entity, body, wardrobe, views, entityMeshes: meshCount(body)};
}

export async function catalogPlacement(scene, params, signal) {
  const list = await json(new URL('../library/catalog.json', sim), signal);
  const {world, entity, point} = placementSelection(list, params);
  const [placedWorld, placedEntity] = await Promise.all([
    addCatalogWorld(scene, world, point, signal), addCatalogEntity(scene, entity, world, point, signal)
  ]);
  return {...placedWorld, ...placedEntity};
}

export function displaySettings(scene, placement, surface, signal) {
  const {body, ambient, key, views} = placement;
  let axes, prefs, phase = 0, previous;
  const light = new T.Color(), night = new T.Color(0x0e1d33), day = new T.Color(0x9ec4de);
  const warm = new T.Color(0xfca471);
  function illuminate() {
    const elevation = ({sunset:.105, moonlit:-.22, night:-.65, cycle:Math.sin(phase)})[prefs.value('sky')] ?? .79;
    const daylight = T.MathUtils.clamp((elevation+.3)*1.22,0,1);
    const dusk = Math.max(0,1-Math.abs(elevation-.1)*3.2);
    key.position.set(.5,elevation,.4).normalize();
    key.intensity = .15 + Math.max(elevation,0)*2.3 + daylight*.15;
    key.color.setHex(0x99c2ff).lerp(light.setHex(0xfff9ed),daylight).lerp(warm,dusk);
    ambient.intensity = .17+daylight*1.33;
    scene.background.copy(night).lerp(day,daylight).lerp(warm,dusk);
    scene.fog.color.copy(scene.background);
    const detail = {low:0, balanced:2, high:3}[prefs.value('quality')];
    surface?.setWeather(Number(prefs.value('wind')), key.position, detail);
  }
  signal.addEventListener('abort',() => axes?.dispose(),{once:true});
  return {
    water:!!surface,
    update(values, showAxes) {
      prefs = values;
      if (showAxes && !axes) {
        axes = new T.AxesHelper(views[0].orbit.distance * .32);
        axes.rotation.x = -Math.PI/2;
        body.add(axes);
      }
      if (axes) axes.visible = showAxes;
      illuminate();
    },
    ratio() {
      const quality = prefs.value('quality');
      if (quality === 'low') return Math.min(devicePixelRatio,1)*.75;
      return Math.min(devicePixelRatio,quality === 'high' ? 2 : 1.5);
    },
    animate(now,state) {
      const dt = Math.min((now-(previous ?? now))*.001,.1);
      previous = now;
      if (prefs.value('sky') !== 'cycle' || state === 'paused') return false;
      phase += dt * Math.PI / 60;
      illuminate();
      return true;
    }
  };
}
