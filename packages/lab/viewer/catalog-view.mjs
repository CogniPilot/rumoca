import {DrawingScale,SceneSurface,graphicsProfile,legend} from './gui-actions.mjs';
import {cameraPlacement, cameraPreset, tileSpawn, tileSurface} from './generated/scene-projections.mjs';
import {footprint} from './world-tile-streaming.mjs';
import {inspectionLayer} from './scene-inspection.mjs';
import {airfieldLights} from './airfield-lights.mjs';
import {enuToScene, sceneKit as T} from './frames.mjs';
import {glbForward} from './linked-visual.mjs';
import {loadModel} from './library-model.mjs';
import {addSpawnedModel} from './model-spawn.mjs';
import {earthSite,modelAssetUrl,worlds} from './worlds.mjs';
import {cameraAccess,cameraMenu,formationFor,isCharacter,placementSelection,worldId} from './catalog-placements.mjs';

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

function sceneSurface({ground,waterHeight}={}) {
  const ocean=ground==='water';
  return {ocean,...SceneSurface({ocean:+ocean,hasDatum:+Number.isFinite(waterHeight),datum:waterHeight??0,grid:+(ground==='grid')})};
}

async function localScenery(model,point,group,signal){
  const p=model.preview??{};
  if(!p.tiles)return;
  const root=assetRoot(model);
  const map=await json(new URL(p.tiles,root),signal);
  if(!map.tiles.length)throw Error('Missing scenery at '+point.label);
  const initial=[];
  if(!group.children.length){
    // A fully tiled world needs a patch under the spawn before the first frame.
    const [east, north] = point.positionENU;
    const {tile} = map.tiles.map(tile => ({tile, ...footprint(tile, east, -north)}))
      .sort((a, b) => a.distance - b.distance)[0];
    const payload=await loadModel(new URL(tile.near,root),undefined,{signal});
    group.add(payload.scene);
    initial.push({tile,level:'near',payload:payload.scene});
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
  return {solids,map,root,initial};
}

function meshCount(object) {
  let n = 0;
  object.traverse(node => { if (node.isMesh) n++; });
  return n;
}

export async function addCatalogWorld(scene, world, point, signal) {
  const scenery = await loadGroup(world, signal);
  const district = await localScenery(world, point, scenery, signal);
  const terrain = world.preview ?? {};
  const [east, north] = point.positionENU;
  const {water:wet,level,showGrid,ocean} = sceneSurface(terrain);
  const {size, segments, rotation, red, green, blue, fogStart, fogEnd} = tileSurface(wet);
  if(wet){
    const water=new T.Mesh(new T.PlaneGeometry(size,size,segments,segments),new T.MeshBasicMaterial({name:'Water',side:T.DoubleSide}));
    water.rotation.x=rotation;
    enuToScene(east, north, level, water.position);
    scenery.add(water);
  }
  scene.background=new T.Color((red << 16) | (green << 8) | blue);
  scene.fog=new T.Fog(scene.background,fogStart,fogEnd);
  scene.add(scenery);
  return {world, point, scenery, district, solids:district?.solids, worldId: worldId(world), grid:!!showGrid, ocean, waterLevel:wet ? level : undefined,
    worldMeshes: meshCount(scenery)};
}

export async function addCatalogEntity(scene, entity, world, point, signal, duel=false) {
  const body = entity ? await loadGroup(entity, signal) : new T.Group();
  const p = entity?.preview ?? {};
  const [east, north, up] = point.positionENU;
  const {water,level} = sceneSurface(world.preview);
  const spawn = tileSpawn(water, level,
    up, point.surfaceOffset ?? 0, p.lift ?? 0, p.groundLift ?? p.lift ?? 0, point.heading ?? 0, Number(point.heading != null));
  enuToScene(east, north, spawn.height, body.position);
  body.rotation.y = spawn.yaw;
  for (const mesh of body.children) {
    mesh.rotation.y = p.yaw ?? (entity?.visualization?.links?.length ? glbForward : 0);
    if (p.zUp) mesh.rotation.x = -Math.PI/2;
    mesh.scale.setScalar(p.scale ?? 1);
  }
  addSpawnedModel(scene,body);
  const mount=cameraPlacement(p.distance??0,p.height??0,point.orbitAngle??0,point.orbitTilt??0,
    Number(p.height!=null),Number(point.orbitAngle!=null),Number(point.orbitTilt!=null),
    cameraAccess(entity).walking);
  const [follow,onboard,overview]=legend.cameras;
  const preset = high => {
    const {angle,tilt,range} = cameraPreset(0,0,0,high,mount.azimuth,mount.elevation,mount.range);
    return {levelHorizon:true,angle,tilt,distance:range,minDistance:mount.minimum,maxDistance:mount.maximum};
  };
  const orbit={
    id:'follow',label:follow,mode:'orbit',frame:'root',anchor:'root',
    forward:[1,0,0],up:[0,0,1],offset:[0,0,mount.lift],
    near:mount.nearPlane,fovDegrees:mount.field,
    orbit:preset(0)
  };
  const views=cameraMenu(entity,world,duel,{
    follow:orbit,
    onboard:{...orbit, id:'onboard', label:onboard, mode:'firstPerson', lockPosition:true, offset:[0,0,mount.seat]},
    overview:{...orbit, id:'overview', label:overview, orbit:preset(1)},
    shared:{...orbit,id:'duel',label:legend.duelCamera,fovDegrees:mount.duelField,
      orbit:{...orbit.orbit,distance:mount.duelRange,minDistance:mount.duelMinimum}}
  });
  const wardrobe = p.wardrobeScene == null ? undefined : body.children[0];
  return {entity, body, character:isCharacter(entity), wardrobe, views, mount, entityMeshes: meshCount(body)};
}

export async function catalogPlacement(scene, params, signal) {
  const list = await json(new URL('../library/catalog.json', sim), signal);
  const {world, entity, point} = placementSelection(list, params);
  const duel=params.get('pilot')==='match' && !!formationFor(world,entity);
  const [placedWorld, placedEntity] = await Promise.all([
    addCatalogWorld(scene, world, point, signal), addCatalogEntity(scene, entity, world, point, signal, duel)
  ]);
  return {...placedWorld, ...placedEntity, initialView:params.get('camera')==='chase'?'follow':params.get('camera')};
}

async function streamScenery(placement,surface,signal,redraw){
  const {district,scenery,body}=placement;
  const {mountDistricts}=await import('./worlds/city/districts.mjs');
  if(signal.aborted)return;
  const {root,map,initial}=district;
  const layers=mountDistricts(scenery,map,file=>new URL(file,root),signal,redraw,
    tile=>surface.apply(tile,true),initial);
  return camera=>{
    const {x,z}=body.position;
    layers.update(x,z,camera.position.x,camera.position.z,undefined,camera);
  };
}

export async function displaySettings(scene, placement, surface, signal, renderer, redraw) {
  const {body,mount}=placement;
  let prefs, time=0, paused=false;
  const geographic=worlds[placement.worldId]?.geographic ?? earthSite(placement.world);
  const lamps=airfieldLights(scene,geographic,signal,redraw);
  const {catalogSky}=await import('./earth-sky.mjs');
  const earth=await catalogSky({
    scene,renderer,geographic,signal,redraw,surface,
    value:name=>prefs.value(name),clock:()=>time
  });
  const districts=placement.district && await streamScenery(placement,surface,signal,redraw);
  const inspection=inspectionLayer(renderer.domElement,body,redraw,signal,mount.inspectionRadius);
  return {
    water:surface.water, inspection,
    lighting:earth.frame,
    mountWeather:geographic ? earth.mount : undefined,
    sky(camera) {
      earth.draw(camera,time,paused);
      districts?.(camera);
      lamps?.update(time,earth.frame,this.ratio());
      inspection.draw(camera,earth,surface);
    },
    update(values, active) {
      prefs = values;
      inspection.configure(active,values.value('waveLayer'));
    },
    ratio() {
      const preset=graphicsProfile(prefs.value('quality'));
      return DrawingScale({ratio:devicePixelRatio,limit:preset.previewLimit,scale:preset.previewScale}).pixels;
    },
    animate(now,state,seconds) {
      time=seconds;
      paused=state==='paused';
      return !state;
    }
  };
}
