import {districtContacts, districtShore, readPacked, resourceDigest} from './district-data.mjs';
import {DrawingScale,SceneSurface,graphicsProfile,legend} from './gui-actions.mjs';
import {cameraPlacement, cameraPreset, tileSpawn, tileSurface} from './generated/scene-projections.mjs';
import {launchTiles} from './world-tile-streaming.mjs';
import {observeStreetClock} from './street-clock.mjs';
import {inspectionLayer} from './scene-inspection.mjs';
import {airfieldLights} from './airfield-lights.mjs';
import {enuToScene, sceneKit as T} from './frames.mjs';
import {glbForward} from './linked-visual.mjs';
import {bindVehicleShadows} from './vehicle-shadows.mjs';
import {loadModel} from './library-model.mjs';
import {labRuntime} from './modelica-gltf.mjs';
import {addSpawnedModel} from './model-spawn.mjs';
import {earthSite,modelAssetUrl,worlds} from './worlds.mjs';
import {cameraAccess,cameraMenu,formationFor,isCharacter,placementSelection,worldId} from './catalog-placements.mjs';

const sim=new URL('./',import.meta.url);

async function json(url,signal,digest){
  if (digest !== undefined) return JSON.parse(new TextDecoder().decode(await readPacked(url,signal,digest)));
  const response=await fetch(url,{signal});
  if(!response.ok)throw Error('Cannot load '+url.pathname);
  return response.json();
}

function assetRoot(model){
  return model.preview?.simFolder
    ?new URL(model.preview.simFolder+'/',sim)
    :modelAssetUrl(model.id,'./');
}

function surveyDigest(map,file) {
  const digest = resourceDigest(map,file);
  if (typeof digest !== 'string' || !/^[a-f0-9]{64}$/.test(digest)) throw Error('Missing terrain digest for '+file);
  return digest;
}

function surveyFiles(files, map, role) {
  const indexed = map?.[role];
  if (indexed === undefined) return files.map(file => ({file}));
  if (!Array.isArray(indexed) || !Array.isArray(files) || indexed.length !== files.length ||
      indexed.some((file,i) => typeof file !== 'string' || file !== files[i])) {
    throw Error('Required terrain '+role+' differ from the survey index');
  }
  return files.map(file => {
    if (!file || file === '.' || file === '..' || /[\\/:?#%]/.test(file)) {
      throw Error('Invalid district resource '+file);
    }
    return {file,digest:surveyDigest(map,file)};
  });
}

function files(model,map){
  const p=model.preview??{};
  const path=p.scene??model.visualization?.glb??(model.key+'.glb');
  const paths=surveyFiles(p.layers??[],map,'layers');
  if(!p.simFolder && model.resources.some(file=>file.name===path))paths.unshift({file:path});
  return paths;
}

async function loadGroup(model,signal,map){
  const group=new T.Group();
  group.name=model.name;
  const paths=files(model,map);
  if(!paths.length && model.kind==='Entities')throw Error('No visual asset for '+model.name);
  const root=assetRoot(model);
  const parts=await Promise.all(paths.map(({file,digest})=>loadModel(new URL(file,root),undefined,{signal,digest})));
  for(const part of parts)group.add(part.scene);
  return group;
}

function sceneSurface({ground,waterHeight}={}) {
  const ocean=ground==='water';
  return {ocean,...SceneSurface({ocean:+ocean,hasDatum:+Number.isFinite(waterHeight),datum:waterHeight??0,grid:+(ground==='grid')})};
}

async function localScenery(map,root,point,group,signal){
  const {districtAssets}=await import('./worlds/city/districts.mjs');
  const assets=districtAssets(map,file=>new URL(file,root),signal);
  const patch=launchTiles(map,point.positionENU,group.children.length>0);
  const [solids, shore, initial] = await Promise.all([
    districtContacts(map, root, signal),
    districtShore(map, root, signal),
    Promise.all(patch.map(async ({tile,level})=>({tile,level,payload:await assets(tile,level,signal)}))),
  ]);
  for(const {payload} of initial)group.add(payload);
  return {solids,shore,map,root,initial,assets};
}

function meshCount(object) {
  let n = 0;
  object.traverse(node => { if (node.isMesh) n++; });
  return n;
}

export async function addCatalogWorld(scene, world, point, signal) {
  const terrain = world.preview ?? {};
  if (terrain.terrainId != null && !terrain.tiles) throw Error('Missing tile index for terrainId');
  const root = assetRoot(world);
  const map = terrain.tiles ? await json(new URL(terrain.tiles,root),signal,terrain.terrainId) : undefined;
  if (terrain.tiles && !map?.tiles?.length) throw Error('Missing scenery at '+point.label);
  const scenery = await loadGroup(world, signal, map);
  const district = world.stream ? await world.stream.prepare(root,scenery,signal) : map && await localScenery(map,root,point,scenery,signal);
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
  return {world, point, scenery, district, solids:district?.solids, worldId: worldId(world), grid:!!showGrid, ocean, waterLevel:wet ? level : district?.waterLevel,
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
  if (entity?.visualization && !isCharacter(entity)) bindVehicleShadows(body);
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
  if(world.tags?.includes('Geographic')){
    const {earthStream}=await import('./neural-earth.mjs');
    world.stream=await earthStream(params,signal);
  }
  const expected=params.get('terrainId');
  if(expected && expected !== world.preview?.terrainId) throw Error('This session requires a different terrain snapshot');
  const duel=params.get('pilot')==='match' && !!formationFor(world,entity);
  const [placedWorld, placedEntity] = await Promise.all([
    addCatalogWorld(scene, world, point, signal), addCatalogEntity(scene, entity, world, point, signal, duel)
  ]);
  return {...placedWorld, ...placedEntity, initialView:params.get('camera')==='chase'?'follow':params.get('camera')};
}

export async function loadDistrictActivity({root,map}, fallback, signal) {
  const pinned = map.actors !== undefined;
  if (pinned && (typeof map.activity !== 'string' || !map.activity)) throw Error('Missing survey activity for actors');
  const source = map.activity ?? fallback;
  if (!source) return;
  const digest = pinned ? surveyDigest(map,source) : resourceDigest(map,source);
  const {routes} = await json(new URL(source,root),signal,digest);
  const models = new Map();
  if (routes.some(r=>r.walk)) models.set('Person.glb',modelAssetUrl('Entities.Actor.Walker','Momentum/Person.glb'));
  if (routes.some(r=>!r.walk)) models.set('vehicle.glb',new URL('vehicle.glb',root));
  const files = surveyFiles([...models.keys()],map,'actors');
  const loaded = await Promise.all(files.map(async ({file,digest}) => {
    const {scene} = await loadModel(models.get(file),undefined,{signal,digest});
    return [file,scene];
  }));
  signal.throwIfAborted();
  const scenes = new Map(loaded);
  return {routes,person:scenes.get('Person.glb'),car:scenes.get('vehicle.glb')};
}

async function streamScenery(placement,surface,signal,redraw,canvas,frame){
  const {district,scenery,body}=placement;
  if(district?.mount)return district.mount(placement,surface,signal,redraw,canvas,frame);
  const address=new URL(location.href).searchParams.get('traffic');
  if(!district){
    observeStreetClock({address,canvas,signal,redraw});
    return;
  }
  const [{mountDistricts,mountActivity},{Turf}]=await Promise.all([
    import('./worlds/city/districts.mjs'), T.native ?? labRuntime()
  ]);
  if(signal.aborted)return;
  const {root,map,initial}=district;
  // The tile elevations share the subject's datum. Older recipes can lack
  // heights, so retain the underlying survey and skip unbounded layers.
  frame.terrainTop=map.tiles.reduce((top,tile)=>Math.max(top,tile.maxY??-Infinity),-Infinity);
  frame.sceneryRevision=0;
  const changed=()=>{frame.sceneryRevision++;redraw();};
  const layers=mountDistricts(scenery,map,file=>new URL(file,root),signal,changed,
    tile=>surface.apply(tile,true),initial,district.assets,Turf);
  const activity=await loadDistrictActivity(district,placement.world.preview?.activity,signal);
  const terrainId=activity?.routes.length && Array.isArray(map.actors) ? placement.world.preview?.terrainId : undefined;
  const traffic=observeStreetClock({address,terrainId,canvas,signal,redraw});
  const update=activity && mountActivity(scenery,activity.routes,activity.person,activity.car,signal,changed,root=>surface.apply(root),traffic);
  return (camera,time,sunUp)=>{
    const {x,z}=body.position;
    layers.update(x,z,camera.position.x,camera.position.z,placement.poseTime,camera);
    update?.(camera.position,time,sunUp);
  };
}

export async function displaySettings(scene, placement, surface, signal, renderer, redraw) {
  const {body,mount}=placement;
  let prefs, time=0, paused=false;
  const geographic=placement.world.stream?.site ?? worlds[placement.worldId]?.geographic ?? earthSite(placement.world);
  const lamps=airfieldLights(scene,geographic,signal,redraw);
  const {catalogSky}=await import('./earth-sky.mjs');
  const earth=await catalogSky({
    scene,renderer,geographic,signal,redraw,surface,
    shadows:placement.world.preview?.shadows,focus:body.position,
    value:name=>prefs.value(name),clock:()=>time
  });
  earth.frame.shelters=placement.district?.map.shelters;
  const districts=await streamScenery(placement,surface,signal,redraw,renderer.domElement,earth.frame);
  const inspection=inspectionLayer(renderer.domElement,body,redraw,signal,mount.inspectionRadius);
  return {
    water:surface.water, inspection,
    lighting:earth.frame,
    mountWeather:geographic ? earth.mount : undefined,
    sky(camera) {
      earth.draw(camera,time,paused);
      districts?.(camera,time,earth.frame.sun.z);
      lamps?.update(time,earth.frame,this.ratio());
      inspection.draw(camera,earth,surface,placement.district?.collisionRows);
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
