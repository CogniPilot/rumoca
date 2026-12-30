import assert from 'node:assert/strict';
import {test} from 'node:test';
import {checkVisuals, modelMetadata, modelPackages, visualFiles} from '../../../infra/modelica_models/model-metadata.mjs';
import {fileURLToPath} from 'node:url';
import {sessionFiles, viewerModules} from '../session-files.mjs';
import {generateViews} from '../build-weather-runtime.mjs';
import {availablePlacements,bookmarkTarget,launchForm,matchAddress,preferredPoint,startAddress,status,worldRank} from '../viewer/launch-catalog.mjs';
import {cameraAccess, cameraMenu,placementSelection,suggested} from '../viewer/catalog-placements.mjs';
import {adapterFor,missingServices,systemStatus} from '../viewer/scenario.mjs';
import {discoverable,displayTags,SceneServices} from '../viewer/gui-launcher.mjs';
import {geographicWorld,installedCatalog} from '../viewer/catalog-worlds.mjs';
import earth from '../../../modelica/packs/RumPakCities/Worlds/NeuralEarth/model.json' with {type:'json'};
import {installedScenario} from '../../model-browser/configure.mjs';
import fleet from '../viewer/generated/fleet.json' with {type:'json'};
import hosts from '../viewer/world-hosts.json' with {type:'json'};
import stations from '../viewer/generated/stations.json' with {type:'json'};

const model='RumPakStd.Worlds.Ocean.World';
const variant='RumPakStd.Entities.Hobie16.System';
const shoreline={id:'launch',label:'Harbor launch',positionENU:[3,-15,0]};
const water={id:'offshore',label:'Open water',positionENU:[30,-15,0]};
const world={name:'Open Ocean',model,id:'Worlds.Ocean.World',key:'Ocean',kind:'Worlds',
  spawnPoints:[shoreline,water],systems:{[variant]:[]}};
const boat={tags:['Sailboat','Controllable'],name:'Hobie 16',id:'Entities.Hobie16.Plant',key:'Hobie16',kind:'Entities',variants:[{model:variant}]};
const actor=modelMetadata(fileURLToPath(new URL('../../../modelica/packs/RumPakStd/Entities/Actor/',import.meta.url)));
const live={world:model,entity:boat.key,spawn:'offshore',positionEnu:water.positionENU,heading:Math.PI/2,
  links:[],hasControls:true,scene:'model PlacementScene\nend PlacementScene;\n'};

test('Modelica fleet identities match the world and have valid start groups and unique peer hulls',async()=>{
  const ocean=fleet.filter(member=>member.world==='ocean');
  assert.deepEqual(ocean.map(member=>member.id).sort(),Object.keys(hosts.ocean.entities).sort());
  assert.deepEqual(ocean.filter(member=>member.previewOnly).map(member=>member.id),hosts.ocean.previewOnly);
  const hulls=new Set();
  for(const member of fleet){
    assert.ok(hosts[member.world],member.world);
    const choices=stations.berths.filter(b=>b.groups.includes(member.starts));
    assert.ok(choices.length,member.id);
    assert.equal(new Set(choices.map(b=>b.id)).size,choices.length,member.id);
    const {peerHullClass}=member.capabilities;
    if(peerHullClass){
      assert(!hulls.has(peerHullClass));
      hulls.add(peerHullClass);
    }
  }
  const modules=await viewerModules(fileURLToPath(new URL('../viewer/',import.meta.url)),['live-training-worker.mjs'],true);
  assert.ok(modules.includes('generated/fleet.json'));
});

test('launcher lists public worlds and only selectable entity packages', () => {
  for (const kind of ['Worlds','Systems','Entities']) {
    assert.equal(discoverable({kind}),kind!=='Entities');
    assert.equal(discoverable({kind,tags:['Game','Controllable']}),false);
  }
  assert.equal(discoverable(boat),true);
  assert.equal(discoverable({...boat,libraryOnly:true}),false);
  assert.equal(discoverable({...boat,tags:['Sailboat']}),false);
  assert.deepEqual(displayTags(boat),['Sailboat']);
});

test('a geographic catalog replaces local maps in both launchers, leaving standalone packs usable', () => {
  const entry = id => ({kind:'Worlds',id,model:id.startsWith('Worlds.')?'RumPakStd.'+id:id,
    key:id.split('.').at(-2),tags:[],spawnPoints:[shoreline]});
  const provider={...entry('RumPakCities.Worlds.NeuralEarth.World'),...earth};
  const retired=earth.replaces.map(entry);
  const baked={...entry('Other.Worlds.Survey.World'),preview:{terrainId:'pinned'}};
  const other=entry('Other.Worlds.McAllisterPark.World');
  const mixed=[other,...retired,baked,boat,provider];
  const standalone=mixed.filter(row=>!geographicWorld(row));
  assert.deepEqual(installedCatalog(standalone),standalone);
  assert.deepEqual(installedCatalog(mixed),[other,boat,provider]);
  assert.deepEqual(installedCatalog(installedCatalog(mixed)),[other,boat,provider]);
  const worlds=availablePlacements(mixed,{catalog:true}).flatMap(w=>w.entry?[w.entry]:[]);
  assert.deepEqual(worlds,[other,provider]);
  for(const item of [...retired,baked]){
    const params=new URLSearchParams({placement:item.id});
    assert.equal(placementSelection(standalone,params).world,item);
    assert.throws(()=>placementSelection(mixed,params));
  }
});

function catalog(entry=live) {
  return availablePlacements([boat,world], {catalog:true}, {placements:[entry]});
}

test('the session viewer loads without the old world HUD, training plants or scene bootstrap', async () => {
  const files=await sessionFiles(fileURLToPath(new URL('../viewer/', import.meta.url)));
  for (const needed of ['placement-worker.mjs','session-hud.mjs','gui-actions.mjs','gui-charts.mjs','launch-catalog.mjs',
    'ground-lights/lafayette.bin','earth-dome.mjs']) {
    assert(files.includes(needed),needed);
  }
  for (const unused of ['ocean-entry.mjs','ocean-picker.mjs','harbor-hud.mjs','harbor-map.mjs',
    'setup.mjs','ocean-surface.mjs','ocean-sky.mjs','ocean-lighting.mjs','live-training-tasks.mjs','propulsion.js','vehicle.js']) {
    assert(!files.includes(unused),unused);
  }
});

test('session modules reach the Three.js stages and library only through the renderer loader', async () => {
  const viewer=fileURLToPath(new URL('../viewer/', import.meta.url));
  const files=await sessionFiles(viewer);
  const three=['vendor/three.module.mjs','vendor/gltf-loader.mjs','generated/earth-materials.mjs'];
  for(const file of three)assert.ok(files.includes(file),file);
  const entries=files.filter(name=>!three.includes(name));
  const eager=await viewerModules(viewer,entries,true);
  for(const file of three)assert.ok(!eager.includes(file),file);
  const bevy=await viewerModules(viewer,['bevy-ocean.mjs'],true);
  for(const file of three)assert.ok(!bevy.includes(file),file);
  assert.ok(bevy.includes('generated/stations.json'));
  const shared=await import('../viewer/generated/scene-projections.mjs');
  for(const port of ['cameraPlacement','reflective','cloudShift'])assert.equal(typeof shared[port],'function');
  assert.ok(!('WaterSurfaceVertexStage' in shared));
});

test('a catalog reports the capability of the selected spawn and cannot fall back to a separate host', () => {
  const area=catalog()[0], choice=area.choices.get('hobie');
  assert.equal(status(choice),'active');
  assert.equal(status(choice,'launch'),'preview');
  assert.equal(preferredPoint(area,choice),water);
  for (const spawn of ['launch','offshore']) {
    const source=new URL('https://example.org/library/?pack=../a/&pack=https://packs.example/b/');
    const url=startAddress(area,'hobie',spawn,'three',source);
    assert.deepEqual(url.searchParams.getAll('pack'),['https://example.org/a/','https://packs.example/b/']);
    assert(!url.pathname.endsWith('ocean.html'));
    assert.equal(url.searchParams.get('placement'),world.id);
    assert.equal(url.searchParams.get('spawn'),spawn);
  }
  const other=catalog({...live,positionEnu:shoreline.positionENU})[0];
  assert.equal(status(other.choices.get('hobie')),'preview');
});

test('optional hosts require deployment but still offer a catalog preview', () => {
  const airport={...world,key:'PurdueAirport',id:'Worlds.PurdueAirport.World',model:hosts['purdue-airport'].model};
  const jet={...boat,key:'F16',id:'Entities.F16.F16'};
  const choices=features=>availablePlacements([jet,airport],features).find(w=>w.entry===airport).choices;
  assert.equal(choices({}).get('F16').live,false);
  assert.equal(choices({purdue:true}).get('f16').live,true);
  assert.equal(choices({catalog:true}).get('f16').live,false);
});

test('a combined Ocean build prefers the shared RDD2 panel at prepared spawns', () => {
  const model='RumPakStd.Entities.Rdd2.Standalone';
  const metadata=modelMetadata(fileURLToPath(new URL('../../../modelica/packs/RumPakStd/Entities/Rdd2/',import.meta.url)));
  const drone={...metadata,id:'Entities.Rdd2.Plant',key:'Rdd2',kind:'Entities',variants:[{model}]};
  const ocean={...world,systems:{[model]:[]}};
  const prepared={...live,entity:drone.key,links:drone.visualization.links,spawn:shoreline.id,positionEnu:shoreline.positionENU};
  const address=(placements,spawn)=>{
    const [area]=availablePlacements([drone,ocean],{sessions:!!placements},placements && {placements});
    return startAddress(area,'drone',spawn,'three',new URL('https://example.org/sim/'));
  };
  const shared=address([prepared],shoreline.id);
  assert.equal(shared.searchParams.get('placement'),world.id);
  assert.equal(shared.searchParams.get('entity'),drone.id);
  for (const url of [address(null,shoreline.id),address([prepared],water.id)]) {
    assert(url.pathname.endsWith('/ocean.html'));
    assert.equal(url.searchParams.get('system'),'drone');
  }
});

test('Modelica ranks installed controls ahead of suggestions and honours an explicit site', () => {
  const pier={...shoreline,suggest:[{}, {any:['Boat','Sailboat'],all:['Controllable'],none:['Air']}]};
  const area={points:[water,pier],entry:world};
  const choice={entity:boat, sessions:new Map()};
  assert.equal(suggested(boat,pier),true);
  assert.equal(suggested({...boat,tags:[...boat.tags,'Air']},pier),false);
  assert.equal(suggested({...boat,tags:['Sailboat']},pier),false);
  assert.equal(preferredPoint(area,choice),pier);
  choice.sessions.set(water.id,{hasControls:false});
  assert.equal(preferredPoint(area,choice),water);
  assert.equal(status(choice),'passive');
  choice.sessions.set(pier.id,{hasControls:false});
  assert.equal(preferredPoint(area,choice),pier);
  choice.sessions.set(water.id,live);
  assert.ok(worldRank(area,choice,water)>worldRank(area,choice,pier));
  assert.equal(preferredPoint(area,choice),water);
  assert.equal(preferredPoint(area,choice,pier.id),pier);
  assert.equal(preferredPoint(area,choice,'unknown'),water);
  assert.equal(preferredPoint({points:[]},choice),undefined);
});

test('unverified adapters stay unavailable and the first least-missing adapter wins', () => {
  const item={variants:['Unknown','NeedsSea','NeedsAir','NeedsRoad'].map(model=>({model}))};
  const systems={NeedsSea:['wind','waves'],NeedsAir:['wind'],NeedsRoad:['road']};
  assert.equal(adapterFor({systems},item),undefined);
  assert.deepEqual(missingServices({systems},item),['wind']);
  assert.equal(missingServices({},item),undefined);
  assert.equal(systemStatus({systems},item),'Missing wind');
  assert.equal(systemStatus({},item),'No connected controller');
  assert.equal(systemStatus({}),'Free camera');
  systems.NeedsRoad=[];
  assert.equal(systemStatus({systems},item),'Modelica scenario available');
  assert.equal(adapterFor({systems},item),'NeedsRoad');
  assert.deepEqual(missingServices({systems},item),[]);
});

test('the character role selects walking camera framing independently of wardrobe assets',()=>{
  assert.equal(cameraAccess({...actor,preview:{}}).walking,1);
  assert.equal(cameraAccess({...boat,preview:{wardrobeScene:0}}).walking,0);
  assert.equal(cameraAccess(undefined).walking,1);
});

test('the label, launch address and scene agree on editing a character in an installed studio',()=>{
  const walker={...actor,id:'Entities.Walker.Walker',key:'Walker',kind:'Entities'};
  const from=new URL('https://example.org/library/');
  for(const [item,studio,edit] of [[walker,true,1],[walker,false,0],
    [{...walker,preview:{}},true,0],[{...walker,key:'Actor',tags:boat.tags},true,0]]){
    const index={placements:[{...live,entity:item.key}]};
    const area=availablePlacements([item,world],{catalog:true,actorStudio:studio},index).find(w=>w.entry===world);
    const key=[...area.choices].find(([,choice])=>choice.entity===item)[0];
    for(const point of [shoreline,water]){
      const form=launchForm(area,key,point.id,false);
      assert.equal(form.canBuild,+(point===water));
      assert.equal(form.createCharacter,edit);
      const url=startAddress(area,key,point.id,'three',from);
      assert.equal(url.searchParams.get('edit'),edit?'actor':null);
    }
    const scene=SceneServices({catalog:1,hasEntity:1,coreOnly:0,grid:0,sessions:1,editor:+studio,
      character:cameraAccess(item).walking,wardrobe:+(item.preview.wardrobeScene!=null),
      cockpit:0,audio:0,tower:0,instruments:0});
    assert.equal(scene.showEditor,edit);
  }
});

test('catalog cameras retain every seat and world observer around optional formation views',()=>{
  const standard={follow:'follow',onboard:{id:'onboard'},overview:'overview',shared:'pair'};
  const area={cameras:[{anchor:'root'},{anchor:'world',id:'tower'},{anchor:'world',id:'balcony'}]};
  const seat={mode:'firstPerson',anchor:'root',frame:'root'};
  const aircraft={cameras:[{...seat,id:'pilot'},{...seat,id:'instructor'}]};
  const names=(entity,duel)=>cameraMenu(entity,area,duel,standard).map(view=>view.id??view);
  assert.deepEqual(names(null,false),['follow','onboard','overview']);
  assert.deepEqual(names({},false),['follow','onboard','overview','tower','balcony']);
  assert.deepEqual(names(aircraft,true),['follow','pilot','instructor','overview','pair','tower','balcony']);
});

test('the launch form, camera and match depend on installed components', () => {
  const [area]=catalog();
  assert.equal(launchForm(area,'hobie',water.id,true).showTuning,1);
  assert.equal(launchForm(area,'hobie',shoreline.id,true).canBuild,0);
  assert.equal(cameraAccess(boat,{mode:'firstPerson',frame:'root',anchor:'root'}).seat,1);
  assert.equal(cameraAccess(boat,{mode:'firstPerson',frame:'link',anchor:'root'}).seat,0);
  assert.equal(cameraAccess(boat,{anchor:'world'}).observer,1);
  const entry={...world,traffic:[{entity:boat.key,match:{seats:[[1,water.id,'helm']]}}]};
  assert.equal(matchAddress(area,'hobie','modelica'),undefined);
  const url=matchAddress({...area,entry},'hobie','modelica',new URL('https://example.org/sim/'));
  assert.equal(url.searchParams.get('spawn'),water.id);
  assert.equal(url.searchParams.get('pilot'),'match');
});

test('old world bookmarks resolve to installed model IDs with view and renderer choices intact', () => {
  const placements=catalog();
  for (const selection of ['system=hobie','control=hobie','boat=Hobie16']) {
    const url=new URL('https://example.org/build/sim/ocean.html?'+selection+'&camera=chase&renderer=modelica&method=ray');
    const next=bookmarkTarget(url,placements);
    assert.equal(next.pathname,'/build/sim/');
    assert.equal(next.searchParams.get('entity'),boat.id);
    assert.equal(next.searchParams.get('placement'),world.id);
    assert.equal(next.searchParams.get('spawn'),'offshore');
    assert.equal(next.searchParams.get('method'),'ray');
    assert.equal(next.searchParams.get('camera'),'chase');
  }
  const blank=bookmarkTarget(new URL('https://example.org/build/sim/ocean.html'),placements);
  assert(!blank.searchParams.has('entity'));
  assert.equal(blank.searchParams.get('placement'),world.id);
});

test('a saved Indianapolis placement follows the pack move only if the original ID is absent', () => {
  const id='Worlds.Indianapolis.World';
  const original={...world,id}, current={...world,id:'RumPakCities.'+id};
  const url=new URLSearchParams({placement:id,spawn:shoreline.id});
  assert.equal(placementSelection([current],url).world,current);
  assert.equal(placementSelection([current,original],url).world,original);
  assert.throws(()=>placementSelection([{...world,id:'OtherPack.'+id}],url),/Unknown catalog placement/);
});

test('a legacy Plant link resolves only a unique, published system in its own package', () => {
  const jet={...boat,id:'Entities.F16.F16',key:'F16',tags:['Controllable']};
  const url=new URLSearchParams({placement:world.id,entity:'Entities.F16.Plant',spawn:shoreline.id});
  assert.equal(placementSelection([world,jet],url).entity,jet);
  const other={...jet,id:'Entities.F16.Trainer'};
  for (const entries of [[world,jet,other],[world,{...jet,libraryOnly:true}],[world,boat],
    [world,jet,{...other,id:'Entities.F16.Plant',libraryOnly:true}]])
    assert.throws(()=>placementSelection(entries,url),/Unknown catalog placement/);
  url.set('entity',jet.id);
  assert.equal(placementSelection([world,other,jet],url).entity,jet);
});

test('opening saved Modelica only selects a matching installed session', () => {
  const catalogWorlds=catalog().filter(w=>w.entry);
  const result=installedScenario(catalogWorlds,live.scene.replaceAll('\n','\r\n'));
  assert.equal(result.world.id,'ocean');
  assert.equal(result.key,'hobie');
  assert.equal(result.spawn,'offshore');
  assert.equal(installedScenario(catalogWorlds,'model Different end Different;'),undefined);
});

test('the catalog can stage every packaged entity without a viewer checkout', () => {
  generateViews(undefined, {meshesOnly:true});
  const directory = fileURLToPath(new URL('../../../modelica/packs/RumPakStd/Entities/',import.meta.url));
  for (const {name, folder} of modelPackages(directory)) {
    const metadata = modelMetadata(folder);
    const files = visualFiles(folder + '/Resources/Visualization',metadata);
    checkVisuals(name, metadata, files, true);
  }
  assert.throws(() => checkVisuals('Boat', {}, ['preview.webp'], true), /Boat.glb/);
  assert.throws(() => checkVisuals('Bay', {preview:{layers:['pier.glb']}}, [], false), /pier.glb/);
  assert.throws(() => checkVisuals('Boat', {preview:{asset:'boat.glb'}}, [], true), /preview.scene/);
  checkVisuals('Empty', {}, [], false);
});
