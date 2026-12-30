import assert from 'node:assert/strict';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {cameraFlightKey,cameraSystem,modelCameraComponents} from '../viewer/camera-system.mjs';
import {
  cameraWaterline, cameraVesselMount, cameraCapture, cameraFraming, cameraGesture, cameraGlass, cameraObliqueClip, cameraTransmission,
  actorTick, cameraWaveClip, cameraWorldLens, cameraWorldZoom, geoGround, geoMarker, sceneViewport, tilePreview, tileSpawn,
} from '../viewer/generated/scene-projections.mjs';
import {modelicaReflections} from '../viewer/modelica-reflections.mjs';
import {planetBlend,planetDistance,planetOrbitOffset,planetTangent,planetFrame,eyeToPlanet} from '../viewer/planet-camera.mjs';
import {planetNavigation} from '../viewer/planet-navigation.mjs';
import {geodetic, geodeticText, local, viewTiles, worldOrigin} from '../viewer/geo-origin.mjs';
import {groundAt, groundSupport} from '../viewer/terrain-support.mjs';
import {islandViews,islandMount} from '../viewer/harbor-sites.mjs';
import {emptyWorldCameraViews} from '../viewer/scene-camera.mjs';
import {orbitFallback} from '../viewer/gui-actions.mjs';
import {bindCameraViews, cameraChoice, cycleCameraOption} from '../viewer/presentation-system.mjs';
import {addCatalogEntity, addCatalogWorld} from '../viewer/catalog-view.mjs';
import defender from '../../../modelica/packs/RumPakStd/Entities/Defender110/model.json' with {type:'json'};
import airport from '../../../modelica/packs/RumPakStd/Worlds/PurdueAirport/model.json' with {type:'json'};

test('catalog mounts distinguish explicit zero angles from missing values', async () => {
  const views = async opts => (await addCatalogEntity(new T.Scene(), null, {},
    {positionENU:[0,0,0], ...opts})).views;
  const [orbit, seat, overview] = await views({orbitAngle:0, orbitTilt:0});
  assert.deepEqual([orbit.orbit.angle, orbit.orbit.tilt], [0, 0]);
  assert.deepEqual([orbit.fovDegrees, orbit.near, orbit.orbit.distance], [48, .08, 9]);
  assert.equal(seat.offset[2], 1.61);
  assert.deepEqual([overview.orbit.distance, overview.orbit.angle, overview.orbit.tilt], [45,Math.PI,1.35]);
  const [standard] = await views({});
  assert.deepEqual([standard.orbit.angle, standard.orbit.tilt], [2.48, .28]);
});

test('standalone scene caps physics debt and applies the camera inset only to outside views', () => {
  const preview = tilePreview(3);
  assert.deepEqual([preview.ratio, preview.spacing, preview.background], [2,1,0x667d84]);
  let tick = actorTick(0, 300, 0), steps = 0;
  while (tick.advance && steps < 10) {
    tick = actorTick(tick.remainder, 0, tick.nextTime);
    steps++;
  }
  assert.equal(steps, 7);
  assert(Math.abs(tick.remainder - .01) < 1e-12);
  assert(Math.abs(tick.nextTime - .14) < 1e-12);
  assert.equal(geoGround(100, 35, 1, 10).altitude, 65);
  assert.equal(geoGround(100, 35, 0, -2).altitude, -2);
  const view = onBoard => sceneViewport(801, 600, 1.5, 120, 80, 1, onBoard);
  assert.deepEqual(view(0), {columns:1201, rows:900, aspect:801/600, shift:1, x:-60, y:40});
  assert.equal(view(1).shift, 0);
});

test('the Defender driver keeps a centered lens while Purdue observers clear the drawer', async () => {
  const {views}=await addCatalogEntity(new T.Scene(),{...defender,resources:[]},airport,airport.spawnPoints[0]);
  const bound=bindCameraViews(views,{root:new T.Group(),world:new T.Group()});
  const shift=id=>sceneViewport(801,600,1.5,120,80,1,+!!bound.get(id).onboard).shift;
  assert.equal(shift('driver'),0);
  for(const id of ['follow','overview','tower','balcony'])assert.equal(shift(id),1);
});

test('catalog water, elevation offsets and compass headings use the same spawn datum', async () => {
  const scene = new T.Scene();
  const point = {positionENU:[9, 12, -2], heading:0, surfaceOffset:.5};
  const world = {preview:{waterHeight:-2},key:'Ocean', resources:[]};
  const {scenery} = await addCatalogWorld(scene, world, point);
  assert.deepEqual(scenery.children[0].position.toArray(), [9,-2,-12]);
  assert.equal(scenery.children[0].geometry.parameters.width, 6000);
  assert.equal(scene.background.getHex(), 0x9ec4de);
  const {body,mount} = await addCatalogEntity(scene, null, world, point);
  assert.deepEqual(body.position.toArray(), [9,-1.5,-12]);
  assert.equal(body.rotation.y, Math.PI/2);
  assert.deepEqual([mount.duelRange,mount.duelMinimum,mount.duelField],[39,16,40]);
  assert.equal(mount.farPlane, 24000);
  assert.equal(tileSpawn(1,-2,-2,.5,1,3,0,1).height, -.5);
  assert.equal(tileSpawn(1,-2,-1,.5,1,3,0,1).height, 2.5);
  assert.equal(tileSpawn(0,-2,-2,.5,1,3,0,1).height, 1.5);
  const spawn=tileSpawn(0,0,0,0,0,0,.8,0);
  assert.equal(spawn.compass, Math.PI/2);
  assert.equal(spawn.yaw, 0);
  assert.equal(tileSpawn(0,0,0,0,0,0,0,1).compass, 0);
});

test('empty world and fallback cameras bind to the root without loading a camera file', () => {
  const grid = emptyWorldCameraViews();
  assert.deepEqual(grid.map(view => view.id), ['overview', 'overhead', 'ground']);
  const root = new T.Group();
  root.rotation.x = -Math.PI / 2;
  const views = bindCameraViews([...grid, orbitFallback], {root});
  const camera = new T.PerspectiveCamera();
  const rig = cameraSystem(T, camera, id => modelCameraComponents(views.get(id)));
  for (const [id, distance, height, tilt, fov] of [
    ['overview', 33, 0, .523599, 48],
    ['overhead', 25, 0, 1.39, 48],
    ['ground', 19, .15, .085, 48],
    ['orbit', 11, 1, .38, 50],
  ]) {
    const view = views.get(id);
    assert.equal(view.fovDegrees, fov);
    rig.select(id);
    rig.place(view);
    const target = new T.Vector3(0, height, 0);
    assert.ok(Math.abs(camera.position.distanceTo(target) - distance) < 1e-9, id);
    assert.ok(Math.abs(camera.position.y - height - distance * Math.sin(tilt)) < 1e-9, id);
  }
  grid[0].orbit.distance = 2;
  assert.equal(emptyWorldCameraViews()[0].orbit.distance, 33, 'new sessions start at the declared distance');
});


test('camera selection saves the occupied seat once and restores it after impact', () => {
  const views = new Map([['pilot', {mode: 'firstPerson'}], ['chase', {mode: 'orbit'}], ['far', {mode: 'orbit'}]]);
  const initial = cameraChoice(views, 'absent');
  assert.equal(initial.selected, 'pilot');
  const forced = cameraChoice(views, initial.selected, true);
  assert.deepEqual(forced, {selected: 'chase', prior: 'pilot', changed: true, canCycle: true});
  const held = cameraChoice(views, 'far', true, forced.prior);
  assert.equal(held.changed, false);
  assert.equal(held.prior, 'pilot');
  const restored = cameraChoice(views, held.selected, false, held.prior);
  assert.deepEqual(restored, {selected: 'pilot', prior: undefined, changed: true, canCycle: true});
  const locked = cameraChoice(new Map([['pilot', views.get('pilot')]]), 'pilot', true);
  assert.deepEqual(locked, {selected: 'pilot', prior: undefined, changed: false, canCycle: false});
});

test('both directions cycle only the available camera mounts', () => {
  const ids = ['chase', 'hidden', 'disabled', 'pilot'];
  const menu = new EventTarget();
  menu.options = ids.map(value => ({value, hidden: value === 'hidden', disabled: value === 'disabled'}));
  menu.value = 'chase';
  const selections = [];
  menu.addEventListener('change', () => selections.push(menu.value));
  assert.ok(cycleCameraOption(menu, ids, -1));
  assert.ok(cycleCameraOption(menu, ids));
  assert.deepEqual(selections, ['pilot', 'chase']);
  menu.options[3].disabled = true;
  assert.equal(cycleCameraOption(menu, ids), false);
  assert.equal(selections.length, 2);
});

test('fast free flight normalizes diagonals and cancels opposing keys', () => {
  const camera = new T.PerspectiveCamera();
  const controls = cameraSystem(T, camera, () => ({mount: {freeFlight: true}, orbit: {}}));
  controls.select('free');
  for (const key of ['ArrowRight', 'ArrowUp', 'Numpad9', 'Numpad3']) controls.keys.add(key);
  controls.apply(1, .25, true);
  assert.ok(Math.abs(camera.position.length() - 6) < 1e-10);
  assert.equal(camera.position.y, 0);
  assert.equal(camera.position.x, -camera.position.z);
});

test('water reflection uses the local tide and the scaled capture lens', t => {
  const flags = globalThis.GPUTextureUsage;
  globalThis.GPUTextureUsage = {TEXTURE_BINDING: 1, RENDER_ATTACHMENT: 2};
  t.after(() => {
    if (flags) globalThis.GPUTextureUsage = flags;
    else delete globalThis.GPUTextureUsage;
  });
  const device = {createTexture: ({size}) => ({createView: () => size, destroy() {}})};
  const pass = modelicaReflections(device, 'rgba8unorm');
  const eye = new T.PerspectiveCamera(48, 1.5, .01, 500);
  eye.position.set(2, -3, 5);
  eye.up.set(0, 0, 1);
  eye.lookAt(2, 1, 2);
  eye.updateMatrixWorld();
  const result = pass.prepare(eye, 2, .5, {width: 641, height: 383});
  assert.equal(result.enabled, true);
  assert.deepEqual(result.view, [321, 192]);
  assert.ok(Math.abs(pass.depth(new T.Vector3(2, -3, -1))) < 1e-12);
  assert.ok(Math.abs(pass.depth(new T.Vector3(2, 1, 2)) + 5) < 1e-12);
  const center = new T.Vector3(2, 1, 2).applyMatrix4(result.projection);
  assert.ok(Math.abs(center.x) < 1e-12 && Math.abs(center.y) < 1e-12);
  assert.equal(eye.position.z, 5);
  assert.deepEqual(pass.prepare(eye, 2, 0).view, [1, 1]);
});

test('mirror clips, glass orientation and transmission capture bounds follow their apertures', () => {
  const edge = cameraGlass(.4, .2, .2, .1);
  assert.deepEqual([edge.u, edge.v, edge.columns, edge.rows], [0, 1, 384, 192]);
  const size = cameraCapture(-1, -1, .25, 1);
  assert.deepEqual([size.columns, size.rows, size.throughColumns, size.throughRows], [96, 60, 240, 150]);
  assert.equal(cameraWaveClip(2, 1.9, 2.1, 1.5, 2).plane, .035 - 1.5);
  assert.equal(cameraObliqueClip(0, 1, 1, 0, 1, 1).valid, 0);
  assert.equal(cameraObliqueClip(-1, 1e-6, 1, 0, 1, 1).valid, 0);
  assert.deepEqual(cameraObliqueClip(-1, 4, 1, 0, 1, -2),
    {valid: 1, rx: .5, ry: 0, rz: 1.5, rw: -1});
  assert.deepEqual(cameraTransmission(2048, 1024, 320, 200, 15),
    {closeHousing: 1, columns: 768, rows: 384});
  assert.deepEqual(cameraTransmission(2048, 1024, 320, 200, 16),
    {closeHousing: 0, columns: 320, rows: 200});
});

test('Harbor cameras use the survey datum, tide or local sample for both eye and aim',()=>{
  const fixed=islandMount(islandViews.dock,2,()=>assert.fail('dry camera sampled a wave'));
  assert.deepEqual([fixed.eyeE,fixed.eyeN,fixed.eyeU,fixed.aimE,fixed.aimN,fixed.aimU],[52,12,5.3,40,21,1.5]);
  const beach=islandMount(islandViews.surf,.5);
  assert.equal(beach.eyeU,1.94);
  assert.equal(beach.aimU,.72);
  const floating=islandMount(islandViews.waterline,.5,(e,n)=>{
    assert.deepEqual([e,n],[25,3]);
    return -.3;
  });
  assert.equal(floating.eyeU,-.3);
  assert.equal(floating.aimU,-.3);
  const aft=cameraVesselMount(1,2,3,Math.PI/2,0);
  assert.equal(aft.eyeN,-5.5);
  assert.equal(aft.aimN,3.4);
  const helm=cameraVesselMount(1,2,3,0,1);
  assert.equal(helm.eyeE,1.18);
  assert.equal(helm.aimE,13);
  assert.equal(helm.eyeU,helm.aimU);
});

test('Waterline camera slows vertical movement near the surface',()=>{
  const waterlineCameraHeight=(eye,surface)=>cameraWaterline(eye,surface).height;
  const surface=0.25;
  assert.equal(waterlineCameraHeight(surface,surface),surface);
  assert.equal(waterlineCameraHeight(surface+1,surface),surface+1);
  assert.equal(waterlineCameraHeight(surface-1,surface),surface-1);
  const above=waterlineCameraHeight(surface+.4,surface)-surface;
  const below=surface-waterlineCameraHeight(surface-.4,surface);
  assert(above>0&&above<.08);
  assert(Math.abs(above-below)<1e-12);
});

test('arrow keys move the independent free camera and keep their vehicle bindings elsewhere',()=>{
  const camera=new T.PerspectiveCamera();
  const controls=cameraSystem(T,camera,id=>({
    mount:{freeFlight:id==='free',range:4},orbit:{distance:4},
  }));
  assert.equal(cameraFlightKey('ArrowUp',false),undefined);
  assert.equal(cameraFlightKey('KeyW',true),undefined);
  assert.equal(cameraFlightKey('Numpad8',false),'Numpad8');
  camera.position.set(1,2,3);
  controls.select('free');
  camera.position.set(20,30,40);
  controls.keys.add('ArrowUp');
  controls.apply(4,.5,false);
  assert.deepEqual(camera.position.toArray(),[1,2,1]);
  controls.keys.clear();
  controls.keys.add('ArrowRight');
  controls.apply(4,.5,false);
  assert.deepEqual(camera.position.toArray(),[3,2,1]);
});

function fixture(){
  const camera=new T.PerspectiveCamera(52,1,.045,300);
  const controls=cameraSystem(T,camera,id=>({
    mount:{tracked:['surf','fpv','motorCabin'].includes(id),range:4,maxTilt:1.4,
      relative:id.startsWith('npc-'),waterline:id==='line',minDistance:2,maxDistance:22},
    orbit:{angle:1,tilt:.3,distance:10}
  }));
  function track(origin=new T.Vector3(),attitude=new T.Quaternion()){
    camera.position.copy(origin);
    camera.quaternion.copy(attitude);
    controls.projection(52);
    controls.apply(4,.1,false,()=>-14);
  }
  return {controls,camera,track};
}

test('each new view starts at its own mount, switching back restores adjustments and Home is local',()=>{
  const {controls,camera,track}=fixture();
  controls.select('surf');
  track();
  controls.turn(.5,.25);
  controls.pan(16,8,720);
  controls.zoom(.75);
  track();
  const pose=camera.clone();
  assert.ok(pose.position.length()>0 && pose.fov<52 && pose.quaternion.w<1);
  controls.select('fpv');
  track();
  assert.ok(camera.position.length()===0 && camera.quaternion.w===1);
  assert.ok(Math.abs(camera.fov-52)<1e-10);
  controls.zoom(1.5);
  controls.select('surf');
  track();
  assert.ok(pose.position.equals(camera.position) && pose.quaternion.equals(camera.quaternion));
  assert.equal(camera.fov,pose.fov);
  controls.reset('surf');
  track();
  assert.equal(camera.position.length(),0);
  assert.equal(camera.quaternion.w,1);
  assert.equal(controls.select('fpv').zoom,1.5);
});

test('the observer follows a moving sensor without changing the sensor or accumulating offsets',()=>{
  const {controls,camera,track}=fixture();
  controls.select('fpv');
  track();
  controls.turn(.4,-.2);
  controls.pan(10,-6,360);
  track();
  const first=camera.clone();
  const point=new T.Vector3(3,2,1);
  const q=new T.Quaternion().setFromAxisAngle(new T.Vector3(0,0,1),Math.PI/2);
  const expected=first.position.clone().applyQuaternion(q).add(point);
  const facing=q.clone().multiply(first.quaternion);
  // The sensor mount rotates its up vector with its body.
  camera.up.applyQuaternion(q);
  for(let i=0;i<10;i++)track(point,q);
  assert.ok(camera.position.distanceTo(expected)<1e-9);
  assert.ok(camera.quaternion.angleTo(facing)<1e-7);
  assert.deepEqual(point.toArray(),[3,2,1]);
  assert.ok(Math.abs(q.w-Math.SQRT1_2)<1e-9);
  controls.keys.add('Numpad8');
  track(point,q);
  assert.ok(camera.position.distanceTo(expected)>.39);
  controls.select('motorCabin');
  track(point,q);
  assert.equal(controls.keys.size,0);
  assert.ok(camera.position.equals(point));
});

test('orbit, waterline tilt, NPC zoom and mounted controls survive a session restore independently',()=>{
  const {controls,track}=fixture();
  for(const id of ['deck','line','npc-2','motorCabin']){
    controls.select(id);
    track();
    controls.turn(.3,.15);
    controls.zoom(.8);
    controls.pan(12,9,720);
  }
  assert.equal(controls.select('deck').orbit.distance,8);
  assert.equal(controls.select('line').look.pitch,-.15);
  assert.equal(controls.select('npc-2').zoom,.8);
  const next=fixture().controls;
  next.restore(JSON.parse(JSON.stringify(controls.snapshot())),'deck');
  assert.deepEqual(next.snapshot(),controls.snapshot());
  assert.equal(next.select('drone-deck').orbit.distance,10);
  next.remove('npc-2');
  assert.equal(next.select('npc-2').zoom,1);
});

test('a sideways drag on a pitched beach camera keeps the horizon level, including during free flight',()=>{
  const {controls,camera,track}=fixture();
  camera.up.set(0,0,1);
  camera.lookAt(-5,-1,-1);
  const base=camera.quaternion.clone();
  const direction=()=>camera.getWorldDirection(new T.Vector3());
  const height=direction().z;
  const roll=()=>new T.Vector3(1,0,0).applyQuaternion(camera.quaternion).z;
  controls.select('surf');
  controls.turn(-1,0);
  track(new T.Vector3(),base);
  assert.ok(Math.abs(roll())<1e-9);
  assert.ok(Math.abs(direction().z-height)<1e-9);
  controls.keys.add('Numpad4');
  track(new T.Vector3(),base);
  controls.turn(-.87,.18);
  track(new T.Vector3(),base);
  assert.ok(Math.abs(roll())<1e-9);
  assert.ok(direction().z<height);
});

test('pan, free flight and orbit stay above the local beach or seabed without clamping to sea level',()=>{
  const {camera,controls}=fixture();
  const bed=x=>x<0?-4:1;
  function draw(x,z,guard){
    camera.position.set(x,0,z);
    camera.quaternion.setFromAxisAngle(new T.Vector3(1,0,0),Math.PI/2);
    controls.apply(4,.1,false,bed,.20,guard);
    return camera.position.z;
  }
  controls.select('surf');
  draw(1,2);
  controls.pan(0,-800,360);
  assert.equal(draw(1,2),1.2);
  controls.pan(0,10,360);
  assert.ok(draw(1,2)>1.2);
  controls.reset('surf');
  assert.equal(draw(-2,-2),-2);
  assert.equal(draw(-2,-6),-3.8);
  controls.keys.add('Numpad2');
  assert.equal(draw(-2,-6),-3.8);
  controls.select('deck');
  assert.equal(draw(-2,-2,eye=>{eye.position.x=3;}),1.2);
});

test('F-16 follow tracks heading through a full roll with a level horizon',async()=>{
  const {readFile}=await import('node:fs/promises');
  const path=new URL('../../../modelica/packs/RumPakStd/Entities/F16/model.json',import.meta.url);
  const [follow,cockpit]=JSON.parse(await readFile(path)).cameras;
  const camera=new T.PerspectiveCamera(),body=new T.Group(),root=new T.Group();
  body.add(root);
  root.rotation.x=-Math.PI/2;
  const rig=cameraSystem(T,camera,id=>modelCameraComponents(id===follow.id?follow:cockpit));
  rig.select(follow.id);
  for(const heading of [0,.8,-2]){
    const axis=new T.Vector3(Math.cos(heading),0,-Math.sin(heading));
    for(let i=0;i<=16;i++){
      body.rotation.set(i*Math.PI/8,heading,0,'YXZ');
      rig.place({...follow,anchor:root,frame:root});
      assert(camera.up.distanceTo(new T.Vector3(0,1,0))<1e-8);
      const expected=axis.clone().multiplyScalar(-follow.orbit.distance*Math.cos(follow.orbit.tilt));
      expected.y=follow.offset[2]+follow.orbit.distance*Math.sin(follow.orbit.tilt);
      assert(camera.position.distanceTo(expected)<1e-8);
    }
  }
  rig.select(cockpit.id);
  body.rotation.set(Math.PI,0,0);
  rig.place({...cockpit,anchor:root,frame:root});
  assert(camera.up.y<-.99);
});

test('an off-centre mount tracks a separate moving anchor and follows the chosen horizon',()=>{
  const camera=new T.PerspectiveCamera(), anchor=new T.Group(), frame=new T.Group();
  const view={mode:'orbit', anchor, frame, offset:[2,-.4,.8], forward:[1,0,0], up:[0,0,1],
    orbit:{angle:.74,distance:6,tilt:.32}};
  const rig=cameraSystem(T,camera,()=>modelCameraComponents(view));
  const {orbit}=rig.select('side');
  for(const level of [false,true]){
    orbit.levelHorizon=level;
    for(const pitch of [.22,-.9,Math.PI/2]){
      frame.rotation.set(.63,.87,pitch,'YZX');
      anchor.position.set(24+pitch,5,-48);
      const basis=frame.quaternion.clone();
      if(level){
        const yaw=pitch===Math.PI/2?0:.87;
        basis.setFromEuler(new T.Euler(-Math.PI/2,yaw,0,'YXZ'));
      }
      const target=new T.Vector3(...view.offset).applyQuaternion(basis).add(anchor.position);
      const boom=new T.Vector3(orbit.distance,0,0).applyEuler(new T.Euler(0,-orbit.tilt,orbit.angle,'ZYX'));
      rig.place(view);
      assert(camera.position.distanceTo(boom.applyQuaternion(basis).add(target))<1e-11);
      assert(camera.up.distanceTo(new T.Vector3(...view.up).applyQuaternion(basis))<1e-11);
      assert(camera.getWorldDirection(new T.Vector3()).distanceTo(target.sub(camera.position).normalize())<1e-11);
    }
  }
});

test('orbit can look up from below a flying subject without passing under the runway',()=>{
  const camera=new T.PerspectiveCamera(),anchor=new T.Group();
  anchor.rotation.x=-Math.PI/2;
  const view={anchor,frame:anchor,mode:'orbit',offset:[0,0,0],forward:[1,0,0],up:[0,0,1],
    orbit:{angle:0,distance:20,tilt:.3,levelHorizon:true}};
  const controls=cameraSystem(T,camera,()=>modelCameraComponents(view));
  controls.select('aircraft');
  controls.turn(0,-2);
  anchor.position.y=100;
  controls.place(view,.15);
  assert.ok(Math.abs(camera.position.distanceTo(anchor.position)-20)<1e-9);
  assert.ok(camera.position.y<81);
  anchor.position.y=2;
  controls.place(view,.15);
  assert.ok(Math.abs(camera.position.y-.15)<1e-9);
  assert.ok(camera.position.x>19);
  assert.ok(camera.getWorldDirection(new T.Vector3()).y>.999);
  controls.reset('aircraft');
  controls.place(view,.15);
  assert.ok(camera.position.y>2);
});

test('a panned camera keeps the eye above the floor while head yaw rotates the boom', () => {
  const camera = new T.PerspectiveCamera(), root = new T.Group();
  root.rotation.x = -Math.PI/2;
  root.position.y = 5;
  const view = {mode:'orbit', frame:root, anchor:root, offset:[0,0,0], forward:[1,0,0],
    up:[0,0,1], orbit:{angle:0,distance:10,tilt:-1.3,levelHorizon:true}};
  const controls = cameraSystem(T,camera,()=>modelCameraComponents(view));
  const state = controls.select('follow');
  state.pan.y = -2;
  controls.place(view,.5,Math.PI/2);
  controls.apply(10,0,false);
  assert(Math.abs(camera.position.y-.5)<1e-9);
  assert(Math.abs(camera.position.x)<1e-9);
  assert(Math.abs(camera.position.z+Math.sqrt(100-2.5**2))<1e-9);
});

test('a locked camera permits aiming and magnification while the seat stays fixed', () => {
  const camera = new T.PerspectiveCamera();
  const rig = cameraSystem(T,camera,()=>modelCameraComponents({mode:'firstPerson',lockPosition:true}));
  const seat = rig.select('pilot');
  camera.position.set(1,2,3);
  rig.pan(30,40,200);
  rig.turn(.3,.1);
  rig.zoom(.6);
  rig.keys.add('Numpad8');
  rig.apply(1,.1,false);
  assert.deepEqual(seat.look, {yaw:-.3,pitch:-.1});
  assert.equal(seat.zoom,.6);
  assert.equal(seat.pan.length(),0);
  assert.deepEqual(camera.position.toArray(),[1,2,3]);
});

test('first-person zoom avoids extreme edge magnification and reverses immediately',()=>{
  for(const aspect of [0.7,1,16/9,2,3.6]){
    const camera=new T.PerspectiveCamera(54,aspect);
    const rig=cameraSystem(T,camera,()=>modelCameraComponents({mode:'firstPerson'}));
    rig.select('seat');
    rig.projection(54);
    assert.equal(camera.fov,54);
    rig.zoom(10);
    rig.projection(54);
    const wide=camera.fov;
    const horizontal=f=>360/Math.PI*Math.atan(aspect*Math.tan(f*Math.PI/360));
    assert(wide>=54-1e-8 && wide<=74+1e-8);
    assert(horizontal(wide)<=Math.max(106,horizontal(54))+1e-8);
    rig.zoom(.95);
    rig.projection(54);
    assert(camera.fov<wide);
  }
});


test('camera input preserves screen steps, scroll units, phone framing and subject size',()=>{
  const keyboard=cameraGesture(1,-1,1,0,0,720);
  assert.deepEqual([keyboard.panX,keyboard.panY,keyboard.turnX,keyboard.turnY],[20,-20,.16,-.16]);
  for(const [mode,units] of [[0,720],[1,45],[2,1],[3,-6]]){
    assert.equal(cameraGesture(0,0,0,units,mode,720).scale,Math.exp(.72));
  }
  assert(Number.isFinite(cameraGesture(0,0,0,-10000,3,0).scale));
  const portrait=cameraFraming(48,.5,1,-1,0,.1);
  assert(Math.abs(Math.tan(portrait.vertical*Math.PI/360)*.5-Math.tan(48*Math.PI/360))<1e-12);
  assert(Math.abs(portrait.clearance-.16)<1e-12);
  assert.equal(cameraFraming(70,.25,1,-1,0,.02).vertical,100);
  assert.equal(cameraFraming(48,.5,0,-1,0,.02).vertical,48);
  assert.equal(cameraFraming(48,.5,0,3,1e4,.02).vertical,.75);
  assert(Math.abs(cameraFraming(48,.5,0,2,5,.02).vertical-360/Math.PI*Math.atan(.2))<1e-12);
});

test('planet zoom blends from a local orbit to a regional view with bounded lens and range',()=>{
  assert.deepEqual([undefined,0,-4,1e12].map(planetDistance),[115,115,38,384400000]);
  assert.deepEqual([650,1525,2400,250000].map(planetBlend),[0,.5,1,1]);
  assert.equal(cameraWorldZoom(250000,1).regional,1);
  const remote=cameraWorldZoom(10,0);
  assert.deepEqual([remote.range,remote.localDistance,remote.opacity],[250000,2400,1]);
  assert.equal(planetTangent(50,384400000),.03);
  const frame=planetFrame({latitude:90,longitude:0});
  assert(Math.abs(eyeToPlanet(0,0,0,frame).squaredOffset)<1e-12);
  for(const distance of [115,450,650,2400,250000,384400000]){
    const offset=planetOrbitOffset(distance,.6,.2);
    assert(Math.abs(Math.hypot(...offset)/distance-1)<1e-12);
  }
});

test('planet markers track lens aspect and cull horizon, viewport edge and behind-camera sites', () => {
  const {horizontal, vertical} = cameraWorldLens(60, 120, 2);
  const project = (x, y, z, up = 1) => geoMarker(x, y, z, horizontal, vertical, 0, 0, 1, 0, 0, 0, 0, 0, up);
  assert.deepEqual(project(horizontal, -vertical, -2), {shown: 1, left: 75, top: 75});
  assert.equal(project(0, 0, -1, -1).shown, 0);
  assert.equal(project(0, 0, -1, 0).shown, 0);
  assert.equal(project(horizontal * .99, 0, -1).shown, 0);
  assert.equal(project(0, -vertical * .99, -1).shown, 0);
  assert.equal(project(0, 0, 0).shown, 0);
  assert.equal(project(0, 0, 1).shown, 0);
});

test('planet grab follows an ellipsoid hit and releases the regional minimum on reset',()=>{
  const camera=new T.PerspectiveCamera(50,2);
  const viewport={getBoundingClientRect:()=>({left:20,top:40,width:800,height:400})};
  const navigation=planetNavigation(T,camera,viewport,()=>new T.Vector3(),{latitude:45,longitude:-73});
  const pose=()=>navigation.applyAnchor(400000,1.2,.4);
  pose();
  navigation.begin(420,240,400000);
  navigation.drag(520,240);
  pose();
  assert(!navigation.atIsland);
  assert.equal(navigation.minDistance,250000);
  assert(camera.position.toArray().every(Number.isFinite));
  navigation.reset();
  assert(navigation.atIsland);
  assert.equal(navigation.minDistance,38);
});

test('local chart coordinates round-trip and imagery wraps at the antimeridian without a seam', () => {
  assert.equal(geodeticText(worldOrigin), '42.0000° N 67.0000° W');
  assert.equal(geodeticText(worldOrigin, true), '42.00° N, 67.00° W');
  assert.equal(geodeticText({latitude: -89.999, longitude: 180}, true), '90.00° S, 180.00° E');
  assert.equal(geodeticText({latitude: -0, longitude: -180}), '0.0000° N 180.0000° W');
  const origin = {latitude:0, longitude:179.999};
  const point = geodetic(500, -500, origin);
  assert(point.longitude > 180);
  const [east, north] = local(point.latitude, point.longitude, origin);
  assert(Math.abs(east - 500) < 1e-8 && Math.abs(north + 500) < 1e-8);
  const bounds = {west:-500, south:-500, east:500, north:500};
  const {tiles} = viewTiles(bounds, 1, undefined, origin);
  assert.deepEqual(tiles.map(t => t.key), ['14/16383/8191', '14/16383/8192', '14/0/8191', '14/0/8192']);
  assert.equal(tiles[0].east, tiles[2].west);
  assert.equal(tiles[0].south, tiles[1].north);
  assert(tiles[2].url.endsWith('/14/8191/0.jpg'));
  assert.equal(viewTiles(bounds, 1, undefined, {latitude:86, longitude:0}).tiles.length, 0);
  assert.equal(viewTiles({west:-50000, east:50000, south:-50000, north:50000}, 1).tiles.length, 0);
});

test('planet flight crosses an antipode and returns to the same local orbit', () => {
  const site = {latitude:0, longitude:0}, camera = new T.PerspectiveCamera(50, 2);
  const navigation = planetNavigation(T, camera, null, () => new T.Vector3(), site);
  const pose = f => {
    navigation.fly(f);
    navigation.applyAnchor(400000, 1.2, .4);
    assert(camera.position.toArray().every(Number.isFinite));
    return camera.position.clone();
  };
  const start = pose(0);
  navigation.flyTo({latitude:0, longitude:180});
  assert(pose(0).distanceTo(start) < 1e-8);
  const halfway = pose(.5), end = pose(1);
  assert(halfway.distanceTo(start) > 8e6 && halfway.distanceTo(end) > 8e6);
  assert(end.distanceTo(start) > 12e6);
  assert.equal(navigation.minDistance, 250000);
  navigation.flyTo(site);
  assert(pose(1).distanceTo(start) < 1e-8);
  assert(navigation.atIsland);
});

test('ground contact tracks rotated geometry until the skid settles, then retains its height', () => {
  const mesh = new T.Mesh(new T.BoxGeometry(2, 4, 1));
  const support = groundSupport(mesh);
  mesh.position.y = 4;
  assert(!support(1));
  assert(support(3));
  assert.equal(mesh.position.y, 5);
  mesh.rotation.z = Math.PI / 2;
  assert(support(1, true));
  assert(Math.abs(mesh.position.y - 2) < 1e-12);
  mesh.rotation.z = 0;
  assert(support(2));
  assert(Math.abs(mesh.position.y - 3) < 1e-12);
  mesh.name = 'terrain';
  assert.equal(groundAt(mesh, new T.Vector3(), -10), 5);
  assert.equal(groundAt(mesh, new T.Vector3(10, 0, 0), -10), -10);
});
