import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import {generateViews} from '../build-weather-runtime.mjs';
import test from 'node:test';
import {runInNewContext} from 'node:vm';
import * as T from '../viewer/vendor/three.module.mjs';
import {finishWhaler} from '../viewer/marine-finishes.mjs';
import {committeeCloth, flagFabric} from '../viewer/committee-flag.mjs';
import {beaconState,bindSailStripe,bowFoamGrid,cruiserSurvey,cruiserSection,cruiserVertex,deckHit} from '../viewer/generated/earth-materials.mjs';
import {addSpawnedModel,modelSpawnEffects,scanEquipment} from '../viewer/model-spawn.mjs';
import {WaterReflectionBudget} from '../viewer/water-reflection-budget.mjs';
import {harborShadows, oceanProfiles, oceanProfile, oceanQuality, oceanPixelRatio, OceanResolution} from '../viewer/ocean-graphics.mjs';
import {GLTFLoader} from '../viewer/vendor/gltf-loader.mjs';
import {cabinCruiser} from '../viewer/motorboat.mjs';
import actions,{DrawingScale,RayBuffer,graphicsProfile,waterEffects} from '../viewer/gui-actions.mjs';
import {boundedOcean, oceanSurface} from '../viewer/ocean-surface.mjs';

test('the three graphics choices match the profiles and accept legacy links', async () => {
  const html = await readFile(new URL('../viewer/index.html', import.meta.url), 'utf8');
  const options = html.match(/<select id="quality"[^>]*>(.*?)<\/select>/s)[1];
  const entries = [...options.matchAll(/<option value="([^"]+)">([^<]+)<\/option>/g)];
  assert.deepEqual(entries.map(([,value,label])=>({value,label})),actions.quality.choices);
  const switches=html.match(/id="qualityEffects">(.*?)<\/div>/s)[1];
  for(const {value,label} of waterEffects.choices)assert.ok(switches.includes('value="'+value+'"><span>'+label+'</span>'));
  assert.deepEqual(actions.quality.choices.map(({value})=>value), Object.keys(oceanProfiles));
  assert.deepEqual(actions.quality.choices.map(({label})=>label), ['Low', 'Balanced', 'High']);
  assert.deepEqual(waterEffects.choices.map(({value})=>value),
    ['reflections','refraction','shadows','spray','breakers','shafts']);
  assert.equal(oceanQuality(false, 'fast', 'high'), 'low');
  assert.equal(oceanQuality(false, null, 'medium'), 'balanced');
  assert.equal(oceanQuality(true, 'constructor', 'low'), 'low');
  assert.equal(oceanQuality(false, 'unknown'), 'balanced');
  assert.equal(oceanQuality(true), 'low');
  const {low, balanced, high} = oceanProfiles;
  for (const key of ['pixels', 'mesh', 'foam', 'sky', 'capture', 'shadow', 'shafts']) {
    assert.ok(low[key] < balanced[key] && balanced[key] < high[key], key);
  }
});

test('raster and ray buffers use the GUI profile and respect the texture limit', () => {
  assert.equal(graphicsProfile('missing'),graphicsProfile(actions.quality.initialValue));
  assert.equal(graphicsProfile('constructor'),graphicsProfile(actions.quality.initialValue));
  for(const {value} of actions.quality.choices){
    const profile=graphicsProfile(value);
    const {pixels}=DrawingScale({ratio:3,limit:profile.previewLimit,scale:profile.previewScale});
    assert.equal(pixels,profile.previewLimit*profile.previewScale);
    const size=(width,height,limit)=>RayBuffer({width,height,deviceRatio:2,preset:profile.traceScale,limit});
    assert.deepEqual(size(3840,2160,1024),{columns:1024,rows:576});
    assert.deepEqual(size(720,1280,1024),{columns:576,rows:1024});
    assert.deepEqual(size(0,0,1024),{columns:1,rows:1});
    assert.equal(size(800,600,8192).columns,1600*profile.traceScale);
  }
});

test('graphics budgets cap large displays and high-DPI phones', () => {
  const {low, balanced, high} = oceanProfiles;
  assert.equal(oceanPixelRatio(low, true, 840, 420, 3), 1);
  assert.equal(oceanPixelRatio(balanced, false, 1920, 1080, 2), 1);
  assert.equal(oceanPixelRatio(high, false, 1920, 1080, 1), 4 / 3);
  assert.equal(oceanPixelRatio(high, false, 3840, 2160, 1), 2 / 3);
  for (const mobile of [false, true]) {
    for (const profile of Object.values(oceanProfiles)) {
      const ratio = oceanPixelRatio(profile, mobile, 2048, 1536, 3);
      assert.ok(2048 * 1536 * ratio ** 2 <= profile.pixels + 1);
      assert.equal(oceanPixelRatio(profile, mobile, 2048, 1536, 3, .8), ratio * .8);
    }
  }
});

test('resolution responds to repeated missed deadlines and waits for sustained headroom', () => {
  const budget = new OceanResolution(1000 / 30);
  let endMs = 0;
  function frames(count, gapMs, previousDrawMs = 10) {
    let changes = 0;
    for (let i = 0; i < count; i++) {
      endMs += gapMs;
      if (budget.sample({endMs, gapMs, previousDrawMs})) changes++;
    }
    return changes;
  }
  frames(10, 33);
  frames(1, 130);
  frames(30, 33);
  assert.equal(budget.scale, 1);
  assert.equal(frames(90, 50), 2);
  assert.ok(Math.abs(budget.scale - .6) < 1e-6);
  assert.equal(frames(240, 33, 26), 0);
  assert.equal(frames(100, 33), 0);
  budget.pause();
  assert.equal(frames(100, 33), 0);
  assert.equal(frames(140, 33), 1);
  budget.reset();
  assert.equal(budget.scale, 1);
});

// Run the classic viewer script with real Three objects and no browser image IO.
async function createOcean(sun, hobieSurface = false) {
  const source = await readFile(new URL('../viewer/atmosphere.js', import.meta.url), 'utf8');
  const THREE = {...T, TextureLoader: class { load() { return new T.Texture(); } }};
  const atmosphere = runInNewContext(source + '\natmosphere', {THREE});
  const scene = new T.Scene();
  const ocean = atmosphere(scene, {
    oceanSurface, sun, waterCaptureLayer: 3, objectDrawRange: 5500, cruiserSurface: !hobieSurface, hobieSurface,
    bowFoamGrid:bowFoamGrid(1), islandBed: {}, hasHullWake: true
  }, () => ({elevation: () => 0}), null);
  const sea = {tile: new Float32Array(1024).fill(.125), wind: 9, tide: .25};
  ocean.update(sea, sea);
  const hull = new Float32Array(4096).fill(.25);
  const bow = new Float32Array(1024).fill(.0625);
  ocean.updateHullSpectrum(hull, 0, 0, 64, bow);
  return ocean;
}

test('changing graphics preserves the Modelica snapshot and the displayed hull and bow fields', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const before = ocean.waterSnapshot(0, 0);
  const background = ocean.sampleSurface(0, 0);
  assert.ok(Math.abs(background - .375) < .001);
  for (const key of ['high', 'low', 'balanced', 'high']) {
    ocean.setQuality(oceanProfiles[key]);
    assert.deepEqual(ocean.waterSnapshot(0, 0), before);
    assert.equal(ocean.sampleSurface(0, 0), background);
    assert.equal(ocean.sampleSurface(0, 0, true), background + .3125);
    assert.equal(ocean.water.material.defines.OCEAN_DETAIL, oceanProfiles[key].detail);
  }
});

test('Whaler water clipping follows displayed hull poses and releases removed instances', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const {whalerLocal, whalerCenter, whalerCount, whalerSections} = ocean.U;
  const stations = Float64Array.from({length: 6 * 7 * 3}, (_, i) => i);
  const launch = new T.Group(), tender = new T.Group(), peer = new T.Group();
  launch.position.set(-41, -2, .2);
  launch.rotation.set(.13, -.18, 1.3, 'ZYX');
  peer.position.set(4, 2, -.21);
  ocean.updateWhalers(stations, launch, tender, [{group: peer}]);
  assert.equal(whalerCount.value, 3);
  assert.deepEqual([...whalerSections.value.slice(12, 18)], [42, 43, 44, 45, 46, 47]);
  const port = new T.Vector3(-.45, .91, .42);
  const world = launch.localToWorld(port.clone());
  assert.ok(world.applyMatrix4(whalerLocal.value[0]).distanceTo(port) < 1e-9);
  assert.ok(whalerCenter.value[2].equals(peer.position));
  launch.position.z += .34;
  tender.visible = false;
  ocean.updateWhalers(stations, launch, tender, []);
  assert.equal(whalerCount.value, 1);
  assert.ok(launch.position.clone().applyMatrix4(whalerLocal.value[0]).length() < 1e-9);
  ocean.updateWhalers(null, launch, tender, []);
  assert.equal(whalerCount.value, 0);
});

test('foam drifts with wind and current while the lip follows the faster crest', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const renderer = {getRenderTarget: () => null, setRenderTarget() {}, render() {}};
  const {tm, referenceWind, bearing, spectrumDrift, foamTravel} = ocean.U;
  function step(time, x = 0) {
    tm.value = time;
    ocean.updateWhitecaps(renderer, x, 0, 0, 0);
    return foamTravel.value.toArray().map(v => Math.round(v * 1000) / 1000);
  }
  referenceWind.value = 10;
  bearing.value = 0;
  step(120, 0);
  assert.deepEqual(step(121), [.25, 0, 2.4, 0]);
  bearing.value = Math.PI / 2;
  referenceWind.value = 8;
  assert.deepEqual(step(121, 15), [.25, 0, 2.4, 0], 'paused camera pan');
  spectrumDrift.value.set(.4, -.1);
  assert.deepEqual(step(121.5, 15), [.65, 0, 2.8, 1.1], 'wind turn and current');
});

test('the short waves follow the swell clock across packet gaps, pauses and restarts', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const modes = new Float64Array(48);
  function sample(time, displayTime, phase) {
    modes.set([1.5, .5, .04, phase]);
    ocean.U.tm.value = displayTime;
    ocean.updateShortWaves(modes, time);
    assert.equal(modes[3], phase);
    return ocean.U.shortModes.value[3];
  }
  assert.equal(sample(1, 1, 2), 2);
  assert.ok(Math.abs(sample(1.04, 1.03, 1.84) - 1.88) < 1e-6);
  assert.ok(Math.abs(sample(1.04, 1.06, 1.84) - 1.76) < 1e-6);
  assert.ok(Math.abs(sample(1.04, 1.04, 1.84) - 1.84) < 1e-6);
  assert.equal(sample(0, .02, 2), 2);
});

test('whitecaps advance on every presented water frame, including consecutive 60 Hz draws', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  let renders = 0;
  const renderer = {getRenderTarget: () => null, setRenderTarget() {}, render() { renders++; }};
  const {tm, bearing, foamTravel} = ocean.U;
  bearing.value = 0;
  for (const ms of [0, 16.7, 33.3, 50, 66.7, 100, 116.7, 150, 166.7, 200]) {
    tm.value = ms / 1000;
    ocean.updateWhitecaps(renderer, 0, 0, 0, 0);
    assert.ok(Math.abs(foamTravel.value.z - 2.4 * tm.value) < 1e-6, 'crest at ' + ms + ' ms');
  }
  ocean.updateWhitecaps(renderer, 0, 0, 0, 0);
  assert.equal(renders, 10, 'pause holds both the crest and the history pass');
});

test('a sky-only frame cannot bind old reflection or transmission attachments', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const renderer = {capabilities: {}, setRenderTarget() {}, setClearColor() {}, render() {},
    getDrawingBufferSize: size => size.set(800, 500)};
  const camera = new T.PerspectiveCamera();
  camera.position.z = 5;
  for (const profile of [oceanProfiles.low, oceanProfile('low', true), oceanProfiles.high]) {
    ocean.setQuality(profile);
    for (const sampler of ['reflection', 'reflectionDepth', 'transmission', 'transmissionDepth']) {
      assert.equal(ocean.U[sampler].value, null);
    }
    if (profile.skipCaptures) continue;
    ocean.capture(renderer, camera);
    assert.equal(ocean.U.planarCapture.value, 2);
    assert.equal(ocean.U.reflection.value.image.width, 512 * profile.capture);
    assert.equal(ocean.U.transmission.value.image.height, 320 * profile.capture);
  }
});

test('planar refraction compiles and captures only when the quality profile enables it', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const renderer = {capabilities: {}, setRenderTarget() {}, setClearColor() {}, render() {},
    getDrawingBufferSize: size => size.set(800, 500)};
  const camera = new T.PerspectiveCamera();
  camera.position.z = 5;
  for (const [quality, disabled, refraction] of [
    ['balanced', [], false], ['high', [], true], ['high', ['refraction'], false], ['high', [], true],
  ]) {
    ocean.setQuality(oceanProfile(quality, false, disabled));
    assert.equal(Boolean(ocean.water.material.defines.PLANAR_REFRACTION), refraction);
    ocean.capture(renderer, camera);
    assert.equal(ocean.U.planarCapture.value, refraction ? 2 : 1);
    assert.equal(Boolean(ocean.U.transmission.value), refraction);
  }
});

test('close sun shadows track a moving deck through heave and camera orbit', () => {
  const sun = new T.DirectionalLight();
  const renderer = {shadowMap: {}, capabilities: {maxTextureSize: 2048}};
  const shadows = harborShadows(T, renderer, sun);
  shadows.configure(oceanProfiles.high.shadow);
  assert.equal(renderer.shadowMap.type, T.PCFSoftShadowMap);
  assert.equal(sun.shadow.mapSize.x, 2048);
  const direction = new T.Vector3(3, 4, 5).normalize();
  function project(center, orbit) {
    shadows.update(direction, center.clone().add(orbit), center);
    sun.updateMatrixWorld();
    sun.shadow.updateMatrices(sun);
    return center.clone().add(new T.Vector3(.5, 1, .25)).applyMatrix4(sun.shadow.matrix);
  }
  const first = project(new T.Vector3(10.49, 4, .1), new T.Vector3(5, 3, 2));
  const next = project(new T.Vector3(11.64, 3.47, .29), new T.Vector3(-2, 5, 3));
  assert.ok(first.distanceTo(next) < 1e-9);
  shadows.dispose();
});

test('island overview shadows cover the scenery at the camera aim', () => {
  const sun = new T.DirectionalLight();
  const shadows = harborShadows(T, {shadowMap: {}}, sun);
  const eye = new T.Vector3(-34, -78, 69);
  const aim = new T.Vector3(0, -1, 0);
  shadows.configure(oceanProfiles.balanced.shadow);
  shadows.update(new T.Vector3(3, 4, 5).normalize(), eye, eye, false, null, aim);
  sun.updateMatrixWorld();
  sun.shadow.updateMatrices(sun);
  assert.ok(sun.target.position.equals(aim));
  assert.equal(sun.shadow.camera.right, 64);
  const projected = aim.clone().applyMatrix4(sun.shadow.matrix);
  assert.ok(Math.abs(projected.x - .5) < 1e-8 && Math.abs(projected.y - .5) < 1e-8);
  assert.ok(projected.z > 0 && projected.z < 1);
  shadows.dispose();
});

test('boardwalk ropes stay on fixed shadow texels as walkers step, bob and turn', () => {
  const sun = new T.DirectionalLight();
  const shadows = harborShadows(T, {shadowMap: {}}, sun);
  const walk = new T.Sphere(new T.Vector3(36, 38, 4), 9.4);
  const direction = new T.Vector3(3, 4, 5).normalize();
  function project(center, eye) {
    shadows.update(direction, eye, center, false, walk);
    sun.updateMatrixWorld();
    sun.shadow.updateMatrices(sun);
    return new T.Vector3(36, 37, 5).applyMatrix4(sun.shadow.matrix);
  }
  for (const preset of [oceanProfiles.balanced, oceanProfiles.high]) {
    shadows.configure(preset.shadow);
    const first = project(new T.Vector3(36, 37, 4), new T.Vector3(38, 37, 5));
    const next = project(new T.Vector3(37.23, 37, 4.03), new T.Vector3(36, 36, 5));
    assert.ok(first.distanceTo(next) < 1e-12);
    assert.ok(sun.shadow.camera.right > walk.radius);
    assert.ok(.036 * preset.shadow / (2 * sun.shadow.camera.right) >= 3);
    project(walk.center, new T.Vector3(36, 38, 50));
    assert.equal(sun.shadow.camera.right, 27);
  }
  shadows.dispose();
});

test('cruiser close-ups resolve a rail and restore the harbor shadow coverage on zoom out', () => {
  const sun = new T.DirectionalLight();
  const shadows = harborShadows(T, {shadowMap: {}}, sun);
  shadows.configure(oceanProfiles.high.shadow);
  const width = () => sun.shadow.camera.right - sun.shadow.camera.left;
  const harbor = width();
  const direction = new T.Vector3(3, 4, 5).normalize();
  const update = (range, cruiser) => shadows.update(direction, new T.Vector3(range, 0, 0), new T.Vector3(), cruiser);
  update(4, true);
  assert.ok(.02 * sun.shadow.mapSize.x / width() >= 4);
  const close = width();
  update(15, true);
  assert.ok(width() > close && width() < harbor);
  update(30, true);
  assert.equal(width(), harbor);
  update(4, false);
  assert.equal(width(), harbor);
  shadows.dispose();
});

test('switching shadows releases the previous target and keeps the sun direction', () => {
  const sun = new T.DirectionalLight();
  const renderer = {shadowMap: {}};
  const shadows = harborShadows(T, renderer, sun);
  const direction = new T.Vector3(3, 4, 5).normalize();
  shadows.configure(oceanProfiles.high.shadow);
  shadows.update(direction, new T.Vector3(10, 4, 3), new T.Vector3(10, 4, 0));
  assert.ok(renderer.shadowMap.needsUpdate && sun.castShadow);
  let released = 0;
  sun.shadow.map = {dispose() { released++; }};
  shadows.configure(oceanProfiles.low.shadow);
  assert.equal(released, 1);
  assert.equal(sun.castShadow, false);
  assert.ok(sun.position.clone().normalize().distanceTo(direction) < 1e-10);
  shadows.dispose();
});

test('missed frames shed the remaining reflection pass and recovery honors the preset', () => {
  const budget = new WaterReflectionBudget(20);
  budget.reset(0, 2);
  assert.equal(budget.level, 2);
  let endMs = 0;
  function sample(gapMs) {
    endMs += gapMs;
    budget.sample({endMs, gapMs, previousDrawMs: gapMs - 10, time: endMs / 1000}, true);
  }
  for (let i = 0; i < 28; i++) sample(40);
  assert.equal(budget.level, 3);
  for (let i = 0; i < 500; i++) sample(20);
  assert.equal(budget.level, 2);
  budget.reset(0);
  assert.equal(budget.level, 0);
});

test('render effects can be limited without changing the shared preset', () => {
  const medium = oceanProfile('balanced', false);
  assert.ok(!medium.skipCaptures && !medium.refraction && medium.spray);
  const low = oceanProfile('low', false);
  assert.ok(low.skipCaptures && !low.spray && low.breakers);
  const off = oceanProfile('high', false, ['reflections','shadows','spray','breakers','shafts']);
  assert.ok(off.skipCaptures && !off.refraction && !off.spray && !off.breakers);
  assert.equal(off.shadow + off.shafts, 0);
  const reflectionOnly = oceanProfile('high', false, ['refraction']);
  assert.ok(!reflectionOnly.skipCaptures && !reflectionOnly.refraction);
  const full = oceanProfile('high', false);
  assert.ok(!full.skipCaptures && full.refraction && full.shadow && full.spray && full.breakers && full.shafts);
  assert.equal(oceanProfile('high', true).shadow, 1024);
});

test('Low on mobile keeps foam and bow detail without planar scene passes', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const mobile = oceanProfile('low', true);
  ocean.setQuality(mobile, true);
  assert.equal(mobile.skipCaptures, true);
  const defines = ocean.water.material.defines;
  assert.equal(defines.SIMPLE_SURFACE, 1);
  assert.equal(defines.OCEAN_DETAIL, 1);
  assert.equal(defines.DISABLE_STERN_FOAM, undefined);
  assert.equal(defines.DISABLE_BOW_FIELD, undefined);
  assert.ok(oceanProfile('low', false).skipCaptures);
});

test('water follows the current sun map across shadow quality changes', async t => {
  const sun = new T.DirectionalLight();
  const ocean = await createOcean(sun);
  t.after(ocean.dispose);
  const {water, U} = ocean;
  sun.castShadow = true;
  water.onBeforeRender();
  assert.equal(U.shadowTexel.value, 0);
  for (const width of [2048, 1024]) {
    const map = new T.WebGLRenderTarget(width, width);
    sun.shadow.map = map;
    water.onBeforeRender();
    assert.equal(U.harborLight.value, sun.shadow.matrix);
    assert.equal(U.harborDepth.value, map.texture);
    assert.equal(U.shadowTexel.value, 1 / width);
    map.dispose();
  }
  sun.castShadow = false;
  water.onBeforeRender();
  assert.equal(U.harborDepth.value, null);
  assert.equal(U.shadowTexel.value, 0);
});

test('the cruiser water mask inverts the physical loft at every plating seam', () => {
  const {stations,plating,sides} = cruiserSurvey;
  const bow = stations.at(-1)[0];
  const grid = bowFoamGrid(1);
  assert.ok(grid.extent / 2 > bow);
  assert.ok(grid.extent > bowFoamGrid(0).extent);
  assert.ok(Math.abs(grid.y * 2 + grid.spacing * (grid.rows - 1)) < 1e-10);
  for (const [station,beam,top,keel] of stations) {
    for (const [f,t] of plating.slice(1)) {
      const vertex = cruiserVertex(station,beam,top,keel,bow,1,f,t);
      const section = cruiserSection(station,vertex.z,beam,top,keel,bow);
      assert.ok(Math.abs(section.width - Math.abs(vertex.y)) < 1e-10);
      if (station > 0) assert.ok(Math.abs(section.stem - vertex.x) < 1e-10);
    }
  }
  for (const [side] of sides) {
    for (const [station,fraction] of cruiserSurvey.fixtures) {
      assert.ok(Math.abs(side) === 1 && fraction > 0 && fraction < 1);
      assert.ok(station >= stations[0][0] && station <= bow);
    }
  }
});

test('searchlight depth retains the nearest deck regardless of survey order', () => {
  const panels = cruiserSurvey.decks;
  const trace = (rows,dx,dy,dz) => rows.reduce((range,panel) =>
    deckHit(0,0,3,dx,dy,dz,range,...panel).distance_m,48);
  const hit = trace(panels,0,0,-1);
  assert.ok(hit > 0 && hit < 1);
  assert.equal(trace([...panels].reverse(),0,0,-1),hit);
  assert.equal(trace(panels,0,1,0),48);
  assert.equal(trace(panels,0,0,1),48);
});

// Parse the actual export in Node. Only the browser needs to decode image data.
generateViews(undefined, {meshesOnly:true});
const bytes = await readFile(new URL('../../../modelica/packs/RumPakStd/Entities/SeaRaySundancer320/Resources/Visualization/sundancer-320.glb', import.meta.url));
const loader = new GLTFLoader();
loader.register(() => ({name: 'testTextures', loadTexture: async () => new T.Texture()}));
const {scene: sundancer} = await loader.parseAsync(bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.length), '');
sundancer.rotation.x = Math.PI / 2;
sundancer.traverse(o => {o.userData.sharedVehicleAsset = true;});
function testCruiser() {
  return cabinCruiser(T, undefined, undefined, undefined, sundancer.clone(true));
}

test('Sundancer viewer asset matches the editable Blender scene', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/SeaRaySundancer320/Resources/Source/Sundancer320.blend', import.meta.url);
  const digest = createHash('sha256').update(await readFile(file)).digest('hex');
  assert.equal(sundancer.userData.sundancerSource, digest, 'Re-export Sundancer320.blend using packages/lab/authoring/Entities/SeaRaySundancer320/export_sundancer.py');
  const mapped = new Set();
  sundancer.traverse(({material}) => {
    if (material?.map && material.normalMap && material.roughnessMap) mapped.add(material.name);
  });
  for (const name of ['Satin steel', 'Graphite', 'Gelcoat.001', 'Saddle', 'Quartz', 'Canvas', 'Driftwood', 'Linen']) {
    assert.ok(mapped.has(name), name);
  }
});

test('the three Sundancer bow backrests recline aft with the headrests', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  cruiser.group.updateMatrixWorld(true);
  const seats = cruiser.group.getObjectByName('Furnishings');
  for (const y of [-.487, 0, .487]) {
    const front = z => new T.Raycaster(new T.Vector3(3.5, y, z), new T.Vector3(-1, 0, 0), 0, 1.2)
      .intersectObject(seats, true)[0].point.x;
    assert.ok(front(1.43) - front(1.58) > .03);
    assert.ok(front(1.72) < front(1.43));
  }
});

test('Sundancer hull windows span the cabin without intervening opaque hull triangles', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  cruiser.group.updateMatrixWorld(true);
  const windows = cruiser.group.getObjectByName('HullWindows');
  assert.ok(windows.material.transparent);
  for (const sign of [-1, 1]) {
    const panel = cruiser.group.getObjectByName(sign < 0 ? 'Panel6' : 'Panel3');
    for (let i = 0; i < 28; i++) {
      const ray = new T.Raycaster(new T.Vector3(1.4 + i * .065, sign * 2, .70 + i * .005),
        new T.Vector3(0, -sign, 0), 0, 1);
      assert.ok(ray.intersectObject(windows).length);
      assert.equal(ray.intersectObject(panel).length, 0);
    }
  }
});

test('full-height glazing opens over the port steps and leaves the starboard helm covered', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  const {group, deckObjects} = cruiser;
  function advance(time) {
    cruiser.update(time, 0, 0, [false, false, 0, 0]);
    group.updateMatrixWorld(true);
  }
  const hit = (object, x, y, z) => new T.Raycaster(new T.Vector3(x, y, z),
    new T.Vector3(1, 0, 0), 0, 2.4).intersectObject(object, true).length > 0;
  const port = deckObjects.get('windshield');
  const fixed = group.getObjectByName('Glazing');
  advance(0);
  for (const height of [1.34, 1.88, 2.04]) assert.ok(hit(port, 0, .79, height));
  assert.ok(hit(fixed, 0, -.55, 2.04));
  const pivots = group.getObjectsByProperty('name', 'Windshield wiper');
  const mounts = pivots.map(p => p.getWorldPosition(new T.Vector3()).y);
  cruiser.toggleWindshield();
  advance(.97);
  for (const height of [1.34, 1.88, 2.04]) assert.equal(hit(port, 0, .79, height), false);
  assert.ok(hit(fixed, 0, -.55, 2.04));
  assert.equal(pivots[0].getWorldPosition(new T.Vector3()).y, mounts[0]);
  assert.ok(pivots[1].getWorldPosition(new T.Vector3()).y < mounts[1] - .65);
  cruiser.toggleWindshield();
  advance(2);
  assert.ok(hit(port, 0, .79, 1.88));
  for (const y of [-.10, .16, .41]) {
    for (const z of [.63, .95, 1.29]) assert.ok(hit(deckObjects.get('cabin'), -.5, y, z));
  }
});

test('Sundancer keeps the cockpit clear for the hoist and the spotlight off the sunroof', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  const {group, searchlight} = cruiser;
  assert.equal(group.getObjectByName('TeakTable'), undefined);
  const {x, y, z} = searchlight.swivel.position;
  assert.ok(x > .97 && x < 1.08 && Math.abs(y) < .001 && z > 2.35);
  cruiser.update(0, 0, 0, [true, false, .4, .2]);
  const lens = searchlight.light.getWorldPosition(new T.Vector3());
  assert.ok(lens.x > x && lens.z < z);
  const keeper = group.getObjectByName('Folding magnet keeper');
  cruiser.setLift(1, undefined, undefined, true);
  assert.equal(keeper.visible, false);
  cruiser.setLift(.5);
  assert.equal(keeper.visible, false);
  cruiser.setLift(1);
  assert.ok(keeper.visible);
});

test('both cruiser wipers remain on the raked windshield through their sweep', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  const glass = cruiser.group.getObjectByName('Glazing').children.find(o => o.material.transparent);
  const glassAt = (y, z) => new T.Raycaster(new T.Vector3(0, y, z),
    new T.Vector3(1, 0, 0)).intersectObject(glass)[0].point;
  cruiser.group.updateMatrixWorld();
  const pane = new T.Plane().setFromCoplanarPoints(glassAt(-.6, 1.7), glassAt(.2, 1.7), glassAt(.2, 2));
  const wipers = cruiser.group.getObjectsByProperty('name', 'Windshield wiper');
  assert.equal(wipers.length, 2);
  for (const angle of [0, .68, 1.35]) {
    cruiser.setWiper(angle);
    cruiser.group.updateMatrixWorld();
    for (const pivot of wipers) {
      const blade = pivot.children[1];
      for (const y of [-.155, .155]) {
        const p = blade.localToWorld(new T.Vector3(0, y, 0));
        assert.ok(Math.abs(pane.distanceToPoint(p)) < .025);
        assert.ok(Math.abs(p.y) < 1.08);
      }
    }
  }
});

test('stern releases follow wet volume, forward speed and loss of aeration', () => {
  const {contact, spread, pixel} = oceanSurface.materials.sternTrack;
  const release = speed => contact(10, 4, .042, 11, 4, .1, 2, 1, speed, 1);
  assert.equal(release(-2).strength, 0);
  const {east, north, strength, breaking} = release(9);
  assert.deepEqual([east, north, strength, breaking], [8.5, 3, 1, 1]);
  const newborn = spread(0, 0, strength, breaking, 1);
  const older = spread(2, 0, strength, breaking, 1);
  assert.equal(newborn.opacity, 1);
  assert.ok(older.opacity < newborn.opacity && older.width > newborn.width);
  assert.equal(spread(5, 0, strength, breaking, 1).opacity, 0);
  assert.equal(pixel(.5, 0, 1, 0, 1, 0, .4, .2, .8, -.4), 255 * (.8 - .2));
  assert.equal(pixel(.5, .5, 1, 0, 1, 0, .4, .2, .8, -.4), 0);
});

test('spray points outboard and transom foam follows each release rather than the current heading', () => {
  const {course, spray, shoulders} = oceanSurface.materials.sternTrack;
  const {heading, speed} = course(0, 0, 4, 0, -1);
  assert.deepEqual([heading, speed], [0, 0]);
  for (const hull of [0, 1]) {
    const jet = spray(hull, heading, 0, 0, 1, 0, .375, 2, 0, .25);
    const side = hull ? -1 : 1;
    assert.deepEqual([jet.midJetN, jet.bowJetN, jet.midArea, jet.bowArea], [.16*side, .095*side, .125, .25]);
  }
  const fresh = shoulders(0, 0, 0, 1, -1, 0, 1);
  const old = shoulders(20, 0, 0, 1, 0, -1, 1);
  assert.equal(fresh.portN, 1.85);
  assert.equal(fresh.starboardN, -1.85);
  assert.ok(old.starboardE > fresh.portN && old.strength < fresh.strength);
  assert.equal(shoulders(1, 0, 0, 1, -1, 0, 0).strength, 0);
  assert.equal(shoulders(1, 0, 0, 1, -20, 0, 1).strength, 0);
});

test('a lifted hull leaves a gap while the other stern keeps its trail', async t => {
  const source = await readFile(new URL('../viewer/atmosphere.js', import.meta.url), 'utf8');
  const {sternFoamField, sailingFoam} = runInNewContext(
    source + '\n({sternFoamField, sailingFoam})', {THREE: T});
  const {sternTrack} = oceanSurface.materials;
  const uniforms = {spectrumDrift: {value: new T.Vector2(1, -.5)}};
  const field = sternFoamField(uniforms, sternTrack);
  t.after(field.dispose);
  const track = sailingFoam(uniforms, field, sternTrack);
  function record(x, time, lifted = false) {
    const strips = new Float32Array(36);
    strips.set([x + 1, -2, lifted ? 0 : .04, x + 2, -2, 0]);
    strips.set([x + 1, 1, .04, x + 2, 1, 0], 18);
    track.sample(strips, time, 7, true);
  }
  const region = uniforms.sternFoamRegion.value;
  const map = uniforms.sternFoamMap.value;
  function red(east, north) {
    const {data, width, height} = map.image;
    const i = Math.floor((east - region.x) * region.z * width);
    const j = Math.floor((north - region.y) * region.w * height);
    return data[4 * (j * width + i)];
  }
  record(-4, 0);
  record(-2, .1);
  record(0, .2, true);
  record(2, .3);
  record(4, .4);
  assert.ok(red(-3, -1.5) > 0 && red(3, -1.5) > 0);
  assert.equal(red(0, -1.5), 0);
  assert.ok(red(0, 1.5) > 0);
  const version = map.version;
  record(5, .4);
  assert.equal(map.version, version);
  record(6, 1);
  assert.equal(region.z, 0);
  record(7, 1.1);
  assert.ok(region.z > 0);
  record(5, .5);
  assert.equal(region.z, 0);
});

test('wake inspection follows texture interpolation, drift and interrupted deliveries', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const frame = new Float32Array(4096);
  frame[1] = -.25;
  ocean.updateHullSpectrum(frame, 4, 6, 64);
  ocean.U.spectrumBlend.value = .25;
  ocean.U.spectrumDrift.value.set(1, 1.5);
  const grid = ocean.readWakeGrid();
  assert.equal(grid.east, 1);
  assert.equal(grid.north, 1.5);
  assert.equal(grid.values[1], .125);
  assert.equal(grid.values[0], .1875);
  assert.equal(grid.focus, ocean.U.boat.value);
  assert.equal(grid.wakeWeight(32, grid.length), 0);
  ocean.updateHullSpectrum(new Float32Array(4096), 4, 6, 64);
  ocean.U.spectrumBlend.value = 0;
  assert.equal(ocean.readWakeGrid().values[1], .125);
  ocean.U.spectrumBlend.value = .5;
  assert.equal(ocean.readWakeGrid().values[1], .0625);
  assert.equal(frame[1], -.25);
});

test('split wake contours subtract the incident field at both ends of a blend', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const tile = value => new Float32Array(4096).fill(value);
  ocean.updateSpectrum(tile(.75), 0, 0, 64, tile(.125));
  ocean.updateSpectrum(tile(-.5), 0, 0, 64, tile(-.25));
  ocean.U.spectrumBlend.value = .5;
  assert.equal(ocean.readWakeGrid().values[0], -.0625);
});

test('Hobie touch profiles resize the water lattice and its foam field together', async t => {
  const ocean = await createOcean(undefined, true);
  t.after(ocean.dispose);
  for (const [quality, mobile, span, foam, near, far] of [
    ['low', true, 48, 192, 4, 10], ['balanced', true, 96, 320, 4, 10],
    ['high', true, 192, 512, 9, 21], ['balanced', false, 136, 512, 9, 21],
  ]) {
    ocean.setQuality(oceanProfile(quality, mobile), mobile);
    const {position,waterLevel}=ocean.water.geometry.attributes;
    assert.equal(position.getX(0), -waterLevel.getX(0) * span / 2);
    assert.equal(position.getX(position.count-1), 5628);
    assert.equal(ocean.U.whitecapMap.value.image.width, foam);
    assert.deepEqual(ocean.U.shortWaveRange.value.toArray(), [near,far]);
  }
});

test('surveyed water uses ENU lighting and advects the cloud map on the simulation clock', t => {
  const scene = new T.Scene(), controller = new AbortController();
  const renderer = {getRenderTarget: () => null, setRenderTarget() {}, render() {}};
  const water = boundedOcean(T, scene, renderer, [0,3,4], {wind:2}, controller.signal);
  t.after(() => controller.abort());
  const {sunDir,moonDir,cloudTravel} = scene.children[0].material.uniforms;
  assert.ok(sunDir.value.distanceTo(new T.Vector3(0,.6,.8))<1e-12);
  water.setWeather(3, new T.Vector3(3,0,4), 1);
  assert.ok(sunDir.value.distanceTo(new T.Vector3(.6,-.8,0))<1e-12);
  assert.ok(moonDir.value.distanceTo(sunDir.value.clone().negate())<1e-12);
  const camera = new T.PerspectiveCamera();
  water.draw(camera, 7);
  assert.deepEqual(cloudTravel.value.toArray(), [21,0]);
  water.draw(camera, .5);
  assert.deepEqual(cloudTravel.value.toArray(), [1.5,0]);
  water.setWeather(5, new T.Vector3(3,0,4), 1, {weather:{east:3,north:-2}});
  water.draw(camera, 2);
  assert.equal(scene.children[0].visible, false);
  assert.deepEqual(cloudTravel.value.toArray(), [1.5,0], 'Earth supplies the replacement sky');
});

test('water rings halve resolution and meet at the same world lattice on either side of zero', t => {
  const geometry = oceanSurface.waterMesh(T, oceanProfiles.high.mesh, 5628);
  t.after(() => geometry.dispose());
  const {position, waterLevel} = geometry.attributes;
  const rings = new Map();
  for (let i = 0; i < position.count; i++) {
    const cell = waterLevel.getX(i);
    if (!rings.has(cell)) rings.set(cell, {inner: Infinity, outer: 0});
    const ring = rings.get(cell);
    const radius = Math.max(Math.abs(position.getX(i)), Math.abs(position.getY(i)));
    ring.inner = Math.min(ring.inner, radius);
    ring.outer = Math.max(ring.outer, radius);
  }
  assert.deepEqual(rings.get(1/16), {inner: 0, outer: 6});
  let last = 0;
  for (const [cell, ring] of rings) {
    if (last) {
      assert.equal(cell, last * 2);
      assert.equal(ring.inner, rings.get(last).outer);
      for (const center of [-5.32, -.001, 0, .5, 7.03]) {
        const edge = step => {
          const values = new Set();
          for (let y = -ring.inner; y <= ring.inner; y += step) {
            const world = Math.floor(center / step) * step + y;
            values.add(Math.floor(world / cell) * cell);
          }
          return values;
        };
        assert.deepEqual(edge(last), edge(cell));
      }
    }
    last = cell;
  }
  assert.equal(rings.get(last).outer, 5628);
  const indices = geometry.index.array;
  let area = 0;
  for (let i = 0; i < indices.length; i += 3) {
    const a = indices[i], b = indices[i+1], c = indices[i+2];
    const x = j => position.getX(j), y = j => position.getY(j);
    const twice = (x(b)-x(a))*(y(c)-y(a)) - (x(c)-x(a))*(y(b)-y(a));
    assert.ok(twice > 0);
    area += twice / 2;
  }
  assert.equal(area, (2 * 5628) ** 2);
});

test('boarding water drains independently of cabin flooding and stays inside the V bottom', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  const part = name => cruiser.group.getObjectByName(name);
  const flood = new Float64Array(30);
  function update(level, bow = 0, cockpit = 0, flow = 0) {
    for (let i = 0; i < 6; i++) {
      flood[5*i] = .09;
      flood[5*i+3] = level;
    }
    cruiser.updateDamage(Array(6).fill(100), flood, [], 1, bow, cockpit, [flow, flow]);
  }
  update(-.54, .11, .06, .005);
  assert.ok(part('Bow lounge flood surface').visible);
  assert.ok(part('Cockpit flood surface').visible);
  assert.ok(part('Companionway inflow').visible);
  assert.equal(part('Cabin flood surface').visible, false);
  for (const index of [3, 6]) {
    const {geometry, position} = part('Bilge water ' + index);
    const {start, count} = geometry.drawRange;
    assert.ok(count > 0 && count < geometry.index.count);
    for (const i of geometry.index.array.slice(start, start + count)) {
      const beam = Math.abs(geometry.attributes.position.getY(i));
      assert.ok(beam < .5);
      assert.ok(position.z > -.76 + beam * Math.tan(21 * Math.PI / 180));
    }
  }
  update(.39);
  assert.equal(part('Bow lounge flood surface').visible, false);
  assert.equal(part('Cockpit flood surface').visible, false);
  assert.equal(part('Companionway inflow').visible, false);
  assert.equal(part('Bilge water 3').visible, false);
  assert.ok(part('Cabin flood surface').visible);
  assert.equal(cruiser.cabinWaterLevel, .39);
  update(-.65);
  assert.equal(part('Cabin flood surface').visible, false);
});

test('flood surfaces stay level in world space and rebound when the boat rolls', t => {
  const cruiser = testCruiser();
  t.after(cruiser.dispose);
  const hull = cruiser.group;
  const flood = new Float64Array(30);
  for (let i = 0; i < 6; i++) {
    flood[5*i] = .3;
    flood[5*i+3] = i%3 === 2 ? .46 : -.36;
  }
  function sample(time) {
    cruiser.updateDamage(Array(6).fill(100), flood, [], time, .18, .22);
    hull.updateMatrixWorld();
  }
  function heights(name) {
    const mesh = hull.getObjectByName(name);
    const {attributes, index, drawRange} = mesh.geometry;
    const p = new T.Vector3();
    const points = index.array.slice(drawRange.start, drawRange.start + drawRange.count);
    assert.ok(mesh.visible && points.length);
    return Array.from(points, i => p.fromBufferAttribute(attributes.position,i).applyMatrix4(mesh.matrixWorld).z);
  }
  hull.rotation.set(.08,-.03,1.2,'ZYX');
  sample(0);
  for (const name of ['Cabin flood surface','Cockpit flood surface','Bow lounge flood surface','Bilge water 1']) {
    const h = heights(name);
    assert.ok(Math.max(...h)-Math.min(...h)<.001, name);
  }
  hull.rotation.x = -.08;
  const cross = () => cruiser.cabinSurfaceAt(2, .8) - cruiser.cabinSurfaceAt(2, -.8);
  sample(1/30);
  const initial = cross();
  assert.ok(initial > 0);
  let peak = initial;
  for (let i = 2; i <= 90; i++) {
    sample(i/30);
    peak = Math.max(peak,cross());
  }
  assert.ok(peak > initial+.02);
  assert.ok(cross() < peak);
});

test('hull probes shelter incident waves and chop while keeping the local bow displacement', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const {boat, shortWaveRange, shortModes, referenceWind} = ocean.U;
  boat.value.set(46, 17, Math.PI / 2, 0);
  const base = ocean.sampleSurface(46, 17);
  const surface = ocean.sampleSurface(46, 17, true);
  assert.ok(Math.abs(surface - base - (.32 * .25 + .0625)) < 1e-6);
  shortWaveRange.value.set(60, 80);
  shortModes.value.set([0, 0, -.1, 0]);
  referenceWind.value = 12;
  assert.equal(ocean.sampleHullWater(46, 17), surface);
  const sheltered = ocean.sampleSurface(52, 17, true);
  assert.ok(Math.abs(ocean.sampleHullWater(52, 17) - sheltered + .032) < 1e-6);
  referenceWind.value = 2;
  assert.equal(ocean.sampleHullWater(52, 17), sheltered);
});

test('the downwind swell face shelters chop while crosswind waves stay exposed', async t => {
  const ocean = await createOcean();
  t.after(ocean.dispose);
  const {bearing, shortModes, shortWaveRange, swell, referenceWind} = ocean.U;
  shortWaveRange.value.set(10, 20);
  referenceWind.value = 12;
  shortModes.value.set([0, 0, -.1, 0]);
  const chop = (phase, direction) => {
    bearing.value = direction;
    swell.value.set(1.7, phase - .6, .1, 0);
    return ocean.sampleHullWater(6, 0) - ocean.sampleSurface(6, 0, true);
  };
  assert.ok(Math.abs(chop(0, 0) + .1) < 1e-6);
  assert.ok(Math.abs(chop(Math.PI, 0) + .038) < 1e-6);
  assert.ok(Math.abs(chop(Math.PI, Math.PI / 2) + .1) < 1e-6);
  assert.ok(Math.abs(chop(0, Math.PI) + .038) < 1e-6);
});

test('the committee cloth keeps ENU displacements on a pitching, turning launch', () => {
  const launch = new T.Group();
  launch.rotation.set(.15, -.08, 2, 'ZYX');
  const cloth = committeeCloth(T, launch, new T.MeshBasicMaterial(), 2.4);
  const vertices = cloth.flag.geometry.attributes.position;
  const data = new Float64Array(vertices.count * 3);
  data.set([.4, .7, -.1], data.length - 3);
  cloth.updateFlag({has: name => name === 'flag.vertex', get: () => data});
  launch.updateMatrixWorld(true);
  const fly = new T.Vector3().fromBufferAttribute(vertices, vertices.count - 1);
  const offset = cloth.flag.localToWorld(fly).sub(cloth.flag.getWorldPosition(new T.Vector3()));
  assert.ok(offset.distanceTo(new T.Vector3(.4, .7, -.1)) < 1e-6);
  assert.ok(cloth.flagOutline().some(x => Math.abs(x - .7) < 1e-6));
  cloth.flag.geometry.dispose();
  cloth.flag.material.dispose();
});

test('moving equipment reverses its reveal without a jump and restores the original material', () => {
  for (const axis of ['y','z']) {
    const scene=new T.Scene(),renderer={localClippingEnabled:false},controller=new AbortController();
    const effects=modelSpawnEffects(T,scene,renderer,controller.signal,axis);
    const original=new T.MeshStandardMaterial(),geometry=new T.BoxGeometry(2,2,2);
    const mesh=addSpawnedModel(scene,new T.Mesh(geometry,original));
    effects.draw(0);
    effects.draw(300);
    const wire=mesh.children[0].material;
    assert.ok(Math.abs(wire.clippingPlanes[0].constant-.51)<1e-12);
    scanEquipment(scene,[mesh],{removing:true});
    mesh.position[axis]=2;
    effects.draw(350);
    assert.ok(Math.abs(wire.clippingPlanes[0].constant-2.51)<1e-12);
    assert.equal(renderer.localClippingEnabled,true);
    effects.draw(650);
    assert.equal(mesh.material,original);
    assert.equal(mesh.children.length,0);
    assert.equal(renderer.localClippingEnabled,false);
    controller.abort();
    geometry.dispose();
    original.dispose();
  }
});

test('lighthouse pulses only on the observer bearing and fades in daylight', () => {
  const east=beaconState(0,-.2,5,1,1,1);
  const west=beaconState(5,-.2,5,1,1,1);
  assert.equal(east.beam,720);
  assert.equal(east.strength,.62);
  assert.equal(west.strength,.22);
  assert.equal(west.dx,-1);
  assert.equal(beaconState(10,.3,5,1,1,1).visible,0);
});

test('harbor cloud sprites track the sun and moon through one live vector uniform', async t => {
  const source = await readFile(new URL('../viewer/atmosphere.js', import.meta.url), 'utf8');
  const context = {
    createImageData: (w,h) => ({data: new Uint8ClampedArray(w*h*4)}),
    putImageData() {},
  };
  const document = {createElement: () => ({getContext: () => context})};
  const harborClouds = runInNewContext(source + '\nharborClouds', {document});
  const scene = new T.Scene();
  const update = harborClouds(T, scene, oceanSurface.materials);
  const {material} = scene.getObjectByProperty('isSprite', true);
  t.after(() => { material.map.dispose(); material.dispose(); });
  const shader = {...T.ShaderLib.sprite, uniforms: {}};
  material.onBeforeCompile(shader);
  assert.match(shader.fragmentShader, /diffuseColor\.rgb\s*\*=\s*bayCloudLight\(/);
  const light = shader.uniforms.cloudLight.value;
  assert.ok(light instanceof T.Vector3);
  const sky = {sunDir: {value: new T.Vector3(.6,0,.8)}, moonDir: {value: new T.Vector3(0,-.8,.6)}};
  const travel = new T.Vector2(), eye = new T.Vector3(0,0,20);
  update(travel, eye, false, sky);
  assert.deepEqual(light, sky.sunDir.value);
  sky.sunDir.value.z = -.8;
  update(travel, eye, false, sky);
  assert.deepEqual(light, sky.moonDir.value);
});

test('harbor sun shadows refresh only when the refracted direction changes', () => {
  const {harborSunRay} = oceanSurface.materials;
  const day = harborSunRay(10,1,.6,0,.8,.25,0,0,0);
  assert.equal(day.lit,1);
  assert.equal(day.refresh,1);
  assert.ok(Math.abs(day.strength-.64)<1e-12);
  const ray = [day.rayX,day.rayY,day.rayZ];
  assert.ok(Math.abs(Math.hypot(...ray)-1)<1e-12);
  assert.ok(day.rayZ<-.8);
  const next = harborSunRay(100,1,.6,0,.8,.25,...ray);
  assert.equal(next.refresh,0);
  assert.ok(next.shiftX>=0 && next.shiftX<1 && next.shiftX!==day.shiftX);
  assert.equal(harborSunRay(100,1,0,.8,.6,.25,...ray).refresh,1);
  assert.equal(harborSunRay(100,1,.6,0,-.8,0,...ray).lit,0);
  assert.equal(harborSunRay(100,1,1,0,.0005,0,...ray).strength,0);
  assert.equal(harborSunRay(100,0,.6,0,.8,0,...ray).lit,0);
});

test('fish poses wrap across the same keyframes for instanced and individual meshes', async () => {
  const source = await readFile(new URL('../viewer/fauna.js',import.meta.url),'utf8');
  const {setSchoolMorph,schoolFishMaterial} = runInNewContext(source+'\n({setSchoolMorph,schoolFishMaterial})');
  const {materials} = oceanSurface;
  const mesh = {morphTargetInfluences:new Array(8).fill(1)};
  setSchoolMorph(mesh,-.25,.5,materials);
  assert.deepEqual(mesh.morphTargetInfluences,[.375,0,0,0,0,0,0,.125]);
  const phase = {value:2};
  const pose = materials.swimPose(phase.value,1,-1.25,.5,.5,0,8);
  assert.equal(mesh.morphTargetInfluences[pose.first],pose.weightA);
  assert.equal(mesh.morphTargetInfluences[pose.second],pose.weightB);
  const material = schoolFishMaterial(T,phase,true,undefined,true,materials);
  const shader = {...T.ShaderLib.standard,uniforms:{}};
  material.onBeforeCompile(shader);
  assert.equal(shader.uniforms.swimPhase,phase);
  assert.match(shader.vertexShader,/pose=harborSwimPose\(swimPhase/);
  assert.doesNotMatch(shader.vertexShader,/#include <morph(normal|target)_vertex>/);
  material.dispose();
});

test('the generated fabric and pressure stripes bind the installed Three material stages', () => {
  const fabric=flagFabric(T,{load:()=>new T.Texture()});
  const flag={...T.ShaderLib.physical};
  fabric.onBeforeCompile(flag);
  assert.match(flag.fragmentShader,/outgoingLight\s*\+=\s*earthFlagBacklight\(/);
  fabric.map.dispose();
  fabric.bumpMap.dispose();
  fabric.dispose();

  function sail(rows) {
    const shader={...T.ShaderLib.standard,uniforms:{}};
    bindSailStripe(shader,rows);
    assert.equal(shader.uniforms.tapRows.value,rows);
    assert.match(shader.vertexShader,/sailZ\s*=\s*position\.z/);
    assert.match(shader.fragmentShader,/diffuseColor\.rgb\s*\*=\s*earthSailStripe\(/);
    return shader.fragmentShader;
  }
  assert.equal(sail(new T.Vector4(100,200,300,400)),sail(new T.Vector4(110,220,330,440)));
});

test('the Whaler shares textured finishes on its CAD shell and the flag uses separate linear relief', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/BostonWhaler190/Resources/Visualization/boston-whaler-190.glb', import.meta.url);
  const data = await readFile(file);
  const {scene} = await loader.parseAsync(data.buffer.slice(data.byteOffset, data.byteOffset + data.length), '');
  const tiles = new Map();
  const images = new T.TextureLoader();
  images.load = (url, onLoad) => {
    assert.ok(!tiles.has(url), 'load each material tile once');
    const texture = new T.Texture();
    tiles.set(url, texture);
    queueMicrotask(() => onLoad?.(texture));
    return texture;
  };
  await finishWhaler(T, scene, images);
  const motor = scene.getObjectByName('Outboard'), shaft = scene.getObjectByName('Propeller');
  assert.equal(shaft.parent, motor);
  assert.ok(motor.position.distanceTo(new T.Vector3(-3.08, 0, 0)) < 1e-5);
  assert.ok(shaft.position.distanceTo(new T.Vector3(-.39, 0, -.56)) < 1e-5);
  const cover = motor.children.find(part => part.material?.name === 'Outboard cowling');
  assert.ok(cover?.material.map);
  const center = part => new T.Box3().setFromObject(part, true).getCenter(new T.Vector3());
  const start = center(cover);
  motor.rotation.z = .42;
  scene.updateMatrixWorld(true);
  const steered = center(cover);
  assert.ok(steered.distanceTo(start) > .02);
  shaft.rotation.x = 1;
  assert.ok(center(cover).equals(steered));
  const mapped = new Set();
  scene.traverse(({material, geometry}) => {
    if (!material?.map) return;
    mapped.add(material.name);
    assert.equal(geometry.attributes.uv.count, geometry.attributes.position.count);
    assert.ok(geometry.attributes.uv.array.every(Number.isFinite));
    assert.ok(material.bumpMap && material.roughnessMap);
  });
  for (const name of ['Gelcoat', 'Cockpit sole', 'Seat upholstery', 'Stainless steel', 'T-top canvas']) {
    assert.ok(mapped.has(name), name);
  }
  const fabric = flagFabric(T, images);
  assert.equal(fabric.map.colorSpace, T.SRGBColorSpace);
  assert.equal(fabric.bumpMap.colorSpace, T.NoColorSpace);
  assert.equal(fabric.roughnessMap, fabric.bumpMap);
  assert.equal(fabric.metalnessMap, fabric.bumpMap);
  for (const url of tiles.keys()) {
    assert.equal((await readFile(new URL(url))).toString('ascii', 8, 12), 'WEBP');
  }
});
