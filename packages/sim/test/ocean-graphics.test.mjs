import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import {runInNewContext} from 'node:vm';
import * as T from '../viewer/vendor/three.module.mjs';
import {finishWhaler} from '../viewer/marine-finishes.mjs';
import {committeeCloth, flagFabric} from '../viewer/committee-flag.mjs';
import {bowFoamGrid} from '../viewer/bow-grid.mjs';
import {WaterReflectionBudget} from '../viewer/water-reflection-budget.mjs';
import {harborShadows, oceanProfiles, oceanProfile, oceanQuality, oceanPixelRatio, OceanResolution} from '../viewer/ocean-graphics.mjs';
import {GLTFLoader} from '../viewer/vendor/gltf-loader.mjs';
import {cabinCruiser} from '../viewer/motorboat.mjs';
import {oceanSurface} from '../viewer/ocean-surface.mjs';

test('the three graphics choices match the profiles and accept legacy links', async () => {
  const html = await readFile(new URL('../viewer/index.html', import.meta.url), 'utf8');
  const options = html.match(/<select id="quality"[^>]*>(.*?)<\/select>/s)[1];
  const entries = [...options.matchAll(/<option value="([^"]+)">([^<]+)</g)];
  assert.deepEqual(entries.map(([, id]) => id), Object.keys(oceanProfiles));
  assert.deepEqual(entries.map(([, , label]) => label), ['Low', 'Medium', 'High']);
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
async function createOcean(sun) {
  const source = await readFile(new URL('../viewer/atmosphere.js', import.meta.url), 'utf8');
  const THREE = {...T, TextureLoader: class { load() { return new T.Texture(); } }};
  const atmosphere = runInNewContext(source + '\natmosphere', {THREE});
  const scene = new T.Scene();
  const ocean = atmosphere(scene, {
    oceanSurface, sun, waterCaptureLayer: 3, objectDrawRange: 5500, cruiserSurface: true,
    bowFoamGrid, islandBed: {}, hasHullWake: true
  }, () => ({elevation: () => 0}), null, '', '', []);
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

// Parse the actual export in Node. Only the browser needs to decode image data.
const bytes = await readFile(new URL('../viewer/assets/sundancer-320.glb', import.meta.url));
const loader = new GLTFLoader();
loader.register(() => ({name: 'testTextures', loadTexture: async () => new T.Texture()}));
const {scene: sundancer} = await loader.parseAsync(bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.length), '');
sundancer.rotation.x = Math.PI / 2;
sundancer.traverse(o => {o.userData.sharedVehicleAsset = true;});
function testCruiser() {
  return cabinCruiser(T, undefined, undefined, undefined, sundancer.clone(true));
}

test('Sundancer viewer asset matches the editable Blender scene', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/Powerboat/SeaRaySundancer320/Resources/Source/Sundancer320.blend', import.meta.url);
  const digest = createHash('sha256').update(await readFile(file)).digest('hex');
  assert.equal(sundancer.userData.sundancerSource, digest, 'Re-export Sundancer320.blend using Source/export_sundancer.py');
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

test('the Whaler shares textured finishes on its CAD shell and the flag uses separate linear relief', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/Powerboat/BostonWhaler190/Resources/Visualization/boston-whaler-190.glb', import.meta.url);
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
