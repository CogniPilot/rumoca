import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import {runInNewContext} from 'node:vm';
import * as T from '../viewer/vendor/three.module.mjs';
import {breakingLine, shoreBreakers} from '../viewer/shore-breakers.mjs';
import {courseExamples} from '../viewer/race-course.mjs';
import {islandSurfGain} from '../viewer/regatta.mjs';

test('the surf follows the beach on both sides of the island as the tide moves', async () => {
  const shelf = await islandShelf();
  const [x, y] = shelf.center;
  shelf.plane(x, y);
  const gain = islandSurfGain(shelf);
  const eastBeach = x + 37.5;
  assert.ok(gain(eastBeach, y, 0) > .99);
  assert.ok(gain(x, y + 32, 0) > .95);
  assert.ok(gain(x, y, 0) < .5);
  assert.ok(gain(eastBeach + 15, y, 0) < .5);
  assert.equal(gain(eastBeach + 65, y, 0), 0);
  assert.ok(gain(eastBeach - 2, y, .6) > gain(eastBeach - 2, y, -.6));
  assert.equal(islandSurfGain()(x, y, 0), 0);
});

test('the library publishes the two Opus loops with recording-specific credits', async () => {
  const base = new URL('../../../modelica/Rumoca/Worlds/Resources/Audio/', import.meta.url);
  const catalog = JSON.parse(await readFile(new URL('index.json', base), 'utf8'));
  for (const [name, license] of [['beach-ocean-waves', 'CC0-1.0'], ['bilge-pump', 'CC-BY-3.0']]) {
    const file = 'Effects/' + name + '.opus';
    const track = catalog.find(item => item.file === file);
    assert.equal(track.license, license);
    assert.equal(track.uri, 'modelica://Rumoca/Worlds/Resources/Audio/' + file);
    const credit = await readFile(new URL('Effects/' + name + '.LICENSE.md', base), 'utf8');
    assert.ok(credit.includes(track.source) && credit.includes(track.artist) && credit.includes(license));
    const data = await readFile(new URL(file, base));
    assert.equal(data.toString('ascii', 0, 4), 'OggS');
    assert.ok(data.includes('OpusHead') && data.includes(license));
  }
});

async function islandShelf() {
  const source = await readFile(new URL('../viewer/bathymetry.js', import.meta.url), 'utf8');
  return runInNewContext(source + '\nharborBed.shelf', {});
}

async function islandTerrain() {
  const shelf = await islandShelf();
  const [x, y] = shelf.center;
  return {center: shelf.center, height: (a, b) => shelf.plane(x + a, y + b)?.height ?? -13.7};
}

test('the cove has connected headlands and a sloping shelf that meets the harbor bed', async () => {
  const shelf = await islandShelf();
  const [cx, cy] = shelf.center;
  let land = 0, steepest = 0;
  for (let y = -shelf.height / 2; y <= shelf.height / 2; y++) {
    for (let x = -shelf.width / 2; x <= shelf.width / 2; x++) {
      const {height} = shelf.plane(cx + x, cy + y);
      if (height >= 0) land++;
      if (Math.abs(x) === shelf.width / 2 || Math.abs(y) === shelf.height / 2) {
        assert.ok(Math.abs(height + 13.7) < .00001);
      }
    }
  }
  // Sample both faces of every submerged cell, including the datum join.
  for (const [i, z] of shelf.samples.entries()) {
    if (z > 0) continue;
    const x = cx - shelf.width / 2 + 2 * (i % (shelf.columns + 1));
    const y = cy - shelf.height / 2 + 2 * Math.floor(i / (shelf.columns + 1));
    for (const delta of [-.1, .1]) {
      const face = shelf.plane(x + delta, y + delta);
      if (face) steepest = Math.max(steepest, Math.hypot(...face.normal.slice(0, 2)) / face.normal[2]);
    }
  }
  assert.ok(land > 4450 && land < 4700, 'mean-tide land area in square metres ' + land);
  assert.ok(steepest < 1.35, 'maximum submerged slope ' + steepest);
});

test('race marks, course legs, finish lines and the jetty approach stay navigable', async () => {
  const shelf = await islandShelf();
  const check = ([x, y]) => assert.ok((shelf.plane(x, y)?.height ?? -13.7) < -2, 'clearance at ' + [x, y]);
  for (const {coordinates, sequence} of Object.values(courseExamples)) {
    coordinates.forEach(check);
    let from = [-10, -6.5];
    for (const [a, b] of sequence) {
      const first = coordinates[a], second = coordinates[b] ?? first;
      const to = first.map((v, i) => .5 * (v + second[i]));
      for (let j = 0; j <= 200; j++) {
        check(from.map((v, i) => v + j / 200 * (to[i] - v)));
        check(first.map((v, i) => v + j / 200 * (second[i] - v)));
      }
      from = to;
    }
  }
  // Survey a 20 m approach from open water, a 24 m turning circle south
  // of the pontoon, and the water along its seaward boarding face.
  for (let y = -18; y <= 5; y += .5) {
    for (let x = 32; x <= 52; x += .5) check([x, y]);
  }
  for (let y = -12; y <= 12; y += .5) {
    for (let x = -12; x <= 12; x += .5) {
      if (x*x + y*y <= 144) check([43 + x, 5 + y]);
    }
  }
  for (let x = 33; x <= 47; x += .5) check([x, 17]);
  for(let i=0;i<=50;i++)check([29+11*i/50,5+11*i/50]);
  for(const [x,y] of [[23,25],[62,5],[71,7],[75,16],[71,29]])
    assert.ok(shelf.plane(x,y).height>0,'exposed headland at '+[x,y]);
});

test('both planes of a shelf cell meet at the SE to NW contact edge', async () => {
  const shelf = await islandShelf();
  const [x, y] = shelf.center, dx = shelf.width / shelf.columns, dy = shelf.height / shelf.rows;
  const at = (u, v) => shelf.plane(x + dx * u, y + dy * v).height;
  const edge = .5 * (at(1, 0) + at(0, 1));
  assert.ok(Math.abs(at(.5, .5) - edge) < 1e-6);
  assert.ok(Math.abs(at(.25, .25) - .5 * (at(0, 0) + edge)) < 1e-6);
  assert.ok(Math.abs(at(.75, .75) - .5 * (at(1, 1) + edge)) < 1e-6);
});

test('the breaker follows the depth contour on the actual beach at different tides', async () => {
  const terrain = await islandTerrain();
  const [x, y] = terrain.center;
  for (const tide of [-.6, 0, .6]) {
    for (const [east, north] of breakingLine(terrain, tide, .325, 128)) {
      const depth = tide - terrain.height(east - x, north - y);
      assert.ok(Math.abs(depth - .65 / .8) < .002);
    }
  }
});

test('on the Calm preset, wind waves shift the breaking line into deeper water', async () => {
  const terrain = await islandTerrain();
  const water = new T.Mesh(new T.BufferGeometry(), new T.ShaderMaterial()), camera = new T.PerspectiveCamera();
  camera.position.set(...terrain.center, 1);
  const U = {
    swell: {value: new T.Vector4(0, 0, .1, .18)}, tide: {value: 0},
    referenceWind: {value: 0}, foamTravel: {value: new T.Vector4()}
  };
  const surf = shoreBreakers(T, terrain, {water, U, heightShader: ''});
  surf.update(camera, 3);
  const [lip, , wash] = water.children;
  const shore = lip.geometry.attributes.shore;
  const distance = () => Math.hypot(shore.getX(0) - terrain.center[0], shore.getY(0) - terrain.center[1]);
  const calm = distance(), span = () => Math.hypot(shore.getZ(0), shore.getW(0));
  const calmWidth = span();
  U.referenceWind.value = 12.86;
  surf.update(camera, 3);
  assert.ok(distance() > calm + .5);
  assert.ok(span() > calmWidth, 'the roller has farther to travel to the beach');
  assert.equal(U.swell.value.x, 0);
  assert.equal(wash.material.uniforms.shoreWind, U.shoreWind);
  assert.ok(U.shoreWind.value > .2);
  const version = shore.version;
  surf.update(camera, 3);
  assert.equal(shore.version, version);
  U.referenceWind.value = 0;
  surf.update(camera, 3);
  assert.equal(distance(), calm);
  surf.dispose();
});

test('the lip folds back on itself and follows the ocean uniforms without rebuilding each frame', async () => {
  const terrain = await islandTerrain();
  const water = new T.Mesh(new T.BufferGeometry(), new T.ShaderMaterial()), camera = new T.PerspectiveCamera();
  camera.position.set(...terrain.center, 1);
  const swell = {value: new T.Vector4(0, 0, .1, .18)}, tide = {value: 0};
  const referenceWind = {value: 0}, foamTravel = {value: new T.Vector4()};
  const surf = shoreBreakers(T, terrain, {water, U: {swell, tide, referenceWind, foamTravel}, heightShader: '', foamPatchGLSL: ''});
  const [lip, spray, wash, caps, spindrift] = water.children;
  const {shoreLine, surfControl} = lip.material.uniforms;
  surf.update(camera, 2);
  assert.ok(lip.visible, 'calm water retains the small beach spill');
  assert.ok(wash.visible && !caps.visible);
  const sheet = wash.geometry.attributes;
  for (let i = 0; i < sheet.position.count; i++) {
    const {position, shore} = sheet;
    const a = position.getX(i) - terrain.center[0], b = position.getY(i) - terrain.center[1];
    assert.ok(Math.abs(position.getZ(i) - terrain.height(a, b)) < .00002);
    if (shore.getZ(i) === shore.getW(i)) assert.ok(position.getZ(i) >= .92);
  }
  const motion = lip.material.uniforms.breakerMotion.value;
  const {width, data} = motion.image;
  const value = (frame, station, axis) => T.DataUtils.fromHalfFloat(data[4 * (frame * width + 4 * station) + axis]);
  const throwAt = frame => value(frame, 8, 0) - value(frame, 12, 0);
  assert.ok(throwAt(10) < 0, 'the rising face has no premature fold');
  assert.ok(throwAt(14) > .95, 'overhang spans at least one crest height');
  assert.ok(throwAt(16) > throwAt(14) && value(16, 8, 1) < value(16, 12, 1),
    'the jet moves forward and drops below the returning face');
  assert.ok(throwAt(21) < 0, 'the broken crest rejoins the sheet');
  assert.ok(value(14, 8, 1) > value(14, 12, 1));
  assert.ok(value(18, 8, 1) < .2 && value(18, 8, 0) > value(14, 8, 0), 'the lip lands forward');
  assert.equal(value(32, 8, 1), 0);
  swell.value.y -= .5;
  surf.update(camera, 2);
  assert.equal(lip.material.uniforms.swell, swell);
  swell.value.x = .325;
  for (const detail of [3, 1, 2]) {
    surf.update(camera, detail);
    assert.ok(lip.visible);
    assert.equal(spray.visible, detail > 1);
    const {shore} = lip.geometry.attributes;
    assert.ok(shore.array.every(Number.isFinite));
    assert.equal(lip.material.uniforms.breakerMotion.value, motion);
    assert.equal(lip.material.uniforms.swell, swell);
    const profile = shoreLine.value.image;
    assert.equal(profile.width, detail === 3 ? 1200 : 240 * detail);
    const stride = shore.count / (profile.width + 1);
    for (let i = 0; i < profile.width; i++) {
      const [dx, dy, nx, ny] = Array.from(profile.data.subarray(4*i, 4*i+4), T.DataUtils.fromHalfFloat);
      assert.ok(Math.abs(dx + terrain.center[0] - shore.getX(i*stride)) < .04);
      assert.ok(Math.abs(dy + terrain.center[1] - shore.getY(i*stride)) < .04);
      // The direction is inland and the length is the projected surf zone.
      assert.ok(dx * nx + dy * ny < 0);
      const half = v => T.DataUtils.fromHalfFloat(T.DataUtils.toHalfFloat(v));
      assert.equal(nx, half(shore.getZ(i*stride)));
      assert.equal(ny, half(shore.getW(i*stride)));
    }
    const version = shore.version;
    swell.value.y -= .5;
    surf.update(camera, detail);
    assert.equal(lip.geometry.attributes.shore, shore);
    assert.equal(shore.version, version);
    assert.equal(shoreLine.value.image, profile);
    tide.value += .1;
    surf.update(camera, detail);
    assert.ok(shore.version > version);
  }
  surf.setEffects({breakers:false,spray:true});
  surf.update(camera, 3);
  assert.ok(!lip.visible && !wash.visible && !caps.visible && !spray.visible);
  assert.deepEqual(surfControl.value.toArray().slice(2), [0, 0]);
  surf.setEffects({breakers:true,spray:false});
  surf.update(camera, 3);
  assert.ok(lip.visible && wash.visible && !spray.visible);
  surf.setEffects({breakers:true,spray:true});
  surf.update(camera, 3);
  assert.ok(lip.visible && spray.visible);
  camera.position.x += 300;
  surf.update(camera, 2);
  assert.ok(!lip.visible && !spray.visible && !wash.visible);
  camera.position.set(-180, 105, 2);
  referenceWind.value = 12;
  surf.update(camera, 1);
  assert.ok(!caps.visible && !spindrift.visible);
  surf.update(camera, 2);
  const medium = caps.geometry.instanceCount;
  assert.ok(caps.visible && medium > 0 && !lip.visible && !spindrift.visible);
  assert.deepEqual(surfControl.value.toArray().slice(2), [0, 1]);
  assert.equal(caps.material.uniforms.breakerMotion.value, motion);
  surf.update(camera, 3);
  assert.ok(caps.geometry.instanceCount > medium);
  assert.ok(caps.geometry.isInstancedBufferGeometry);
  for (const surface of [lip, caps]) {
    assert.equal(surface.material.fragmentShader, water.material.fragmentShader);
    assert.equal(surface.material.depthWrite, true);
    assert.equal(surface.material.transparent, false);
    assert.ok(surface.renderOrder > water.renderOrder);
    assert.equal(surface.material.defines.ROLLING_SURFACE, 1);
  }
  water.material.defines = {OCEAN_DETAIL: 2, SIMPLE_SURFACE: 1};
  surf.setEffects({breakers:true,spray:true});
  assert.equal(lip.material.defines.OCEAN_DETAIL, 2);
  assert.equal(lip.material.defines.SIMPLE_SURFACE, 1);
  assert.equal(caps.material.defines.OCEAN_DETAIL, 2);
  assert.equal(caps.material.defines.WIND_SEA, 1);
  surf.update(camera, 2);
  surf.update(camera, 3);
  assert.equal(caps.material.uniforms.foamTravel, foamTravel);
  assert.ok(spindrift.visible && spindrift.isPoints);
  assert.equal(spindrift.geometry.instanceCount, caps.geometry.instanceCount);
  surf.setEffects({breakers:true,spray:false});
  surf.update(camera, 3);
  assert.ok(caps.visible && !spindrift.visible);
  surf.setEffects({breakers:false,spray:true});
  surf.update(camera, 3);
  assert.ok(!caps.visible && !spindrift.visible);
  surf.setEffects({breakers:true,spray:true});
  referenceWind.value = 0;
  surf.update(camera, 3);
  assert.ok(!caps.visible && !spindrift.visible);
  surf.dispose();
  assert.equal(shoreLine.value, null);
  assert.equal(water.children.length, 0);
});

test('a wash splits around the rock before reaching its lee and only a rising wave throws spray', async t => {
  const {rockSurf} = await import('../viewer/rock-surf.mjs');
  const water = new T.Group();
  const U = {
    swell: {value: new T.Vector4(0, Math.PI / 2, .1, 0)}, swellCenter: {value: new T.Vector2()},
    tide: {value: 0}, tm: {value: 0}, sunDir: {value: new T.Vector3(0, 0, 1)}, storm: {value: 0}
  };
  const terrain = {center: [0, 0], height: () => -1, rocks: [new T.Matrix4().makeScale(.65, .48, .75)]};
  const eye = new T.Vector3(-4, 0, 1);
  let level = 0;
  const surf = rockSurf(T, terrain, {
    water, U, heightShader: '', sampleSurface: () => level, sampleWind: (x, y, v) => v.set(0, 0)
  });
  globalThis.innerHeight = 720;
  t.after(() => { delete globalThis.innerHeight; });
  const tick = (detail = 3) => { U.tm.value += 1 / 30; surf.update(true, detail, eye); };
  const foam = water.getObjectByName('Boulder wash'), spray = water.getObjectByName('Rock spray');
  const {froth, position} = foam.geometry.attributes;
  const quarter = froth.count / 4;
  for (let i = 0; i < 22; i++) tick();
  assert.ok(position.getX(0) < 0);
  assert.ok(froth.getY(quarter) > .1 && froth.getY(3 * quarter) > .1);
  assert.ok(froth.getY(2 * quarter) < froth.getY(quarter) / 4);
  assert.equal(spray.visible, false);
  for (let i = 0; i < 12; i++) { level += .02; tick(); }
  assert.ok(spray.visible);
  const {origin, launch} = spray.geometry.attributes;
  for (let i = 0; i < spray.geometry.instanceCount; i++) {
    assert.ok(origin.getX(i) < 0 && launch.getX(i) < 0 && launch.getZ(i) > 0);
  }
  for (let i = 0; i < 80; i++) { level -= .003; tick(); }
  assert.equal(spray.visible, false);
  for (let i = 0; i < 12; i++) { level += .02; tick(1); }
  assert.equal(spray.visible, false);
  level = 1;
  tick();
  assert.equal(foam.visible, false);
  assert.equal(spray.visible, false);
  surf.dispose();
  assert.equal(water.children.length, 0);
});

test('the harbor overlay spans the current shoreline and the south jetty', async () => {
  const {contour} = await import('../viewer/cruiser-chart.mjs');
  const {islandChartBounds} = await import('../viewer/harbor-map.mjs');
  const {pierDecks} = await import('../viewer/ocean-pier.mjs');
  const shelf = await islandShelf();
  const [east, north] = shelf.center;
  const height = (x, y) => shelf.plane(east + x, north + y)?.height ?? -13.7;
  const shore = contour({center: shelf.center, height, shelf}, 0);
  const bounds = islandChartBounds(shore);
  for (const [x, y] of shore) {
    assert.ok(Math.abs(shelf.plane(x, y).height) < .01);
    assert.ok(x >= bounds.west && x <= bounds.east && y >= bounds.south && y <= bounds.north);
  }
  for (const [w, e, s, n] of pierDecks) {
    assert.ok(w >= bounds.west && e <= bounds.east && s >= bounds.south && n <= bounds.north);
  }
});

test('coastal leaves gain curvature and veins up close without changing branches', async () => {
  const source = await readFile(new URL('../viewer/island-landscape.js', import.meta.url), 'utf8');
  const make = runInNewContext(source + '\nislandScrub', {
    document: {currentScript: {src: 'https://example.test/land.js'}}, URL
  });
  const land = new T.Group(), deck = new T.Group();
  land.userData.chartTerrain = await islandTerrain();
  land.position.set(...land.userData.chartTerrain.center, 0);
  deck.userData = {centerline: '[[900,900],[910,900]]', helipadSpurBounds: [905,910,900,910], halfWidth: 1};
  const scrub = make(T, land, deck);
  const batch = land.children.find(mesh => mesh.isInstancedMesh);
  const far = batch.geometry, placement = batch.instanceMatrix.array.slice();
  const camera = new T.PerspectiveCamera();
  camera.position.copy(batch.boundingSphere.center).add(land.position);
  scrub.update(camera, 3);
  assert.ok(batch.geometry.index.count > far.index.count);
  assert.ok(batch.material.map && batch.material.map === batch.material.bumpMap);
  assert.ok(batch.geometry.attributes.uv.array.every(Number.isFinite));
  assert.ok(batch.geometry.attributes.normal.array.every(Number.isFinite));
  camera.position.z += 100;
  scrub.update(camera, 3);
  assert.equal(batch.geometry, far);
  assert.deepEqual(batch.instanceMatrix.array, placement);
  scrub.dispose();
});
