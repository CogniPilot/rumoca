import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import {runInNewContext} from 'node:vm';
import {abyssCave,caveSurface,caveWaterColumn} from '../viewer/abyss-cave.mjs';
import {fitSwash} from '../viewer/beach-swash.mjs';
import {wreckApproach} from '../viewer/red-sea-sites.mjs';
import {entryPose,fixedSpawnPoints,harborBed as bed,sailingStart} from '../viewer/harbor-sites.mjs';
import * as materials from '../viewer/generated/earth-materials.mjs';
import * as T from '../viewer/vendor/three.module.mjs';
import {breakingLine, shoreBreakers} from '../viewer/shore-breakers.mjs';
import {courseExamples, courseInputs, formatRaceCourse, parseRaceCourse} from '../viewer/race-course.mjs';
import {raceRules, rightOfWayCall} from '../viewer/race-rules.mjs';
import {drawRacerFrame, racerFrameSize} from '../viewer/npc-sailing-frame.mjs';
import {islandSurfGain} from '../viewer/regatta.mjs';

test('Ocean surface starts and landing pads follow the world catalog', async () => {
  const path = new URL('../../../modelica/packs/RumPakStd/Worlds/Ocean/model.json', import.meta.url);
  const {spawnPoints} = JSON.parse(await readFile(path, 'utf8'));
  for (const [vehicle, ids] of [['whaler', ['launch', 'offshore']], ['drone', ['committee-pad', 'island-pad']]]) {
    for (const id of ids) {
      const {x, y} = fixedSpawnPoints(vehicle).find(p => p.id === id);
      assert.deepEqual([x, y], spawnPoints.find(p => p.id === id).positionENU.slice(0, 2));
    }
  }
  const jetty = fixedSpawnPoints('motorboat').find(p => p.id === 'jetty');
  assert.deepEqual(entryPose(jetty).spawn, {launchEast: 29, launchNorth: 5, launchHeading: 1.23});
  assert.deepEqual(sailingStart(true, 0, Math.PI / 2),
    {launchEast: 4, launchNorth: 25.5, launchHeading: 0, launchSpeed: 2.4});
  assert.ok(Math.abs(fixedSpawnPoints('sloop')[0].x + 33.5485752076087) < 1e-10);
});

test('Ocean divers clear the wreck ends and share submarine shelf clearance', () => {
  const diver = fixedSpawnPoints('diver'), sub = fixedSpawnPoints('sub');
  assert.deepEqual(entryPose(sub[0]).subStart, wreckApproach());
  assert.deepEqual(entryPose(diver.find(p => p.id === 'yatush')).diverSpawn, [-8.2, 18.9, -9.8, Math.PI]);
  assert.deepEqual(entryPose(diver.find(p => p.id === 'satil')).diverSpawn, [26.6, -58.3, -8, 0]);
  for (const points of [diver, sub]) {
    const {x, y, z, yaw} = points.find(p => p.id === 'abyss');
    assert.ok(Math.abs(z - bed.height(x, y) - 1.1) < 1e-10);
    assert.ok(Math.abs(yaw + 2.8138541468092377) < 1e-10);
  }
});

test('the harbor chart preserves its surveyed depths and southwest to northeast creases', () => {
  const {cells, min, max, step, samples, datum, abyss} = bed;
  assert.equal(samples.length, (cells + 1) ** 2);
  assert.equal(min + cells * step, max);
  assert.equal(bed.height(abyss.east, abyss.north), -48.513);
  assert.equal(bed.height(-60, -70), -13.810);
  assert.equal(bed.height(-70, -60), -13.717);
  for (let i = 0; i <= cells; i++) {
    const east = min + step * i;
    for (let j = 0; j <= cells; j++) {
      const north = min + step * j;
      const sw = samples[i * (cells + 1) + j];
      assert.equal(bed.height(east, north), sw);
      if (!i || !j || i === cells || j === cells) assert.equal(sw, datum);
      if (i === cells || j === cells) continue;
      const ne = samples[(i + 1) * (cells + 1) + j + 1];
      assert.equal(bed.height(east + step / 2, north + step / 2), (sw + ne) / 2);
    }
  }
});

test('seabed slopes use one triangle even within a millimetre of its diagonal', () => {
  const {cells,min,step,samples}=bed;
  const i=21,j=21,k=i*(cells+1)+j;
  const a=samples[k],b=samples[k+cells+1],c=samples[k+1],d=samples[k+cells+2];
  const east=min+(i+.5)*step,north=min+(j+.5)*step;
  assert.notEqual(b-a,d-c);
  for(const offset of [-.0001,0,.0001]){
    const slope=[];
    const height=bed.surfaceHeight(east+offset,north,slope);
    assert.equal(height,bed.height(east+offset,north));
    assert.deepEqual(slope,offset<0?[(d-c)/step,(c-a)/step]:[(b-a)/step,(d-b)/step]);
  }
});

test('the surf follows the beach on both sides of the island as the tide moves', () => {
  const {shelf} = bed;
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
  const base = new URL('../../../modelica/packs/RumPakStd/Resources/Audio/', import.meta.url);
  const catalog = JSON.parse(await readFile(new URL('index.json', base), 'utf8'));
  for (const [name, license] of [['beach-ocean-waves', 'CC0-1.0'], ['bilge-pump', 'CC-BY-3.0']]) {
    const file = 'Effects/' + name + '.opus';
    const track = catalog.find(item => item.file === file);
    assert.equal(track.license, license);
    assert.equal(track.uri, 'modelica://RumPakStd/Resources/Audio/' + file);
    const credit = await readFile(new URL('Effects/' + name + '.LICENSE.md', base), 'utf8');
    assert.ok(credit.includes(track.source) && credit.includes(track.artist) && credit.includes(license));
    const data = await readFile(new URL(file, base));
    assert.equal(data.toString('ascii', 0, 4), 'OggS');
    assert.ok(data.includes('OpusHead') && data.includes(license));
  }
});

function islandTerrain() {
  const {shelf} = bed;
  const [x, y] = shelf.center;
  return {center: shelf.center, height: (a, b) => shelf.plane(x + a, y + b)?.height ?? -13.7};
}

test('the cove has connected headlands and a sloping shelf that meets the harbor bed', () => {
  const {shelf} = bed;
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

test('course presets round-trip and assign committee, gates and rounding sides to scorer slots', () => {
  for (const course of Object.values(courseExamples)) {
    assert.deepEqual(parseRaceCourse(JSON.parse(formatRaceCourse(course))), course);
  }
  const {coordinates} = courseExamples.windwardLeeward;
  const route = {coordinates, sequence: [[2, 'ccw'], [3, 4], [2, 'cw'], [1, 0]]};
  const inputs = courseInputs(parseRaceCourse(route));
  assert.equal(inputs.courseBuoyCount, 4);
  assert.equal(inputs.courseLength, 3);
  assert.deepEqual([...inputs.courseRoute.slice(0, 9)], [1, 2, 1, 2, 3, 4, -1, 2, 1]);
  assert.deepEqual(inputs.courseFinish, [9, 1]);
  assert.deepEqual([...inputs.courseLayout.slice(-2)], coordinates[1]);
  assert.throws(() => parseRaceCourse({...route, coordinates: [[0, 0], [0, 1.99]]}), /at least 2 m/);
  assert.throws(() => parseRaceCourse({...route, coordinates: [[0, 0], [2001, 1]]}), /coordinates/);
});

test('race launch and stewardship use the same clock, lanes, wind and contact samples', () => {
  assert.equal(materials.RaceStart({utc: 123.9}).startUTC, 423);
  const start = {pinEast: -10, pinNorth: 0, committeeEast: -10, committeeNorth: -20,
    prevailing: 1, customCourse: 1, assigned: 1, laneIndex: 2, fallbackLane: -13, startUTC: 100, utc: 90};
  const launch = materials.RacerLaunch(start);
  assert.equal(launch.lane, 0);
  assert.equal(launch.heading, 1.04);
  assert.ok(Math.abs(launch.east + 10 + 20 * Math.cos(launch.heading)) < 1e-9);
  assert.ok(Math.abs(launch.north + 10 + 20 * Math.sin(launch.heading)) < 1e-9);
  const fallback = materials.RacerLaunch({...start, assigned: 0, customCourse: 0});
  assert.equal(fallback.lane, -13);
  assert.equal(fallback.heading, 1 + Math.PI + 1.04);
  assert.equal(materials.RaceObserver({fleet: 1, catamaran: 0, bearing: 1}).windFrom, 1 + Math.PI);
  assert.equal(materials.RacePeer({presence: 1, kind: 2}).active, 0);
  assert.deepEqual(materials.RacePeer({presence: 1, kind: 1}), {active: 1, catamaran: 1});
  assert.equal(materials.RaceMarkForce({x: 3, y: 4, z: 12}).load, 13);
  assert.deepEqual(materials.RaceProgress({remaining: 1, degrees: 359}), {allowed: 0, displayed: 350});
});

test('fleet right of way accounts for overlap, tacking and room lost before contact', () => {
  const a = {east: 0, north: 0, heading: 0, cat: true, side: -1};
  const b = {...a, east: 2, side: 1};
  assert.equal(rightOfWayCall(b, a, 0), '10');
  assert.equal(rightOfWayCall({...a, east: 3}, {...b, side: -1}, 0), '11');
  assert.equal(rightOfWayCall(a, {...a, east: 6}, 0), '12');
  assert.equal(rightOfWayCall({...a, turning: true}, b, 0), '13');
  const before = {...a, heading: .3};
  assert.equal(rightOfWayCall(a, b, 0, before, b), '16');
  assert.equal(rightOfWayCall(b, a, 0, b, before), null);
});

test('a rolling start preserves owed turns and both turns must move in the same direction', () => {
  const ledger = raceRules();
  const boat = {east: 0, north: 0, heading: -1, speed: 2, cat: true};
  const peers = new Map([['peer', {...boat, east: 2, heading: 1, force: 11}]]);
  const frame = {time: 0, stage: 1, countdown: 0, windFrom: 0, boat, peers, marks: []};
  assert.equal(ledger.update(frame).remaining, 2);
  assert.equal(ledger.update(frame), undefined);
  peers.clear();
  frame.stage = 0;
  function turn(direction) {
    let result;
    for (let i = 0; i < 16; i++) {
      frame.time += .05;
      boat.east += .25;
      boat.heading += direction * Math.PI / 8;
      result = ledger.update(frame);
    }
    return result;
  }
  assert.equal(turn(1).remaining, 1);
  assert.equal(turn(-1).remaining, 1);
  const finished = turn(1);
  assert.equal(finished.remaining, 0);
  assert.equal(finished.calls.length, 1);
  assert.equal(finished.calls[0].done, true);
  ledger.reset();
  assert.deepEqual(ledger.update(frame).calls, []);
});

test('mark calls debounce while near a buoy and rearm only after leaving it', () => {
  const ledger = raceRules();
  const boat = {east: 0, north: 0, heading: 0, speed: 0};
  const marks = [10, 20, 30, 0].map(east => ({east, north: 0}));
  let time = 0;
  const sample = force => {
    marks[3].force = force;
    time += .1;
    return ledger.update({time, stage: 1, windFrom: 0, boat, peers: new Map(), marks});
  };
  assert.equal(sample(2).reason.detail, 'Touched mark 3');
  assert.equal(sample(0).wellClear, false);
  assert.equal(sample(2).remaining, 1);
  boat.east = 5;
  assert.equal(sample(0).wellClear, true);
  boat.east = 0;
  assert.equal(sample(2).remaining, 2);
});

test('sailing snapshots predict yaw through the wrap and preserve the distant rig', () => {
  const before = new Float64Array(racerFrameSize), after = before.slice(), output = before.slice();
  before[16] = Math.PI - .05;
  after[16] = -Math.PI + .05;
  after.set([3, -4, .2], 5);
  after[14] = 4;
  output[222] = 7;
  const boat = {setPose(state) {
    assert.equal(state[0], 2.75);
    assert.equal(state[1], -1);
    assert.ok(Math.abs(state[2] - Math.PI - .05) < 1e-12);
  }};
  drawRacerFrame(boat, before, after, .5, 0, output, null, .25, null, false, false);
  assert.equal(output[222], 7);
  boat.update = (state, ballast, main, jib, sag, tails, stay, time, {rig, cloth}) => {
    assert.deepEqual([state, ballast, main, jib, sag, tails, stay, ...rig, ...cloth].map(x => x.length),
      [207, 3, 2, 3, 6, 36, 27, 24, 3, 6, 120, 72]);
  };
  drawRacerFrame(boat, before, after, .5, 0, output);
  assert.equal(output[222], 0);
});

test('race marks, course legs, finish lines and the jetty approach stay navigable', () => {
  const {shelf} = bed;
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

test('both planes of a shelf cell meet at the SE to NW contact edge', () => {
  const {shelf} = bed;
  const [x, y] = shelf.center, dx = shelf.width / shelf.columns, dy = shelf.height / shelf.rows;
  const at = (u, v) => shelf.plane(x + dx * u, y + dy * v).height;
  const edge = .5 * (at(1, 0) + at(0, 1));
  assert.ok(Math.abs(at(.5, .5) - edge) < 1e-6);
  assert.ok(Math.abs(at(.25, .25) - .5 * (at(0, 0) + edge)) < 1e-6);
  assert.ok(Math.abs(at(.75, .75) - .5 * (at(1, 1) + edge)) < 1e-6);
});

test('the breaker follows the depth contour on the actual beach at different tides', () => {
  const terrain = islandTerrain();
  const [x, y] = terrain.center;
  for (const tide of [-.6, 0, .6]) {
    for (const [east, north] of breakingLine(terrain, tide, .325, 128)) {
      const depth = tide - terrain.height(east - x, north - y);
      assert.ok(Math.abs(depth - .65 / .8) < .002);
    }
  }
});

test('on the Calm preset, wind waves shift the breaking line into deeper water', () => {
  const terrain = islandTerrain();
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

test('the lip folds back on itself and follows the ocean uniforms without rebuilding each frame', () => {
  const terrain = islandTerrain();
  const water = new T.Mesh(new T.BufferGeometry(), new T.ShaderMaterial()), camera = new T.PerspectiveCamera();
  camera.position.set(...terrain.center, 1);
  const swell = {value: new T.Vector4(0, 0, .1, .18)}, tide = {value: 0};
  const referenceWind = {value: 0}, foamTravel = {value: new T.Vector4()};
  const stages = materials.CoastalStages;
  const heightShader = stages.cycle + stages.rise;
  const surf = shoreBreakers(T, terrain, {
    water, U: {swell, tide, referenceWind, foamTravel}, heightShader, breakerShader: heightShader
  });
  const [lip, spray, wash, caps, spindrift] = water.children;
  for (const [fold, drops, motion] of [[lip, spray, stages.breaker], [caps, spindrift, stages.spill]]) {
    assert.equal(fold.material.vertexShader, heightShader + stages.fold + motion);
    assert.equal(drops.material.vertexShader, heightShader + motion);
    assert.equal(drops.material.fragmentShader, stages.spray);
    assert.equal(drops.material.defines.DROPS, 1);
  }
  assert.equal(wash.material.vertexShader, heightShader + stages.washVertex);
  assert.equal(wash.material.fragmentShader, stages.washFragment);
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

test('offshore whitecaps follow wind and eye height without resurveying the beach', () => {
  const water = new T.Mesh(new T.BufferGeometry(), new T.ShaderMaterial());
  const U = {swell: {value: new T.Vector4()}, tide: {value: .5}, referenceWind: {value: 3.4}};
  const terrain = {center: [0, 0], height: () => assert.fail('offshore frame sampled the terrain')};
  const surf = shoreBreakers(T, terrain, {water, U, heightShader: ''});
  const camera = {position: new T.Vector3(135, 0, 1)};
  const [lip, , , caps, drops] = water.children;
  surf.update(camera, 3);
  assert.ok(!lip.visible && !caps.visible && !drops.visible);
  U.referenceWind.value = 6;
  surf.update(camera, 3);
  assert.ok(caps.visible && !drops.visible);
  U.referenceWind.value = 6.01;
  surf.update(camera, 3);
  assert.ok(caps.visible && drops.visible);
  assert.equal(drops.geometry.instanceCount, 17 * 11);
  surf.update(camera, 2);
  assert.equal(caps.geometry.instanceCount, 13 * 9);
  assert.ok(!drops.visible);
  for (const z of [16.5, -15.5]) {
    camera.position.z = z;
    surf.update(camera, 3);
    assert.ok(!caps.visible && !drops.visible);
  }
  surf.dispose();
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
  assert.equal(foam.material.vertexShader, materials.CoastalStages.rockVertex);
  assert.equal(foam.material.fragmentShader, materials.CoastalStages.rockFragment);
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
  const version = froth.version;
  surf.update(true, 3, eye);
  assert.equal(froth.version, version, 'a paused frame cannot advect the wash twice');
  for (let i = 0; i < 80; i++) { level -= .003; tick(); }
  assert.equal(spray.visible, false);
  for (let i = 0; i < 12; i++) { level += .02; tick(); }
  assert.ok(spray.visible);
  U.tm.value -= .1;
  surf.update(true, 3, eye);
  assert.equal(spray.geometry.instanceCount, 0, 'seeking discards the earlier impact');
  assert.equal(froth.getY(quarter), 0, 'the previous flank history has expired');
  assert.ok(froth.getY(0) > 0, 'the current crest still feeds the face');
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
  const {shelf} = bed;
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
  land.userData.chartTerrain = islandTerrain();
  land.position.set(...land.userData.chartTerrain.center, 0);
  deck.userData = {centerline: '[[900,900],[910,900]]', helipadSpurBounds: [905,910,900,910], halfWidth: 1};
  const scrub = make(T, land, deck, {materials});
  const batch = land.children.find(mesh => mesh.isInstancedMesh);
  const far = batch.geometry, placement = batch.instanceMatrix.array.slice();
  const camera = new T.PerspectiveCamera();
  camera.position.copy(batch.boundingSphere.center).add(land.position);
  scrub.update(camera, 3);
  assert.ok(batch.geometry.index.count > far.index.count);
  assert.ok(batch.material.map && batch.material.map === batch.material.bumpMap);
  assert.equal(typeof materials.bindReefLeaf, 'function');
  assert.equal(batch.material.onBeforeCompile, materials.bindReefLeaf);
  assert.ok(batch.geometry.attributes.uv.array.every(Number.isFinite));
  assert.ok(batch.geometry.attributes.normal.array.every(Number.isFinite));
  camera.position.z += 100;
  scrub.update(camera, 3);
  assert.equal(batch.geometry, far);
  assert.deepEqual(batch.instanceMatrix.array, placement);
  scrub.dispose();
});

test('reef, sand and leaf bindings extend the installed stock material', () => {
  const sediment = {albedo: new T.Texture(), relief: new T.Texture(), tileMeters: 1.6};
  for (const [bind, code] of [
    [materials.bindReefCoral, 'reefCalix'],
    [materials.bindReefLeaf, 'reefLeaf'],
    [materials.bindWreckSediment, 'reefWreckSlope']
  ]) {
    const shader = {...T.ShaderLib.standard, uniforms: {}};
    bind(shader, sediment);
    assert.ok(shader.fragmentShader.split(code + '(').length >= 3, code + ' is declared and used');
    if (bind === materials.bindWreckSediment) {
      assert.equal(shader.uniforms.wreckSedimentTile.value, sediment.tileMeters);
      assert.equal(shader.uniforms.wreckSedimentRelief.value, sediment.relief);
      assert.equal(shader.uniforms.wreckSedimentAlbedo.value, sediment.albedo);
      assert.ok(shader.vertexShader.includes('wreckBedClearance=bedClearance'));
    }
  }
});

test('hinged pier geometry and contact heights follow the same landing level', async () => {
  const {buildPier, pierHeight, pierDecks, pierPosts} = await import('../viewer/ocean-pier.mjs');
  const [axis, hinge, length] = materials.pierLayout.gangway;
  const pier = buildPier(T, new T.Group(), () => -2);
  const gangway = pier.getObjectByName('Hinged gangway'), landing = pier.getObjectByName('Guided landing');
  assert.equal(pierPosts(() => -2).length, 8);
  for (const level of [-1.35, .32, .84, 3.32]) {
    pier.userData.setLevel(level);
    pier.updateMatrixWorld(true);
    const midpoint = gangway.localToWorld(new T.Vector3(0, -length / 2, 0));
    assert.equal(midpoint.x, axis);
    assert.ok(midpoint.y < hinge);
    assert.ok(Math.abs(midpoint.z - pierHeight(midpoint.y, level)) < 1e-10);
    assert.ok(Math.abs(landing.position.z + pierDecks[1][4] - level) < 1e-10);
  }
});

test('wreck tours stay on surveyed legs, face back at the exit and seed nearby currents', async () => {
  const {cabinTour} = await import('../viewer/wreck-tour.mjs');
  const {wreckRoutes,wreckNear,wreckBudget,wreckLane} = materials;
  const camera = new T.PerspectiveCamera(), v = point => new T.Vector3(...point);
  for (const [id,n,count] of [['yatush',13,5],['satil',18,8]]) {
    const route = wreckRoutes[id], shoals = wreckRoutes[id + 'Shoals'];
    assert.equal(route.length,n);
    assert.equal(shoals.length,count);
    const tour = cabinTour(route);
    let s = 0;
    for (let i = 1; i < route.length; i++) {
      const a = v(route[i-1]), b = v(route[i]);
      const length = a.distanceTo(b), midpoint = a.clone().lerp(b,.5);
      tour.pose(camera,s+length/2);
      assert.ok(camera.position.distanceTo(midpoint) < 1e-12);
      assert.equal(wreckNear(...midpoint.toArray(),...route[i-1],...route[i]).inside,1);
      s += length;
    }
    assert.ok(Math.abs(tour.length-s) < 1e-12);
    tour.pose(camera,tour.length);
    const reverse = v(route.at(-2)).sub(v(route.at(-1))).normalize();
    assert.ok(camera.getWorldDirection(new T.Vector3()).distanceTo(reverse) < 1e-12);
    assert.equal(wreckNear(500,500,500,...route[0],...route[1]).inside,0);
  }
  assert.deepEqual(wreckLane(9,-5,1,2,4,...wreckRoutes.yatushShoals[1],1),
    {dx:2,dy:-15.1,rise:.5,species:1,count:12});
  assert.deepEqual(wreckBudget(100,100,20),{passage:12,exterior:8});
  assert.deepEqual(wreckBudget(100,1,20),{passage:19,exterior:1});
});

test('fish finder paints a single visible echo in matching plan and elevation views', async () => {
  const {fishFinder} = await import('../viewer/fish-finder.mjs');
  const dots = [], arcs = [], labels = [], fills = [];
  const ctx = new Proxy({ellipse:(...args)=>dots.push(args),arc:(...args)=>arcs.push(args),
    fillText:(...args)=>labels.push(args),fill(){fills.push([this.fillStyle,this.globalAlpha]);}},
    {get:(obj,key)=>obj[key]??(()=>{})});
  fishFinder({getContext:()=>ctx})([15,.5,-.2,.6, 1,0,0,.8, 2,0,0,0],[0,11,0],10);
  assert.equal(dots.length,2);
  assert.equal(dots[0][0],dots[1][0]);
  assert.ok(Math.abs(dots[0][1]+114*Math.sin(.5)*Math.cos(.2))<1e-12);
  assert.ok(Math.abs(dots[1][1]-114*Math.sin(.2))<1e-12);
  assert.deepEqual(arcs.map(a=>a[2]),[38,76,114,38,76,114]);
  assert.equal(arcs[0][4],.7854);
  assert.equal(arcs[3][4],.3491);
  assert.equal(arcs[0][3],-.7854);
  assert.deepEqual(labels,[['Bearing',8,15],['Elevation',171,15],['15 m',281,130]]);
  assert.deepEqual(fills,[['#ffcd70',.72],['#ffcd70',.72]]);
});

test('fish sweeps preserve initial overlaps, inclined floor normals and swept mesh bounds', async () => {
  const {fishObstacles} = await import('../viewer/fish-obstacles.mjs');
  const sweep = fishObstacles((east,north)=>.5*east-.25*north,bed,AbortSignal.abort());
  const p = sweep(0,0,0,1,0,1,.2);
  assert.equal(p.fraction,0);
  assert.ok(Math.abs(p.nx+.5*p.nz)<1e-12 && Math.abs(p.ny-.25*p.nz)<1e-12);
  assert.ok(Math.abs(p.penetration-.2*p.nz)<1e-12);
  const hit = sweep(0,0,1,0,0,-1,.2);
  assert.ok(hit.fraction<=.4 && hit.fraction>.399);
  assert.equal(sweep(0,0,1,0,0,-1,.2,false),null);
  assert.equal(materials.sweepEarlier(.5,.2,.5,.1).replace,1);
  const flat = materials.sweepAdvance(0,.2,1,0,0,1,0,0,1,.3);
  assert.equal(flat.nx,-1);
  assert.equal(flat.penetration,.2);
});

test('swimmer frames keep the pivot fixed and clip a moving sphere against the hull', () => {
  const {swimmerJoint,swimmerRow,sweepClip,swimmerRelative} = materials;
  const {parent,yaw,pitch} = swimmerJoint(2,.9,.4,1);
  assert.deepEqual([parent,yaw,pitch],[2,.5,0]);
  const {u,v,w,shift} = swimmerRow(1,0,0,12,5,2,1,yaw,pitch);
  assert.ok(Math.abs(shift+5*u+2*v+w-17)<1e-12);
  assert.deepEqual(swimmerRelative(1,0,0,0,0,0,3,0,0,0,0,0,1,0,0,1,1),{start:2,direction:-4});
  const hit = sweepClip(2,0,0,-4,0,0,1,0,0,0,.2,0,1,-Infinity);
  assert.equal(hit.start,.45);
  assert.equal(hit.entering,1);
  assert.equal(hit.useNormal,1);
  assert.equal(hit.penetration,0);
  assert.equal(sweepClip(2,0,0,0,1,0,1,0,0,0,.2,0,1,-Infinity).miss,1);
});

test('shark fins, avoidance bounds and entry normals use the survey frame', () => {
  const {swimmerJoint,swimmerExtent,sweepClip} = materials;
  assert.equal(swimmerJoint(4,0,.4,0).pitch,-.4);
  assert.equal(Math.abs(swimmerJoint(4,0,.4,1).pitch),0);
  assert.equal(swimmerJoint(4,.2,.4,1).pitch,-.2);
  assert.deepEqual(swimmerExtent(1,.5,2,-3,-.2,-1,2,.6,.3),{forward:3,left:.6,vertical:2});
  const overlap=sweepClip(0,0,0,0,0,0,1,0,0,.5,.25,0,1,-Infinity);
  assert.equal(overlap.penetration,.75);
  assert.equal(overlap.useNormal,1);
  // A face closer at the start of the sweep cannot supersede a later entry.
  const other=sweepClip(0,0,0,0,-3,0,0,1,0,-1,0,.5,1,.5);
  assert.equal(other.closest,1);
  assert.equal(other.useNormal,0);
  assert.equal(other.start,.5);
});

test('the surveyed cave has an open approach and a ceiling shared with the acoustic mesh',()=>{
  const ceiling=caveWaterColumn(bed);
  assert.equal(ceiling(...abyssCave.approach),-Infinity);
  assert.ok(ceiling(...abyssCave.lair)>abyssCave.lair[2]);
  const {positions,passage}=caveSurface(bed);
  const [a,b,c]=passage.slice(12,15).map(i=>positions.slice(i*3,i*3+3));
  const [x,y,z]=a.map((v,i)=>(v+b[i]+c[i])/3);
  assert.ok(Math.abs(ceiling(x,y)-z)<1e-9);
});

test('a beach probe stops on the first bank and leaves the far shore alone',()=>{
  const samples=[];
  const position={setXYZ:(_i,...value)=>samples.push(value)},shore={setXYZW(){}};
  const terrain={center:[0,25],height:(_u,v)=>v< -15?v+21:-10};
  const width=fitSwash({attributes:{position,shore}},[[0,0]],terrain,0,2);
  assert.ok(Math.abs(width[0]-4)<.001);
  assert.ok(Math.abs(samples[2][1]-4.93)<.001);
  assert.deepEqual(samples.slice(0,3),samples.slice(3));
  assert.ok(position.needsUpdate && shore.needsUpdate);
});
