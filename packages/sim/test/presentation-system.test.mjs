import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import * as THREE from '../viewer/vendor/three.module.mjs';
import {actionForKey, bindCameraViews} from '../viewer/presentation-system.mjs';
import {cameraSystem, modelCameraComponents} from '../viewer/camera-system.mjs';
import {createAudioSystem} from '../viewer/audio-system.mjs';
import {telemetryAudio} from '../viewer/model-audio.mjs';
import {mirrorView} from '../viewer/planar-mirrors.mjs';
import {mountDaylight} from '../viewer/worlds/city/daylight.mjs';
import {oceanLighting, oceanSkyModes} from '../viewer/ocean-lighting.mjs';

const presentation = JSON.parse(await readFile(new URL(
  '../../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/presentation.json', import.meta.url)));

test('Ocean Night keeps ambient light and removes moonlight', () => {
  const moonlit = oceanLighting('Moonlit', 0), night = oceanLighting('Night', 0);
  assert(oceanSkyModes.includes('Night'));
  assert.deepEqual(night.sun, moonlit.sun);
  assert.equal(night.moonlight, 0);
  assert.equal(moonlit.moonlight, 1);
  assert.equal(night.key, 0);
  assert(night.fill > 0 && night.fill < moonlit.fill);
});

test('one AgiBot camera definition works with both world bases', () => {
  const ocean = new THREE.Group();
  const city = new THREE.Group();
  city.rotation.x = -Math.PI / 2;
  const camera = new THREE.PerspectiveCamera();
  for (const id of ['agibot', 'agibot-fpv']) {
    const sample = root => {
      const pelvis = new THREE.Object3D(), eye = new THREE.Object3D();
      pelvis.position.z = 1;
      eye.position.z = 1.6;
      root.add(pelvis, eye);
      const view = bindCameraViews(presentation.cameras, {root, pelvis, eye}).get(id);
      const system = cameraSystem(THREE, camera, () => modelCameraComponents(view));
      system.select(id);
      system.place(view);
      return [camera.position.clone(), camera.getWorldDirection(new THREE.Vector3())];
    };
    const oceanPose = sample(ocean), cityPose = sample(city);
    for (const [index, vector] of oceanPose.entries()) {
      vector.applyQuaternion(city.quaternion);
      assert.ok(vector.distanceTo(cityPose[index]) < 1e-12);
    }
    if (id === 'agibot') assert.ok(cityPose[0].x < 0, 'orbit starts behind the actor');
    else assert.ok(cityPose[1].distanceTo(new THREE.Vector3(1, 0, 0)) < 1e-12);
  }
  assert.equal(actionForKey(presentation.actions, 'KeyV'), 'cycleCamera');
});

test('the locked driver view can look and zoom without leaving the seat', () => {
  const root = new THREE.Group();
  root.position.set(50, 12, 2);
  root.rotation.z = 0.4;
  const view = {mode: 'firstPerson', lockPosition: true, anchor: root, frame: root,
    offset: [.02, .426, 1.63], up: [0, 0, 1], forward: [1, 0, 0]};
  const camera = new THREE.PerspectiveCamera(55, 1, .3, 3000);
  const rig = cameraSystem(THREE, camera, () => modelCameraComponents(view));
  rig.select('driver');
  rig.place(view);
  const seat = camera.position.clone();
  const straightAhead = camera.getWorldDirection(new THREE.Vector3());
  rig.pan(600, 100, 850);
  rig.keys.add('Numpad8');
  rig.turn(.28, .13);
  rig.zoom(.85);
  rig.projection(69, .035);
  rig.place(view);
  rig.apply(1, .5, false);
  assert.ok(camera.position.distanceTo(seat) < 1e-10);
  assert.ok(camera.getWorldDirection(new THREE.Vector3()).distanceTo(straightAhead) > .1);
  assert.equal(camera.near, .035);
});

test('a planar mirror reflects the eye and clips at its own glass', () => {
  const glass = new THREE.Object3D();
  glass.position.set(2, 3, 4);
  glass.rotation.y = .4;
  glass.updateMatrixWorld();
  const eye = glass.localToWorld(new THREE.Vector3(.18, -.04, .9));
  const view = mirrorView();
  assert.equal(view.place(glass, eye, .4, .2, 150), true);
  assert.ok(glass.worldToLocal(view.camera.position.clone()).distanceTo(new THREE.Vector3(.18, -.04, -.9)) < 1e-12);
  const upperLeft = glass.localToWorld(new THREE.Vector3(.2, .1, 0)).project(view.camera);
  assert.ok(Math.abs(upperLeft.x + 1) < 1e-12 && Math.abs(upperLeft.y - 1) < 1e-12);
  assert.ok(upperLeft.z < -1, 'the glass itself is just outside the near plane');
  assert.equal(view.place(glass, glass.localToWorld(new THREE.Vector3(0, 0, -.8)), .4, .2, 150), false);
});

test('the sun shadow follows even small body and wheel movements', () => {
  const scene = new THREE.Scene();
  const daylight = mountDaylight(scene, {shadowMap: {}});
  const sun = scene.children.find(node => node.isDirectionalLight);
  const direction = new THREE.Vector3(-.76, .68, .56);
  daylight.configure({
    sky: '#b4cde1',
    ambient: {sky: '#d7eaff', ground: '#6b6250', intensity: 1.28},
    sun: {directionENU: [direction.x, -direction.z, direction.y], color: '#fff0d6', intensity: 2.5},
    shadows: {span: 152, size: 1536},
  });
  const frame = (east, wheel) => {
    sun.shadow.needsUpdate = false;
    daylight.follow(east, 0, 0, Float64Array.of(east, wheel));
    return sun.shadow.needsUpdate;
  };
  assert.equal(frame(0, 0), true);
  assert.equal(frame(0, 0), false, 'parked vehicle reuses the map');
  assert.equal(frame(.12, 0), true, 'motion smaller than the former threshold updates the map');
  assert.equal(frame(.12, .05), true, 'the wheels can move without moving the chassis');
  assert.equal(frame(.12, .05), false);
  assert.equal(frame(18, .05), true, 'travelling far enough recenters the map');
  const texel = 152 / 1536;
  const shadowRight = new THREE.Vector3(0, 1, 0).cross(direction).normalize();
  const shadowUp = direction.clone().cross(shadowRight).normalize();
  for (const axis of [shadowRight, shadowUp]) {
    const grid = sun.target.position.dot(axis) / texel;
    assert.ok(Math.abs(grid - Math.round(grid)) < 1e-10);
  }
});

function testAudioContext() {
  const sources = [];
  const parameter = () => ({value: 0, setTargetAtTime(value) {this.value = value;}});
  const node = () => ({connect(next) {return next;}, disconnect() {this.disconnected = true;}});
  return {
    currentTime: 0,
    state: 'running',
    sources,
    createGain: () => ({...node(), gain: parameter()}),
    createStereoPanner: () => ({...node(), pan: parameter()}),
    createBiquadFilter: () => ({...node(), frequency: parameter(), Q: parameter()}),
    createBufferSource() {
      const source = {...node(), start() {}, stop() {this.stopped = true;}, playbackRate: parameter()};
      sources.push(source);
      return source;
    },
  };
}

test('audio shares clip decoding and releases voices when a model is removed', async () => {
  const context = testAudioContext();
  const listener = new THREE.Object3D();
  const transform = new THREE.Object3D();
  transform.position.x = 1;
  let decoded = 0;
  const audio = createAudioSystem({load: async () => {decoded++; return {duration: 1};}});
  audio.setOutput(context, {});
  const settings = {...presentation.audio[0], clip: 'fake.ogg'};
  const emitter = {settings, transform, sample: () => ({volume: .8, speed: 1.4})};
  const lifetime = new AbortController();
  audio.attach({emitters: [emitter, {...emitter}]}, lifetime.signal);
  audio.update(listener);
  await Promise.resolve();
  context.currentTime = .04;
  audio.update(listener);
  assert.equal(decoded, 1);
  assert.equal(context.sources.length, 2);
  assert.ok(context.sources.every(source => source.loop && source.playbackRate.value === 1.4));
  lifetime.abort();
  assert.ok(context.sources.every(source => source.stopped && source.disconnected));
});

test('a one-shot event remains pending while its clip loads and only plays once', async () => {
  const context = testAudioContext();
  const listener = new THREE.Object3D();
  const audio = createAudioSystem({load: async () => ({duration: 1})});
  audio.setOutput(context, {});
  let trigger = 1;
  audio.attach(telemetryAudio([{
    mode: 'once', clip: 'impact.opus', output: 'impacts', referenceDistance: 1, maxDistance: 20,
    curve: [[0, 1, 0], [1, 1, .5]],
  }], name => name, listener, () => trigger));
  audio.update(listener);
  await Promise.resolve();
  context.currentTime = .04;
  audio.update(listener);
  assert.equal(context.sources.length, 1);
  assert.equal(context.sources[0].loop, false);
  context.sources[0].onended();
  context.currentTime = .08;
  audio.update(listener);
  assert.equal(context.sources.length, 1);
  context.currentTime = .12;
  trigger++;
  audio.update(listener);
  assert.equal(context.sources.length, 2);
});
