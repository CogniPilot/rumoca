import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import * as THREE from '../viewer/vendor/three.module.mjs';
import {acceptsSceneKey, actionForKey, bindCameraViews, presentationQueue} from '../viewer/presentation-system.mjs';
import {cameraSystem, modelCameraComponents} from '../viewer/camera-system.mjs';
import {bindLinkCamera} from '../viewer/bevy-ocean-agibot.mjs';
import {walkingSite} from '../viewer/agibot-walking.mjs';
import {createAudioSystem} from '../viewer/audio-system.mjs';
import {telemetryAudio} from '../viewer/model-audio.mjs';
import {mirrorView} from '../viewer/planar-mirrors.mjs';
import {bevyLighting} from '../viewer/browser-bevy-viewport.mjs';
import {mountEarthSky} from '../viewer/earth-sky.mjs';
import {mountDaylight} from '../viewer/worlds/city/daylight.mjs';
import {mountDistricts} from '../viewer/worlds/city/districts.mjs';
import {illumination,skyModes,skyChoice} from '../viewer/weather-model.mjs';
import controls,{pilotViews} from '../viewer/gui-actions.mjs';
import {SessionTransport,SessionFrame,PilotSample,PlayerSample} from '../viewer/gui-launcher.mjs';
import {flightTraining} from '../viewer/gui-f16-deck.mjs';
import {pilotFor,pilotLaunch} from '../viewer/catalog-placements.mjs';

test('opening a control bank keeps numeric and letter shortcuts without taking widget keys', () => {
  const accepts = (widget, code, modifiers = {}) => {
    const control = {
      matches: selector => selector.split(', ').includes(widget),
      closest: selector => selector.includes('.session-dock') ? control : null,
    };
    return acceptsSceneKey({code, target: {closest: () => control}, ...modifiers});
  };
  for (const control of ['summary', 'button', 'input[type=range]']) {
    assert(accepts(control, 'Digit7'));
    assert(accepts(control, 'KeyF'));
    for (const code of ['ArrowDown', 'Enter', 'Space', 'Tab', 'Escape']) {
      assert(!accepts(control, code));
    }
  }
  assert(!accepts('select', 'Digit7'));
  assert(!accepts('input', 'KeyF'));
  assert(!accepts('summary', 'Digit7', {ctrlKey: true}));
});

const presentation = JSON.parse(await readFile(new URL(
  '../../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/presentation.json', import.meta.url)));

test('Ocean Night keeps ambient light and removes moonlight', () => {
  const moonlit = illumination('Moonlit', 0), night = illumination('Night', 0);
  assert(skyModes.includes('Night'));
  assert.deepEqual(night.sun, moonlit.sun);
  assert.equal(night.moonlight, 0);
  assert.equal(moonlit.moon[3], 1);
  assert.equal(moonlit.moonlight, -moonlit.sun[2]);
  assert.equal(moonlit.key, .12*moonlit.moonlight);
  assert.equal(illumination('Day', 0).moonlight, 0);
  assert.equal(night.key, 0);
  assert(night.fill > 0 && night.fill < moonlit.fill);
});

test('Ocean room names follow the same illumination and clock as the catalog controls', () => {
  const sample={sun:[.6,0,.8],moon:[0,-.8,.6,.5],opticalRange:5000,stormStrength:.45};
  const seconds=240*Math.PI/2;
  assert.equal(controls.sky.choices.length,skyModes.length);
  for(const {value} of controls.sky.choices) {
    const item=skyChoice(value);
    assert(skyModes.includes(item.wire));
    assert.deepEqual(illumination(item.wire,seconds,sample),illumination(value,seconds,sample));
  }
  const clock=illumination('clock',seconds,sample);
  assert.deepEqual(clock.sun,sample.sun);
  assert.equal(clock.moonlight,.3);
  assert.equal(clock.style.fogFar,3100);
  assert.deepEqual(illumination('Clock',seconds),illumination('day',seconds));
  const cycle=illumination('cycle',seconds,sample);
  assert.ok(Math.abs(cycle.sun[0])<1e-12);
  assert.ok(Math.abs(cycle.sun[2]-.9524241471993242)<1e-12);
  assert.equal(cycle.style.padIntensity,0);
  assert.equal(illumination('night',seconds).style.padIntensity,.65);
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

test('Bevy link cameras agree with the scene rig under joint and world rotations',()=>{
  const root=new THREE.Group(),pelvis=new THREE.Group(),eye=new THREE.Group();
  root.position.set(32,-29,1.75);
  root.rotation.z=-.87;
  pelvis.position.set(1,2,.8);
  pelvis.rotation.set(.35,.23,-.2);
  eye.position.set(.1,.05,.75);
  eye.rotation.set(-.19,.24,.17);
  root.add(pelvis);
  pelvis.add(eye);
  const {w,x,y,z}=eye.quaternion;
  const visual={mesh:presentation.anchors.eye.mesh,body:2,position:eye.position.toArray(),quaternion:[w,x,y,z]};
  eye.translateX(presentation.anchors.eye.forwardOffset);
  const rig={bodyNames:['unused',presentation.anchors.pelvis.body],visuals:[visual]};
  const matrix=new THREE.Matrix3().setFromMatrix4(new THREE.Matrix4().makeRotationFromQuaternion(pelvis.quaternion));
  const snapshot={positions:[0,0,0,...pelvis.position.toArray()],rotations:[...Array(9).fill(0),...matrix.transpose().toArray()]};
  const views=bindCameraViews(presentation.cameras,{root,pelvis,eye});
  for(const camera of presentation.cameras){
    const sample=bindLinkCamera(camera,presentation.anchors[camera.anchor],rig);
    const frame=sample(snapshot,root.position.toArray(),root.rotation.z);
    const reference=new THREE.PerspectiveCamera(),view=views.get(camera.id);
    const system=cameraSystem(THREE,reference,()=>modelCameraComponents(view));
    system.select(camera.id);
    system.place(view);
    const position=new THREE.Vector3(frame.eyeE,frame.eyeN,frame.eyeU);
    const forward=new THREE.Vector3(frame.aimE,frame.aimN,frame.aimU).sub(position).normalize();
    assert.ok(position.distanceTo(reference.position)<1e-10);
    assert.ok(forward.distanceTo(reference.getWorldDirection(new THREE.Vector3()))<1e-10);
    assert.ok(new THREE.Vector3(frame.upE,frame.upN,frame.upU).distanceTo(reference.up)<1e-10);
    assert.equal(frame.field,camera.fovDegrees);
  }
});

test('walking rigs use the same boardwalk starts and switch to the bed below deck',()=>{
  const walk={centerline:[[1,2,5],[1,4,5]],heightAt:()=>5,
    ramp:{patches:[{alongX:true,sw:4,se:3,x0:8,y0:1,y1:3}]}};
  const bed={surfaceHeight:()=>-2};
  const start=walkingSite(walk,null,bed);
  assert.deepEqual(start.site,[1,2,5]);
  assert.equal(start.heading,Math.PI/2);
  assert.equal(start.heightAt(1,2,4.8),5);
  assert.equal(start.heightAt(1,2,4.79),-2);
  const ramp=walkingSite(walk,'island-ramp',bed);
  assert.deepEqual(ramp.site,[8.4,2,5]);
  assert.equal(ramp.heading,0);
  assert.deepEqual(walkingSite(walk,'island-ramp',bed,{x:6,y:7}).site,[6.7,7.25,5]);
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

test('survey sun offsets track texel width and dispose stale shadow targets', t => {
  const scene = new THREE.Scene(), camera = new THREE.PerspectiveCamera();
  const renderer = {shadowMap:{}, getDrawingBufferSize: size => size.set(800,600)};
  const lifetime = new AbortController(), quality = {value:'balanced'};
  t.after(() => lifetime.abort());
  const survey = {shadows:{span:350, size:2048}, focus:new THREE.Vector3()};
  const draw = mountEarthSky(scene, renderer, undefined, {value:'day'}, lifetime.signal,
    quality, undefined, {}, undefined, false, survey);
  const pack = bevyLighting(), data = new Float32Array(24);
  const sun = draw.frame.sunLight, shadow = sun.shadow;
  const local = scene.children.find(node=>node.isDirectionalLight && node!==sun);
  function render(value, enabled) {
    quality.value = value;
    draw(camera,0,{utc:1704067200, values:{east:0,north:0,low:0,middle:0,high:0},
      derived:{stormStrength:0,opticalRange:24000}});
    pack(data, scene, {...draw.frame,sunLight:undefined});
    assert.equal(data[17],Number(enabled));
    assert.equal(sun.castShadow,enabled);
    assert.equal(local.castShadow,enabled);
    assert.equal(local.visible,enabled);
  }
  render('balanced',true);
  const normal = shadow.normalBias, bias = shadow.bias;
  // Less than one texel left the filter sampling the adjacent face on flat roads.
  assert.ok(normal >= 350/2048 && normal < 2*350/2048);
  assert.ok(bias < 0);
  let released = 0;
  shadow.map = {dispose(){released++;}};
  render('balanced',true);
  assert.equal(released,0);
  render('high',true);
  assert.equal(released,1);
  assert.equal(shadow.mapSize.width,4096);
  assert.equal(shadow.normalBias,normal/2);
  assert.equal(shadow.bias,bias/2);
  assert.equal(local.shadow.mapSize.width,2048);
  local.shadow.map = {dispose(){released++;}};
  render('low',false);
  assert.equal(released,2);
  assert.equal(local.shadow.map,null);
  render('balanced',true);
  assert.equal(shadow.mapSize.width,2048);
});

test('an aerial survey reuses the district map while local shadows follow the aircraft', t => {
  const scene = new THREE.Scene(), camera = new THREE.PerspectiveCamera();
  const renderer = {shadowMap:{}, getDrawingBufferSize: size => size.set(800,600)};
  const lifetime = new AbortController(), quality = {value:'balanced'}, sky = {value:'day'};
  t.after(() => lifetime.abort());
  const focus = new THREE.Vector3(0, 490, 0);
  const draw = mountEarthSky(scene, renderer, undefined, sky, lifetime.signal, quality, undefined,
    {}, undefined, false, {shadows:{span:350}, focus});
  const [district, subject] = scene.children.filter(light=>light.isDirectionalLight);
  const weather = {utc:1704067200, values:{east:0,north:0,low:0,middle:0,high:0},
    derived:{stormStrength:0,opticalRange:24000}};
  function render(seconds, eye = focus.y) {
    camera.position.y = eye;
    district.shadow.needsUpdate = subject.shadow.needsUpdate = false;
    draw(camera, seconds, weather);
    assert.ok(subject.shadow.needsUpdate, 'the subject updates even within the same district sample');
    return district.shadow.needsUpdate;
  }
  assert.equal(render(0),true);
  assert.equal(render(.01),true,'no terrain height metadata');
  draw.frame.terrainTop=216;
  assert.equal(render(1),true);
  assert.equal(subject.shadow.autoUpdate,false);
  assert.equal(subject.shadow.camera.right,6);
  assert.equal(subject.shadow.camera.far,24);
  assert.equal(subject.shadow.mapSize.width,2048);
  assert.equal(subject.intensity,0);
  focus.x+=.8;
  assert.equal(render(1.01),false);
  assert.ok(subject.target.position.x>.5);
  assert.equal(render(1.125),true,'update distant actors');
  assert.equal(render(1.14),false);
  draw.frame.sceneryRevision=1;
  assert.equal(render(1.15),true,'a tile changed');
  focus.z+=18;
  assert.equal(render(1.16),true,'new projection center');
  sky.value='sunset';
  assert.equal(render(1.17),true,'new sun direction');
  assert.equal(render(1.18),false);
  quality.value='high';
  assert.equal(render(1.19),true,'new shadow map size');
  assert.equal(render(.25),true,'clock reset');
  assert.equal(render(.26,221),true,'camera close to terrain');
  draw.frame.terrainTop=480;
  assert.equal(render(.27),true,'high-elevation terrain');
  assert.equal(render(.28),true);
});

test('a direct Bevy survey launch matches Three daylight without any scene lights', t => {
  const scene = new THREE.Scene(), empty = new THREE.Scene(), camera = new THREE.PerspectiveCamera();
  const renderer = {shadowMap: {}, getDrawingBufferSize: size => size.set(800, 600)};
  const lifetime = new AbortController(), preset = {value: 'day'};
  t.after(() => lifetime.abort());
  const survey = {shadows: {span: 350, size: 2048}, focus: new THREE.Vector3()};
  const draw = mountEarthSky(scene, renderer, undefined, preset, lifetime.signal, {value:'balanced'},
    undefined, {}, undefined, false, survey);
  const ambient = scene.children.find(node => node.isHemisphereLight);
  const pack = bevyLighting(), data = new Float32Array(24);
  const values = {east: 2, north: 0, low: 0, middle: 0, high: 0};
  for (const [mode, stormStrength] of [['day', 0], ['day', .8], ['sunset', 0], ['moonlit', 0], ['night', 0]]) {
    preset.value = mode;
    draw(camera, 0, {utc: 1704067200, values, derived: {stormStrength, opticalRange: 24000}});
    const {sunLight, ...frame} = draw.frame;
    pack(data, empty, frame);
    const {skyRed, skyGreen, skyBlue} = frame.skyStyle;
    const direction = sunLight.position.clone().sub(sunLight.target.position).normalize();
    assert.deepEqual(data.slice(10, 22), Float32Array.of(...direction.toArray(), sunLight.intensity,
      ...sunLight.color.toArray(), Number(sunLight.castShadow), ambient.intensity, skyRed, skyGreen, skyBlue));
  }
  assert.equal(data[13], 0);
  pack(data, empty, {...draw.frame, sunLight: undefined, shadows: undefined});
  assert.equal(data[17], 0);
});

test('Bevy keeps scene lights and the ENU sun for standalone ocean views', () => {
  const scene = new THREE.Scene(), sun = new THREE.Vector3(.6, 0, .8);
  const sunLight = new THREE.DirectionalLight(0xffccaa, 1.75);
  scene.add(sunLight, new THREE.HemisphereLight(0xffffff, 0, .35));
  const pack = bevyLighting(), data = new Float32Array(24);
  pack(data, scene, {sun, sunLight, moonlight: 0});
  assert.deepEqual(data.slice(10, 19), Float32Array.of(.6, 0, .8, 1.75, ...sunLight.color.toArray(), 0, .35));
  pack(data, new THREE.Scene(), {});
  assert.deepEqual(data.slice(13, 18), Float32Array.of(2.2, 1, 1, 1, 0));
});

test('catalog daylight lights preloaded survey layers and follows the subject without a pose array', () => {
  const scene = new THREE.Scene(), renderer = {shadowMap: {}};
  const lifetime = new AbortController();
  const surface = new THREE.MeshStandardMaterial(), building = new THREE.MeshStandardMaterial();
  surface.userData = {castsShadow:false, receivesShadow:true};
  building.userData = {castsShadow:true, receivesShadow:true};
  const terrain = new THREE.Mesh(new THREE.PlaneGeometry(), surface);
  const facade = new THREE.Mesh(new THREE.BoxGeometry(), building);
  scene.add(terrain, facade);
  mountDistricts(scene, {tiles:[]}, undefined, lifetime.signal, undefined, undefined, []);
  assert.equal(facade.castShadow, true);
  assert.equal(terrain.castShadow, false);
  assert.equal(terrain.receiveShadow, true);
  assert.equal(terrain.userData.sceneryDetail, undefined);
  const daylight = mountDaylight(scene, renderer);
  daylight.setLighting(illumination('Day', 0));
  daylight.shadows({span:350,size:2048});
  daylight.follow(-468, 220, 323);
  const sun = daylight.frame.sunLight;
  assert.equal(renderer.shadowMap.enabled, true);
  assert.equal(sun.castShadow, true);
  assert.equal(sun.shadow.mapSize.width, 2048);
  assert.ok(sun.target.position.distanceTo(new THREE.Vector3(-468, 220, 323)) < .25);
  daylight.dispose();
  assert.equal(sun.parent, null);
  lifetime.abort();
});

function testAudioContext() {
  const sources = [];
  const parameter = () => ({value: 0, setTargetAtTime(value) {this.value = value;}});
  const node = () => ({connect(next) {this.next = next;return next;}, disconnect() {this.disconnected = true;}});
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

test('telemetry mixes the interpolated drive with cabin, attack, range and immersion', async () => {
  const listener = new THREE.Object3D(), emitter = new THREE.Object3D(), ctx = testAudioContext();
  const audio = createAudioSystem({load: async () => ({duration: 1})});
  const values = {drive: -1, on: 1, impact: -1, door: 0};
  emitter.position.x = 3;
  audio.setOutput(ctx, {});
  audio.attach(telemetryAudio([{
    clip: 'audio/test.wav', output: 'drive', gate: 'on', muteAfter: 'impact',
    curve: [[0, .5, .6], [2, 1.5, 1]], propagate: true, referenceDistance: 3, maxDistance: 16,
    attack: .5, cabinRadius: 2, cabinGain: .5, cabinCutoff: 2000, cabinOpen: 'door',
  }], name => name, emitter, key => values[key]));
  const update = (time, wet = 0) => {
    ctx.currentTime = time;
    audio.update(listener, {wet});
  };
  update(0);
  await Promise.resolve();
  update(.1);
  const [source] = ctx.sources;
  const filter = source.next, gain = filter.next.gain, pan = filter.next.next.pan;
  const close = (actual, expected) => assert.ok(Math.abs(actual - expected) < 1e-6, actual + ' vs ' + expected);
  close(source.playbackRate.value, 1);
  close(pan.value, .5);
  close(gain.value, .6 / Math.sqrt(2));
  close(filter.frequency.value, 6000);
  values.door = 1;
  update(.2, 1);
  close(gain.value, .2 / Math.sqrt(2));
  close(filter.frequency.value, 18000 * .32);
  values.on = 0;
  update(.3);
  close(gain.value, 0);
  values.on = 1;
  update(.4);
  close(gain.value, 0);
  update(.65);
  close(gain.value, .4 / Math.sqrt(2));
  emitter.position.x = 17;
  update(.75);
  close(gain.value, 0);
  audio.dispose();
});

test('a positive rising level counts as event one, including attach and mute', async () => {
  const listener = new THREE.Object3D(), ctx = testAudioContext();
  const audio = createAudioSystem({load: async () => ({duration: 1})});
  let drive = .09;
  audio.setOutput(ctx, {});
  audio.attach(telemetryAudio([{
    clip: 'audio/test.wav', output: 'drive', curve: [[0, 1, 1]], mode: 'rising',
    referenceDistance: 3, maxDistance: 16,
  }], name => name, listener, () => drive));
  const play = (value, active = true) => {
    drive = value;
    ctx.currentTime += .1;
    audio.update(listener, {active});
    return ctx.sources.length;
  };
  assert.equal(play(.09), 0);
  await Promise.resolve();
  assert.equal(play(1.2), 0);
  assert.equal(play(2), 1);
  assert.equal(play(0), 1);
  assert.equal(play(.09, false), 1);
  assert.equal(play(.09), 1);
  assert.equal(play(0), 1);
  assert.equal(play(.09), 2);
  audio.dispose();
});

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

test('shared pack sounds resolve once across entities and stay within the audio library', async () => {
  const base = new URL('../../../modelica/packs/RumPakStd/Resources/Audio/',import.meta.url);
  const index = JSON.parse(await readFile(new URL('index.json',base)));
  const tracks = index.filter(t => t.file.startsWith('Effects/alert-') ||
      ['Effects/airspeed.opus','Effects/impact.opus'].includes(t.file));
  assert.equal(new Set(tracks.map(t => t.uri)).size,tracks.length);
  for (const effect of ['alert-flight-control.opus','alert-terrain.opus','impact.opus','airspeed.opus']) {
    assert.ok(tracks.some(t => t.file === 'Effects/' + effect),effect);
  }
  const resolve = clip => telemetryAudio([{clip}], () => assert.fail('entity path used for shared sound')).emitters[0].settings.clip;
  for (const {uri, file, license} of tracks) {
    assert.ok(resolve(uri).pathname.endsWith('/library/audio/' + file));
    assert.equal(license,'Apache-2.0');
    assert.equal((await readFile(new URL(file,base))).subarray(0,4).toString(),'OggS');
  }
  for (const invalid of ['../Music/a','%2e%2e/secret','/file','a?b','a#b','a\\b']) {
    assert.throws(() => resolve('modelica://RumPakStd/Resources/Audio/Effects/'+invalid), /shared audio/);
  }
});

test('ground impact rearms on reset, suppresses water impacts and does not replay after mute', async () => {
  const ctx = testAudioContext();
  const listener = new THREE.Object3D();
  let decoded = 0;
  const audio = createAudioSystem({load: async () => {decoded++;return {duration: 2.7};}});
  audio.setOutput(ctx,{});
  const values = {time:-1, water:-1};
  const defs = [{clip:'modelica://RumPakStd/Resources/Audio/Effects/impact.opus', output:'time',
    once:true, muteAfter:'water', referenceDistance:2, maxDistance:20, curve:[[0,1,.4]]}];
  const component = telemetryAudio(defs, null, listener, key => values[key]);
  audio.attach(component);
  const update = (time, water = -1, active = true) => {
    ctx.currentTime += .05;
    Object.assign(values,{time,water});
    audio.update(listener,{active});
  };
  update(-1);
  await Promise.resolve();
  update(0);
  assert.equal(ctx.sources.length,1);
  ctx.sources[0].onended();
  update(0);
  update(NaN);
  update(0);
  update(-1);
  update(2,2);
  update(2);
  update(-1);
  update(2,-1,false);
  update(2);
  assert.equal(ctx.sources.length,1);
  update(-1);
  update(0);
  assert.equal(ctx.sources.length,2);
  assert.equal(decoded,1);
  audio.dispose();
  assert.ok(ctx.sources[1].stopped);
});

test('speech waits through unlock and slow decoding, then observes a real gap after playback',async()=>{
  const ctx=testAudioContext(),listener=new THREE.Object3D(),completed=[];
  let decoded;
  const audio=createAudioSystem({load:()=>new Promise(resolve=>{decoded=resolve;})});
  const emitters=[0,1].map(i=>({
    settings:{speech:true,priority:true,mode:'once',clip:'pilot.opus'},
    sample:()=>({trigger:1,offset:i,volume:1,duration:.8}),
    onEnded:id=>completed.push([i,id]),
  }));
  audio.attach({emitters});
  audio.update(listener);
  audio.setOutput(ctx,{});
  ctx.state='suspended';
  audio.update(listener);
  ctx.state='running';
  audio.update(listener);
  assert.equal(ctx.sources.length,0);
  ctx.currentTime=7;
  decoded({duration:2});
  await Promise.resolve();
  audio.update(listener);
  ctx.currentTime=15;
  audio.update(listener);
  assert.equal(ctx.sources.length,1);
  ctx.sources[0].onended();
  ctx.currentTime=15.15;
  audio.update(listener);
  assert.equal(ctx.sources.length,1);
  ctx.currentTime=15.28;
  audio.update(listener);
  assert.equal(ctx.sources.length,2);
  assert.deepEqual(completed,[[0,1]]);
  audio.dispose();
  assert.deepEqual(completed,[[0,1],[1,1]]);
});

test('muting a pending speech request or a failed decode releases the caller',async()=>{
  const ctx=testAudioContext(),listener=new THREE.Object3D(),completed=[];
  const audio=createAudioSystem({load:async()=>{throw Error('missing bank');},warn(){}});
  let trigger=1;
  const talk={settings:{mode:'once',speech:true,clip:'absent.opus'},
    sample:()=>({trigger,volume:1}),onEnded:id=>completed.push(id)};
  audio.setOutput(ctx,{});
  audio.attach({emitters:[talk]});
  audio.update(listener,{active:false});
  assert.deepEqual(completed,[1]);
  trigger=2;
  ctx.currentTime=1;
  audio.update(listener);
  await new Promise(resolve=>setImmediate(resolve));
  ctx.currentTime=2;
  audio.update(listener);
  assert.deepEqual(completed,[1,2]);
  assert.equal(ctx.sources.length,0);
  audio.dispose();
});

test('idle priority messages do not preload an entire voice bank', () => {
  const ctx = testAudioContext();
  const listener = new THREE.Object3D();
  let loads = 0;
  const audio = createAudioSystem({load: async () => {loads++;return {duration:1};}});
  audio.setOutput(ctx,{});
  audio.attach({emitters:[{settings:{mode:'once', spatial:false,priority:true,clip:'call.opus'},
    sample:() => ({volume:0})}]});
  audio.update(listener);
  assert.equal(loads,0);
});

test('consecutive camera draws consume complete simulation samples in order', () => {
  const queue = presentationQueue();
  const observed = [];
  const draw = frame => observed.push([frame.time,frame.poses[0],frame.points[0],frame.water[0]]);
  const snapshot = time => ({time,poses:[time],points:[time+1],water:[time+2]});
  queue.offer(snapshot(1));
  queue.offer(snapshot(2));
  assert.ok(queue.present(draw));
  assert.ok(!queue.present(draw));
  queue.present(draw);
  assert.deepEqual(observed,[[1,1,2,3],[2,2,3,4]]);
});

test('slow cameras retain at most one spare and never replay a previous session', () => {
  const queue = presentationQueue();
  const seen = [], draw = frame => seen.push([frame.time,frame.detail]);
  queue.offer({time:1,detail:'gauge'});
  for (let time=2;time<=10;time++) queue.offer({time});
  queue.present(draw);
  queue.offer({time:.1});
  queue.present(draw);
  queue.offer({time:5});
  queue.clear();
  queue.present(draw);
  assert.deepEqual(seen,[[9,'gauge'],[.1,undefined]]);
});

test('slow draws keep RDD2 rotor speeds with the latest flight panel sample', () => {
  const queue = presentationQueue();
  const panel = {detail:'Flight mode   Acro', motors:'Front right 7200 RPM CCW', levels:[1,2], gauges:['16.2 V']};
  queue.offer({time:1, detail:'Flight mode   Auto level', motors:'Front right 6500 RPM CCW', levels:[1,1], gauges:['16.4 V']});
  queue.offer({time:2, ...panel});
  queue.offer({time:3, poses:[3]});
  queue.offer({time:4, poses:[4]});
  const seen = [];
  queue.present(frame => seen.push(frame));
  queue.present(frame => seen.push(frame));
  assert.deepEqual(seen, [{time:3, poses:[3], ...panel}, {time:4, poses:[4]}]);
});

test('presentation samples a committed pair without extrapolation, even after jitter', () => {
  let now=0;
  const queue=presentationQueue(()=>now);
  const prepare=(a,b)=>t=>({time:a.time+t*(b.time-a.time)});
  const offer=(ms,time)=>{now=ms;queue.offer({time},prepare);};
  const seen=[];
  const draw=ms=>{now=ms;return queue.present(frame=>seen.push(frame.time));};
  offer(0,0);
  assert.ok(!draw(5));
  offer(40,.04);
  assert.ok(draw(50));
  assert.ok(draw(70));
  offer(85,.08);
  assert.ok(draw(90));
  assert.ok(!draw(135));
  assert.ok(!draw(180));
  assert.deepEqual(seen.map(t=>Math.round(t*1000)),[0,10,30,50,80]);
  offer(500,.12);
  assert.ok(draw(510));
  assert.equal(queue.clear().time,.12);
  assert.ok(!draw(520));
  offer(535,.02);
  assert.ok(!draw(540));
  assert.equal(seen.at(-1),.02);
});

test('solver time and delayed message delivery count toward the same presentation interval', () => {
  let now=500;
  const queue=presentationQueue(()=>now);
  const prepare=(a,b)=>t=>({time:a.time+t*(b.time-a.time)});
  const seen=[];
  const draw=()=>queue.present(frame=>seen.push(Math.round(frame.time*1000)));
  queue.offer({time:0},prepare);
  draw();
  now=550;
  queue.offer({time:.04,dispatchedAt:540},prepare);
  assert.ok(draw());
  now=575;
  assert.ok(draw());
  now=653;
  queue.offer({time:.08,dispatchedAt:580},prepare);
  assert.ok(!draw());
  now=700;
  queue.offer({time:.12,dispatchedAt:701},prepare);
  assert.ok(draw());
  now=740;
  assert.ok(!draw());
  assert.deepEqual(seen,[0,10,35,80,80,120]);
});

test('placement playback preserves controller time and the fleet packet budget',()=>{
  const period=flightTraining.dt;
  const partial=PilotSample({elapsed:period*.3,carry:0,period});
  assert.equal(partial.count,0);
  const batch=PilotSample({elapsed:period*2.7-1e-12,carry:partial.remainder,period});
  assert.equal(batch.count,3);
  assert.equal(batch.stepSize,period);
  assert(Math.abs(batch.remainder)<1e-10);
  assert.deepEqual(PilotSample({elapsed:.12,carry:0,period:0}),{count:1,stepSize:.12,remainder:0});
  assert.equal(PilotSample({elapsed:0,carry:0,period:0}).count,0);
  const step={stepSize:.04,rate:4,suppliedMs:-1,nowMs:25,dueMs:26};
  assert.deepEqual(PlayerSample(step),{budgetMs:10,refresh:0,nextDetailMs:125});
  assert.equal(PlayerSample({...step,nowMs:26}).refresh,1);
  assert.equal(PlayerSample({...step,stepSize:0}).refresh,1);
  assert.equal(PlayerSample({...step,rate:0}).budgetMs,0);
  assert.equal(PlayerSample({...step,rate:0,suppliedMs:5}).budgetMs,5);
});

test('paused, hidden and accelerated sessions cannot skew placement timing trials',()=>{
  const live={requested:1,paused:0,hidden:0,live:1};
  assert.deepEqual(SessionTransport(live),{rate:1,measure:1,expose:1});
  assert.deepEqual(SessionTransport({...live,paused:1}),{rate:0,measure:0,expose:0});
  assert.deepEqual(SessionTransport({...live,hidden:1}),{rate:0,measure:0,expose:1});
  assert.equal(SessionTransport({...live,requested:4}).measure,0);
  assert.equal(SessionTransport({...live,live:0}).measure,0);
  const frame={formation:0,starting:0,terminal:0,elapsed:.04,rate:1};
  assert.deepEqual(SessionFrame(frame),{queueFrame:1,queuePose:0});
  for(const change of [{starting:1},{elapsed:0},{terminal:1},{rate:4}]){
    assert.deepEqual(SessionFrame({...frame,...change}),{queueFrame:0,queuePose:0});
  }
  assert.deepEqual(SessionFrame({...frame,formation:1,terminal:1}),{queueFrame:0,queuePose:1});
  assert.deepEqual(SessionFrame({...frame,formation:1,starting:1}),{queueFrame:0,queuePose:0});
});

test('formation selection uses the traffic roster while solo pilots require their authored spawn',()=>{
  const aircraft={key:'Aircraft'};
  const solo={entity:'Aircraft',id:'practice',spawn:'field'};
  const formation={...solo,id:'team',match:{seats:[]}};
  const world={traffic:[{...formation,entity:'Other'},solo,formation]};
  assert.equal(pilotFor(world,aircraft,'match','elsewhere'),formation);
  assert.equal(pilotFor(world,aircraft,'practice','field'),solo);
  assert.equal(pilotFor(world,aircraft,'practice','elsewhere'),undefined);
  assert.equal(pilotFor(world,aircraft,null,'field'),undefined);
});

test('traffic menus and sessions choose only declared controllers and cameras',()=>{
  const pilot={observer:'tower',controllers:[{value:'trim'},{value:'survey'}]};
  const {law,links}=pilotLaunch(pilot,'survey',pilotViews);
  assert.equal(law,'survey');
  assert.deepEqual(links,[
    {label:'Watch from tower',camera:'tower',automated:true},
    {label:'Ride in cockpit',camera:'cockpit',automated:true},
    {label:'Fly manually',camera:'',automated:false},
  ]);
  assert.equal(pilotLaunch(pilot,'unknown').law,'trim');
  assert.deepEqual(pilotLaunch({},'survey',pilotViews),{law:undefined,links:links.slice(1)});
  assert.deepEqual(pilotLaunch({},null,[...pilotViews].reverse()).links,[links[2],links[1]]);
});
