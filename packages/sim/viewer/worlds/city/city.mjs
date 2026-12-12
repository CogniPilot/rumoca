import * as T from '../../vendor/three.module.mjs';
import {GLTFLoader} from '../../vendor/gltf-loader.mjs';
import {openRuntime} from './runtime.mjs';
import {pageWorld, worlds} from '../../worlds.mjs';
import {harborHud} from '../../harbor-hud.mjs';
import {createMusicRadio} from '../../music-radio.mjs';
import {frame, joinCity, requestedRoom} from './peers.mjs';

// The City page: the library's City scene, and the Defender 110 driven in it.
// The model runs in the built runtime; this page sets its five driver inputs
// from the keyboard and draws what its outputs say. The page is the Ocean
// page (site.mjs, cityPage), so City shows the HUD Ocean shows.
const $ = id => document.getElementById(id);
const world = pageWorld();
const step = 0.02;
const inputs = ['drive', 'brake', 'steering', 'boost', 'reverseRequest'];
const outputs = [
  ...[1, 2, 3].map(axis => 'chassisENU[' + axis + ']'),
  ...[1, 2, 3].map(axis => 'attitude[' + axis + ']'),
  ...[1, 2, 3, 4].flatMap(wheel => [1, 2, 3].map(axis => 'wheelsENU[' + wheel + ',' + axis + ']')),
  ...[1, 2, 3, 4].map(wheel => 'wheelSpin[' + wheel + ']'),
  'wheelSteer[1]', 'wheelSteer[2]', 'speed', 'engineRPM', 'gear', 'braking', 'northSouthSignal', 'eastWestSignal',
];
const at = Object.fromEntries(outputs.map((name, index) => [name, index]));
// Modelica east, north, up to glTF: east, up, negative north.
const scenePoint = (values, first, target) => target.set(values[first], values[first + 2], -values[first + 1]);

// A private server's password, asked for on this page.
function askPassword() {
  const dialog = document.createElement('dialog'), form = document.createElement('form'), label = document.createElement('label');
  dialog.className = 'hud-panel';
  dialog.setAttribute('aria-label', 'Server password');
  form.method = 'dialog';
  const field = Object.assign(document.createElement('input'), {type: 'password', autocomplete: 'off', maxLength: 128, required: true});
  label.append('Server password ', field);
  form.append(label, Object.assign(document.createElement('button'), {value: 'join', textContent: 'Join'}),
    Object.assign(document.createElement('button'), {value: 'cancel', textContent: 'Cancel', formNoValidate: true}));
  dialog.append(form);
  document.body.append(dialog);
  dialog.showModal();
  return new Promise((resolve, reject) => {
    dialog.onclose = () => dialog.returnValue === 'join' && field.value ? resolve(field.value) : reject(new Error('This server needs its password.'));
  });
}

function fail(error) {
  $('startupStatus').textContent = error.message;
  $('startupRetry').hidden = false;
  $('startupScreen').hidden = false;
  throw error;
}

async function loadScene(scene) {
  const base = new URL('../../../library/models/Worlds.City.World/', import.meta.url);
  const reply = await fetch(new URL('manifest.json', base));
  if (!reply.ok) throw new Error('The library has no City scene.');
  const manifest = await reply.json();
  const {scene: city} = await new GLTFLoader().loadAsync(new URL(manifest.scene, base).href);
  scene.add(city);
  // Each signal lens is its own mesh, named for its street and aspect.
  const lenses = {NS: [[], [], []], EW: [[], [], []]};
  city.traverse(node => {
    const match = /^CitySignal_(NS|EW)_(Red|Amber|Green)_/.exec(node.name);
    if (!match || !node.isMesh) return;
    node.material = node.material.clone();
    node.material.emissive = node.material.color.clone();
    lenses[match[1]][['Red', 'Amber', 'Green'].indexOf(match[2])].push(node.material);
  });
  return lenses;
}

// The vehicle's size, from the model's wheel centers at rest.
function dimensions(values) {
  const wheels = [0, 1, 2, 3].map(wheel => scenePoint(values, at['wheelsENU[' + (wheel + 1) + ',1]'], new T.Vector3()));
  return {track: wheels[0].distanceTo(wheels[1]), wheelbase: wheels[0].distanceTo(wheels[2]), radius: wheels[0].y};
}

// A body and four wheels.
function vehicle(scene, {track, wheelbase, radius}, color = 0x6f7f5a) {
  const body = new T.Mesh(new T.BoxGeometry(track - 0.2, 1.0, wheelbase + 1.45),
    new T.MeshStandardMaterial({color, roughness: 0.55, metalness: 0.2}));
  const cabin = new T.Mesh(new T.BoxGeometry(track - 0.3, 0.75, wheelbase * 0.9),
    new T.MeshStandardMaterial({color: 0x1b222b, roughness: 0.2, metalness: 0.6}));
  cabin.position.set(0, 0.85, 0.35);
  body.add(cabin);
  const stop = new T.Mesh(new T.BoxGeometry(track - 0.4, 0.12, 0.06), new T.MeshStandardMaterial({color: 0x400000, emissive: 0xff2010, emissiveIntensity: 0}));
  stop.position.set(0, 0.1, (wheelbase + 1.45) / 2);
  body.add(stop);
  const tyre = new T.CylinderGeometry(radius, radius, 0.28, 24).rotateZ(Math.PI / 2);
  const rubber = new T.MeshStandardMaterial({color: 0x16181b, roughness: 0.9});
  const hub = new T.Mesh(new T.BoxGeometry(0.3, radius * 1.1, 0.12), new T.MeshStandardMaterial({color: 0xb8bcc2, metalness: 0.7, roughness: 0.4}));
  const meshes = [0, 1, 2, 3].map(() => { const wheel = new T.Mesh(tyre, rubber); wheel.add(hub.clone()); scene.add(wheel); return wheel; });
  scene.add(body);
  return {body, stop: stop.material, wheels: meshes, radius, track, wheelbase,
    remove() { scene.remove(body, ...meshes); }};
}

// Another player's vehicle, from a pose frame. Its wheels sit where the body's pose puts them on level road.
const wheelSides = [[-1, 1], [1, 1], [-1, -1], [1, -1]];
function placePeer(car, pose) {
  const heading = pose[frame.attitude];
  const east = pose[frame.position], north = pose[frame.position + 1], up = pose[frame.position + 2];
  car.body.position.set(east, up + car.radius + 0.6, -north);
  car.body.rotation.set(pose[frame.attitude + 1], Math.PI - heading, pose[frame.attitude + 2], 'YXZ');
  car.stop.emissiveIntensity = pose[frame.braking] > 0.5 ? 2 : 0;
  car.wheels.forEach((wheel, index) => {
    const [side, along] = wheelSides[index];
    const right = side * car.track / 2, forward = along * car.wheelbase / 2;
    wheel.position.set(east + forward * Math.sin(heading) + right * Math.cos(heading), up + car.radius,
      -(north + forward * Math.cos(heading) - right * Math.sin(heading)));
    wheel.rotation.set(-pose[frame.spin + index], Math.PI - heading - (index < 2 ? pose[frame.steer + index] : 0), 0, 'YXZ');
  });
}

// The parts of the shared HUD that belong to the Ocean's vessels and race,
// hidden in City. check-static holds City's HUD to Ocean's less these.
// Their controls, the harbor chart and the Ocean's settings are hidden too, as
// City has none of them yet.
export const oceanOnly = Object.freeze(['raceSidebar', 'hudRaceClock', 'hudRaceStatus', 'crewTrim', 'hobieQuickTrim', 'hobieTrimButton', 'hobieCockpit', 'dial',
  'harborMapButton', 'settings', 'showPlayerNames', 'sound', 'fleetButton', 'wreckFlowLink', 'hudPlayers']);

// City's keys, shown under Controls in place of the Ocean vessels'.
const keys = [['W or ↑', 'Accelerate'], ['S or ↓', 'Brake'], ['A D or ← →', 'Steer'], ['Shift', 'Boost'], ['R', 'Reverse'], ['P', 'Pause or resume']];

// The shared HUD, for City's vehicle. Returns the pause state its Pause button keeps.
function mountHud(system) {
  // Each is marked, so a check can tell what City hides from what it lacks.
  const hide = node => { node.hidden = true; node.dataset.worldHidden = ''; };
  for (const id of oceanOnly) hide($(id));
  // The page marks what only a boat uses; City has no compass either.
  for (const node of document.querySelectorAll('[data-boat], #showCompass')) hide(node);
  document.querySelector('body > header h1').textContent = worlds.city.systems[system].split('.').pop().replace(/(\d+)$/, ' $1');
  $('readout').textContent = 'Starting vehicle…';
  const controls = $('vehicleControls');
  for (const child of controls.children) child.hidden = true;
  const list = document.createElement('dl');
  list.id = 'cityKeys';
  for (const [key, action] of keys) list.append(Object.assign(document.createElement('dt'), {textContent: key}), Object.assign(document.createElement('dd'), {textContent: action}));
  controls.append(list);
  harborHud(new AbortController().signal, 'car');
  createMusicRadio($('theme'));
  const state = {paused: false};
  const pause = () => { state.paused = !state.paused; $('play').textContent = state.paused ? 'Resume' : 'Pause'; };
  $('play').onclick = pause;
  addEventListener('keydown', event => event.code === 'KeyP' && !event.repeat && !event.target.closest?.('input, textarea') && pause());
  $('mainMenu').onclick = () => location.assign('./');
  $('resetSimulation').onclick = () => location.reload();
  document.querySelector('[data-about-ocean]').onclick = () => $('aboutOcean').showModal();
  return state;
}

async function run() {
  if (world !== 'city') throw new Error('This page presents City.');
  const requested = new URL(location.href).searchParams.get('system') ?? 'defender';
  if (!Object.hasOwn(worlds.city.systems, requested)) throw new Error('This system is unavailable in City.');
  const hud = mountHud(requested);

  const renderer = new T.WebGLRenderer({canvas: $('view'), antialias: true});
  renderer.outputColorSpace = T.SRGBColorSpace;
  renderer.toneMapping = T.ACESFilmicToneMapping;
  const scene = new T.Scene();
  scene.background = new T.Color(0x9fc4e8);
  scene.add(new T.HemisphereLight(0xdfeaff, 0x4a4a42, 1.6));
  const sun = new T.DirectionalLight(0xfff2dc, 2.4);
  sun.position.set(40, 80, 30);
  scene.add(sun);
  const camera = new T.PerspectiveCamera(55, 1, 0.3, 600);

  const [session, lenses] = await Promise.all([openRuntime(), loadScene(scene)]);
  const written = session.bind_inputs(JSON.stringify(inputs)), read = session.bind_outputs(JSON.stringify(outputs));
  let values = session.read_bound(read);
  const size = dimensions(values);
  const car = vehicle(scene, size);

  // With an invitation in the address, join its room; other players are drawn as their poses arrive.
  const invitation = requestedRoom(location.href);
  const others = new Map();
  const room = invitation && await joinCity(invitation, {
    host: new URL(location.href).searchParams.get('host') === '1',
    password: askPassword,
  });

  const held = new Set();
  let reverse = false;
  addEventListener('keydown', event => {
    if (event.code === 'KeyR' && !event.repeat) reverse = !reverse;
    held.add(event.code);
    if (/^(Arrow|Space)/.test(event.code)) event.preventDefault();
  });
  addEventListener('keyup', event => held.delete(event.code));
  addEventListener('blur', () => held.clear());
  const pressed = (...codes) => codes.some(code => held.has(code)) ? 1 : 0;
  const driver = () => Float64Array.of(
    pressed('KeyW', 'ArrowUp'), pressed('KeyS', 'ArrowDown'),
    pressed('KeyD', 'ArrowRight') - pressed('KeyA', 'ArrowLeft'),
    pressed('ShiftLeft', 'ShiftRight'), reverse ? 1 : 0);

  const position = new T.Vector3(), eye = new T.Vector3(), look = new T.Vector3();
  let peerShown;
  const aspects = ['', 'Red', 'Amber', 'Green'];
  function draw(elapsed = Infinity) {
    const heading = values[at['attitude[1]']], pitch = values[at['attitude[2]']], roll = values[at['attitude[3]']];
    scenePoint(values, at['chassisENU[1]'], position);
    // The body sits on its wheels: the model's body origin is at the ground under its center.
    car.body.position.copy(position).setY(position.y + car.radius + 0.6);
    car.body.rotation.set(pitch, Math.PI - heading, roll, 'YXZ');
    car.stop.emissiveIntensity = values[at.braking] > 0.5 ? 2 : 0;
    car.wheels.forEach((wheel, index) => {
      scenePoint(values, at['wheelsENU[' + (index + 1) + ',1]'], wheel.position);
      const steer = index < 2 ? values[at['wheelSteer[' + (index + 1) + ']']] : 0;
      wheel.rotation.set(-values[at['wheelSpin[' + (index + 1) + ']']], Math.PI - heading - steer, 0, 'YXZ');
    });
    for (const [street, name] of [['NS', 'northSouthSignal'], ['EW', 'eastWestSignal']]) {
      lenses[street].forEach((materials, aspect) => {
        for (const material of materials) material.emissiveIntensity = values[at[name]] === aspect + 1 ? 3 : 0.02;
      });
    }
    // A chase camera behind the vehicle, eased over about a third of a second whatever the frame rate.
    eye.set(position.x - Math.sin(heading) * 9, position.y + 4.2, position.z + Math.cos(heading) * 9);
    camera.position.lerp(eye, 1 - Math.exp(-elapsed * 3));
    camera.lookAt(look.copy(position).setY(position.y + 1.4));
    if (room) {
      const now = performance.now(), seen = new Set(), blended = new Float32Array(frame.length);
      for (const [id, left, right, fraction] of room.poses(now)) {
        seen.add(id);
        if (!others.has(id)) others.set(id, vehicle(scene, size, 0x4f6f9a));
        for (let index = 0; index < frame.length; index++) {
          // An angle of the body goes the short way round between samples.
          const change = right[index] - left[index], angle = index >= frame.attitude && index < frame.spin;
          blended[index] = left[index] + fraction * (angle ? Math.atan2(Math.sin(change), Math.cos(change)) : change);
        }
        placePeer(others.get(id), blended);
        peerShown = [blended[frame.position], blended[frame.position + 1]];
      }
      for (const [id, peer] of others) if (!seen.has(id)) { peer.remove(); others.delete(id); }
      if (!seen.size) peerShown = undefined;
    }
    renderer.render(scene, camera);

    const readout = $('readout');
    Object.assign(readout.dataset, {
      time: session.time().toFixed(2), east: values[at['chassisENU[1]']].toFixed(3), north: values[at['chassisENU[2]']].toFixed(3),
      heading: heading.toFixed(4), speed: values[at.speed].toFixed(3), gear: String(values[at.gear]),
      northSouth: aspects[values[at.northSouthSignal]], eastWest: aspects[values[at.eastWestSignal]],
      players: String(room?.count ?? 1), peerEast: peerShown?.[0].toFixed(3) ?? '', peerNorth: peerShown?.[1].toFixed(3) ?? '',
    });
    const speedText = Math.abs(values[at.speed] * 3.6).toFixed(0) + ' km/h · gear ' + (values[at.gear] < 0 ? 'R' : values[at.gear]);
    readout.textContent = speedText + ' · ' + values[at.engineRPM].toFixed(0) + ' rpm' + (reverse ? ' · reverse selected' : '') + (room ? '\n' + room.status : '');
    // The header's one line on a small screen.
    $('hudCompactReadout').textContent = speedText;
  }

  function resize() {
    const {clientWidth: width, clientHeight: height} = $('view');
    renderer.setPixelRatio(Math.min(devicePixelRatio, 2));
    renderer.setSize(width, height, false);
    camera.aspect = width / height;
    camera.updateProjectionMatrix();
  }
  addEventListener('resize', resize);
  resize();

  // Simulated time follows the clock in whole steps; a long pause is not replayed.
  // The header's frame rate and simulated time per second of the clock, each second.
  let last = performance.now(), owed = 0, frames = 0, simulated = 0, since = last;
  function tick(now) {
    const elapsed = (now - last) / 1000;
    owed = hud.paused ? 0 : Math.min(owed + elapsed, 0.25);
    last = now;
    frames++;
    if (now - since >= 1000) {
      $('runStats').textContent = (frames * 1000 / (now - since)).toFixed(0) + ' FPS · ' + (simulated * 1000 / (now - since)).toFixed(2) + '× real time';
      frames = 0; simulated = 0; since = now;
    }
    while (owed >= step) {
      simulated += step;
      session.write_bound(written, driver());
      session.step(step);
      owed -= step;
    }
    values = session.read_bound(read);
    room?.send([values[at['chassisENU[1]']], values[at['chassisENU[2]']], values[at['chassisENU[3]']],
      values[at['attitude[1]']], values[at['attitude[2]']], values[at['attitude[3]']],
      ...[1, 2, 3, 4].map(wheel => values[at['wheelSpin[' + wheel + ']']]), values[at['wheelSteer[1]']], values[at['wheelSteer[2]']],
      values[at.braking]], now);
    draw(elapsed);
    requestAnimationFrame(tick);
  }
  draw();
  $('startupScreen').hidden = true;
  requestAnimationFrame(tick);
}

run().catch(fail);
