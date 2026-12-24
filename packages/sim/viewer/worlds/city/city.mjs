import {mountCrtFilter} from '../../crt-filter.mjs';
import {mountAudioEffects, telemetryAudio} from '../../model-audio.mjs';
import {mountBrowserBevyHud} from '../../browser-bevy-hud.mjs';
import {cycleCameraOption} from '../../presentation-system.mjs';
import {createBrowserViewport} from '../../browser-viewport.mjs';
import * as T from '../../vendor/three.module.mjs';
import {GLTFLoader} from '../../vendor/gltf-loader.mjs';
import {openRuntime} from './runtime.mjs';
import {mountDistricts} from './districts.mjs';
import {boundedOcean} from '../../ocean-surface.mjs';
import {mountDaylight} from './daylight.mjs';
import {mountDriveRecording} from '../../drive-recording.mjs';
import {mountDistrictMap} from './district-map.mjs';
import {modelAssetUrl, modelMetadata, pageWorld, worlds} from '../../worlds.mjs';
import {mountModelExplorer} from '../../model-explorer.mjs';
import {mountPlanarMirrors} from '../../planar-mirrors.mjs';
import {emptyWorldCameraViews, mountSceneCamera} from '../../scene-camera.mjs';
import {inspectParameters} from '../../runtime-inspector.mjs';
import {harborHud} from '../../harbor-hud.mjs';
import {createMusicRadio} from '../../music-radio.mjs';
import {entityPose, renderPrefix, renderedLayout, scalarOutputs, yawOf} from '../../render-system.mjs';
import {renderedScene} from '../../rendered.mjs';
import {loadLinkedVisual} from '../../linked-visual.mjs';
import {bindPlacedObstacles, spawnChoices, spawnedModels} from '../../spawned-models.mjs';
import {lampState, mountLightsMenu} from '../../vehicle-lights.mjs';
import {bindTrafficLights, setStreetlights, trafficAspects} from '../../street-lighting.mjs';
import {joinCity, renderFrame, requestedRoom} from './peers.mjs';

// The City page: the library's City scene, and the world's entities driven in
// it. The model runs in the built runtime. Every entity is drawn from the
// world's Render System (render-system.mjs) and the readout lists the runtime's own
// scalar outputs, so nothing here names a vehicle. What is City's own: the
// scene and its signal lenses, the HUD, and the driver's keys for the five
// inputs of the drive it runs. The page is the Ocean page (site.mjs, cityPage),
// so City shows the HUD Ocean shows.
const $ = id => document.getElementById(id);
const world = pageWorld();
const step = 0.02;
const inputs = ['drive', 'brake', 'steering', 'boost', 'reverseRequest'];
// The entity the camera follows and this page sends to other players.
const followed = 0;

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

async function loadScene(scene, daylight) {
  const [, kind, name, modelName] = worlds[world].model.split('.');
  const model = [kind, name, modelName].join('.');
  const [reply, metadata] = await Promise.all([
    fetch(modelAssetUrl(model, 'manifest.json')),
    modelMetadata(model).catch(() => ({name})),
  ]);
  if (!reply.ok) throw new Error('The library has no scene manifest for ' + model + '.');
  const manifest = await reply.json();
  daylight.configure(manifest.lighting);
  if (manifest.ground) addGround(scene, manifest.ground);
  if (manifest.fog) scene.fog = new T.Fog(scene.background, manifest.fog.near, manifest.fog.far);
  const signals = manifest.signalOutputs ?? [];
  const city = manifest.scene ? (await new GLTFLoader().loadAsync(modelAssetUrl(model, manifest.scene).href)).scene : new T.Group();
  scene.add(city);
  setStreetlights(city, manifest.streetlights === true);
  const map = manifest.tiles && await (await fetch(modelAssetUrl(model, manifest.tiles))).json();
  return {city, signals, updateTraffic: bindTrafficLights(city, signals), metadata, map, model, environment: manifest.environment, sun: manifest.lighting?.sun.directionENU};
}

function addGround(scene, {size,color,grid}) {
  const ground = new T.Mesh(new T.PlaneGeometry(size,size), new T.MeshStandardMaterial({color}));
  ground.rotation.x = -Math.PI / 2;
  ground.position.y = -.012;
  scene.add(ground);
  if(grid)scene.add(new T.GridHelper(grid.size,grid.size/grid.spacing,grid.center,grid.color));
}

// The followed entity's Rendered rows as a peer frame (peers.mjs renderFrame).
function frameOf(layout, values, frame) {
  const rows = new Float64Array(frame.stamp);
  rows[frame.id] = values[layout.offsets.id + followed];
  const pose = layout.offsets.pose + followed * 7;
  rows.set(values.subarray(pose, pose + 7), frame.pose);
  if (layout.offsets.links >= 0) {
    rows[frame.nLinks] = values[layout.offsets.nLinks + followed];
    const links = layout.offsets.links + followed * layout.maxLinks * 7;
    rows.set(values.subarray(links, links + layout.maxLinks * 7), frame.links);
  }
  return rows;
}

// Between two peer frames: positions linearly, each quaternion the short way
// round and renormalised, the link count from the nearer sample.
function blendFrame(left, right, fraction, frame) {
  const blended = new Float64Array(frame.stamp);
  const rows = [frame.pose, ...Array.from({length: frame.maxLinks}, (_, k) => frame.links + 7 * k)];
  for (const row of rows) {
    for (let j = 0; j < 3; j++) blended[row + j] = left[row + j] + fraction * (right[row + j] - left[row + j]);
    const dot = [3, 4, 5, 6].reduce((sum, j) => sum + left[row + j] * right[row + j], 0), sign = dot < 0 ? -1 : 1;
    let norm = 0;
    for (let j = 3; j < 7; j++) { blended[row + j] = left[row + j] + fraction * (sign * right[row + j] - left[row + j]); norm += blended[row + j] ** 2; }
    for (let j = 3; j < 7; j++) blended[row + j] /= Math.sqrt(norm) || 1;
  }
  blended[frame.id] = right[frame.id];
  blended[frame.nLinks] = fraction < 0.5 ? left[frame.nLinks] : right[frame.nLinks];
  return blended;
}

// The parts of the shared HUD that belong to the Ocean's vessels and race,
// hidden in City. check-static holds City's HUD to Ocean's less these.
// Their controls, the harbor chart and the Ocean's settings are hidden too, as
// City has none of them yet.
export const oceanOnly = Object.freeze(['raceSidebar', 'hudRaceClock', 'hudRaceStatus', 'crewTrim', 'hobieQuickTrim', 'hobieTrimButton', 'hobieCockpit', 'dial',
  'harborMapButton', 'settings', 'showPlayerNames', 'fleetButton', 'wreckFlowLink', 'hudPlayers']);

// City's keys, shown under Controls in place of the Ocean vessels'.
const keys = [['W or ↑', 'Accelerate'], ['S or ↓', 'Brake'], ['A D or ← →', 'Steer'], ['Shift', 'Boost'], ['R', 'Reverse'], ['P', 'Pause or resume']];

// The shared HUD, for City's vehicle. Returns the pause state its Pause button keeps.
function mountHud(system, name) {
  // Each is marked, so a check can tell what City hides from what it lacks.
  const hide = node => { node.hidden = true; node.dataset.worldHidden = ''; };
  for (const id of oceanOnly) hide($(id));
  // The page marks what only a boat uses; City has no compass either.
  for (const node of document.querySelectorAll('[data-boat], #showCompass')) hide(node);
  document.querySelector('body > header h1').textContent = name;
  $('readout').textContent = 'Starting vehicle…';
  const controls = $('vehicleControls');
  for (const child of controls.children) child.hidden = true;
  const list = document.createElement('dl');
  list.id = 'cityKeys';
  controls.append(list);
  function mountKeys(entries) {
    list.replaceChildren();
    for (const [key, action] of entries) {
      list.append(Object.assign(document.createElement('dt'), {textContent: key}),
        Object.assign(document.createElement('dd'), {textContent: action}));
    }
  }
  mountKeys(keys);
  if (system === 'agibot') {
    controls.querySelector('.control-grid').hidden = false;
    $('cameraDepth').closest('label').hidden = false;
  }
  const lifetime = new AbortController();
  addEventListener('pagehide', () => lifetime.abort(), {once: true});
  const crtFilter = $('crtFilter');
  controls.append(crtFilter.closest('label'));
  mountCrtFilter(crtFilter, $('crtOverlay'), {signal: lifetime.signal});
  harborHud(lifetime.signal, 'car');
  const musicRadio = createMusicRadio($('theme'));
  musicRadio.mount(lifetime.signal);
  const state = {paused: false, musicRadio, mountKeys, signal: lifetime.signal};
  const pause = () => { state.paused = !state.paused; $('play').textContent = state.paused ? 'Resume' : 'Pause'; };
  $('play').onclick = pause;
  addEventListener('keydown', event => event.code === 'KeyP' && !event.repeat && !event.target.closest?.('input, textarea') && pause());
  $('mainMenu').onclick = () => location.assign('./');
  $('resetSimulation').onclick = () => location.reload();
  document.querySelector('[data-about-ocean]').onclick = () => $('aboutOcean').showModal();
  return state;
}

function createRenderer(canvas, address, controls, signal) {
  const renderer = new T.WebGLRenderer({canvas, antialias: true});
  renderer.outputColorSpace = T.SRGBColorSpace;
  renderer.toneMapping = T.ACESFilmicToneMapping;
  document.body.dataset.renderer = 'three';
  const hasNativeViewport = document.body.dataset.modelicaRenderer === 'true' || document.body.dataset.bevyHud === 'true';
  if (hasNativeViewport) controls.append($('rendererControl'));
  const native = hasNativeViewport && createBrowserViewport(canvas, $('sceneRenderer'), address, signal);
  const mirrors = mountPlanarMirrors(renderer, signal);
  return {
    captureRenderer: renderer,
    render(scene, camera, mirroredBody) {
      if (native?.selected) {
        mirrors(scene, camera);
        native.draw(scene, camera);
      } else {
        mirrors(scene, camera, mirroredBody);
        renderer.render(scene, camera);
      }
    },
    setSize(width, height, updateStyle) { renderer.setSize(width, height, updateStyle); },
    setPixelRatio(ratio) { renderer.setPixelRatio(ratio); },
  };
}

async function run() {
  if (!['city', 'empty', 'indianapolis'].includes(world)) throw new Error('This page needs a driving world.');
  const address = new URL(location.href);
  const requested = address.searchParams.get('system') ?? 'defender';
  if (!Object.hasOwn(worlds[world].entities, requested)) throw new Error('This entity is unavailable in this world.');
  const entity = worlds[world].entities[requested];
  const modelId = 'Entities.' + entity + '.Plant';
  const metadata = await modelMetadata(modelId).catch(() => ({name: entity.split('.').at(-1)}));
  const {name} = metadata;
  const hud = mountHud(requested, name);
  if (document.body.dataset.bevyHud === 'true') $('vehicleControls').append($('guiControl'));
  const cameraMenu = $('cameraDepth');
  mountBrowserBevyHud({select: $('guiManager'), address, signal: hud.signal,
    onAction: [() => $('play').click(), () => {
      if (requested === 'agibot') cycleCameraOption(cameraMenu, [...cameraMenu.options].map(option => option.value));
    }, () => $('resetSimulation').click()],
  });

  const renderer = createRenderer($('view'), address, $('vehicleControls'), hud.signal);
  const scene = new T.Scene();
  const daylight = mountDaylight(scene, renderer.captureRenderer);
  const camera = new T.PerspectiveCamera(55, 1, 0.3, 600);

  if (requested === 'agibot') {
    if (document.body.dataset.agibotWalking !== 'true') throw Error('This viewer has no AgiBot walking runtime.');
    const [{city}, {walkCity}] = await Promise.all([loadScene(scene, daylight), import('./agibot.mjs')]);
    await walkCity({
      scene, city, renderer, camera, canvas: $('view'), menu: $('cameraDepth'), status: $('readout'),
      paused: () => hud.paused, musicRadio: hud.musicRadio,
      mountActions: actions => hud.mountKeys(actions.map(({keys: bindings, label}) =>
        [bindings[0].replace(/^Key/, ''), label]).concat([['P', 'Pause or resume']])),
    });
    $('startupScreen').hidden = true;
    return;
  }

  const visual = metadata.visualization;
  const landscape = loadScene(scene, daylight);
  const runtime = landscape.then(({map}) => {
    if (!map?.spawns?.length) return openRuntime(world);
    const point = map.spawns.find(spawn => spawn.id === address.searchParams.get('spawn')) ?? map.spawns[0];
    return openRuntime(world, {
      'system.initialState[1]': point.east,
      'system.initialState[2]': point.north,
      'system.initialState[3]': point.heading,
      'system.initialState[7]': point.up,
    });
  });
  const [{session, index}, {signals, updateTraffic, metadata: worldMetadata, map, model, environment, sun}, createVisual] = await Promise.all([
    runtime,
    landscape,
    visual && loadLinkedVisual({...visual, url: modelAssetUrl(modelId, visual.glb)}),
  ]);
  const layout = renderedLayout(index.variables, renderPrefix(index.variables));
  const scalars = scalarOutputs(index.variables);
  const written = session.bind_inputs(JSON.stringify(inputs));
  const read = session.bind_outputs(JSON.stringify([...layout.names, ...scalars]));
  const scalarAt = Object.fromEntries(scalars.map((name, offset) => [name, layout.names.length + offset]));
  let values = session.read_bound(read);
  const visuals = [createVisual];
  const drawn = renderedScene(scene, layout, {visuals, shadows: renderer.captureRenderer.shadowMap.enabled});
  const audio = mountAudioEffects(hud.signal, hud.musicRadio);
  const audioChannels = metadata.audio ?? [];
  const eventChannels = new Set(audioChannels.filter(source => source.mode === 'once').map(source => source.output));
  const shown = scalars.filter(name => !eventChannels.has(name) && !signals.some(signal => signal.output === name));
  audio.attach(telemetryAudio(audioChannels, file => modelAssetUrl(modelId, file),
    drawn.body(followed), output => values[scalarAt[output]]));
  if (map?.viewDistance) {
    camera.far = map.viewDistance;
    camera.updateProjectionMatrix();
  }
  const surface = environment && boundedOcean(T, scene, renderer.captureRenderer, sun, environment, hud.signal);
  const districts = map && mountDistricts(scene, map, file => modelAssetUrl(model, file), hud.signal,
    daylight.invalidate, surface?.apply);
  const navigation = map && mountDistrictMap(map, map.spawns);
  const recording = map && metadata.recordingCamera && mountDriveRecording(renderer.captureRenderer ?? renderer,
    scene, drawn.body(followed), metadata.recordingCamera, {
      world, coordinates: map.coordinates, origin: map.origin, appearanceSeed: map.appearanceSeed,
    }, hud.signal);

  // With an invitation in the address, join its room; other players are drawn as their poses arrive.
  const frame = renderFrame(layout.maxLinks);
  const peerLayout = renderedLayout([{name: 'render.id', dimensions: [1]}, {name: 'render.pose', dimensions: [1, 7]},
    ...(layout.maxLinks ? [{name: 'render.nLinks', dimensions: [1]}, {name: 'render.linkPose', dimensions: [1, layout.maxLinks, 7]}] : [])]);
  const invitation = world === 'city' ? requestedRoom(location.href) : null;
  const others = new Map();
  const room = invitation && await joinCity(invitation, {
    host: new URL(location.href).searchParams.get('host') === '1',
    password: askPassword,
    frame,
  });

  const held = new Set();
  let reverse = false;
  addEventListener('keydown', event => {
    if (event.defaultPrevented || event.target.closest?.('dialog, input, select, textarea, [contenteditable]')) return;
    if (event.code === 'KeyR' && !event.repeat) reverse = !reverse;
    held.add(event.code);
    if (/^(Arrow|Space)/.test(event.code)) event.preventDefault();
  });
  addEventListener('keyup', event => held.delete(event.code));
  addEventListener('blur', () => held.clear());
  const neutral = new Float64Array(inputs.length);
  const pressed = (...codes) => codes.some(code => held.has(code)) ? 1 : 0;
  const driver = () => Float64Array.of(
    pressed('KeyW', 'ArrowUp'), pressed('KeyS', 'ArrowDown'),
    pressed('KeyD', 'ArrowRight') - pressed('KeyA', 'ArrowLeft'),
    pressed('ShiftLeft', 'ShiftRight'), reverse ? 1 : 0);

  let peerShown;
  const lightMode = mountLightsMenu($('vehicleControls'));
  const placedObstacles = bindPlacedObstacles(session,index);
  const spawned = spawnedModels(scene, {
    clock: session.time, occupied: () => [[values[layout.offsets.pose], values[layout.offsets.pose + 1]]],
    redraw: draw, signal: hud.signal, audio,
    placementCapacity: placedObstacles?.capacity,
  });
  const cameraPane = mountSceneCamera($('view'), camera, {
    world: {label: worldMetadata.name, views: world === 'empty' ? await emptyWorldCameraViews() : worldMetadata.cameras},
    redraw: draw, signal: hud.signal,
  });
  const number = value => Number.isInteger(value) ? String(value) : value.toFixed(3);
  function draw() {
    drawn.update(values);
    drawn.lights(followed, lampState(lightMode(), false, values[scalarAt.braking], values[scalarAt.gear]));
    spawned.update(lightMode(), false);
    updateTraffic(output => values[scalarAt[output]]);
    const mirroredBody = cameraPane.draw();
    const {r, q} = entityPose(layout, values, followed);
    const yaw = yawOf(q);
    daylight.follow(r[0], r[2], -r[1], values.subarray(0, layout.names.length));
    if (districts) {
      const speed = values[scalarAt.speed] ?? 0;
      const lead = Math.max(-200, Math.min(200, 4 * speed));
      districts.update(r[0], -r[1], camera.position.x, camera.position.z, {
        x: r[0] + lead * Math.cos(yaw),
        z: -r[1] - lead * Math.sin(yaw),
      });
    }
    if (room) {
      const now = performance.now(), seen = new Set();
      for (const [id, left, right, fraction] of room.poses(now)) {
        seen.add(id);
        if (!others.has(id)) others.set(id, renderedScene(scene, peerLayout, {visuals, color: 0x4f6f9a}));
        const blended = blendFrame(left, right, fraction, frame);
        others.get(id).update(blended);
        peerShown = [blended[frame.pose], blended[frame.pose + 1]];
      }
      for (const [id, peer] of others) if (!seen.has(id)) { peer.remove(); others.delete(id); }
      if (!seen.size) peerShown = undefined;
    }
    surface?.draw(camera,session.time());
    renderer.render(scene, camera, mirroredBody);
    audio.update(camera, !hud.paused);

    // The readout: the followed entity's pose, every scalar output by its own name, and the room.
    navigation?.setPose(r[0], r[1], yaw);
    recording?.capture(session.time());
    const readout = $('readout');
    Object.assign(readout.dataset, {
      time: session.time().toFixed(2), east: r[0].toFixed(3), north: r[1].toFixed(3), up: r[2].toFixed(3), yaw: yaw.toFixed(4),
      ...Object.fromEntries(scalars.map(name => [name, number(values[scalarAt[name]])])),
      ...Object.fromEntries(signals.map(({output,label})=>[label,trafficAspects[values[scalarAt[output]]-1]??''])),
      players: String(room?.count ?? 1), peerEast: peerShown?.[0].toFixed(3) ?? '', peerNorth: peerShown?.[1].toFixed(3) ?? '',
    });
    const line = shown.map(name => name + ' ' + number(values[scalarAt[name]])).join(' · ');
    readout.textContent = line + (reverse ? ' · reverse selected' : '') + (room ? '\n' + room.status : '');
    // The header's one line on a small screen.
    $('hudCompactReadout').textContent = shown.slice(0, 2).map(name => name + ' ' + number(values[scalarAt[name]])).join(' · ');
  }

  mountModelExplorer(document.body, [
    {label: worldMetadata.name, focus: spawned.deselect,
      properties: [{label:'Entities', read: () => layout.count + spawned.count}],
      fixed: inspectParameters(session, index, 'world').fixed},
    ...layout.entities.map((_, slot) => {
      const id = values[layout.offsets.id + slot];
      const fields = slot === followed ? inspectParameters(session, index, 'system', metadata.liveParameters) : {};
      return {
        label: slot === followed ? name : 'Entity ' + id, depth: 1,
        focus: spawned.deselect,
        camera: {body: drawn.body(slot), views: slot === followed ? metadata.cameras : undefined},
        properties: [{label:'Entity ID', read: () => id}, ...(fields.properties ?? [])],
        fixed: fields.fixed,
      };
    }),
  ], {initial: followed + 1, camera: cameraPane, panels: [navigation,recording].filter(Boolean).map(item=>item.panel), add: world !== 'indianapolis' && {
    list: () => spawnChoices(world, new URL('../../spawn-pack.json', import.meta.url)),
    spawn: spawned.spawn,
  }});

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
    if (owed >= step && districts && placedObstacles) {
      const {r} = entityPose(layout, values, followed);
      placedObstacles.write(districts.obstacles(r[0], r[1], placedObstacles.capacity));
    }
    while (owed >= step) {
      simulated += step;
      const commands = driver();
      const boxes = spawned.placementBoxes();
      if (boxes.length) placedObstacles?.write(boxes);
      session.write_bound(written, spawned.controlled ? neutral : commands);
      session.step(step);
      spawned.step(step, commands, boxes);
      owed -= step;
    }
    values = session.read_bound(read);
    room?.send(frameOf(layout, values, frame), now);
    draw();
    requestAnimationFrame(tick);
  }
  draw();
  $('startupScreen').hidden = true;
  requestAnimationFrame(tick);
}

run().catch(fail);
