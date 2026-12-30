import {groundGrid} from '../../ground-grid.mjs';
import {labRuntime} from '../../modelica-gltf.mjs';
import {mountJetHeat} from './flight-heat.mjs';
import {flightTouch} from './flight-touch.mjs';
import {mountHud, mountWorldCredits} from './hud.mjs';
import {mountWeatherSettings} from '../../weather-settings.mjs';
import {mountAudioEffects, telemetryAudio} from '../../model-audio.mjs';
import {mountBrowserBevyHud} from '../../browser-bevy-hud.mjs';
import {cycleCameraOption} from '../../presentation-system.mjs';
import {createBrowserViewport} from '../../browser-viewport.mjs';
import * as T from '../../vendor/three.module.mjs';
import {loadModel} from '../../library-model.mjs';
import {openRuntime} from './runtime.mjs';
import {openFlight} from './flight-session.mjs';
import {pilotInputs} from '../../gui-f16-deck.mjs';
import {flightControls, mountFlightMode, mountWheelBrakes} from './flight-controls.mjs';
import {mountFlightEffects} from './flight-effects.mjs';
import {mountFlightLights} from './flight-lights.mjs';
import {mountFlightDamage} from './flight-damage.mjs';
import {mountFlightPhysics} from './flight-physics.mjs';
import {DrawingScale,graphicsProfiles,graphicsProfile} from '../../gui-actions.mjs';
import {frameMeter, localTimeline, reportStartup} from '../../world-hud.mjs';
import {mountFlightDeck} from './flight-deck.mjs';
import {mountCockpitDisplays} from './flight-displays.mjs';
import {flightReadout, mountAirportControls, towerAudio} from './flight-instruments.mjs';
import {mountDistricts} from './districts.mjs';
import {boundedOcean} from '../../ocean-surface.mjs';
import {mountDaylight} from './daylight.mjs';
import {airframeShadow} from './airfield-shadow.mjs';
import {airfieldGround} from './airfield-ground.mjs';
import {mountEarthSky} from '../../earth-sky.mjs';
import {mountDriveRecording} from '../../drive-recording.mjs';
import {mountDistrictMap} from './district-map.mjs';
import {catalogModelId, modelAssetUrl, modelMetadata, pageWorld, worlds} from '../../worlds.mjs';
import {mountModelExplorer} from '../../model-explorer.mjs';
import {frameQueue} from '../../frame-queue.mjs';
import {guardedFrame, showPageError} from '../../frame-errors.mjs';
import {driverControls} from '../../keyboard-sticks.mjs';
import {mountActorSpawn} from '../../actor-spawn-panel.mjs';
import {mountPlanarMirrors} from '../../planar-mirrors.mjs';
import {emptyWorldCameraViews, mountSceneCamera} from '../../scene-camera.mjs';
import {inspectParameters} from '../../runtime-inspector.mjs';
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
// scalar outputs. Driver bindings and readout units come from each entity's
// compiled Controls model. The page shares the Ocean HUD.
const $ = id => document.getElementById(id);
const world = pageWorld();
const step = 0.02;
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
  showPageError(error, {title: 'Unable to start City'});
  throw error;
}

async function loadScene(scene, daylight) {
  const [, , name] = worlds[world].model.split('.');
  const model = catalogModelId(worlds[world].model);
  const [reply, metadata] = await Promise.all([
    fetch(modelAssetUrl(model, 'manifest.json')),
    modelMetadata(model).catch(() => ({name})),
  ]);
  if (!reply.ok) throw new Error('The library has no scene manifest for ' + model + '.');
  const manifest = await reply.json();
  daylight.configure(manifest.lighting);
  if (manifest.ground) scene.add(groundGrid(await labRuntime(), manifest.ground));
  if (manifest.fog) scene.fog = new T.Fog(scene.background, manifest.fog.near, manifest.fog.far);
  const signals = manifest.signalOutputs ?? [];
  reportStartup('Loading scenery',.12);
  const city = manifest.scene ? (await loadModel(modelAssetUrl(model, manifest.scene),undefined,{
    onProgress: fraction=>reportStartup(fraction===1?'Preparing scenery':'Loading scenery',.12+.32*fraction),
  })).scene : new T.Group();
  reportStartup('Loading regional map',.5);
  scene.add(city);
  setStreetlights(city, manifest.streetlights === true);
  const map = manifest.tiles && await (await fetch(modelAssetUrl(model, manifest.tiles))).json();
  return {city, surfaces: manifest.supportSurfaces, signals, updateTraffic: bindTrafficLights(city, signals), metadata, map, model, environment: manifest.environment, sun: manifest.lighting?.sun.directionENU};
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

function createRenderer(canvas, address, controls, signal) {
  // The airport camera spans cockpit distances and kilometre-long runways.
  // The terrain, asphalt, and paint are only centimetres apart.
  const renderer = new T.WebGLRenderer({
    canvas, powerPreference: world === 'purdue-airport' ? 'high-performance' : 'default',
    antialias: world !== 'purdue-airport' || address.searchParams.get('msaa') === '1', logarithmicDepthBuffer: world === 'purdue-airport',
  });
  renderer.outputColorSpace = T.SRGBColorSpace;
  renderer.toneMapping = T.ACESFilmicToneMapping;
  document.body.dataset.renderer = 'three';
  controls.append($('rendererControl'));
  const native = createBrowserViewport(canvas, $('sceneRenderer'), address, signal, {preferThree: world === 'purdue-airport'});
  const mirrors = mountPlanarMirrors(renderer, signal);
  const frames = frameQueue(renderer.getContext());
  return {
    captureRenderer: renderer,
    viewport: native,
    /** Draws the scene, unless the GPU is behind; returns whether it drew. */
    render(scene, camera, mirroredBody, frame) {
      if (native?.selected) {
        mirrors(scene, camera);
        native.draw(scene, camera, frame);
        return true;
      }
      if (!frames.ready()) return false;
      mirrors(scene, camera, mirroredBody);
      renderer.render(scene, camera);
      frames.submitted();
      return true;
    },
    setSize(width, height, updateStyle) {
      renderer.setSize(width, height, updateStyle);
      // A resized canvas is blank, so its next frame is always drawn.
      frames.clear();
    },
    setPixelRatio(ratio) { renderer.setPixelRatio(ratio); },
  };
}

function runtimeProgress({phase,received,total}) {
  if(phase==='download')reportStartup('Loading physics',.58+.19*(total ? received/total : 0));
  if(phase==='compile')reportStartup('Compiling physics',.78);
  if(phase==='construct')reportStartup('Creating simulation',.81);
  if(phase==='initialize')reportStartup('Initializing physics',.85);
}

async function run() {
  reportStartup('Loading model information',.04);
  if (!['city', 'empty', 'indianapolis', 'purdue-airport'].includes(world)) throw new Error('This page needs a local simulation world.');
  const address = new URL(location.href);
  const requested = address.searchParams.get('system') ?? Object.keys(worlds[world].entities)[0];
  if (requested === 'agibot' && document.body.dataset.agibotWalking !== 'true' && world === 'city') {
    const {carryRenderer} = await import('../../renderer-choice.mjs');
    const preview = new URL('./', address);
    preview.searchParams.set('placement', worlds[world].model.split('.').slice(1).join('.'));
    preview.searchParams.set('entity', 'Entities.' + worlds[world].entities[requested] + '.Plant');
    if (address.searchParams.has('spawn')) preview.searchParams.set('spawn', address.searchParams.get('spawn'));
    location.replace(carryRenderer(address, preview));
    return;
  }
  if (!Object.hasOwn(worlds[world].entities, requested)) throw new Error('This entity is unavailable in this world.');
  const entity = worlds[world].entities[requested];
  const flight = requested === 'f16';
  const modelId = 'Entities.' + entity + (flight ? '.F16' : '.Plant');
  const metadata = await modelMetadata(modelId).catch(() => ({name: entity.split('.').at(-1)}));
  reportStartup('Setting up controls',.08);
  const {name} = metadata;
  const hud = mountHud(requested, name);
  const quality = $('quality');
  const touch = flight && matchMedia('(pointer:coarse)').matches;
  if (flight) {
    const requestedQuality = address.searchParams.get('quality');
    quality.value = Object.hasOwn(graphicsProfiles,requestedQuality) ? requestedQuality : touch ? 'low' : 'balanced';
    hud.display.append(quality.closest('label'));
  }
  if (document.body.dataset.bevyHud === 'true') hud.display.append($('guiControl'));
  const cameraMenu = $('cameraDepth');
  mountBrowserBevyHud({select: $('guiManager'), address, signal: hud.signal,
    onAction: [() => $('play').click(), () => {
      if (requested === 'agibot') cycleCameraOption(cameraMenu, [...cameraMenu.options].map(option => option.value));
    }, () => $('resetSimulation').click()],
  });

  const renderer = createRenderer($('view'), address, hud.display, hud.signal);
  const beginTiming = localTimeline(hud, flight ? 'flight' : name, renderer.captureRenderer.getContext());
  const scene = new T.Scene();
  if (world === 'city') mountActorSpawn($('vehicleControls'), {
    scene, signal: hud.signal,
    placement(actor, actors) {
      // Use the same sidewalk start as the City pedestrian example.
      actor.position.set(-4 + .85 * actors.length, 0, -7);
    },
  });
  const daylight = mountDaylight(scene, renderer.captureRenderer);
  const camera = new T.PerspectiveCamera(55, 1, 0.3, flight ? 20000 : 600);

  if (requested === 'agibot') {
    const [{city, surfaces, metadata: worldInfo}, {walkCity}] = await Promise.all([loadScene(scene, daylight), import('./agibot.mjs')]);
    const points = worldInfo.spawnPoints ?? [];
    const point = points.find(p => p.id === address.searchParams.get('spawn')) ?? points[0];
    await walkCity({
      point, surfaces, scene, city, renderer, camera, beginTiming, canvas: $('view'), menu: $('cameraDepth'), status: $('readout'),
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
    reportStartup('Opening simulation',.56);
    if (flight) {
      const start = address.searchParams.get('approach');
      const parameters = start === 'clouds' ? {cloudStart:1} : start === 'ils10' ? {approachStart:1} : undefined;
      return openFlight(world, parameters, hud.signal, map, runtimeProgress);
    }
    if (!map?.spawns?.length) return openRuntime(world, undefined, runtimeProgress);
    const point = map.spawns.find(spawn => spawn.id === address.searchParams.get('spawn')) ?? map.spawns[0];
    return openRuntime(world, {
      'positionENU[1]': point.east,
      'positionENU[2]': point.north,
      'positionENU[3]': point.up,
      heading: point.heading,
    }, runtimeProgress);
  });
  const [{session, index}, {signals, updateTraffic, metadata: worldMetadata, map, model, environment, sun}, createVisual] = await Promise.all([
    runtime,
    landscape,
    visual && loadLinkedVisual({...visual, url: modelAssetUrl(modelId, visual.glb)}),
  ]);
  mountWorldCredits(worldMetadata.credits);
  const layout = renderedLayout(index.variables, renderPrefix(index.variables));
  const scalars = scalarOutputs(index.variables);
  const held = new Set(), analog = new Map();
  const pressed = (...codes) => codes.some(code => held.has(code)) ? 1 : analog.get(codes[0]) ?? 0;
  const driver = !flight && driverControls(metadata.driver, pressed);
  if (driver) hud.mountDriver(driver);
  const written = driver && session.bind_inputs(JSON.stringify(driver.names));
  const read = session.bind_outputs(JSON.stringify([...layout.names, ...scalars]));
  reportStartup('Connecting instruments',.9);
  const scalarAt = Object.fromEntries(scalars.map((name, offset) => [name, layout.names.length + offset]));
  let values = session.read_bound(read);
  const readScalar = name => values[scalarAt[name]];
  const visuals = [createVisual];
  const primaryVisual = createVisual?.();
  const drawn = renderedScene(scene, layout, {visuals: [() => primaryVisual], shadows: renderer.captureRenderer.shadowMap.enabled});
  const jetHeat = flight && mountJetHeat(drawn.body(followed),hud.signal);
  const drawFlightEffects = flight && mountFlightEffects(scene, drawn.body(followed), hud.signal, readScalar, modelId);
  const noseDoor = visual?.links?.indexOf('NoseGearDoor');
  const drawFlightLights = flight && primaryVisual && mountFlightLights(
    primaryVisual.body, primaryVisual.links[noseDoor], readScalar, hud.signal, modelId);
  const drawCockpit = flight && primaryVisual && mountCockpitDisplays(
    primaryVisual.body, drawn.body(followed), readScalar, hud.signal, scene, renderer.captureRenderer, quality,
    {world:{model:worlds[world].model,id:model},viewport:renderer.viewport,redraw:draw});
  const drawDamage = flight && primaryVisual && mountFlightDamage(
    scene, drawn.body(followed), primaryVisual, visual.links, readScalar, hud.signal);
  const drawPhysics = flight && mountFlightPhysics(scene,drawn.body(followed),{
    session,index,signal:hud.signal,inspect:address.searchParams.get('physics')==='1',read:readScalar,
  });
  const audio = mountAudioEffects(hud.signal, hud.musicRadio);
  const audioChannels = metadata.audio ?? [];
  const eventChannels = new Set(audioChannels.filter(source => source.mode === 'once').map(source => source.output));
  const shown = scalars.filter(name => !eventChannels.has(name) && !signals.some(signal => signal.output === name));
  const sounds = telemetryAudio(audioChannels, file => modelAssetUrl(modelId, file), drawn.body(followed), readScalar);
  if (flight) audioChannels.forEach(({output}, i) => {
    if (output !== 'exhaustPower' && output !== 'jetIntensity') return;
    const {sample} = sounds.emitters[i];
    sounds.emitters[i].sample = () => {
      if(pilot.engineOff || session.crashed)return {volume:0};
      const playback=sample();
      if(output==='jetIntensity')playback.frequency=82;
      return playback;
    };
  });
  audio.attach(sounds);
  const tower = flight && Number.isFinite(readScalar('towerTransmission')) &&
    towerAudio(file => modelAssetUrl(model, file), readScalar, session.time);
  if (tower) audio.attach(tower);
  const updateTowerCaption = flight && mountAirportControls(address, readScalar, tower, hud);
  if (map?.viewDistance) {
    camera.far = map.viewDistance;
    camera.updateProjectionMatrix();
  }
  const surface = environment && boundedOcean(T, scene, renderer.captureRenderer, sun, environment, hud.signal);
  const weatherOrigin=worlds[world].geographic;
  const weather = mountWeatherSettings($('environmentSettings'), {
    origin:weatherOrigin,signal:hud.signal,clock:()=>session.time(),
    onClock: flight ? () => { $('sky').value = 'Clock'; } : undefined,
  });
  const shadow = flight && primaryVisual && airframeShadow(scene,renderer.captureRenderer,primaryVisual,drawn.body(followed),hud.signal);
  const drawSky = flight && mountEarthSky(scene, renderer.captureRenderer, daylight, $('sky'), hud.signal, quality, shadow);
  if (flight && map?.streaming) {
    map.streaming.far = Math.min(map.streaming.far,touch ? 1550 : 2700);
  }
  const districts = map && mountDistricts(scene, map, file => modelAssetUrl(model, file), hud.signal,
    daylight.invalidate, surface?.apply ?? (drawSky ? airfieldGround(scene,drawSky.frame.astronomy,hud.signal,shadow) : undefined));
  const navigation = map?.spawns?.length && mountDistrictMap(map, map.spawns);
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

  const pilot = flight && flightControls(index.variables, pressed, hud.mountKeys,
    readScalar('launchThrottle'), {parked: readScalar('launchThrottle') === 0});
  if (pilot && address.searchParams.get('approach') === 'clouds') pilot.toggle(pilotInputs.gear.key);
  const flightMode = pilot && mountFlightMode($('vehicleControls'), pilot, draw);
  const releaseBrake = pilot && mountWheelBrakes($('vehicleControls'), pilot, hud.signal);
  const trimming = new Set();
  const editing = event => event.target.closest?.('dialog, input, select, textarea, [contenteditable]');
  const clearKeys = () => { held.clear(); trimming.clear(); };
  addEventListener('keydown', event => {
    if (event.defaultPrevented || editing(event)) return;
    if (pilot && event.shiftKey && !event.ctrlKey && !event.metaKey && pilot.trim?.adjust(event.code)) {
      event.preventDefault();
      held.delete(event.code);
      trimming.add(event.code);
      return;
    }
    if (trimming.has(event.code)) return;
    if (!event.repeat) {
      if (pilot) pilot.toggle(event.code);
      else activeDriver().toggle(event.code);
    }
    held.add(event.code);
    if (/^(Arrow|Space)/.test(event.code)) event.preventDefault();
  }, {signal: hud.signal});
  addEventListener('keyup', event => { held.delete(event.code); trimming.delete(event.code); }, {signal: hud.signal});
  addEventListener('focusin', event => { if (editing(event)) clearKeys(); }, {signal: hud.signal});
  addEventListener('blur', clearKeys, {signal: hud.signal});
  let peerShown;
  const lightMode = flight ? () => 'off' : mountLightsMenu($('vehicleControls'));
  const placedObstacles = flight ? undefined : bindPlacedObstacles(session,index);
  const spawned = spawnedModels(scene, {
    clock: session.time, occupied: () => [[values[layout.offsets.pose], values[layout.offsets.pose + 1]]],
    redraw: draw, signal: hud.signal, audio, pressed,
    focus(_body, selected) {
      clearKeys();
      hud.mountDriver(selected ?? driver);
    },
    placementCapacity: placedObstacles?.capacity,
  });
  const activeDriver = () => spawned.driver ?? driver;
  function focusPrimary() {
    spawned.deselect();
    if (driver) {
      clearKeys();
      hud.mountDriver(driver);
    }
  }
  const cameraPane = mountSceneCamera($('view'), camera, {
    world: {label: worldMetadata.name, views: world === 'empty' ? await emptyWorldCameraViews() : worldMetadata.cameras},
    ground: () => Number.isFinite(readScalar('heightAboveAirport'))
      ? drawn.body(followed).position.y - readScalar('heightAboveAirport') : 0,
    redraw: draw, signal: hud.signal, arrowNavigation: !flight,
  });
  const pads = touch && flightTouch(pilot,analog,cameraPane,hud);
  const deck = drawCockpit && mountFlightDeck({
    scene, camera, canvas: $('view'), pilot, displays: drawCockpit, signal: hud.signal, reset: cameraPane.reset, redraw: draw,
  });
  const respawnDelay = 3;
  let crashAge = 0;
  function advanceFlight(elapsed) {
    const crashed = session.crashed;
    owed -= session.advance(owed,step,pilot,hud.paused);
    if (session.crashed) {
      owed = 0;
      if (!hud.paused) crashAge += elapsed;
      if (crashAge >= respawnDelay) session.respawn();
    } else if (crashed) {
      crashAge = 0;
      held.clear();
      trimming.clear();
      releaseBrake?.();
      pilot.reset();
      if (pads) pads.reset();
      if (address.searchParams.get('approach') === 'clouds') pilot.toggle(pilotInputs.gear.key);
      if (tower) tower.reset();
      if (drawDamage) drawDamage.restore();
    }
  }
  const number = value => Number.isInteger(value) ? String(value) : value.toFixed(3);
  let lastReadout=-Infinity;
  function draw(timing, tickFrame=false) {
    drawn.update(values);
    updateTraffic(output => values[scalarAt[output]]);
    const mirroredBody = cameraPane.draw();
    const {r, q} = entityPose(layout, values, followed);
    const yaw = yawOf(q);
    if (flight && session.crashed) {
      const range = 29 + 3*crashAge;
      camera.position.set(r[0]-range*Math.cos(yaw+.93), r[2]+8, -r[1]+range*Math.sin(yaw+.93));
      camera.up.set(0,1,0);
      camera.lookAt(r[0],r[2]+2,-r[1]);
    }
    const restoreView = jetHeat && jetHeat(camera,session.time(),
      pilot.engineOff || session.crashed ? 0 : readScalar('jetIntensity') ?? 0,
      document.body.dataset.renderer==='three');
    daylight.follow(r[0], r[2], -r[1], values.subarray(0, layout.names.length));
    if (districts) {
      const speed = values[scalarAt[flight ? 'airspeed' : 'speed']] ?? 0;
      const lead = Math.max(-200, Math.min(200, 4 * speed));
      districts.update(r[0], -r[1], camera.position.x, camera.position.z, {
        x: r[0] + lead * Math.cos(yaw),
        z: -r[1] - lead * Math.sin(yaw),
      }, camera);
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
    timing?.mark?.('scene and scenery');
    if (drawSky) drawSky(camera, session.time(), weather.applyAt(session.time()),readScalar('heightAboveAirport'),hud.paused || session.crashed);
    else if(weatherOrigin&&weather.hasClock){
      const lighting=weather.applyAt(session.time()).derived;
      if(lighting)daylight.setSun(lighting.sun);
    }
    const sunUp = (drawSky?.sun ?? daylight.frame.sun).z;
    if (!flight) drawn.lights(followed, lampState(lightMode(), sunUp, values[scalarAt.braking], values[scalarAt.gear]));
    spawned.update(lightMode(), sunUp);
    if (drawFlightEffects) drawFlightEffects(camera, session.time(), crashAge);
    if (drawFlightLights) drawFlightLights(drawSky.sun.z);
    if (deck) deck(!renderer.viewport.selected);
    if (drawDamage) drawDamage.draw(session.time()+crashAge);
    if (drawPhysics) drawPhysics();
    timing?.mark?.('sky, shadows and instruments');
    const rendered = renderer.render(scene, camera, mirroredBody, drawSky?.frame ?? daylight.frame);
    timing?.mark?.('render');
    audio.update(camera, !hud.paused);
    if(restoreView)restoreView();

    // The readout: the followed entity's pose, every scalar output by its own name, and the room.
    navigation?.setPose(r[0], r[1], yaw);
    recording?.capture(session.time());
    if (flight && tickFrame && performance.now()-lastReadout<100) return;
    lastReadout=performance.now();
    const readout = $('readout');
    Object.assign(readout.dataset, {
      time: session.time().toFixed(2), east: r[0].toFixed(3), north: r[1].toFixed(3), up: r[2].toFixed(3), yaw: yaw.toFixed(4),
      ...Object.fromEntries(scalars.map(name => [name, number(values[scalarAt[name]])])),
      ...Object.fromEntries(signals.map(({output,label})=>[label,trafficAspects[values[scalarAt[output]]-1]??''])),
      players: String(room?.count ?? 1), peerEast: peerShown?.[0].toFixed(3) ?? '', peerNorth: peerShown?.[1].toFixed(3) ?? '',
    });
    const reading = name => driver.format(name,readScalar(name)) ?? name + ' ' + number(readScalar(name));
    const line = pilot ? flightReadout(readScalar) : shown.map(reading).join(' · ');
    if (pads) pads.update();
    if (flightMode) flightMode(readScalar('autopilotEngaged') > 0);
    if (updateTowerCaption) updateTowerCaption();
    readout.textContent = line + (pilot ? '\n' + pilot.status(readScalar('flapExtension'),readScalar('speedBrakeAngle'),readScalar('mainWheelLoad'),readScalar('leadingEdgeAngle'))
      : activeDriver().activeLabel ? ' · ' + activeDriver().activeLabel : '') + (room ? '\n' + room.status : '');
    if (flight && session.crashed) readout.textContent = (readScalar('ditchTime')>=0 ? 'Water landing' : 'Aircraft destroyed') + ' · Respawning in ' +
      Math.max(0,Math.ceil(respawnDelay-crashAge)) + ' s';
    // The header's one line on a small screen.
    $('hudCompactReadout').textContent = flight && session.crashed ? readout.textContent : pilot ? (touch ? line.split(' · ').slice(0,2).join(' · ') + ' · ' + (pilot.engineOff ? 'Off' : pilot.throttlePercent+'%') : line) + (pilot.parked ? ' · Park' : pilot.brakesApplied ? ' · Braking' : '')
      : shown.slice(0, 2).map(reading).join(' · ');
    return rendered;
  }

  mountModelExplorer(document.body, [
    {label: worldMetadata.name, focus: focusPrimary,
      properties: [{label:'Entities', read: () => layout.count + spawned.count}],
      fixed: inspectParameters(session, index, 'world').fixed},
    ...layout.entities.map((_, slot) => {
      const id = values[layout.offsets.id + slot];
      const fields = slot === followed ? inspectParameters(session, index, flight ? 'aircraft' : 'system', metadata.liveParameters) : {};
      return {
        label: slot === followed ? name : 'Entity ' + id, depth: 1,
        focus: focusPrimary,
        camera: {body: drawn.body(slot), views: slot === followed ? metadata.cameras : undefined,
          initialView: flight && ['ils10','clouds'].includes(address.searchParams.get('approach')) ? 'cockpit' : undefined},
        properties: [{label:'Entity ID', read: () => id}, ...(fields.properties ?? [])],
        fixed: fields.fixed,
      };
    }),
  ], {initial: followed + 1, camera: cameraPane, panels: [navigation,recording].filter(Boolean).map(item=>item.panel), add: !flight && world !== 'indianapolis' && {
    list: () => spawnChoices(world, new URL('../../spawn-pack.json', import.meta.url)),
    spawn: spawned.spawn,
  }});

  let scale = 1;
  function resize() {
    const {clientWidth: width, clientHeight: height} = $('view');
    const preset = graphicsProfile(quality.value);
    const limit = !flight ? 2 : touch ? preset.touchLimit : preset.flightLimit;
    renderer.setPixelRatio(DrawingScale({ratio:devicePixelRatio,limit,scale}).pixels);
    renderer.setSize(width, height, false);
    camera.aspect = width / height;
    camera.updateProjectionMatrix();
  }
  addEventListener('resize', resize);
  if (flight) quality.addEventListener('change',resize,{signal:hud.signal});
  resize();

  // Simulated time follows the clock in whole steps; a long pause is not replayed.
  let last = performance.now(), owed = 0;
  const measure = frameMeter();
  const tick = guardedFrame(now => {
    const elapsed = (now - last) / 1000;
    owed = hud.paused ? 0 : Math.min(owed + elapsed, 0.25);
    last = now;
    const timing = beginTiming();
    if (owed >= step && districts && placedObstacles) {
      const {r} = entityPose(layout, values, followed);
      placedObstacles.write(districts.obstacles(r[0], r[1], placedObstacles.capacity));
    }
    if (flight) {
      advanceFlight(elapsed);
    } else while (owed >= step) {
      const commands = activeDriver().sample();
      const boxes = spawned.placementBoxes();
      if (boxes.length) placedObstacles?.write(boxes);
      session.write_bound(written, spawned.controlled ? driver.neutral : commands);
      session.step(step);
      spawned.step(step, commands, boxes);
      owed -= step;
    }
    values = session.read_bound(read);
    room?.send(frameOf(layout, values, frame), now);
    const inlineMs = timing && !flight ? performance.now()-timing.startMs : 0;
    timing?.mark?.('simulation and inputs');
    const fps = measure(now, session.time(), draw(timing, true));
    if (flight && fps > 5 && !document.hidden && !hud.paused) {
      const next = fps < 47 ? Math.max(.75,scale-.125) : fps >= 58 ? Math.min(1,scale+.125) : scale;
      if (next !== scale) { scale = next; resize(); }
    }
    if (timing) {
      timing.mark('audio and readout');
      timing.end(session.time(), inlineMs);
    }
    requestAnimationFrame(tick);
  });
  reportStartup('Rendering first frame',.96);
  await new Promise(requestAnimationFrame);
  draw();
  reportStartup('Ready',1);
  $('startupScreen').hidden = true;
  requestAnimationFrame(tick);
}

run().catch(fail);
