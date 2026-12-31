import {launcher, placementText as labels, SceneServices} from './gui-launcher.mjs';
import {actorTick, geoGround, sceneViewport, tilePreview} from './generated/scene-projections.mjs';
import {sceneKit as T, useThree} from './frames.mjs';
import {mountModelExplorer} from './model-explorer.mjs';
import {emptyWorldCameraViews, mountSceneCamera} from './scene-camera.mjs';
import {guardedFrame} from './frame-errors.mjs';

import {groundGrid} from './ground-grid.mjs';
import {bindHinges} from './linked-visual.mjs';
import {labRuntime} from './modelica-gltf.mjs';

async function emptyViewport(canvas, signal, redraw, ocean) {
  const {createBrowserViewport} = await import('./browser-viewport.mjs');
  const {carryRenderer} = await import('./renderer-choice.mjs');
  const menu = document.getElementById('sceneRenderer');
  const picker = document.getElementById('worldPicker');
  const address = new URL(location.href);
  const viewport = createBrowserViewport(canvas, menu, address, signal, {ocean, preferThree:ocean});
  menu.addEventListener('change', () => {
    picker.href = carryRenderer(address, new URL(picker.href)).href;
    redraw();
  }, {signal});
  return viewport;
}

// Streaming resources may be live while the HUD and controls are still loading.
export async function mountPageScene(page, mount) {
  const lifetime = new AbortController();
  const {signal} = lifetime;
  page.addEventListener('pagehide', event => {
    if (!event.persisted) lifetime.abort();
  }, {signal});
  try {
    await mount(signal);
  } catch (error) {
    lifetime.abort();
    throw error;
  }
}

export function openEmptyWorld(canvas, reset) {
  return mountPageScene(window, signal => mountEmptyWorld(canvas, reset, signal));
}

async function mountEmptyWorld(canvas, reset, signal) {
  const [views, runtime] = await Promise.all([emptyWorldCameraViews(), T.native ?? labRuntime()]);
  signal.throwIfAborted();
  const scene = new T.Scene();
  const preview = tilePreview(devicePixelRatio);
  const lighting = {sun: new T.Vector3(preview.sunX, preview.sunY, preview.sunZ).normalize(), yUp: true};
  scene.background = new T.Color(preview.background);
  scene.fog = new T.Fog(scene.background, preview.fogStart, preview.fogEnd);
  let grid;
  let spacing = preview.spacing;
  function sizeGrid(value) {
    grid?.dispose();
    spacing = value;
    grid = groundGrid(runtime, {grid: {spacing}}, T.MeshBasicMaterial);
    scene.add(grid);
  }
  const camera = new T.PerspectiveCamera(preview.fov, 1, preview.nearPlane, preview.farPlane);
  const params = new URLSearchParams(location.search);
  const placement = !document.body.hasAttribute('data-core-only') && params.has('placement')
    ? await (await import('./catalog-view.mjs')).catalogPlacement(scene, params, signal)
    : undefined;
  signal.throwIfAborted();
  // A cockpit near plane of a few centimetres and a 20 km landscape
  // must still resolve the centimetres between water, paint and terrain.
  const renderer = useThree ? new T.WebGLRenderer({
    canvas, antialias: true, logarithmicDepthBuffer: Boolean(placement?.district)
  }) : {domElement:canvas};
  signal.addEventListener('abort', () => {
    grid?.dispose();
    renderer.dispose?.();
  }, {once:true});
  const worldLabel = placement?.world.name ?? labels.empty;
  const services = (names=[], audio=[]) => SceneServices({
    catalog:+!!placement, hasEntity:+!!placement?.entity, grid:+!!placement?.grid,
    coreOnly:+document.body.hasAttribute('data-core-only'), sessions:+document.body.hasAttribute('data-sessions'),
    editor:+document.body.hasAttribute('data-actor-studio'), character:+!!placement?.character, wardrobe:+!!placement?.wardrobe,
    cockpit:+!!placement?.entity?.cameras?.some(view=>view.id==='cockpit'),
    audio:+!!audio?.length, tower:+names.includes('towerTransmission'), instruments:+names.includes('hudHeading')
  });
  const sceneAccess = services();
  if (sceneAccess.showGrid) sizeGrid(spacing);
  if (placement) {
    camera.far = Math.max(camera.far, placement.mount.farPlane);
    const {world, entity, point, worldId, entityMeshes, worldMeshes} = placement;
    const title = entity ? entity.name + ' · ' + worldLabel : worldLabel;
    document.querySelector('h1').textContent = title;
    document.title = title + ' · ' + launcher.title.label;
    const picker = document.getElementById('worldPicker');
    const url = new URL(picker.href);
    url.searchParams.delete('placement');
    url.searchParams.delete('entity');
    url.searchParams.set('choose', worldId);
    picker.href = url.href;
    const help = document.getElementById('cameraHelp');
    const {systemStatus} = await import('./scenario.mjs');
    placement.systemStatus = systemStatus(world, entity);
    help.textContent = point.label + ' · ' + labels.preview + ' · ' + placement.systemStatus + ' · ' + help.textContent;
    canvas.setAttribute('aria-label', title + ' ' + labels.camera);
    Object.assign(canvas.dataset, {world: world.id, entity: entity?.id ?? '', entityMeshes, worldMeshes});
  }
  let frame, drawFrame, actors, last, elapsed = 0, time = 0;
  const ocean = !!placement?.ocean;
  const viewport = await emptyViewport(canvas, signal, redraw, ocean);
  let surface;
  if (placement) {
    const {viewMaterials} = await import('./material-bindings.mjs');
    surface = viewMaterials(T, scene, placement.waterLevel, signal);
    surface.apply(scene, Boolean(placement.district));
  }
  const keys = new Set();
  const help = document.getElementById('cameraHelp'), cameraHint = help.textContent;
  let lightMode = () => 'auto';
  let heightAboveGround;
  const ground = () => geoGround(placement?.body.position.y ?? 0, heightAboveGround ?? 0,
    Number(Number.isFinite(heightAboveGround)), placement?.waterLevel ?? 0).altitude;
  const environment = placement && await (await import('./catalog-view.mjs')).displaySettings(
    scene, placement, surface, signal, renderer, redraw);
  signal.throwIfAborted();
  viewport?.projectToWebGL({
    lighting: environment?.lighting, surface, tiled:Boolean(placement?.district), redraw,
    logarithmicDepthBuffer:Boolean(placement?.district),
  });
  const planet = environment?.lighting.site?.orbitalZoom
    ? (await import('./scene-planet.mjs')).scenePlanet(canvas, camera, environment.lighting, signal, redraw)
    : undefined;
  const cameraPane = mountSceneCamera(canvas, camera, {
    world: {label: worldLabel, views}, signal, redraw, ground, planet, arrowNavigation: !placement?.entity,
  });
  const hud = placement && (await import('./session-hud.mjs')).sessionHud({
    runtime,
    canvas,signal,camera:cameraPane,gl:renderer.getContext?.(),redraw,placement,environment
  });

  const media = placement && await import('./model-audio.mjs');
  const library = placement && await import('./worlds.mjs');
  const cockpitLights = sceneAccess.panelLights
    ? (await import('./worlds/city/flight-lights.mjs')).deckLights(scene, signal)
    : undefined;
  signal.throwIfAborted();
  let instruments, updateAudio;
  function connectInstruments({instruments:names = [], audio = []}, signal, tapKey) {
    const access = services(names,audio);
    const slots = new Map(names.map((name, i) => [name, i]));
    let values;
    const read = name => values?.[slots.get(name)];
    // Flight effects already drive the panel aircraft's hinges.
    const poseHinges = access.panel ? undefined : bindHinges(placement.body,read);
    surface.bindLights(placement,read,signal,redraw);
    if (audio?.length || placement.world.ambience || placement.district?.ambience) {
      const effects = media.mountAudioEffects(signal,hud.radio);
      const atc=access.receiver && hud.tower(signal);
      let tower;
      if(atc) import('./worlds/city/flight-instruments.mjs').then(({towerAudio})=>{
        if(signal.aborted)return;
        tower=towerAudio(file=>library.modelAssetUrl(placement.world.id,file),read,()=>Number(canvas.dataset.time??0),atc,()=>!placement.matchAudio?.teamChannel);
        effects.attach(tower);
      });
      const landscape = media.mountLandscape(effects,placement,signal);
      const level = hud.enableAudio(signal,audio ?? []);
      const clip = file => library.modelAssetUrl(placement.entity.id,file);
      if (placement.matchAudio) {
        placement.matchAudio.voiceEnabled(hud.voiceEnabled);
        effects.attach(placement.matchAudio);
      }
      if (audio?.length) effects.attach(media.telemetryAudio(audio,clip,placement.body,read,hud.voiceEnabled));
      updateAudio = () => {
        if (tower) atc.display(tower.message());
        const {gain,playing} = level();
        effects.setVolume(gain);
        landscape?.update(camera.position,environment.lighting.sun.z,environment.lighting.weather);
        effects.update(camera,!!playing);
      };
      signal.addEventListener('abort',() => { updateAudio = undefined; },{once:true});
    }
    if (access.panel) import('./worlds/city/flight-deck.mjs').then(({connectFlightDeck}) => {
      if (signal.aborted) return;
      instruments = connectFlightDeck({radio:hud.radio,placement,scene,camera,canvas,renderer,read,signal,tapKey,redraw,cockpitLights,viewport});
      signal.addEventListener('abort', () => { instruments = undefined; }, {once:true});
      redraw();
    }).catch(error => console.error('Flight deck',error));
    signal.addEventListener('abort', () => {
      heightAboveGround = undefined;
      cameraPane.impact(placement,false);
    }, {once:true});
    return (sample,terminal) => {
      values = sample;
      poseHinges?.();
      heightAboveGround = read('heightAboveTerrain') ?? read('heightAboveAirport');
      cameraPane.impact(placement,terminal ?? read('crashTime') >= 0);
    };
  }

  function stepActors(now) {
    if (!actors?.count) return;
    let tick = actorTick(elapsed, now - (last ?? now), time);
    last = now;
    const commands = actors.driver?.sample();
    while (tick.advance) {
      actors.step(tick.step, commands);
      time = tick.nextTime;
      tick = actorTick(tick.remainder, 0, time);
    }
    elapsed = tick.remainder;
    actors.update(lightMode(), environment?.lighting?.sun?.z);
    redraw();
  }

  function draw(now) {
    frame = undefined;
    const capture = hud?.begin();
    placement?.presentFrame?.();
    stepActors(now);
    capture?.mark('simulation and inputs');
    const {clientWidth: width, clientHeight: height} = canvas;
    if (!width || !height) {
      capture?.end(Number(canvas.dataset.time ?? 0));
      return;
    }
    const ratio = environment?.ratio() ?? tilePreview(devicePixelRatio).ratio;
    if (environment?.animate(now,canvas.dataset.session,Number(canvas.dataset.time ?? now*.001))) redraw();
    const inset = hud?.cameraInset;
    const frameSize = sceneViewport(width, height, ratio, inset?.left ?? 0, inset?.bottom ?? 0,
      Number(!!inset), Number(cameraPane.onboard));
    if (canvas.width !== frameSize.columns || canvas.height !== frameSize.rows) {
      if(renderer.setSize) {
        renderer.setPixelRatio(ratio);
        renderer.setSize(width, height, false);
      } else {
        canvas.width = frameSize.columns;
        canvas.height = frameSize.rows;
      }
    }
    camera.aspect = frameSize.aspect;
    camera.updateProjectionMatrix();
    const hidden = cameraPane.draw();
    if (frameSize.shift) {
      camera.setViewOffset(width, height, frameSize.x, frameSize.y, width, height);
    } else if (camera.view?.enabled) camera.clearViewOffset();
    const restoreDetail = placement?.matchView?.(camera,cameraPane.viewId,cameraPane.angles);
    let restoreView, submitted=true;
    try {
      capture?.mark('camera');
      environment?.sky(camera);
      const blend = planet?.blend() ?? 0;
      const globalView = blend >= 1;
      viewport?.cover(useThree ? blend : 0);
      capture?.mark('sky and weather');
      if (hidden) hidden.visible = false;
      restoreView = instruments?.(Number(canvas.dataset.presentationTime), useThree && !viewport?.selected);
      capture?.mark('instruments and effects');
      if (updateAudio) {
        updateAudio();
        capture?.mark('audio updates');
      }
      if (!globalView && surface) {
        surface.draw(camera, Number(canvas.dataset.time ?? now * .001), !viewport?.selected);
        capture?.mark('water captures');
        if (!viewport?.selected && surface.reflects && !canvas.dataset.session) redraw();
      }
      if (!globalView && viewport && (viewport.selected || !useThree)) {
        submitted=viewport.draw(scene, camera, environment?.lighting ?? lighting, ocean ? surface.waterFrame : undefined);
        if (!viewport.presented && !viewport.failed) redraw();
      }
      if (!globalView && useThree && !viewport?.selected) renderer.render(scene, camera);
      if (blend > 0) planet.draw(renderer, viewport?.presented ? 1 : blend);
    } finally {
      restoreDetail?.();
      restoreView?.();
      if (hidden) hidden.visible = true;
    }
    capture?.mark('render');
    if (hud) {
      const elapsed = Number(canvas.dataset.time ?? 0);
      hud.draw(now,elapsed);
      if(placement?.measureScene){
        if(submitted)placement.measureScene(now,elapsed);
        redraw();
      }
      capture?.mark('HUD');
      capture?.end(elapsed);
      if (capture) redraw();
    }
    canvas.dataset.ready = 'true';
  }

  drawFrame = guardedFrame(draw);
  function redraw() {
    if (drawFrame && !signal.aborted) frame ??= requestAnimationFrame(drawFrame);
  }
  signal.addEventListener('abort', () => {
    if (frame !== undefined) cancelAnimationFrame(frame);
  }, {once:true});

  reset.addEventListener('click', cameraPane.reset, {signal});
  const editing = event => event.target.closest?.('dialog, input, select, textarea, [contenteditable]');
  addEventListener('keydown', event => {
    if (event.defaultPrevented || !actors?.driver?.codes.has(event.code) || editing(event)) return;
    event.preventDefault();
    if (!event.repeat) actors.driver.toggle(event.code);
    keys.add(event.code);
  }, {signal});
  addEventListener('keyup', event => keys.delete(event.code), {signal});
  addEventListener('focusin', event => { if (editing(event)) keys.clear(); }, {signal});
  addEventListener('blur', () => keys.clear(), {signal});

  const add = !sceneAccess.offerSpawn ? undefined : {
    async list() {
      const {spawnChoices} = await import('./spawned-models.mjs');
      return spawnChoices('empty', new URL('./spawn-pack.json', import.meta.url));
    },
    async spawn(choice) {
      if (!actors) {
        const [{spawnedModels}, {mountLightsMenu}] = await Promise.all([
          import('./spawned-models.mjs'), import('./vehicle-lights.mjs'),
        ]);
        actors = spawnedModels(scene, {
          clock: () => time, occupied: () => [], signal, redraw,
          pressed: (...codes) => Number(codes.some(code => keys.has(code))),
          focus(_body, driver) {
            keys.clear();
            help.textContent = driver ? driver.hint + ' · ' + cameraHint : cameraHint;
          },
        });
        scene.add(new T.HemisphereLight(preview.sky, preview.ground, preview.intensity));
        lightMode = mountLightsMenu(document.querySelector('.camera'));
      }
      return actors.spawn(choice);
    },
  };

  function focusWorld() {
    actors?.deselect();
    keys.clear();
    help.textContent = cameraHint;
  }
  const entries = [{label: worldLabel, focus: focusWorld, camera: placement, properties: [
    {label: labels.entities, read: () => placement?.entity ? 1 : actors?.count ?? 0}
  ]}];
  if (placement?.entity) entries.push({
    label: placement.entity.name, depth: 1, camera: placement, properties: [
      {label: launcher.spawn.label, read: () => placement.point.label},
      {label: labels.system, read: () => placement.systemStatus},
    ],
  });
  if (grid) entries.push(
    {label: labels.grid, camera: placement, depth: 1, focus: () => { focusWorld(); cameraPane.resetWorld(); }, properties: [
      {label: labels.spacing, read: () => spacing, range: {min: preview.minSpacing, max: preview.maxSpacing, step: preview.stepSpacing},
        write: value => { sizeGrid(value); redraw(); }},
    ]},
  );
  const explorer = mountModelExplorer(document.querySelector("main"), entries, {open: !!sceneAccess.openExplorer, add, camera: cameraPane});
  hud?.sceneTools(explorer.panel,cameraPane.panel);
  if (placement) cameraPane.select(placement.entity?.name ?? worldLabel, placement);

  if (sceneAccess.showEditor) {
    const button = Object.assign(document.createElement('button'), {type:'button', textContent:labels.edit});
    reset.before(button);
    let edit;
    button.addEventListener('click', async () => {
      button.disabled = true;
      try {
        const {editWorldActor} = await import('./actor-studio/world-actor.mjs');
        edit ??= await editWorldActor(placement.wardrobe, signal, redraw);
        edit();
      } catch (error) {
        if (!signal.aborted) document.getElementById('cameraHelp').textContent = error.message;
      } finally {
        button.disabled = false;
      }
    }, {signal});
    if (params.get('edit') === 'actor') button.click();
  }

  if (sceneAccess.runSession) {
    import('./placement-session.mjs').then(m => m.openSession(placement,canvas,signal,redraw,hud,connectInstruments,surface))
      .catch(error => {
        if (signal.aborted) return;
        canvas.dataset.session = 'failed';
        placement.systemStatus = error.message;
        document.getElementById('cameraHelp').textContent = error.message;
      });
  } else if (hud) {
    const {bindGamepad} = await import('./session-gamepad.mjs');
    bindGamepad({signal,hud});
  }

  signal.throwIfAborted();
  const observer = new ResizeObserver(redraw);
  signal.addEventListener('abort', () => observer.disconnect(), {once:true});
  observer.observe(canvas);
  redraw();
}
