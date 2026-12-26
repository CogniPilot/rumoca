import * as T from './vendor/three.module.mjs';
import {mountModelExplorer} from './model-explorer.mjs';
import {emptyWorldCameraViews, mountSceneCamera} from './scene-camera.mjs';
import {guardedFrame} from './frame-errors.mjs';

import {groundGrid} from './ground-grid.mjs';

async function emptyViewport(canvas, signal, redraw) {
  if (document.body.hasAttribute('data-core-only')) return;
  const {createBrowserViewport} = await import('./browser-viewport.mjs');
  const {carryRenderer} = await import('./renderer-choice.mjs');
  const menu = document.getElementById('sceneRenderer');
  const picker = document.getElementById('worldPicker');
  const address = new URL(location.href);
  const viewport = createBrowserViewport(canvas, menu, address, signal);
  menu.addEventListener('change', () => {
    picker.href = carryRenderer(address, new URL(picker.href)).href;
    redraw();
  }, {signal});
  return viewport;
}

export async function openEmptyWorld(canvas, reset) {
  const views = await emptyWorldCameraViews();
  const renderer = new T.WebGLRenderer({canvas, antialias: true});
  const scene = new T.Scene();
  const lighting = {sun: new T.Vector3(0.4, -0.3, 0.8).normalize(), yUp: true};
  scene.background = new T.Color(0x667d84);
  scene.fog = new T.Fog(scene.background, 35, 260);
  let grid;
  let spacing = 1;
  function sizeGrid(value) {
    grid?.dispose();
    spacing = value;
    const divisions = 2 * Math.floor(256 / spacing);
    grid = groundGrid({size: 1024, color: '#2d4347',
      grid: {size: spacing * divisions, spacing, center: '#8bb9b5', color: '#445d60'}}, T.MeshBasicMaterial);
    scene.add(grid);
  }
  const camera = new T.PerspectiveCamera(48, 1, .05, 700);
  const lifetime = new AbortController();
  const {signal} = lifetime;
  const params = new URLSearchParams(location.search);
  const placement = !document.body.hasAttribute('data-core-only') && params.has('placement')
    ? await (await import('./catalog-view.mjs')).catalogPlacement(scene, params, signal)
    : undefined;
  const worldLabel = placement?.world.name ?? 'Empty World';
  if (!placement || placement.grid) sizeGrid(spacing);
  if (placement) {
    camera.far = 6000;
    const {world, entity, point, worldId, entityMeshes, worldMeshes} = placement;
    const title = entity ? entity.name + ' · ' + worldLabel : worldLabel;
    document.title = document.querySelector('h1').textContent = title;
    const picker = document.getElementById('worldPicker');
    const url = new URL(picker.href);
    url.searchParams.delete('placement');
    url.searchParams.delete('entity');
    url.searchParams.set('choose', worldId);
    picker.href = url.href;
    const help = document.getElementById('cameraHelp');
    const {missingServices} = await import('./scenario.mjs');
    const missing = missingServices(world, entity);
    placement.systemStatus = !entity ? 'Free camera' : missing?.length ? 'Missing ' + missing.join(', ')
      : missing ? 'Modelica scenario available' : 'No connected controller';
    help.textContent = point.label + ' · Scene preview · ' + placement.systemStatus + ' · ' + help.textContent;
    canvas.setAttribute('aria-label', title + ' camera');
    Object.assign(canvas.dataset, {world: world.id, entity: entity?.id ?? '', entityMeshes, worldMeshes});
  }
  let frame, drawFrame, actors, last, elapsed = 0, time = 0, reverse = false;
  const viewport = await emptyViewport(canvas, signal, redraw);
  const coast = placement?.world.preview;
  let surface;
  if (coast?.ground === 'water' || Number.isFinite(coast?.waterHeight)) {
    const {boundedOcean} = await import('./ocean-surface.mjs');
    surface = boundedOcean(T, scene, renderer, [5,8,4], {wind: 10 * 1852 / 3600}, signal);
    surface.apply(scene);
  }
  const keys = new Set(), driverKeys = new Set(['KeyW', 'KeyS', 'KeyA', 'KeyD', 'KeyR', 'ShiftLeft', 'ShiftRight']);
  const commands = new Float64Array(5);
  let lightMode = () => 'auto';
  const cameraPane = mountSceneCamera(canvas, camera, {world: {label: worldLabel, views}, signal, redraw});

  const environment = placement && (await import('./catalog-view.mjs')).displaySettings(scene,placement,surface,signal);
  const hud = placement && (await import('./session-hud.mjs')).sessionHud({
    canvas,signal,camera:cameraPane,gl:renderer.getContext(),redraw,placement,environment
  });

  function stepActors(now) {
    if (!actors?.count) return;
    elapsed = Math.min(.15, elapsed + (now - (last ?? now)) / 1000);
    last = now;
    commands.set([
      Number(keys.has('KeyW')), Number(keys.has('KeyS')), Number(keys.has('KeyD')) - Number(keys.has('KeyA')),
      Number(keys.has('ShiftLeft') || keys.has('ShiftRight')), Number(reverse),
    ]);
    while (elapsed >= .02) {
      actors.step(.02, commands);
      time += .02;
      elapsed -= .02;
    }
    actors.update(lightMode(), false);
    redraw();
  }

  function draw(now) {
    frame = undefined;
    const capture = hud?.begin();
    stepActors(now);
    capture?.mark('simulation and inputs');
    const {clientWidth: width, clientHeight: height} = canvas;
    if (!width || !height) {
      capture?.end(Number(canvas.dataset.time ?? 0));
      return;
    }
    const ratio = environment?.ratio() ?? Math.min(devicePixelRatio,2);
    if (environment?.animate(now,canvas.dataset.session)) redraw();
    if (canvas.width !== Math.floor(width * ratio) || canvas.height !== Math.floor(height * ratio)) {
      renderer.setPixelRatio(ratio);
      renderer.setSize(width, height, false);
    }
    camera.aspect = width / height;
    camera.updateProjectionMatrix();
    const hidden = cameraPane.draw();
    if (hidden) hidden.visible = false;
    capture?.mark('camera and sky');
    if (surface && !viewport?.selected) {
      surface.draw(camera, Number(canvas.dataset.time ?? now * .001));
      capture?.mark('water captures');
      if (!canvas.dataset.session) redraw();
    }
    if (viewport?.selected) {
      viewport.draw(scene, camera, lighting);
      if (!viewport.presented) redraw();
    }
    if (!viewport?.presented) renderer.render(scene, camera);
    capture?.mark('render');
    if (hidden) hidden.visible = true;
    if (hud) {
      const elapsed = Number(canvas.dataset.time ?? 0);
      hud.draw(now,elapsed);
      capture?.mark('HUD');
      capture?.end(elapsed);
      if (capture) redraw();
    }
    canvas.dataset.ready = 'true';
  }

  drawFrame = guardedFrame(draw);
  function redraw() {
    if (drawFrame) frame ??= requestAnimationFrame(drawFrame);
  }

  reset.addEventListener('click', cameraPane.reset, {signal});
  addEventListener('keydown', event => {
    if (!actors?.controlled || !driverKeys.has(event.code) ||
        event.target.closest?.('dialog, input, select, textarea, [contenteditable]')) return;
    if (event.code === 'KeyR' && !event.repeat) reverse = !reverse;
    keys.add(event.code);
  }, {signal});
  addEventListener('keyup', event => keys.delete(event.code), {signal});
  addEventListener('blur', () => keys.clear(), {signal});

  const add = placement || document.body.hasAttribute('data-core-only') ? undefined : {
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
          focus() { reverse = false; },
        });
        scene.add(new T.HemisphereLight(0xf0f4ff, 0x747160, 2.1));
        lightMode = mountLightsMenu(document.querySelector('.camera'));
        document.getElementById('cameraHelp').textContent = 'W/S drive · A/D steer · R reverse · Drag to orbit';
      }
      return actors.spawn(choice);
    },
  };

  function focusWorld() {
    actors?.deselect();
  }
  const entries = [{label: worldLabel, focus: focusWorld, camera: placement, properties: [
    {label: 'Entities', read: () => placement?.entity ? 1 : actors?.count ?? 0}
  ]}];
  if (placement?.entity) entries.push({
    label: placement.entity.name, depth: 1, camera: placement, properties: [
      {label: 'Spawn point', read: () => placement.point.label},
      {label: 'System', read: () => placement.systemStatus},
    ],
  });
  if (grid) entries.push(
    {label: "Ground grid", camera: placement, depth: 1, focus: () => { focusWorld(); cameraPane.resetWorld(); }, properties: [
      {label: "Grid spacing (m)", read: () => spacing, range: {min: 1, max: 8, step: 1},
        write: value => { sizeGrid(value); redraw(); }},
    ]},
  );
  mountModelExplorer(document.querySelector("main"), entries, {open: !placement, add, camera: cameraPane});
  if (placement) cameraPane.select(placement.entity?.name ?? worldLabel, placement);

  if (placement?.wardrobe && document.body.hasAttribute('data-actor-studio')) {
    const button = Object.assign(document.createElement('button'), {type:'button', textContent:'Edit character'});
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

  if (placement?.entity && document.body.hasAttribute('data-sessions')) {
    import('./placement-session.mjs').then(m => m.openSession(placement,canvas,signal,redraw,hud))
      .catch(error => {
        if (signal.aborted) return;
        canvas.dataset.session = 'failed';
        placement.systemStatus = error.message;
        document.getElementById('cameraHelp').textContent = error.message;
      });
  }

  const observer = new ResizeObserver(redraw);
  observer.observe(canvas);
  addEventListener('pagehide', event => {
    if (event.persisted) return;
    lifetime.abort();
    observer.disconnect();
    if (frame !== undefined) cancelAnimationFrame(frame);
    grid?.dispose();
    renderer.dispose();
  }, {signal});
  redraw();
}
