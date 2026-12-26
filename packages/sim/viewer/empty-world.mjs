import * as T from './vendor/three.module.mjs';
import {mountModelExplorer} from './model-explorer.mjs';
import {emptyWorldCameraViews, mountSceneCamera} from './scene-camera.mjs';
import {guardedFrame} from './frame-errors.mjs';

// A software renderer drops a line that has an end behind the camera, as every
// line across the whole ground has. In pieces, only those by the camera go.
function splitLines(geometry, pieces) {
  for (const [name, {array}] of Object.entries(geometry.attributes)) {
    const split = new Float32Array(array.length * pieces);
    for (let i = 0; i < split.length; i++) {
      const line = Math.floor(i / (6 * pieces)) * 6, end = Math.floor(i / 3) % (2 * pieces);
      const along = Math.ceil(end / 2) / pieces, axis = i % 3;
      split[i] = array[line + axis] * (1 - along) + array[line + 3 + axis] * along;
    }
    geometry.setAttribute(name, new T.BufferAttribute(split, 3));
  }
}

export async function openEmptyWorld(canvas, reset) {
  const views = await emptyWorldCameraViews();
  const renderer = new T.WebGLRenderer({canvas, antialias: true});
  const scene = new T.Scene();
  scene.background = new T.Color(0x667d84);
  scene.fog = new T.Fog(scene.background, 35, 260);
  const ground = new T.Mesh(new T.PlaneGeometry(1024, 1024), new T.MeshBasicMaterial({color: 0x2d4347}));
  ground.rotation.x = -Math.PI / 2;
  ground.position.y = -.015;
  scene.add(ground);
  let grid;
  let spacing = 1;
  function sizeGrid(value) {
    if (grid) { scene.remove(grid); grid.dispose(); }
    spacing = value;
    const divisions = 2 * Math.floor(256 / spacing);
    grid = new T.GridHelper(spacing * divisions, divisions, 0x8bb9b5, 0x445d60);
    splitLines(grid.geometry, 64);
    scene.add(grid);
  }
  sizeGrid(spacing);

  const camera = new T.PerspectiveCamera(48, 1, .05, 700);
  const lifetime = new AbortController();
  const {signal} = lifetime;
  let frame, actors, last, elapsed = 0, time = 0, reverse = false;
  const keys = new Set(), driverKeys = new Set(['KeyW', 'KeyS', 'KeyA', 'KeyD', 'KeyR', 'ShiftLeft', 'ShiftRight']);
  const commands = new Float64Array(5);
  let lightMode = () => 'auto';
  const cameraPane = mountSceneCamera(canvas, camera, {world: {label: 'Empty World', views}, signal, redraw});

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
    stepActors(now);
    const {clientWidth: width, clientHeight: height} = canvas;
    if (!width || !height) return;
    const ratio = Math.min(devicePixelRatio, 2);
    if (canvas.width !== Math.floor(width * ratio) || canvas.height !== Math.floor(height * ratio)) {
      renderer.setPixelRatio(ratio);
      renderer.setSize(width, height, false);
    }
    camera.aspect = width / height;
    camera.updateProjectionMatrix();
    cameraPane.draw();
    renderer.render(scene, camera);
    canvas.dataset.ready = 'true';
  }

  const drawFrame = guardedFrame(draw);
  function redraw() {
    frame ??= requestAnimationFrame(drawFrame);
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

  const add = document.body.hasAttribute('data-core-only') ? undefined : {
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
  mountModelExplorer(document.querySelector("main"), [
    {label: "Empty World", focus: focusWorld, properties: [{label: "Entities", read: () => actors?.count ?? 0}]},
    {label: "Ground grid", depth: 1, focus: () => { focusWorld(); cameraPane.resetWorld(); }, properties: [
      {label: "Grid spacing (m)", read: () => spacing, range: {min: 1, max: 8, step: 1},
        write: value => { sizeGrid(value); redraw(); }},
    ]},
  ], {open: true, add, camera: cameraPane});

  const observer = new ResizeObserver(redraw);
  observer.observe(canvas);
  addEventListener('pagehide', event => {
    if (event.persisted) return;
    lifetime.abort();
    observer.disconnect();
    if (frame !== undefined) cancelAnimationFrame(frame);
    grid.dispose();
    ground.geometry.dispose();
    ground.material.dispose();
    renderer.dispose();
  }, {signal});
  redraw();
}
