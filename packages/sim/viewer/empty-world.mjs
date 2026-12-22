import * as T from './vendor/three.module.mjs';
import {mountModelExplorer} from './model-explorer.mjs';
import {trainingCameraDrag} from './training-camera.mjs';

const home = {distance: 33, inclination: Math.PI / 3, azimuth: -.64};

export function openEmptyWorld(canvas, reset) {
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
    scene.add(grid);
  }
  sizeGrid(spacing);

  const camera = new T.PerspectiveCamera(48, 1, .05, 700);
  const target = new T.Vector3(), offset = new T.Vector3(), right = new T.Vector3(), forward = new T.Vector3();
  const lifetime = new AbortController();
  const {signal} = lifetime;
  let {distance, inclination, azimuth} = home;
  let frame, actors, focused, last, elapsed = 0, time = 0, reverse = false;
  const keys = new Set(), driverKeys = new Set(['KeyW', 'KeyS', 'KeyA', 'KeyD', 'KeyR', 'ShiftLeft', 'ShiftRight']);
  const commands = new Float64Array(5);
  let lightMode = () => 'auto';

  function stepActors(now) {
    if (!actors?.count) return;
    elapsed = Math.min(.15, elapsed + (now - (last ?? now)) / 1000);
    last = now;
    commands.set([
      Number(keys.has('KeyW')), Number(keys.has('KeyS')), Number(keys.has('KeyD')) - Number(keys.has('KeyA')),
      Number(keys.has('ShiftLeft') || keys.has('ShiftRight')), Number(reverse),
    ]);
    const previous = focused?.position.clone();
    while (elapsed >= .02) {
      actors.step(.02, commands);
      time += .02;
      elapsed -= .02;
    }
    actors.update(lightMode(), false);
    if (previous) target.add(focused.position).sub(previous);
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
    offset.setFromSphericalCoords(distance, inclination, azimuth);
    camera.position.copy(target).add(offset);
    camera.lookAt(target);
    renderer.render(scene, camera);
    canvas.dataset.ready = 'true';
  }

  function redraw() {
    frame ??= requestAnimationFrame(draw);
  }

  function orbit(dx, dy) {
    azimuth -= dx * .008;
    inclination = T.MathUtils.clamp(inclination - dy * .008, .08, Math.PI / 2 - .035);
    redraw();
  }

  function pan(dx, dy) {
    const scale = 2 * distance * Math.tan(T.MathUtils.degToRad(camera.fov / 2)) / canvas.clientHeight;
    right.set(Math.cos(azimuth), 0, -Math.sin(azimuth));
    forward.set(Math.sin(azimuth), 0, Math.cos(azimuth));
    target.addScaledVector(right, -dx * scale).addScaledVector(forward, -dy * scale);
    target.clampScalar(-210, 210);
    redraw();
  }

  trainingCameraDrag(canvas, signal, {orbit, pan});
  canvas.addEventListener('wheel', event => {
    event.preventDefault();
    const pixels = event.deltaY * ([1, 16, canvas.clientHeight][event.deltaMode] ?? 1);
    distance = T.MathUtils.clamp(distance * Math.exp(pixels * .001), 2, 180);
    redraw();
  }, {passive: false, signal});
  canvas.addEventListener('keydown', event => {
    const dx = Number(event.key === 'ArrowRight') - Number(event.key === 'ArrowLeft');
    const dy = Number(event.key === 'ArrowDown') - Number(event.key === 'ArrowUp');
    if (!dx && !dy) return;
    event.preventDefault();
    (event.shiftKey ? pan : orbit)(dx * 20, dy * 20);
  }, {signal});
  function resetCamera() {
    ({distance, inclination, azimuth} = home);
    focused = undefined;
    actors?.deselect();
    target.set(0, 0, 0);
    redraw();
  }
  reset.addEventListener("click", resetCamera, {signal});
  addEventListener('keydown', event => {
    if (!focused || !driverKeys.has(event.code) ||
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
          focus(body) {
            focused = body;
            reverse = false;
            target.copy(body.position).add(new T.Vector3(0, .9, 0));
            distance = 11;
          },
        });
        scene.add(new T.HemisphereLight(0xf0f4ff, 0x747160, 2.1));
        lightMode = mountLightsMenu(document.querySelector('.camera'));
        document.getElementById('cameraHelp').textContent = 'W/S drive · A/D steer · R reverse · Drag to orbit';
      }
      return actors.spawn(choice);
    },
  };

  mountModelExplorer(document.querySelector("main"), [
    {label: "Empty World", focus: resetCamera, properties: [{label: "Entities", read: () => actors?.count ?? 0}]},
    {label: "Ground grid", depth: 1, focus: resetCamera, properties: [
      {label: "Grid spacing (m)", read: () => spacing, range: {min: 1, max: 8, step: 1},
        write: value => { sizeGrid(value); redraw(); }},
    ]},
  ], {open: true, add});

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
