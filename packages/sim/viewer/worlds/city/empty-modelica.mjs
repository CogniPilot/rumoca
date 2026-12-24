import {renderPrefix, renderedEntity, renderedLayout} from '../../render-system.mjs';
import {meshParts, readModelicaGlb} from '../../modelica-gltf.mjs';
import {openModelicaViewport} from '../../modelica-viewport.mjs';
import {modelAssetUrl, modelMetadata} from '../../worlds.mjs';
import {mountHud} from './hud.mjs';
import {openRuntime} from './runtime.mjs';

const $ = id => document.getElementById(id);
const step = .02;
const identity = [0, 0, 0, 1, 0, 0, 0];
const bindings = ['drive', 'brake', 'steering', 'boost', 'reverseRequest'];

async function fetchAsset(address, read) {
  const response = await fetch(address);
  if (!response.ok) throw new Error('Could not load ' + new URL(address).pathname);
  return response[read]();
}

function ground({size, color, grid}) {
  function mesh(color, positions, triangles) {
    const normal = new Float32Array(positions.length);
    for (let i = 2; i < normal.length; i += 3) normal[i] = 1;
    return {slot: -1, local: identity, parent: identity, normal,
      color: [...color.slice(1).match(/../g).map(hex => (parseInt(hex, 16) / 255) ** 2.2), 1],
      position: new Float32Array(positions), triangle: new Uint32Array(triangles)};
  }
  const r = size / 2, z = -.012;
  const parts = [mesh(color, [-r, -r, z, r, -r, z, r, r, z, -r, r, z], [0, 1, 2, 0, 2, 3])];
  if (grid?.size > 0 && grid.spacing > 0) {
    const radius = grid.size / 2, lines = Math.min(500, Math.floor(radius / grid.spacing));
    const position = [], triangle = [];
    function line(a, b, c, d) {
      const index = position.length / 3, top = z + .001;
      position.push(a, b, top, c, b, top, c, d, top, a, d, top);
      triangle.push(index, index + 1, index + 2, index, index + 2, index + 3);
    }
    for (let i = -lines; i <= lines; i++) {
      const p = i * grid.spacing, width = .012;
      line(-radius, p - width, radius, p + width);
      line(p - width, -radius, p + width, radius);
    }
    parts.push(mesh(grid.color, position, triangle));
  }
  return parts;
}

function driver(signal) {
  const held = new Set();
  let reverse = false;
  addEventListener('keydown', event => {
    if (event.defaultPrevented || event.target.closest?.('dialog, input, select, textarea, [contenteditable]')) return;
    if (event.code === 'KeyR' && !event.repeat) reverse = !reverse;
    held.add(event.code);
    if (event.code.startsWith('Arrow')) event.preventDefault();
  }, {signal});
  addEventListener('keyup', event => held.delete(event.code), {signal});
  addEventListener('blur', () => held.clear(), {signal});
  const pressed = (...codes) => Number(codes.some(code => held.has(code)));
  return () => Float64Array.of(pressed('KeyW', 'ArrowUp'), pressed('KeyS', 'ArrowDown'),
    pressed('KeyD', 'ArrowRight') - pressed('KeyA', 'ArrowLeft'), pressed('ShiftLeft', 'ShiftRight'), Number(reverse));
}

function orbit(canvas, signal) {
  const view = new Float32Array([3.42, .35, 9.5]);
  let pointer;
  canvas.addEventListener('pointerdown', event => {
    if (event.button !== 0) return;
    canvas.setPointerCapture(event.pointerId);
    pointer = event.pointerId;
  }, {signal});
  canvas.addEventListener('pointermove', event => {
    if (pointer !== event.pointerId) return;
    view[0] -= event.movementX * .006;
    view[1] = Math.max(.05, Math.min(1.5, view[1] + event.movementY * .006));
  }, {signal});
  canvas.addEventListener('lostpointercapture', () => { pointer = undefined; }, {signal});
  canvas.addEventListener('wheel', event => {
    event.preventDefault();
    view[2] = Math.max(3, Math.min(24, view[2] * Math.exp(event.deltaY * .001)));
  }, {signal, passive: false});
  return view;
}

async function run() {
  const entity = 'Entities.Defender110.Plant';
  const metadata = modelMetadata(entity);
  const [{session, index}, {name, visualization}, world, shader] = await Promise.all([
    openRuntime('empty', {'system.meshId': 1}), metadata,
    fetchAsset(modelAssetUrl('Worlds.Empty.World', 'manifest.json'), 'json'),
    fetchAsset(new URL('../../assets/modelica-render/viewport-vertex.wgsl', import.meta.url), 'text'),
  ]);
  const hud = mountHud('defender', name);
  const canvas = $('view');
  const readout = $('readout');
  const layout = renderedLayout(index.variables, renderPrefix(index.variables));
  if (layout.count !== 1) throw new Error('The Empty World viewport needs one vehicle.');
  const read = session.bind_outputs(JSON.stringify([...layout.names, 'speed']));
  const write = session.bind_inputs(JSON.stringify(bindings));
  const binary = await fetchAsset(modelAssetUrl(entity, visualization.glb), 'arrayBuffer');
  const parts = meshParts(readModelicaGlb(binary), visualization);
  for (const part of parts) part.scale = layout.entities[0].scale;
  const viewport = await openModelicaViewport(canvas, shader, [...ground(world.ground), ...parts], hud.signal);
  viewport.lost.then(({reason, message}) => {
    if (reason !== 'destroyed' && !hud.signal.aborted) fail(new Error(message || 'The WebGPU device was lost.'));
  });
  $('vehicleControls').append($('rendererControl'));
  $('rendererControl').hidden = false;
  $('sceneRenderer').value = 'modelica';
  const view = orbit(canvas, hud.signal);
  const commands = driver(hud.signal);
  let previous = performance.now(), owed = 0, frames = 0, simulated = 0, since = previous;
  function draw(now) {
    if (hud.signal.aborted) return;
    owed = hud.paused ? 0 : Math.min(.10, owed + (now - previous) / 1000);
    previous = now;
    if (owed >= step) session.write_bound(write, commands());
    while (owed >= step) {
      session.step(step);
      owed -= step;
      simulated += step;
    }
    const values = session.read_bound(read);
    const root = renderedEntity(layout, values, 0);
    const rows = [root, ...root.links].map(({r, q}) => [...r, ...q]);
    viewport.draw(rows[0], root.meshId === 1 ? rows : [], view);
    readout.textContent = (values[layout.names.length] * 3.6).toFixed(1) + ' km/h';
    frames++;
    if (now - since > 500) {
      const elapsed = (now - since) / 1000;
      $('runStats').textContent = (frames / elapsed).toFixed(0) + ' FPS · ' +
        (simulated / elapsed).toFixed(2) + '× real time';
      since = now;
      frames = simulated = 0;
    }
    document.body.dataset.renderer = 'modelica-webgpu';
    $('startupScreen').hidden = true;
    requestAnimationFrame(time => { try { draw(time); } catch (error) { fail(error); } });
  }
  draw(previous);
}

function fail(error) {
  $('startupTitle').textContent = 'Unable to start Modelica';
  $('startupStatus').textContent = error.message;
  $('startupProgress').hidden = true;
  $('startupScreen').hidden = false;
  $('startupRetry').hidden = false;
  $('startupRetry').onclick = () => location.reload();
  console.error(error);
}

run().catch(fail);
