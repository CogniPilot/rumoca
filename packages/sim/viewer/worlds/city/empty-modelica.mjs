import {ground} from '../../ground-buffers.mjs';
import {frameMeter, localTimeline} from '../../world-hud.mjs';
import {renderPrefix, renderedEntity, renderedLayout} from '../../render-system.mjs';
import {meshParts, readModelicaGlb} from '../../modelica-gltf.mjs';
import {openModelicaViewport} from '../../modelica-viewport.mjs';
import {modelAssetUrl, modelMetadata} from '../../worlds.mjs';
import {mountHud} from './hud.mjs';
import {openRuntime} from './runtime.mjs';
import {guardedFrame, showPageError} from '../../frame-errors.mjs';

const $ = id => document.getElementById(id);
const step = .02;
const bindings = ['drive', 'brake', 'steering', 'boost', 'reverseRequest'];

async function fetchAsset(address, read) {
  const response = await fetch(address);
  if (!response.ok) throw new Error('Could not load ' + new URL(address).pathname);
  return response[read]();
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
  const beginTiming = localTimeline(hud,name);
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
  const measure = frameMeter();
  let previous = performance.now(), owed = 0;
  function draw(now) {
    if (hud.signal.aborted) return;
    const timing = beginTiming();
    owed = hud.paused ? 0 : Math.min(.10, owed + (now - previous) / 1000);
    previous = now;
    if (owed >= step) session.write_bound(write, commands());
    while (owed >= step) {
      session.step(step);
      owed -= step;
    }
    const values = session.read_bound(read);
    const inlineMs = timing && performance.now()-timing.startMs;
    timing?.mark('simulation and inputs');
    const root = renderedEntity(layout, values, 0);
    const rows = [root, ...root.links].map(({r, q}) => [...r, ...q]);
    const rendered = viewport.draw(rows[0], root.meshId === 1 ? rows : [], view);
    readout.textContent = (values[layout.names.length] * 3.6).toFixed(1) + ' km/h';
    measure(now, session.time(), rendered);
    document.body.dataset.renderer = 'modelica-webgpu';
    $('startupScreen').hidden = true;
    timing?.mark('scene');
    timing?.end(session.time(),inlineMs);
    requestAnimationFrame(next);
  }
  const next = guardedFrame(draw);
  draw(previous);
}

function fail(error) {
  showPageError(error, {title: 'Unable to start Modelica'});
}

run().catch(fail);
