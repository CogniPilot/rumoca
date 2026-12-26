import {east, north, earthRadius, enuDirectionToEcef, eyeToPlanet, planetOrigin, planetTangent, polarRatio} from './planet-camera.mjs';
import {planetRenderPass} from './planet-render-pass.mjs';
import {oceanVaporTexture} from './modelica-sky.mjs';

const cloudBase = 2000, cloudTop = 2820, atmosphereTop = 85000;
const shell = height => (1 + height / earthRadius) ** 2 - 1;

async function resource(path, signal) {
  const response = await fetch(new URL(path, import.meta.url), {signal});
  if (!response.ok) throw new Error('Earth viewport resource unavailable: ' + path);
  return response;
}

async function loadPlanetShader(name, prefix, signal) {
  const response = await resource('./assets/modelica-render/planet-' + name + '.wgsl', signal);
  return (await response.text()).replace(/\brumoca_/g, prefix + '_');
}

async function planetTexture(device, source, format, signal) {
  const response = await resource('./assets/planet/' + source, signal);
  const image = await createImageBitmap(await response.blob());
  try {
    const size = [image.width, image.height];
    const texture = device.createTexture({size, format,
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST | GPUTextureUsage.RENDER_ATTACHMENT});
    device.queue.copyExternalImageToTexture({source: image}, {texture}, size);
    return texture.createView();
  } finally {
    image.close();
  }
}

async function planetPipeline(canvas, signal) {
  if (!navigator.gpu) throw new Error('Orbit zoom requires WebGPU.');
  const [adapter, ray, air] = await Promise.all([
    navigator.gpu.requestAdapter({powerPreference: 'high-performance'}),
    loadPlanetShader('ray', 'intervals', signal),
    loadPlanetShader('air', 'air', signal),
  ]);
  if (!adapter) throw new Error('No WebGPU adapter for the Earth viewport.');
  signal.throwIfAborted();
  const device = await adapter.requestDevice();
  try {
    const context = canvas.getContext('webgpu');
    if (!context) throw new Error('The Earth viewport could not create a WebGPU canvas.');
    const format = navigator.gpu.getPreferredCanvasFormat();
    context.configure({device, format, alphaMode: 'opaque'});
    const module = device.createShaderModule({label: 'Modelica planetary atmosphere', code: ray + air + planetRenderPass});
    const [pipeline, surface, satelliteCloud] = await Promise.all([
      device.createRenderPipelineAsync({layout: 'auto',
        vertex: {module, entryPoint: 'vertex'}, fragment: {module, entryPoint: 'fragment', targets: [{format}]},
        primitive: {topology: 'triangle-list'}}),
      planetTexture(device, 'earth-july.webp', 'rgba8unorm-srgb', signal),
      planetTexture(device, 'clouds.webp', 'rgba8unorm', signal),
    ]);
    signal.throwIfAborted();
    return {device, context, pipeline, surface, satelliteCloud};
  } catch (error) {
    device.destroy();
    throw error;
  }
}

export function mountPlanetViewport(canvas, signal) {
  const defaultClouds = new URLSearchParams(window.location.search).get('clouds') !== 'off';
  const credit = document.createElement('small');
  credit.className = 'planet-credit';
  credit.textContent = 'Surface and cloud imagery · NASA';
  credit.hidden = true;
  const status = document.createElement('output');
  status.className = 'hud-panel renderer-status';
  status.setAttribute('role', 'status');
  status.hidden = true;
  canvas.after(credit, status);
  let state, loading, error;
  const data = new Float32Array(44);
  signal.addEventListener('abort', () => {
    state?.device.destroy();
    credit.remove();
    status.remove();
  }, {once: true});

  function prepare() {
    if (loading) return;
    loading = planetPipeline(canvas, signal).then(({device, context, pipeline, surface, satelliteCloud}) => {
      const uniforms = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
      const surfaceSampler = device.createSampler({addressModeU: 'repeat', magFilter: 'linear', minFilter: 'linear'});
      const vaporSampler = device.createSampler({addressModeU: 'repeat', addressModeV: 'repeat', addressModeW: 'repeat', magFilter: 'linear', minFilter: 'linear'});
      state = {device, context, pipeline, uniforms, surface, satelliteCloud, surfaceSampler, vaporSampler,
        vaporView: oceanVaporTexture(device)};
      device.lost.then(details => {
        state = null;
        if (!signal.aborted) error = details.message || 'WebGPU device lost.';
      });
    }).catch(cause => {
      if (signal.aborted) return;
      console.error('Earth viewport:', cause);
      error = cause.message;
    });
  }

  function visible(selected, blend) {
    canvas.hidden = !selected || !state || blend <= 0;
    credit.hidden = canvas.hidden;
    status.hidden = !selected || !error;
    if (error) status.textContent = error;
    canvas.style.opacity = String(blend);
    credit.style.opacity = String(blend);
  }

  function draw(camera, sun, cloud) {
    const {device, context, pipeline, uniforms, vaporView} = state;
    const scale = Math.min(devicePixelRatio, 1, 1600 / canvas.clientWidth);
    const width = Math.max(1, Math.round(canvas.clientWidth * scale));
    const height = Math.max(1, Math.round(canvas.clientHeight * scale));
    if (canvas.width !== width) canvas.width = width;
    if (canvas.height !== height) canvas.height = height;
    camera.updateMatrixWorld();
    const m = camera.matrixWorld.elements;
    const {eye, squaredOffset} = eyeToPlanet(...camera.position.toArray());
    const directions = [enuDirectionToEcef(m[0], m[1], m[2]), enuDirectionToEcef(m[4], m[5], m[6]),
      enuDirectionToEcef(-m[8], -m[9], -m[10])];
    const tangent = planetTangent(camera.fov, camera.position.length());
    const right = directions[0].map(value => value * tangent * width / height);
    const vertical = directions[1].map(value => value * tangent);
    const forecast = cloud.forecast;
    const attribution = forecast ? 'Surface · NASA   |   Clouds · NOAA GFS' : 'Surface and cloud imagery · NASA';
    if (credit.textContent !== attribution) credit.textContent = attribution;
    data.set([...eye, squaredOffset, ...right, 0, ...vertical, 0, ...directions[2], 0,
      ...enuDirectionToEcef(sun.x, sun.y, sun.z), earthRadius, polarRatio, shell(atmosphereTop), shell(cloudBase), shell(cloudTop),
      ...planetOrigin, 0, ...east, cloudBase, ...north, cloudTop,
      cloud.travel.x * .001, cloud.travel.y * .001, Number(cloud.storm), 2 * tangent / height,
      Number(cloud.visible ?? defaultClouds), Number(Boolean(forecast)), forecast ? .72 : 1, cloud.low ?? -1]);
    device.queue.writeBuffer(uniforms, 0, data);
    const vapor = vaporView(cloud.volume);
    if (state.forecast !== forecast) {
      state.forecastTexture?.destroy();
      state.forecastTexture = undefined;
      state.activeCloud = state.satelliteCloud;
      state.forecast = forecast;
      if (forecast) {
        const size = [forecast.width, forecast.height];
        const texture = device.createTexture({size, format: 'r8unorm',
          usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
        const coverage = Uint8Array.from(atob(forecast.cells), value => value.charCodeAt(0));
        device.queue.writeTexture({texture}, coverage, {bytesPerRow: forecast.width}, size);
        state.forecastTexture = texture;
        state.activeCloud = texture.createView();
      }
      state.bindings = undefined;
    }
    if (!state.bindings || state.vapor !== vapor) {
      state.vapor = vapor;
      state.bindings = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
        {binding: 0, resource: {buffer: uniforms}}, {binding: 1, resource: state.surface},
        {binding: 2, resource: vapor}, {binding: 3, resource: state.surfaceSampler}, {binding: 4, resource: state.vaporSampler},
        {binding: 5, resource: state.activeCloud ?? state.satelliteCloud},
      ]});
    }
    const commands = device.createCommandEncoder();
    const pass = commands.beginRenderPass({colorAttachments: [{
      view: context.getCurrentTexture().createView(), loadOp: 'clear', clearValue: [0, 0, 0, 1], storeOp: 'store',
    }]});
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, state.bindings);
    pass.draw(3);
    pass.end();
    device.queue.submit([commands.finish()]);
  }

  return {prepare, visible, draw, get ready() {return Boolean(state);}};
}
