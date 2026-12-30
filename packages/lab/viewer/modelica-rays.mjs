import {RayBuffer,graphicsProfile} from './gui-actions.mjs';
import {displayPass} from './modelica-textures.mjs';
import {requestAdapter} from './frame-queue.mjs';
import {flightDraws} from './match-particles.mjs';
import {writeSurface, earthBindings, loadEarthShader} from './modelica-earth.mjs';
import {clampLayerOffset, layerStride, rayTextures} from './modelica-ray-textures.mjs';
import {createRayGeometryBuffers, createRayScene, rayObjectFrame, raySections, rayTriangleHierarchy, triangleWidth} from './modelica-ray-scene.mjs';
import {labRuntime} from './modelica-gltf.mjs';
import {rayWaterBindings} from './modelica-ray-water.mjs';
import {waterRelease} from './modelica-wave-field.mjs';
import {modelicaSpray} from './modelica-spray.mjs';

const objectWidth = 48;
const neutralInstanceTint = [1, 1, 1];

function createRayObjectBuffer() {
  let packed = new Float32Array(0);
  return (objects, {tree, order, matrices, sections}) => {
    if (packed.length !== objects.length * objectWidth) packed = new Float32Array(objects.length * objectWidth);
    for (let i = 0; i < objects.length; i++) {
      const index = sections ? i : order[i];
      const object = objects[index];
      const {chunk, printLayer, printRegion, instanceTint = neutralInstanceTint} = object;
      const at = i * objectWidth, src = index * 32;
      const node = chunk.nodeOffset / 8, triangle = chunk.triangleOffset / triangleWidth;
      for (let j=0; j<32; j++) packed[at+j] = matrices[src+j];
      writeSurface(packed,at+44,object.surface);
      packed[at + 32] = node;
      packed[at + 33] = triangle;
      packed[at + 34] = chunk.hierarchy.nodes.length / 8;
      packed[at + 35] = printLayer;
      if (printRegion) packed.set(printRegion, at + 36);
      packed.set(instanceTint, at + 40);
    }
    return sections ? tree.arrange(packed, sections) : packed;
  };
}

function sceneHierarchy(RayHierarchy, canvas) {
  let hierarchy, layout, sections, refits = 0;
  return (objects,camera,eye) => {
    const {rows,bounds,matrices,sampling,coverage} = rayObjectFrame(RayHierarchy,objects,camera,eye,canvas.width,canvas.height);
    // A changed roster needs new leaf indices. Periodically regroup moving
    // objects so their bounds can rejoin nearby static geometry.
    const rebuild = layout?.length !== objects.length || refits >= 120 ||
      objects.some(({mesh, chunk}, index) => mesh !== layout[index].mesh || chunk !== layout[index].chunk);
    if (eye && (rebuild || objects.some(({chunk}) => chunk.changed))) sections = raySections(objects);
    const boxes = sections ? RayHierarchy.section_bounds(rows, sections) : bounds;
    if (rebuild) {
      hierarchy?.tree.free();
      hierarchy = rayTriangleHierarchy(RayHierarchy, boxes, 1, eye?.toArray());
      layout = objects;
      refits = 0;
    } else {
      hierarchy.nodes = hierarchy.tree.refit(boxes);
      refits++;
    }
    return {tree:hierarchy.tree,nodes:hierarchy.nodes,order:hierarchy.order,matrices,sections,sampling,coverage};
  };
}

export async function createModelicaRayViewport(canvas, signal, {ocean = true} = {}) {
  const [adapter, triangles, atmosphere, {RayHierarchy, rayDaylight}] = await Promise.all([
    requestAdapter(),
    loadEarthShader(signal, ['ray-triangle','EarthRay']),
    loadEarthShader(signal),
    labRuntime(),
  ]);
  if (!adapter) throw new Error('Ray tracing needs WebGPU and the Modelica ray shader.');
  const device = await adapter.requestDevice();
  if (signal.aborted) {
    device.destroy();
    signal.throwIfAborted();
  }
  signal.addEventListener('abort', () => device.destroy(), {once: true});
  const format = navigator.gpu.getPreferredCanvasFormat(), context = canvas.getContext('webgpu');
  context.configure({device, format, alphaMode: 'premultiplied', usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.COPY_SRC});
  const release = await waterRelease(device, signal);
  const module = device.createShaderModule({
    label: 'Modelica Ocean ray tracing', code: triangles + release.source + atmosphere,
  });
  const rayCoverageTile = RayHierarchy.coverage_tile();
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'pixel', constants: {layerStride,clampLayerOffset,rayCoverageTile}, targets: [{format}]},
    depthStencil: {format:'depth32float',depthWriteEnabled:true,depthCompare:'always'},
  });
  const frame = new Float32Array(52);
  const uniform = device.createBuffer({size: frame.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const buffers = [uniform, null, null, null, null, null, null];
  const textures = rayTextures(device);
  const skyBindings = await earthBindings(device,pipeline,signal);
  const waterBindings = await rayWaterBindings(device, pipeline, release);
  const [spray,effects] = await Promise.all([
    ocean && modelicaSpray(device, format, 1, atmosphere, release, signal),
    flightDraws(device, format, 1, signal),
  ]);
  const sprayMeshes = spray ? [] : null;
  let depth;
  function frameDepth(heat) {
    if (depth?.width !== canvas.width || depth?.height !== canvas.height) {
      depth?.destroy();
      depth = device.createTexture({size:[canvas.width,canvas.height], format:'depth32float',
        usage:GPUTextureUsage.RENDER_ATTACHMENT});
    }
    return {view:depth.createView(),depthLoadOp:'clear',depthClearValue:0,depthStoreOp:heat?'store':'discard'};
  }
  const storageLimit = Math.min(device.limits.maxStorageBufferBindingSize, device.limits.maxBufferSize);
  // Buffers grow by powers of two. Use the largest size that can still be bound.
  const triangleLimit = Math.floor(2 ** Math.floor(Math.log2(storageLimit)) /
    (triangleWidth * Float32Array.BYTES_PER_ELEMENT));
  const sceneCache = createRayScene(RayHierarchy, triangleLimit, textures.layer,
    Math.min(600000, Math.floor(.65 * triangleLimit)), ocean ? 8 : 4, ocean ? 0 : 256);
  let bindings, presented = false, pending = 0;
  function update(bufferIndex, values) {
    const minimum = bufferIndex === 6 ? objectWidth : bufferIndex === 2 ? triangleWidth : 8;
    const size = Math.max(minimum * Float32Array.BYTES_PER_ELEMENT, values.byteLength);
    if (!(buffers[bufferIndex]?.size >= size)) {
      buffers[bufferIndex]?.destroy();
      buffers[bufferIndex] = device.createBuffer({size: 2 ** Math.ceil(Math.log2(size)),
        usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
      bindings = undefined;
    }
    if (values.length) write(bufferIndex, 0, values);
  }
  function write(bufferIndex, offset, values) {
    device.queue.writeBuffer(buffers[bufferIndex], offset * Float32Array.BYTES_PER_ELEMENT, values);
  }
  const uploadGeometry = createRayGeometryBuffers(update, write);
  const buildHierarchy = sceneHierarchy(RayHierarchy, canvas);
  const packedObjects = createRayObjectBuffer();
  const ready = () => pending < 2;
  return {
    displays: {...await displayPass(device,signal,textures.displayTarget),ready},
    lost: device.lost,
    get presented() { return presented; },
    resizePixels(width, height, quality) {
      const {columns:w,rows:h} = RayBuffer({width,height,deviceRatio:devicePixelRatio,
        preset:graphicsProfile(quality).traceScale,limit:device.limits.maxTextureDimension2D});
      if (canvas.width !== w || canvas.height !== h) {
        canvas.width = w;
        canvas.height = h;
      }
    },
    render(scene, camera, oceanFrame = {}) {
      if (!ready()) return false;
      const {sun, tide = 0, simulationTime = 0, water} = oceanFrame;
      camera.updateMatrixWorld();
      const {objects: capture, count} = sceneCache.capture(scene, camera, sprayMeshes);
      uploadGeometry(capture);
      const top = buildHierarchy(capture, camera, ocean ? null : camera.position);
      update(3, top.nodes);
      update(6, packedObjects(capture, top));
      update(9, top.coverage);
      frame[36] = count;
      frame[38] = top.nodes.length / 8;
      bindings ??= device.createBindGroup({layout: pipeline.getBindGroupLayout(0),
        entries: [...[0, 1, 2, 3, 6, 9].map(binding => ({binding, resource: {buffer: buffers[binding]}})),
          ...textures.bindings]});
      frame.set(camera.matrixWorld.elements, 0);
      frame.set(camera.projectionMatrixInverse.elements, 16);
      if (sun) sun.toArray(frame, 32);
      frame[35] = tide;
      frame[37] = simulationTime;
      frame[39] = camera.far;
      frame[40] = water?.wind ?? oceanFrame.waves?.wind ?? 0;
      frame[41] = Number(water?.reflections ?? true);
      frame[42] = camera.near;
      frame[43] = Number(!ocean);
      frame.set(top.sampling, 44);
      frame.set(rayDaylight(sun?.z ?? 0, Boolean(sun && (oceanFrame.sunLight || oceanFrame.earth)),
        Boolean(oceanFrame.clouds?.storm)), 48);
      device.queue.writeBuffer(uniform, 0, frame);
      const encoder = device.createCommandEncoder();
      const waterGroup = waterBindings(encoder, camera.position, oceanFrame);
      const texture=context.getCurrentTexture(), view=texture.createView();
      const heat=effects?.prepare(scene,camera), depth=frameDepth(heat);
      const skyGroup = skyBindings(encoder,scene,camera,oceanFrame,canvas.width,canvas.height);
      const pass = encoder.beginRenderPass({depthStencilAttachment:depth,colorAttachments: [{
        view, loadOp: 'clear', storeOp: 'store',
      }]});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindings);
      pass.setBindGroup(1, waterGroup);
      pass.setBindGroup(2, skyGroup);
      pass.draw(3);
      if (spray) spray.draw(pass, camera, sprayMeshes, canvas.height, oceanFrame);
      effects?.draw(pass);
      pass.end();
      if(heat)effects.refract(encoder,texture,view,depth.view);
      device.queue.submit([encoder.finish()]);
      pending++;
      device.queue.onSubmittedWorkDone().then(() => {
        if (!signal.aborted) canvas.dataset.simulationTime = String(simulationTime);
      }, () => {
        // The viewport's device-loss handler owns this failure.
      }).finally(() => { pending--; });
      presented = true;
    },
  };
}
