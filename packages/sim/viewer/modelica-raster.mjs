// Three.js supplies asset objects and transforms. WebGPU owns the draw and
// Rumoca's generated Modelica function evaluates each shaded sample.
import {Frustum, Matrix3, Matrix4, SRGBColorSpace} from './vendor/three.module.mjs';

const raster = `
struct Frame {
    view_projection: mat4x4<f32>,
    up_and_tide: vec4<f32>,
    sun: vec3<f32>,
};
struct Object {
    world: mat4x4<f32>,
    normal_transform: mat3x3<f32>,
    tint: vec4<f32>,
    emission: f32,
    alpha_cutoff: f32,
};
@group(0) @binding(0) var<uniform> frame: Frame;
@group(0) @binding(1) var<storage, read> objects: array<Object>;
@group(1) @binding(0) var image: texture_2d<f32>;
@group(1) @binding(1) var image_sampler: sampler;

struct SurfaceVertex {
    @builtin(position) position: vec4<f32>,
    @location(0) normal: vec3<f32>,
    @location(1) uv: vec2<f32>,
    @location(2) height: f32,
    @location(3) @interpolate(flat) object_index: u32,
};

@vertex fn vertex(
    @location(0) position: vec3<f32>,
    @location(1) normal: vec3<f32>,
    @location(2) uv: vec2<f32>,
    @builtin(instance_index) object_index: u32,
) -> SurfaceVertex {
    let object = objects[object_index];
    let world_position = object.world * vec4<f32>(position, 1.0);
    var clip = frame.view_projection * world_position;
    clip.z = 0.5 * (clip.z + clip.w);
    return SurfaceVertex(clip, object.normal_transform * normal, uv, dot(world_position.xyz, frame.up_and_tide.xyz), object_index);
}

@fragment fn fragment(in: SurfaceVertex, @builtin(front_facing) front: bool) -> @location(0) vec4<f32> {
    let object = objects[in.object_index];
    let base = textureSample(image, image_sampler, in.uv) * object.tint;
    if (base.a < object.alpha_cutoff || in.height < frame.up_and_tide.w) { discard; }
    let normal = normalize(in.normal) * select(-1.0, 1.0, front);
    return vec4<f32>(rumoca_surface(base.rgb, dot(normal, frame.up_and_tide.xyz),
        dot(normal, normalize(frame.sun)), object.emission), base.a);
}`;

function upload(device, data, kind) {
  const buffer = device.createBuffer({size: data.byteLength, usage: kind | GPUBufferUsage.COPY_DST});
  device.queue.writeBuffer(buffer, 0, data);
  return buffer;
}

function meshBuffers(device, geometry) {
  const position = geometry.getAttribute('position');
  if (!geometry.getAttribute('normal')) geometry.computeVertexNormals();
  const normal = geometry.getAttribute('normal'), uv = geometry.getAttribute('uv');
  const vertices = new Float32Array(position.count * 8);
  for (let index = 0; index < position.count; index++) {
    const at = 8 * index;
    vertices[at] = position.getX(index);
    vertices[at + 1] = position.getY(index);
    vertices[at + 2] = position.getZ(index);
    vertices[at + 3] = normal.getX(index);
    vertices[at + 4] = normal.getY(index);
    vertices[at + 5] = normal.getZ(index);
    if (uv) {
      vertices[at + 6] = uv.getX(index);
      vertices[at + 7] = uv.getY(index);
    }
  }
  const vertex = upload(device, vertices, GPUBufferUsage.VERTEX);
  const source = geometry.getIndex();
  const index = source ? upload(device, Uint32Array.from(source.array), GPUBufferUsage.INDEX) : null;
  return {vertex, index, count: source?.count ?? position.count};
}

function colorTexture(device, map) {
  const image = map?.image;
  const external = image && !image.data && image.width && image.height;
  const width = external ? image.width : 1, height = external ? image.height : 1;
  const texture = device.createTexture({size: [width, height], format: 'rgba8unorm-srgb',
    usage: GPUTextureUsage.COPY_DST | GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.RENDER_ATTACHMENT});
  if (external) {
    device.queue.copyExternalImageToTexture({source: image, flipY: map.flipY}, {texture}, [width, height]);
  } else {
    device.queue.writeTexture({texture}, new Uint8Array([255, 255, 255, 255]), {bytesPerRow: 4}, [1, 1]);
  }
  return texture.createView();
}

// Storage-array stride of the WGSL Object, including the final alignment padding.
const objectFloats = 36;

function writeObject(object, material, data, at, normalTransform) {
  data.set(object.matrixWorld.elements, at);
  const normal = normalTransform.getNormalMatrix(object.matrixWorld).elements;
  for (let column = 0; column < 3; column++) {
    for (let row = 0; row < 3; row++) data[at + 16 + 4 * column + row] = normal[3 * column + row];
  }
  data[at + 28] = material.color?.r ?? 1;
  data[at + 29] = material.color?.g ?? 1;
  data[at + 30] = material.color?.b ?? 1;
  data[at + 31] = material.opacity ?? 1;
  const emissive = material.emissive;
  data[at + 32] = emissive ? (material.emissiveIntensity ?? 1) * Math.max(emissive.r, emissive.g, emissive.b) : 0;
  data[at + 33] = Math.max(material.alphaTest ?? 0, .005);
}

export async function createModelicaRaster(canvas, {overlay = false, up = [0, 1, 0], signal} = {}) {
  const shaderUrl = new URL('./assets/modelica-render/surface.wgsl', import.meta.url);
  const [adapter, response] = await Promise.all([navigator.gpu?.requestAdapter({powerPreference: 'high-performance'}), fetch(shaderUrl)]);
  if (!adapter) throw new Error('The Modelica renderer needs WebGPU. Select Three.js on this device.');
  if (!response.ok) throw new Error('The Modelica surface shader is unavailable.');
  const device = await adapter.requestDevice();
  if (signal?.aborted) {
    device.destroy();
    throw signal.reason;
  }
  const context = canvas.getContext('webgpu'), format = navigator.gpu.getPreferredCanvasFormat();
  context.configure({device, format, alphaMode: overlay ? 'premultiplied' : 'opaque'});
  signal?.addEventListener('abort', () => device.destroy(), {once: true});
  const module = device.createShaderModule({code: await response.text() + raster});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'vertex', buffers: [{arrayStride: 32, attributes: [
      {shaderLocation: 0, offset: 0, format: 'float32x3'},
      {shaderLocation: 1, offset: 12, format: 'float32x3'},
      {shaderLocation: 2, offset: 24, format: 'float32x2'},
    ]}]},
    fragment: {module, entryPoint: 'fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'},
      alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    primitive: {topology: 'triangle-list'},
    depthStencil: {format: 'depth24plus', depthWriteEnabled: true, depthCompare: 'less'},
  });
  const projection = new Matrix4(), normal = new Matrix3(), frame = new Float32Array(24);
  const frustum = new Frustum();
  frame.set(up, 16);
  frame[19] = -1e20;
  frame.set([.4, .8, .3], 20);
  const background = {r: .62, g: .76, b: .9};
  const frameBuffer = upload(device, frame, GPUBufferUsage.UNIFORM);
  const meshes = new WeakMap(), textures = new WeakMap();
  const draws = [];
  let data, objectBuffer, frameBindings;
  const sampler = device.createSampler({magFilter: 'linear', minFilter: 'linear', addressModeU: 'repeat', addressModeV: 'repeat'});
  const white = textureBindings();
  let depth, depthView, ratio = Math.min(devicePixelRatio, 1.5);

  function resizePixels(width, height) {
    if (depth && width === canvas.width && height === canvas.height) return;
    canvas.width = Math.max(1, width);
    canvas.height = Math.max(1, height);
    depth?.destroy();
    depth = device.createTexture({size: [canvas.width, canvas.height], format: 'depth24plus', usage: GPUTextureUsage.RENDER_ATTACHMENT});
    depthView = depth.createView();
  }

  function setSize(width, height) {
    resizePixels(Math.round(width * ratio), Math.round(height * ratio));
  }

  function textureBindings(map) {
    return device.createBindGroup({layout: pipeline.getBindGroupLayout(1), entries: [
      {binding: 0, resource: colorTexture(device, map)},
      {binding: 1, resource: sampler},
    ]});
  }

  function reserveObjects(count) {
    if (data?.length >= count * objectFloats) return;
    const capacity = Math.max(64, 2 ** Math.ceil(Math.log2(count)));
    data = new Float32Array(capacity * objectFloats);
    objectBuffer?.destroy();
    objectBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
    frameBindings = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
      {binding: 0, resource: {buffer: frameBuffer}},
      {binding: 1, resource: {buffer: objectBuffer}},
    ]});
  }

  function collectMesh(object) {
    const {geometry, material} = object;
    if (!object.isMesh || object.isInstancedMesh || !geometry?.getAttribute('position')?.count ||
        (object.frustumCulled && !frustum.intersectsObject(object))) return;
    if (!meshes.has(geometry)) meshes.set(geometry, meshBuffers(device, geometry));
    const buffers = meshes.get(geometry);
    const addDraw = (material, start, count) => {
      if (!material?.visible || material.isShaderMaterial || count < 3) return;
      const map = material.map;
      if (map && !textures.has(map)) textures.set(map, textureBindings(map));
      draws.push({buffers, object, material, start, count, bind: textures.get(map) ?? white});
    };
    if (Array.isArray(material)) {
      for (const group of geometry.groups) addDraw(material[group.materialIndex], group.start, group.count);
    } else {
      const {start, count} = geometry.drawRange;
      addDraw(material, start, Math.min(count, buffers.count - start));
    }
  }

  function renderMeshes(roots, camera, {tide, sun} = {}) {
    if (!depth) setSize(canvas.clientWidth, canvas.clientHeight);
    camera.updateMatrixWorld();
    projection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse).toArray(frame);
    frustum.setFromProjectionMatrix(projection);
    if (tide !== undefined) frame[19] = tide;
    if (sun) sun.toArray(frame, 20);
    device.queue.writeBuffer(frameBuffer, 0, frame);
    draws.length = 0;
    const visit = object => { if (camera.layers.test(object.layers)) collectMesh(object); };
    for (const root of roots) {
      root?.updateWorldMatrix(true, true);
      root?.traverseVisible(visit);
    }
    reserveObjects(draws.length);
    draws.forEach(({object, material}, index) => writeObject(object, material, data, index * objectFloats, normal));
    if (draws.length) device.queue.writeBuffer(objectBuffer, 0, data, 0, draws.length * objectFloats);

    const commands = device.createCommandEncoder();
    const pass = commands.beginRenderPass({
      colorAttachments: [{view: context.getCurrentTexture().createView(), clearValue: overlay ? {r: 0, g: 0, b: 0, a: 0} : {...background, a: 1}, loadOp: 'clear', storeOp: 'store'}],
      depthStencilAttachment: {view: depthView, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard'},
    });
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, frameBindings);
    draws.forEach(({buffers, start, count, bind}, index) => {
      pass.setVertexBuffer(0, buffers.vertex);
      pass.setBindGroup(1, bind);
      if (buffers.index) {
        pass.setIndexBuffer(buffers.index, 'uint32');
        pass.drawIndexed(count, 1, start, 0, index);
      } else {
        pass.draw(count, 1, start, index);
      }
    });
    pass.end();
    device.queue.submit([commands.finish()]);
  }
  addEventListener('pagehide', () => device.destroy(), {once: true});
  function render(scene, camera) {
    scene.background?.getRGB?.(background, SRGBColorSpace);
    renderMeshes([scene], camera);
  }

  return {render, renderMeshes, setSize, resizePixels, setPixelRatio(value) { ratio = value; }};
}
