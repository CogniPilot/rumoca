// Three.js supplies asset objects and transforms. WebGPU owns the draw and
// Rumoca's generated Modelica function evaluates each shaded sample.
import {Color, Frustum, Matrix3, Matrix4, SRGBColorSpace, Vector3} from './vendor/three.module.mjs';
import {modelicaDiagnostics} from './modelica-diagnostics.mjs';
import {modelicaMeshBuffers} from './modelica-mesh-buffers.mjs';
import {modelicaColorTextures} from './modelica-textures.mjs';

const raster = `
struct Frame {
    view_projection: mat4x4<f32>,
    up: vec4<f32>,
    sun_and_tide: vec4<f32>,
    eye_and_depth: vec4<f32>,
    lamps: array<Lamp, 2>,
    optics: vec4<f32>,
};
struct Lamp {
    position_and_power: vec4<f32>,
    axis_and_cone: vec4<f32>,
};
struct Object {
    world: mat4x4<f32>,
    normal_transform: mat3x3<f32>,
    tint: vec4<f32>,
    emission: f32,
    alpha_cutoff: f32,
    vertex_color_weight: f32,
    terrain: f32,
    print_uv: vec4<f32>,
    woven_fabric: f32,
};
@group(0) @binding(0) var<uniform> frame: Frame;
@group(0) @binding(1) var<storage, read> objects: array<Object>;
@group(1) @binding(0) var image: texture_2d<f32>;
@group(1) @binding(1) var image_sampler: sampler;
@group(1) @binding(2) var relief_image: texture_2d<f32>;
@group(1) @binding(3) var print_image: texture_2d<f32>;

struct SurfaceVertex {
    @builtin(position) position: vec4<f32>,
    @location(0) normal: vec3<f32>,
    @location(1) uv: vec2<f32>,
    @location(2) height: f32,
    @location(3) @interpolate(flat) object_index: u32,
    @location(4) vertex_color: vec3<f32>,
    @location(5) world_position: vec3<f32>,
};

@vertex fn vertex(
    @location(0) position: vec3<f32>,
    @location(1) normal: vec3<f32>,
    @location(2) uv: vec2<f32>,
    @location(3) vertex_color: vec3<f32>,
    @builtin(instance_index) object_index: u32,
) -> SurfaceVertex {
    let object = objects[object_index];
    let world_position = object.world * vec4<f32>(position, 1.0);
    var clip = frame.view_projection * world_position;
    clip.z = 0.5 * (clip.z + clip.w);
    return SurfaceVertex(clip, object.normal_transform * normal, uv, dot(world_position.xyz, frame.up.xyz), object_index, vertex_color, world_position.xyz);
}

fn shade_surface(color: vec3<f32>, normal_up: f32, facing: f32, object: Object,
    shore_elevation: f32, water_path: f32, object_depth: f32, water_light: f32, lamp_light: f32,
    point: vec2<f32>, fabric: vec2<f32>, ink: vec4<f32>) -> vec3<f32> {
    var p: array<f32, rumoca_p_count>;
    p[rumoca_p_red] = color.r;
    p[rumoca_p_green] = color.g;
    p[rumoca_p_blue] = color.b;
    p[rumoca_p_normalUp] = normal_up;
    p[rumoca_p_facing] = facing;
    p[rumoca_p_emission] = object.emission;
    p[rumoca_p_sandWeight] = object.terrain;
    p[rumoca_p_shoreElevation] = shore_elevation;
    p[rumoca_p_waterPath] = water_path;
    p[rumoca_p_objectDepth] = object_depth;
    p[rumoca_p_waterLight] = water_light;
    p[rumoca_p_lampLight] = lamp_light;
    p[rumoca_p_east] = point.x;
    p[rumoca_p_north] = point.y;
    p[rumoca_p_waveTime] = frame.optics.x;
    p[rumoca_p_fabricOpacity] = fabric.x;
    p[rumoca_p_fabricHeight] = fabric.y;
    p[rumoca_p_printRed] = ink.r;
    p[rumoca_p_printGreen] = ink.g;
    p[rumoca_p_printBlue] = ink.b;
    p[rumoca_p_printCoverage] = ink.a;
    let y = rumoca_evaluate(p, 0.0);
    return vec3<f32>(y[rumoca_y_outRed], y[rumoca_y_outGreen], y[rumoca_y_outBlue]);
}

fn sample_print(uv: vec2<f32>, dx: vec2<f32>, dy: vec2<f32>, region: vec4<f32>, front: bool) -> vec4<f32> {
    if (any(region.zw <= vec2<f32>(0.0))) { return vec4<f32>(0.0); }
    let local = (uv - region.xy) / region.zw;
    if (any(local < vec2<f32>(0.0)) || any(local > vec2<f32>(1.0))) { return vec4<f32>(0.0); }
    let mirror = vec2<f32>(select(-1.0, 1.0, front), 1.0);
    let sample_uv = vec2<f32>(select(1.0 - local.x, local.x, front), local.y);
    return textureSampleGrad(print_image, image_sampler, sample_uv, mirror * dx / region.zw, mirror * dy / region.zw);
}

@fragment fn fragment(in: SurfaceVertex, @builtin(front_facing) front: bool) -> @location(0) vec4<f32> {
    let object = objects[in.object_index];
    let vertex_color = mix(vec3<f32>(1.0), in.vertex_color, object.vertex_color_weight);
    let p = in.world_position;
    let normal = normalize(in.normal) * select(-1.0, 1.0, front);
    let uv_dx = dpdx(in.uv);
    let uv_dy = dpdy(in.uv);
    let dx = dpdx(p);
    let dy = dpdy(p);
    var base = textureSampleGrad(image, image_sampler, in.uv, uv_dx, uv_dy) * object.tint * vec4<f32>(vertex_color, 1.0);
    var shading_normal = normal;
    if (object.terrain > 0.5) {
        let transform = mat2x2<f32>(vec2<f32>(0.78, -0.626), vec2<f32>(0.626, 0.78));
        let coarse = 0.094 * p.xy + vec2<f32>(0.74, 0.23);
        let fine = 0.19 * (transform * p.xy) + vec2<f32>(0.38, 0.77);
        let coarse_sample = textureSampleGrad(image, image_sampler, coarse, 0.094 * dx.xy, 0.094 * dy.xy).rgb;
        let fine_sample = textureSampleGrad(image, image_sampler, fine, 0.19 * (transform * dx.xy), 0.19 * (transform * dy.xy)).rgb;
        let blend = smoothstep(-0.6, 0.6, sin(0.29 * p.x) * sin(0.34 * p.y));
        base = vec4<f32>(mix(coarse_sample, fine_sample, blend), 1.0);
        let du = 0.002;
        let ddx = textureSampleGrad(relief_image, image_sampler, fine + vec2<f32>(du, 0.0),
            0.19 * (transform * dx.xy), 0.19 * (transform * dy.xy)).r -
            textureSampleGrad(relief_image, image_sampler, fine - vec2<f32>(du, 0.0),
            0.19 * (transform * dx.xy), 0.19 * (transform * dy.xy)).r;
        let ddy = textureSampleGrad(relief_image, image_sampler, fine + vec2<f32>(0.0, du),
            0.19 * (transform * dx.xy), 0.19 * (transform * dy.xy)).r -
            textureSampleGrad(relief_image, image_sampler, fine - vec2<f32>(0.0, du),
            0.19 * (transform * dx.xy), 0.19 * (transform * dy.xy)).r;
        let slope = transpose(transform) * vec2<f32>(ddx, ddy);
        shading_normal = normalize(normal - vec3<f32>(0.26 * slope, 0.0));
    }
    if (base.a < object.alpha_cutoff) { discard; }
    var fabric = vec2<f32>(0.0);
    if (object.woven_fabric > 0.0) {
        fabric = vec2<f32>(base.a, textureSampleGrad(relief_image, image_sampler, in.uv, uv_dx, uv_dy).r);
    }
    let ink = sample_print(in.uv, uv_dx, uv_dy, object.print_uv, front);
    let depth = frame.up.w * max(0.0, frame.sun_and_tide.w - in.height);
    let water_fraction = clamp(frame.eye_and_depth.w / max(0.0001, in.height - dot(frame.eye_and_depth.xyz, frame.up.xyz)), 0.0, 1.0);
    let water_path = select(water_fraction, 1.0, depth > 0.0) * distance(p, frame.eye_and_depth.xyz);
    let daylight = mix(0.15, 1.0, smoothstep(-0.10, 0.08, frame.sun_and_tide.z));
    let water_light = daylight * exp(-0.045 * frame.eye_and_depth.w);
    var lamp_light = 0.0;
    for (var i = 0u; i < 2u; i++) {
        let lamp = frame.lamps[i];
        if (lamp.position_and_power.w <= 0.0) { continue; }
        let offset = p - lamp.position_and_power.xyz;
        let range = max(0.01, length(offset));
        let direction = offset / range;
        let cone = smoothstep(lamp.axis_and_cone.w, min(1.0, lamp.axis_and_cone.w + 0.12), dot(direction, lamp.axis_and_cone.xyz));
        lamp_light += lamp.position_and_power.w * cone * exp(-0.11 * range) * max(0.0, -dot(shading_normal, direction)) / (1.0 + range * range);
    }
    return vec4<f32>(shade_surface(base.rgb, dot(shading_normal, frame.up.xyz),
        dot(shading_normal, normalize(frame.sun_and_tide.xyz)), object,
        in.height - frame.sun_and_tide.w, water_path, depth, water_light, lamp_light, p.xy, fabric, ink), base.a);
}`;

function upload(device, data, kind) {
  const buffer = device.createBuffer({size: data.byteLength, usage: kind | GPUBufferUsage.COPY_DST});
  device.queue.writeBuffer(buffer, 0, data);
  return buffer;
}

// Storage-array stride of the WGSL Object, including the final alignment padding.
const objectFloats = 44;

function materialValues(material) {
  const {color, emissive, emissiveIntensity, alphaTest, opacity, vertexColors} = material;
  const {terrainTextures, surfaceAppearance} = material.userData;
  const {print, wovenFabric} = surfaceAppearance ?? {};
  return [color?.r, color?.g, color?.b, emissive?.r, emissive?.g, emissive?.b,
    emissiveIntensity, alphaTest, opacity, vertexColors, terrainTextures?.ready.value, wovenFabric, ...(print?.uv ?? [])];
}

function writeObject(world, material, data, at, normalTransform, tint) {
  data.set(world.elements, at);
  const normal = normalTransform.getNormalMatrix(world).elements;
  for (let column = 0; column < 3; column++) {
    for (let row = 0; row < 3; row++) data[at + 16 + 4 * column + row] = normal[3 * column + row];
  }
  data[at + 28] = (material.color?.r ?? 1) * tint.r;
  data[at + 29] = (material.color?.g ?? 1) * tint.g;
  data[at + 30] = (material.color?.b ?? 1) * tint.b;
  data[at + 31] = material.opacity ?? 1;
  const emissive = material.emissive;
  data[at + 32] = emissive ? (material.emissiveIntensity ?? 1) * Math.max(emissive.r, emissive.g, emissive.b) : 0;
  data[at + 33] = Math.max(material.alphaTest ?? 0, .005);
  data[at + 34] = Number(material.vertexColors ?? false);
  data[at + 35] = material.userData?.terrainTextures?.ready.value ?? 0;
  data.fill(0, at + 36, at + 40);
  const appearance = material.userData.surfaceAppearance;
  if (appearance?.print) data.set(appearance.print.uv, at + 36);
  data[at + 40] = Number(Boolean(appearance?.wovenFabric));
}

export async function createModelicaRaster(canvas, {up = [0, 1, 0], ocean = false, signal} = {}) {
  const shaderUrl = new URL('./assets/modelica-render/surface.wgsl', import.meta.url);
  const requests = [navigator.gpu?.requestAdapter({powerPreference: 'high-performance'}), fetch(shaderUrl)];
  if (ocean) requests.push(fetch(new URL('./assets/modelica-render/ocean.wgsl', import.meta.url)));
  const [adapter, response, oceanResponse] = await Promise.all(requests);
  if (!adapter) throw new Error('The Modelica renderer needs WebGPU. Select Three.js on this device.');
  if (!response.ok || (ocean && !oceanResponse?.ok)) throw new Error('The Modelica shader is unavailable.');
  const device = await adapter.requestDevice();
  device.addEventListener('uncapturederror', event => console.error('Modelica WebGPU:', event.error.message));
  if (signal?.aborted) {
    device.destroy();
    throw signal.reason;
  }
  const context = canvas.getContext('webgpu'), format = navigator.gpu.getPreferredCanvasFormat();
  context.configure({device, format, alphaMode: 'premultiplied'});
  signal?.addEventListener('abort', () => device.destroy(), {once: true});
  const module = device.createShaderModule({code: await response.text() + raster});
  const visibility = GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT;
  const frameLayout = device.createBindGroupLayout({entries: [
    {binding: 0, visibility, buffer: {type: 'uniform'}},
    {binding: 1, visibility, buffer: {type: 'read-only-storage'}},
  ]});
  const fragmentVisibility = GPUShaderStage.FRAGMENT;
  const textureLayout = device.createBindGroupLayout({entries: [
    {binding: 0, visibility: fragmentVisibility, texture: {}},
    {binding: 1, visibility: fragmentVisibility, sampler: {}},
    {binding: 2, visibility: fragmentVisibility, texture: {}},
    {binding: 3, visibility: fragmentVisibility, texture: {}},
  ]});
  const layout = device.createPipelineLayout({bindGroupLayouts: [frameLayout, textureLayout]});
  const makePipeline = depthWriteEnabled => device.createRenderPipelineAsync({
    layout,
    vertex: {module, entryPoint: 'vertex', buffers: [{arrayStride: 44, attributes: [
      {shaderLocation: 0, offset: 0, format: 'float32x3'},
      {shaderLocation: 1, offset: 12, format: 'float32x3'},
      {shaderLocation: 2, offset: 24, format: 'float32x2'},
      {shaderLocation: 3, offset: 32, format: 'float32x3'},
    ]}]},
    fragment: {module, entryPoint: 'fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'},
      alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    primitive: {topology: 'triangle-list'},
    depthStencil: {format: 'depth24plus', depthWriteEnabled, depthCompare: 'less'},
  });
  const [pipeline, transparentPipeline] = await Promise.all([makePipeline(true), makePipeline(false)]);
  const environment = ocean ? await import('./modelica-environment.mjs').then(async ({createModelicaEnvironment}) =>
    createModelicaEnvironment(device, format, await oceanResponse.text())) : undefined;
  const projection = new Matrix4(), normal = new Matrix3(), frame = new Float32Array(48);
  const frustum = new Frustum();
  const position = new Vector3(), direction = new Vector3();
  frame.set(up, 16);
  frame[19] = Number(ocean);
  frame.set([.4, .8, .3], 20);
  const background = {r: .62, g: .76, b: .9};
  const frameBuffer = upload(device, frame, GPUBufferUsage.UNIFORM);
  const meshBuffers = modelicaMeshBuffers(device), materialBindings = new WeakMap();
  const draws = [], transparent = [];
  const instanceTint = new Color(), instanceMatrix = new Matrix4(), instanceWorld = new Matrix4();
  let instanceCount = 0;
  const instanceRows = new WeakMap();
  const whiteTint = new Color();
  let data, objectBuffer, frameBindings;
  const colorTexture = modelicaColorTextures(device);
  const reliefTexture = modelicaColorTextures(device, 'rgba8unorm');
  const sampler = device.createSampler({magFilter: 'linear', minFilter: 'linear', mipmapFilter: 'linear',
    maxAnisotropy: 8, addressModeU: 'repeat', addressModeV: 'repeat'});
  let depth, depthView, target, diagnostics, ratio = Math.min(devicePixelRatio, 1.5);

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

  function textureBindings(material) {
    const {terrainTextures, surfaceAppearance} = material.userData;
    const {print, wovenFabric} = surfaceAppearance ?? {};
    const sand = terrainTextures?.ready.value;
    const color = colorTexture(sand ? terrainTextures.sand : material.map);
    const relief = reliefTexture(sand ? terrainTextures.height : wovenFabric ? material.bumpMap : undefined);
    const ink = colorTexture(print?.map);
    let cached = materialBindings.get(material);
    if (cached?.color === color && cached.relief === relief && cached.ink === ink) return cached.bind;
    const bind = device.createBindGroup({layout: textureLayout, entries: [
      {binding: 0, resource: color},
      {binding: 1, resource: sampler},
      {binding: 2, resource: relief},
      {binding: 3, resource: ink},
    ]});
    materialBindings.set(material, {color, relief, ink, bind});
    return bind;
  }

  function reserveObjects(count) {
    if (data?.length >= count * objectFloats) return;
    const capacity = Math.max(64, 2 ** Math.ceil(Math.log2(count)));
    data = new Float32Array(capacity * objectFloats);
    objectBuffer?.destroy();
    objectBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
    frameBindings = device.createBindGroup({layout: frameLayout, entries: [
      {binding: 0, resource: {buffer: frameBuffer}},
      {binding: 1, resource: {buffer: objectBuffer}},
    ]});
  }

  function collectMesh(object) {
    const {geometry, material} = object;
    if (!object.isMesh || !geometry?.getAttribute('position')?.count ||
        (object.frustumCulled && !frustum.intersectsObject(object))) return;
    const buffers = meshBuffers(geometry);
    const addDraw = (material, start, count) => {
      if (!material?.visible || material.isShaderMaterial || count < 3) return;
      const bind = textureBindings(material);
      const instances = object.isInstancedMesh ? object.count : 1;
      if (!instances) return;
      const draw = {buffers, object, material, start, count, instances, first: instanceCount, bind};
      if (material.transparent) {
        if (!geometry.boundingSphere) geometry.computeBoundingSphere();
        draw.depth = position.copy(geometry.boundingSphere.center).applyMatrix4(object.matrixWorld).applyMatrix4(view).z;
        transparent.push(draw);
      } else draws.push(draw);
      instanceCount += instances;
    };
    if (Array.isArray(material)) {
      for (const group of geometry.groups) addDraw(material[group.materialIndex], group.start, group.count);
    } else {
      const {start, count} = geometry.drawRange;
      addDraw(material, start, Math.min(count, buffers.count - start));
    }
  }

  function packDraw({object, material, instances, first}) {
    const at = first * objectFloats;
    if (!object.isInstancedMesh) {
      writeObject(object.matrixWorld, material, data, at, normal, whiteTint);
      return;
    }
    let materials = instanceRows.get(object);
    if (!materials) {
      materials = new WeakMap();
      instanceRows.set(object, materials);
    }
    const values = materialValues(material);
    let cached = materials.get(material);
    if (!cached || cached.rows.length !== instances * objectFloats ||
        cached.matrices !== object.instanceMatrix || cached.matrixVersion !== object.instanceMatrix.version ||
        cached.colors !== object.instanceColor || cached.colorVersion !== object.instanceColor?.version ||
        !cached.world.equals(object.matrixWorld) || values.some((value, i) => value !== cached.values[i])) {
      const rows = cached?.rows.length === instances * objectFloats ? cached.rows : new Float32Array(instances * objectFloats);
      for (let i = 0; i < instances; i++) {
        object.getMatrixAt(i, instanceMatrix);
        if (object.instanceColor) object.getColorAt(i, instanceTint);
        const world = instanceWorld.multiplyMatrices(object.matrixWorld, instanceMatrix);
        writeObject(world, material, rows, i * objectFloats, normal, object.instanceColor ? instanceTint : whiteTint);
      }
      cached = {rows, matrices: object.instanceMatrix, matrixVersion: object.instanceMatrix.version,
        colors: object.instanceColor, colorVersion: object.instanceColor?.version,
        world: object.matrixWorld.clone(), values};
      materials.set(material, cached);
    }
    data.set(cached.rows, at);
  }

  const view = new Matrix4();
  function render(scene, camera, {tide, sun, waves, bed, eyeHeight = 0, waveTime = 0, lights = []} = {}) {
    if (!depth) setSize(canvas.clientWidth, canvas.clientHeight);
    camera.updateMatrixWorld();
    view.copy(camera.matrixWorldInverse);
    projection.multiplyMatrices(camera.projectionMatrix, view).toArray(frame);
    frustum.setFromProjectionMatrix(projection);
    environment?.update(projection, camera, {tide, sun, waves, bed, eyeHeight, waveTime});
    scene.background?.getRGB?.(background, SRGBColorSpace);
    if (sun) sun.toArray(frame, 20);
    if (tide !== undefined) frame[23] = tide;
    frame.set(camera.matrixWorld.elements.slice(12, 15), 24);
    frame[27] = Math.max(0, -eyeHeight);
    frame[44] = waveTime;
    for (let index = 0; index < 2; index++) {
      const light = lights[index], offset = 28 + 8 * index;
      frame[offset + 3] = light?.visible ? light.intensity : 0;
      if (frame[offset + 3] <= 0) continue;
      light.getWorldPosition(position).toArray(frame, offset);
      light.target.getWorldPosition(direction).sub(position).normalize().toArray(frame, offset + 4);
      frame[offset + 7] = Math.cos(light.angle);
    }
    device.queue.writeBuffer(frameBuffer, 0, frame);
    draws.length = 0;
    transparent.length = 0;
    instanceCount = 0;
    scene.updateWorldMatrix(true, true);
    scene.traverseVisible(object => { if (camera.layers.test(object.layers)) collectMesh(object); });
    reserveObjects(instanceCount);
    for (const draw of draws) packDraw(draw);
    for (const draw of transparent) packDraw(draw);
    if (instanceCount) device.queue.writeBuffer(objectBuffer, 0, data, 0, instanceCount * objectFloats);

    const commands = device.createCommandEncoder();
    target = context.getCurrentTexture().createView();
    const pass = commands.beginRenderPass({
      colorAttachments: [{view: target, clearValue: {...background, a: 1}, loadOp: 'clear', storeOp: 'store'}],
      depthStencilAttachment: {view: depthView, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard'},
    });
    environment?.draw(pass);
    function submitDraw({buffers, start, count, bind, instances, first}) {
      pass.setVertexBuffer(0, buffers.vertex);
      pass.setBindGroup(1, bind);
      if (buffers.index) {
        pass.setIndexBuffer(buffers.index, 'uint32');
        pass.drawIndexed(count, instances, start, 0, first);
      } else {
        pass.draw(count, instances, start, first);
      }
    }
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, frameBindings);
    draws.forEach(submitDraw);
    if (transparent.length) {
      transparent.sort((a, b) => a.object.renderOrder - b.object.renderOrder || a.depth - b.depth);
      let depthWrite = true;
      for (const draw of transparent) {
        if (depthWrite !== draw.material.depthWrite) {
          depthWrite = draw.material.depthWrite;
          pass.setPipeline(depthWrite ? pipeline : transparentPipeline);
        }
        submitDraw(draw);
      }
    }
    pass.end();
    device.queue.submit([commands.finish()]);
  }
  addEventListener('pagehide', () => device.destroy(), {once: true, signal});
  function renderDiagnostics(scene, camera) {
    if (!target) return;
    diagnostics ??= modelicaDiagnostics(device, format);
    diagnostics(target, scene, camera);
  }

  return {render, renderDiagnostics, setSize, resizePixels, lost: device.lost, setPixelRatio(value) { ratio = value; }};
}
