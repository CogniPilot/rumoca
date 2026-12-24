import {collectRayTriangles, rayTriangleHierarchy, refitRayHierarchy} from './modelica-ray-scene.mjs';

const settings = (name, source) => ['X', 'Y', 'Z'].map((axis, i) =>
  'p[rumoca_p_' + name + axis.toLowerCase() + '] = ' + source + '[' + i + '];').join('\n');

const shader = `
struct Camera {
    world: mat4x4<f32>,
    inverseProjection: mat4x4<f32>,
    sunAndTide: vec4<f32>,
    countAndTime: vec4<f32>,
};
struct Node {
    lowAndChild: vec4<f32>,
    highAndCount: vec4<f32>,
};
struct Triangle {
    a: vec4<f32>,
    b: vec4<f32>,
    c: vec4<f32>,
    material: vec4<f32>,
    uvAB: vec4<f32>,
    uvC: vec4<f32>,
};
struct Ray {
    origin: vec3<f32>,
    direction: vec3<f32>,
};
struct Hit {
    distance: f32,
    diffuse: f32,
    triangle: u32,
    uv: vec2<f32>,
};
@group(0) @binding(0) var<uniform> camera: Camera;
@group(0) @binding(1) var<storage, read> nodes: array<Node>;
@group(0) @binding(2) var<storage, read> triangles: array<Triangle>;
@group(0) @binding(3) var<storage, read> order: array<u32>;
@group(0) @binding(4) var layers: texture_2d_array<f32>;
@group(0) @binding(5) var imageSampler: sampler;

fn triangle_hit(ray: Ray, triangle: Triangle, sun: vec3<f32>) -> vec4<f32> {
    var p: array<f32, rumoca_p_count>;
    ${settings('o', 'ray.origin')}
    ${settings('d', 'ray.direction')}
    ${settings('a', 'triangle.a')}
    ${settings('b', 'triangle.b')}
    ${settings('c', 'triangle.c')}
    p[rumoca_p_sunX] = sun.x;
    p[rumoca_p_sunY] = sun.y;
    p[rumoca_p_sunZ] = sun.z;
    let y = rumoca_evaluate(p, 0.0);
    let b = y[rumoca_y_weightB];
    let c = y[rumoca_y_weightC];
    let uv = (1.0 - b - c) * triangle.uvAB.xy + b * triangle.uvAB.zw + c * triangle.uvC.xy;
    return vec4<f32>(y[rumoca_y_distance], y[rumoca_y_diffuse], uv);
}

fn trace(ray: Ray, limit: f32, anyHit: bool) -> Hit {
    var hit = Hit(limit, 0.0, 0xFFFFFFFFu, vec2<f32>(0.0));
    if (camera.countAndTime.x == 0.0) { return hit; }
    let minimum = select(vec3<f32>(-1e-8), vec3<f32>(1e-8), ray.direction >= vec3<f32>(0.0));
    let reciprocal = 1.0 / select(minimum, ray.direction, abs(ray.direction) > vec3<f32>(1e-8));
    var stack: array<u32, 32>;
    stack[0] = 0u;
    var items = 1u;
    while (items > 0u) {
        items--;
        let node = nodes[stack[items]];
        let a = (node.lowAndChild.xyz - ray.origin) * reciprocal;
        let b = (node.highAndCount.xyz - ray.origin) * reciprocal;
        let low = min(a, b);
        let high = max(a, b);
        let entry = max(0.0, max(low.x, max(low.y, low.z)));
        let exit = min(hit.distance, min(high.x, min(high.y, high.z)));
        if (entry > exit) {
            continue;
        }
        let child = u32(node.lowAndChild.w);
        if (node.highAndCount.w < 0.0) {
            stack[items] = child;
            stack[items + 1u] = u32(-node.highAndCount.w);
            items += 2u;
        } else {
            let end = child + u32(node.highAndCount.w);
            for (var i = child; i < end; i++) {
                let face = order[i];
                let triangle = triangles[face];
                let surface = triangle_hit(ray, triangle, camera.sunAndTide.xyz);
                if (surface.x >= hit.distance) { continue; }
                if (triangle.a.w > 0.0 &&
                    textureSampleLevel(layers, imageSampler, surface.zw, i32(triangle.b.w), 0.0).a < triangle.a.w) { continue; }
                hit = Hit(surface.x, surface.y, face, surface.zw);
                if (anyHit) { return hit; }
            }
        }
    }
    return hit;
}

fn sky(direction: vec3<f32>) -> vec3<f32> {
    let day = smoothstep(-0.12, 0.10, camera.sunAndTide.z);
    let height = pow(max(0.0, direction.z), 0.55);
    return mix(vec3<f32>(0.04, 0.06, 0.11),
        mix(vec3<f32>(0.53, 0.65, 0.76), vec3<f32>(0.14, 0.34, 0.58), height), day);
}

fn surface_color(ray: Ray, hit: Hit, shadows: bool) -> vec3<f32> {
    let surface = triangles[hit.triangle];
    let material = surface.material;
    let color = textureSampleLevel(layers, imageSampler, hit.uv, i32(surface.b.w), 0.0).rgb;
    let sun = camera.sunAndTide.xyz;
    var sunlight = hit.diffuse * smoothstep(-0.10, 0.12, sun.z);
    if (shadows && sunlight > 0.0) {
        let point = ray.origin + ray.direction * (hit.distance - 0.003);
        if (trace(Ray(point, sun), 500.0, true).triangle != 0xFFFFFFFFu) { sunlight = 0.0; }
    }
    let day = smoothstep(-0.13, 0.11, sun.z);
    let ambient = mix(vec3<f32>(0.045, 0.061, 0.088), vec3<f32>(0.32), day);
    return material.rgb * color * (ambient + 0.68 * sunlight + material.a);
}

struct Pixel {
    @builtin(position) clip: vec4<f32>,
    @location(0) screen: vec2<f32>,
};
@vertex fn fullscreen(@builtin(vertex_index) i: u32) -> Pixel {
    let screen = array(vec2<f32>(-1.0,-1.0), vec2<f32>(3.0,-1.0), vec2<f32>(-1.0,3.0))[i];
    return Pixel(vec4<f32>(screen, 0.0, 1.0), screen);
}
@fragment fn pixel(in: Pixel) -> @location(0) vec4<f32> {
    let cameraRay = normalize((camera.inverseProjection * vec4<f32>(in.screen, 1.0, 1.0)).xyz);
    let ray = Ray(camera.world[3].xyz, normalize((camera.world * vec4<f32>(cameraRay, 0.0)).xyz));
    let hit = trace(ray, 1200.0, false);
    let tide = camera.sunAndTide.w;
    var color = sky(ray.direction);
    let waterDepth = (tide - ray.origin.z) / min(-1e-7, ray.direction.z);
    if (ray.direction.z < -1e-7 && waterDepth > 0.0 && waterDepth < hit.distance) {
        let point = ray.origin + waterDepth * ray.direction;
        let phase = camera.countAndTime.y;
        let detail = 1.0 - smoothstep(25.0, 100.0, waterDepth);
        let normal = normalize(vec3<f32>(detail * 0.023 * sin(1.8 * point.x + phase),
            detail * 0.026 * cos(1.4 * point.y - 1.2 * phase), 1.0));
        let reflected = reflect(ray.direction, normal);
        var reflection = sky(reflected);
        if (reflected.z > 0.0) {
            let secondary = Ray(point + vec3<f32>(0.0,0.0,0.006), reflected);
            let mirror = trace(secondary, 300.0, false);
            if (mirror.triangle != 0xFFFFFFFFu) { reflection = surface_color(secondary, mirror, false); }
        }
        let fresnel = 0.12 + 0.88 * pow(1.0 - max(0.0, dot(-ray.direction, normal)), 5.0);
        let bedDepth = max(0.0, ray.direction.z * (waterDepth - hit.distance));
        let shallows = 1.0 - smoothstep(0.25, 4.0, bedDepth);
        let body = mix(vec3<f32>(0.015, 0.095, 0.17), vec3<f32>(0.075, 0.27, 0.27), shallows);
        color = mix(body, reflection, fresnel);
    } else if (hit.triangle != 0xFFFFFFFFu) {
        color = surface_color(ray, hit, true);
    }
    return vec4<f32>(pow(clamp(color, vec3<f32>(0.0), vec3<f32>(1.0)), vec3<f32>(1.0/2.2)), 1.0);
}
`;

function rayTextures(device) {
  const size = 192, limit = Math.min(device.limits.maxTextureArrayLayers, 144);
  const texture = device.createTexture({
    size: [size, size, limit], format: 'rgba8unorm-srgb',
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST | GPUTextureUsage.RENDER_ATTACHMENT,
  });
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = size;
  const painter = canvas.getContext('2d');
  const upload = (index, flipY) => device.queue.copyExternalImageToTexture({source: canvas, flipY},
    {texture, origin: {z: index}}, [size, size]);
  painter.fillStyle = '#fff';
  painter.fillRect(0, 0, size, size);
  upload(0, false);
  const entries = new WeakMap();
  let count = 1;
  function layer(map) {
    const image = map?.image;
    if (!image?.width || !image.height || image.data) return 0;
    let entry = entries.get(map);
    if (entry?.image === image && entry.version === map.version) return entry.index;
    if (!entry && count >= limit) return 0;
    painter.clearRect(0, 0, size, size);
    painter.drawImage(image, 0, 0, size, size);
    entry = {image, version: map.version, index: entry?.index ?? count++};
    upload(entry.index, map.flipY);
    entries.set(map, entry);
    return entry.index;
  }
  return {layer, view: texture.createView({dimension: '2d-array'}), sampler: device.createSampler({
    addressModeU: 'repeat', addressModeV: 'repeat', minFilter: 'linear', magFilter: 'linear',
  })};
}

export async function createModelicaRayViewport(canvas, signal) {
  const [adapter, response] = await Promise.all([
    navigator.gpu?.requestAdapter({powerPreference: 'high-performance'}),
    fetch(new URL('./assets/modelica-render/ray-triangle.wgsl', import.meta.url), {signal}),
  ]);
  if (!adapter || !response.ok) throw new Error('Ocean ray tracing needs WebGPU and the Modelica ray shader.');
  const device = await adapter.requestDevice();
  if (signal.aborted) {
    device.destroy();
    signal.throwIfAborted();
  }
  signal.addEventListener('abort', () => device.destroy(), {once: true});
  const format = navigator.gpu.getPreferredCanvasFormat(), context = canvas.getContext('webgpu');
  context.configure({device, format, alphaMode: 'premultiplied'});
  const module = device.createShaderModule({label: 'Modelica Ocean ray tracing', code: await response.text() + shader});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'pixel', targets: [{format}]},
  });
  const frame = new Float32Array(40);
  const uniform = device.createBuffer({size: frame.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const buffers = [uniform, null, null, null];
  const textures = rayTextures(device);
  const ordering = {ranks: new WeakMap(), next: 0};
  let bindings, sceneTime, sceneLayout, hierarchy, captures = 0, presented = false, pending = false;
  function update(bufferIndex, values) {
    const size = Math.max(32, values.byteLength);
    if (!(buffers[bufferIndex]?.size >= size)) {
      buffers[bufferIndex]?.destroy();
      buffers[bufferIndex] = device.createBuffer({size: 2 ** Math.ceil(Math.log2(size)),
        usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
      bindings = undefined;
    }
    if (values.length) device.queue.writeBuffer(buffers[bufferIndex], 0, values);
  }
  return {
    lost: device.lost,
    get presented() { return presented; },
    resizePixels(width, height, quality) {
      const preset = {low: .45, balanced: .7, high: 1}[quality] ?? .7;
      const scale = Math.min(preset * devicePixelRatio, device.limits.maxTextureDimension2D / Math.max(1, width, height));
      const w = Math.max(1, Math.round(width * scale)), h = Math.max(1, Math.round(height * scale));
      if (canvas.width !== w || canvas.height !== h) {
        canvas.width = w;
        canvas.height = h;
      }
    },
    render(scene, camera, {sun, tide = 0, simulationTime = 0} = {}) {
      if (pending) return;
      camera.updateMatrixWorld();
      if (sceneTime !== simulationTime) {
        const {triangles, layout} = collectRayTriangles(scene, camera, 340000, textures.layer, ordering);
        if (!hierarchy || sceneLayout !== layout || ++captures % 12 === 0) {
          hierarchy = rayTriangleHierarchy(triangles);
          update(3, hierarchy.order);
        } else {
          refitRayHierarchy(hierarchy.nodes, hierarchy.order, triangles);
        }
        const {nodes, order} = hierarchy;
        update(1, nodes);
        update(2, triangles);
        frame[36] = order.length;
        sceneTime = simulationTime;
        sceneLayout = layout;
      }
      bindings ??= device.createBindGroup({layout: pipeline.getBindGroupLayout(0),
        entries: [...buffers.map((buffer, binding) => ({binding, resource: {buffer}})),
          {binding: 4, resource: textures.view}, {binding: 5, resource: textures.sampler}]});
      frame.set(camera.matrixWorld.elements, 0);
      frame.set(camera.projectionMatrixInverse.elements, 16);
      if (sun) sun.toArray(frame, 32);
      frame[35] = tide;
      frame[37] = simulationTime;
      device.queue.writeBuffer(uniform, 0, frame);
      const encoder = device.createCommandEncoder();
      const pass = encoder.beginRenderPass({colorAttachments: [{
        view: context.getCurrentTexture().createView(), loadOp: 'clear', storeOp: 'store',
      }]});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindings);
      pass.draw(3);
      pass.end();
      device.queue.submit([encoder.finish()]);
      pending = true;
      device.queue.onSubmittedWorkDone().then(() => {
        if (!signal.aborted) canvas.dataset.simulationTime = String(simulationTime);
      }, () => {
        // The viewport's device-loss handler owns this failure.
      }).finally(() => { pending = false; });
      presented = true;
    },
  };
}
