import {loadWaterOptics} from './modelica-water-optics.mjs';
import {layerStride, rayTextures} from './modelica-ray-textures.mjs';
import {createRayScene, rayObjectBounds, rayTriangleHierarchy, triangleWidth} from './modelica-ray-scene.mjs';

const settings = (name, source) => ['X', 'Y', 'Z'].map((axis, i) =>
  'p[rumoca_p_' + name + axis.toLowerCase() + '] = ' + source + '[' + i + '];').join('\n');

const shader = `
struct Camera {
    world: mat4x4<f32>,
    inverseProjection: mat4x4<f32>,
    sunAndTide: vec4<f32>,
    countAndTime: vec4<f32>,
    swell: vec4<f32>,
    optics: vec4<f32>,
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
struct SceneObject {
    world: mat4x4<f32>,
    inverseWorld: mat4x4<f32>,
    ranges: vec4<f32>,
    printRegion: vec4<f32>,
};
struct Ray {
    origin: vec3<f32>,
    direction: vec3<f32>,
};
struct Footprint {
    origin: mat2x3<f32>,
    direction: mat2x3<f32>,
};
struct Hit {
    distance: f32,
    diffuse: f32,
    triangle: u32,
    objectIndex: u32,
    uv: vec2<f32>,
};
@group(0) @binding(0) var<uniform> camera: Camera;
@group(0) @binding(1) var<storage, read> nodes: array<Node>;
@group(0) @binding(2) var<storage, read> triangles: array<Triangle>;
@group(0) @binding(3) var<storage, read> bounds: array<Node>;
@group(0) @binding(4) var layers: texture_2d_array<f32>;
@group(0) @binding(5) var imageSampler: sampler;
@group(0) @binding(6) var<storage, read> objects: array<SceneObject>;
@group(0) @binding(7) var wideLayers: texture_2d_array<f32>;
@group(0) @binding(8) var tallLayers: texture_2d_array<f32>;

const layerStride = ${layerStride}u;

fn map_sample(uv: vec2<f32>, encoded: f32) -> vec4<f32> {
    let id = u32(encoded);
    let index = i32(id % layerStride);
    switch (id / layerStride) {
        case 1u: { return textureSampleLevel(wideLayers, imageSampler, uv, index, 0.0); }
        case 2u: { return textureSampleLevel(tallLayers, imageSampler, uv, index, 0.0); }
        default: { return textureSampleLevel(layers, imageSampler, uv, index, 0.0); }
    }
}

fn triangle_hit(ray: Ray, triangle: Triangle, world: mat4x4<f32>) -> vec4<f32> {
    let a = (world * vec4<f32>(triangle.a.xyz, 1.0)).xyz;
    let bWorld = (world * vec4<f32>(triangle.b.xyz, 1.0)).xyz;
    let cWorld = (world * vec4<f32>(triangle.c.xyz, 1.0)).xyz;
    let sun = camera.sunAndTide.xyz;
    var p: array<f32, rumoca_p_count>;
    ${settings('o', 'ray.origin')}
    ${settings('d', 'ray.direction')}
    ${settings('a', 'a')}
    ${settings('b', 'bWorld')}
    ${settings('c', 'cWorld')}
    p[rumoca_p_sunX] = sun.x;
    p[rumoca_p_sunY] = sun.y;
    p[rumoca_p_sunZ] = sun.z;
    let y = rumoca_evaluate(p, 0.0);
    let b = y[rumoca_y_weightB];
    let c = y[rumoca_y_weightC];
    let uv = select((1.0 - b - c) * triangle.uvAB.xy + b * triangle.uvAB.zw + c * triangle.uvC.xy,
        ((1.0 - b - c) * a.xy + b * bWorld.xy + c * cWorld.xy) * 0.1, triangle.c.w > 0.0);
    return vec4<f32>(y[rumoca_y_distance], y[rumoca_y_diffuse], uv);
}

fn inverse_direction(direction: vec3<f32>) -> vec3<f32> {
    let minimum = select(vec3<f32>(-1e-8), vec3<f32>(1e-8), direction >= vec3<f32>(0.0));
    return 1.0 / select(minimum, direction, abs(direction) > vec3<f32>(1e-8));
}

fn intersects(node: Node, ray: Ray, reciprocal: vec3<f32>, near: f32, limit: f32, padding: f32) -> bool {
    let a = (node.lowAndChild.xyz - vec3<f32>(padding) - ray.origin) * reciprocal;
    let b = (node.highAndCount.xyz + vec3<f32>(padding) - ray.origin) * reciprocal;
    let low = min(a, b);
    let high = max(a, b);
    return max(near, max(low.x, max(low.y, low.z))) <= min(limit, min(high.x, min(high.y, high.z)));
}

fn trace_object(ray: Ray, objectIndex: u32, closest: Hit, near: f32, anyHit: bool) -> Hit {
    let object = objects[objectIndex];
    let localRay = Ray((object.inverseWorld * vec4<f32>(ray.origin, 1.0)).xyz,
        (object.inverseWorld * vec4<f32>(ray.direction, 0.0)).xyz);
    let reciprocal = inverse_direction(localRay.direction);
    let nodeBase = u32(object.ranges.x);
    let triangleBase = u32(object.ranges.y);
    let padding = 2e-6 * max(1.0, max(abs(localRay.origin.x), max(abs(localRay.origin.y), abs(localRay.origin.z))));
    var hit = closest;
    var nodeIndex = 0u;
    while (nodeIndex < u32(object.ranges.z)) {
        let node = nodes[nodeBase + nodeIndex];
        let internal = node.highAndCount.w < 0.0;
        let child = u32(node.lowAndChild.w);
        let enters = intersects(node, localRay, reciprocal, near, hit.distance, padding);
        nodeIndex = select(nodeIndex + 1u, child, internal && !enters);
        if (enters && !internal) {
            let end = child + u32(node.highAndCount.w);
            for (var i = child; i < end; i++) {
                let face = triangleBase + i;
                let triangle = triangles[face];
                let surface = triangle_hit(ray, triangle, object.world);
                if (surface.x < near || surface.x >= hit.distance) { continue; }
                if (triangle.a.w > 0.0 || (anyHit && triangle.uvC.w >= 0.0)) {
                    let alpha = map_sample(surface.zw, triangle.b.w).a;
                    if (alpha < triangle.a.w || (anyHit && triangle.uvC.w >= 0.0 && alpha * triangle.uvC.w < 0.5)) { continue; }
                }
                hit = Hit(surface.x, surface.y, face, objectIndex, surface.zw);
                if (anyHit) { return hit; }
            }
        }
    }
    return hit;
}

fn trace(ray: Ray, near: f32, limit: f32, anyHit: bool) -> Hit {
    var hit = Hit(limit, 0.0, 0xFFFFFFFFu, 0u, vec2<f32>(0.0));
    if (camera.countAndTime.x == 0.0) { return hit; }
    let reciprocal = inverse_direction(ray.direction);
    var nodeIndex = 0u;
    while (nodeIndex < u32(camera.countAndTime.z)) {
        let node = bounds[nodeIndex];
        let internal = node.highAndCount.w < 0.0;
        let child = u32(node.lowAndChild.w);
        let enters = intersects(node, ray, reciprocal, near, hit.distance, 0.0);
        nodeIndex = select(nodeIndex + 1u, child, internal && !enters);
        if (enters && !internal) {
            let end = child + u32(node.highAndCount.w);
            for (var i = child; i < end; i++) {
                hit = trace_object(ray, i, hit, near, anyHit);
                if (anyHit && hit.triangle != 0xFFFFFFFFu) { return hit; }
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

fn surface_print(ray: Ray, hit: Hit, surface: Triangle) -> vec4<f32> {
    let object = objects[hit.objectIndex];
    if (object.ranges.w == 0.0) { return vec4<f32>(0.0); }
    let local = (hit.uv - object.printRegion.xy) / object.printRegion.zw;
    if (any(local < vec2<f32>(0.0)) || any(local > vec2<f32>(1.0))) { return vec4<f32>(0.0); }
    let direction = (object.inverseWorld * vec4<f32>(ray.direction, 0.0)).xyz;
    let normal = cross(surface.b.xyz - surface.a.xyz, surface.c.xyz - surface.a.xyz);
    let front = dot(direction, normal) < 0.0;
    let uv = vec2<f32>(select(1.0 - local.x, local.x, front), local.y);
    return map_sample(uv, object.ranges.w);
}

// Project each ray differential onto the hit plane, then change basis to UV.
fn texture_gradient(displacement: vec3<f32>, direction: vec3<f32>, surface: Triangle) -> vec2<f32> {
    let b = surface.b.xyz - surface.a.xyz;
    let c = surface.c.xyz - surface.a.xyz;
    let normal = cross(b, c);
    let divisor = dot(normal, direction);
    let area = dot(normal, normal);
    if (abs(divisor) < 1e-10 || area < 1e-20) { return vec2<f32>(0.0); }
    let onPlane = displacement - direction * (dot(normal, displacement) / divisor);
    let weightB = dot(cross(onPlane, c), normal) / area;
    let weightC = dot(cross(b, onPlane), normal) / area;
    return weightB * (surface.uvAB.zw - surface.uvAB.xy) + weightC * (surface.uvC.xy - surface.uvAB.xy);
}

fn filtered_map(ray: Ray, hit: Hit, surface: Triangle, footprint: Footprint) -> vec4<f32> {
    let id = u32(surface.b.w);
    if (id < layerStride) { return map_sample(hit.uv, surface.b.w); }
    let inverse = objects[hit.objectIndex].inverseWorld;
    let direction = (inverse * vec4<f32>(ray.direction, 0.0)).xyz;
    let delta = footprint.origin + hit.distance * footprint.direction;
    let dx = texture_gradient((inverse * vec4<f32>(delta[0], 0.0)).xyz, direction, surface);
    let dy = texture_gradient((inverse * vec4<f32>(delta[1], 0.0)).xyz, direction, surface);
    let index = i32(id % layerStride);
    if (id < 2u * layerStride) {
        return textureSampleGrad(wideLayers, imageSampler, hit.uv, index, dx, dy);
    }
    return textureSampleGrad(tallLayers, imageSampler, hit.uv, index, dx, dy);
}

fn shade_surface(ray: Ray, hit: Hit, shadows: bool, footprint: Footprint) -> vec4<f32> {
    let surface = triangles[hit.triangle];
    let material = surface.material;
    let base = filtered_map(ray, hit, surface, footprint);
    let ink = surface_print(ray, hit, surface);
    let color = mix(material.rgb * base.rgb, ink.rgb, ink.a);
    let sun = camera.sunAndTide.xyz;
    var sunlight = hit.diffuse * smoothstep(-0.10, 0.12, sun.z);
    if (shadows && sunlight > 0.0) {
        let point = ray.origin + ray.direction * (hit.distance - 0.003);
        if (trace(Ray(point, sun), 0.0, 500.0, true).triangle != 0xFFFFFFFFu) { sunlight = 0.0; }
    }
    let day = smoothstep(-0.13, 0.11, sun.z);
    let ambient = mix(vec3<f32>(0.045, 0.061, 0.088), vec3<f32>(0.32), day);
    let alpha = select(1.0, base.a * surface.uvC.w, surface.uvC.w >= 0.0);
    return vec4<f32>(color * (ambient + 0.68 * sunlight + material.a), alpha);
}

fn shade_layers(ray: Ray, first: Hit, limit: f32, shadows: bool, footprint: Footprint) -> vec4<f32> {
    var hit = first;
    var color = vec3<f32>(0.0);
    var transmittance = 1.0;
    for (var layer = 0u; layer < 8u; layer++) {
        if (hit.triangle == 0xFFFFFFFFu || hit.distance >= limit) { break; }
        let sample = shade_surface(ray, hit, shadows, footprint);
        color += transmittance * sample.a * sample.rgb;
        transmittance *= 1.0 - sample.a;
        if (transmittance <= 0.004) { break; }
        hit = trace(ray, hit.distance + max(1e-5, 2e-6 * hit.distance), limit, false);
    }
    return vec4<f32>(color, transmittance);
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
    let dx = dpdx(ray.direction);
    let dy = dpdy(ray.direction);
    let footprint = Footprint(mat2x3<f32>(), mat2x3<f32>(dx, dy));
    let hit = trace(ray, 0.0, 1200.0, false);
    let tide = camera.sunAndTide.w;
    let waterDepth = (tide - ray.origin.z) / min(-1e-7, ray.direction.z);
    let seesWater = ray.direction.z < -1e-7 && waterDepth > 0.0 && waterDepth < 1200.0;
    let viewLimit = select(1200.0, waterDepth, seesWater);
    let foreground = shade_layers(ray, hit, viewLimit, true, footprint);
    var background = sky(ray.direction);
    if (seesWater && foreground.a > 0.004) {
        let point = ray.origin + waterDepth * ray.direction;
        let phase = camera.countAndTime.y;
        let detail = 1.0 - smoothstep(25.0, 100.0, waterDepth);
        let normal = normalize(vec3<f32>(detail * 0.023 * sin(1.8 * point.x + phase),
            detail * 0.026 * cos(1.4 * point.y - 1.2 * phase), 1.0));
        let reflected = reflect(ray.direction, normal);
        let swellPhase = camera.swell.y + dot(point.xy - camera.optics.xy, camera.swell.zw);
        let swellSlope = abs(camera.swell.x * cos(swellPhase)) * length(camera.swell.zw);
        let weights = water_optics(camera.optics.z, swellSlope, dot(-ray.direction, normal));
        let sceneWeight = weights.y * camera.optics.w;
        var reflection = sky(reflected);
        if (reflected.z > 0.0 && sceneWeight > 0.004) {
            let secondary = Ray(point + vec3<f32>(0.0,0.0,0.006), reflected);
            let mirror = trace(secondary, 0.0, 300.0, false);
            if (mirror.triangle != 0xFFFFFFFFu) {
                let waterDx = waterDepth * (dx - ray.direction * (dx.z / ray.direction.z));
                let waterDy = waterDepth * (dy - ray.direction * (dy.z / ray.direction.z));
                let mirrorFootprint = Footprint(mat2x3<f32>(waterDx, waterDy),
                    mat2x3<f32>(reflect(dx, normal), reflect(dy, normal)));
                let seen = shade_layers(secondary, mirror, 300.0, false, mirrorFootprint);
                reflection = mix(reflection, seen.rgb + seen.a * reflection, sceneWeight);
            }
        }
        let fresnel = weights.x;
        var bed = hit;
        if (hit.distance < waterDepth) { bed = trace(ray, waterDepth, 1200.0, false); }
        let bedDepth = max(0.0, ray.direction.z * (waterDepth - bed.distance));
        let shallows = 1.0 - smoothstep(0.25, 4.0, bedDepth);
        let body = mix(vec3<f32>(0.015, 0.095, 0.17), vec3<f32>(0.075, 0.27, 0.27), shallows);
        background = mix(body, reflection, fresnel);
    }
    let color = foreground.rgb + foreground.a * background;
    return vec4<f32>(pow(clamp(color, vec3<f32>(0.0), vec3<f32>(1.0)), vec3<f32>(1.0/2.2)), 1.0);
}
`;

const objectWidth = 40;

function packedObjects(objects, order) {
  const packed = new Float32Array(order.length * objectWidth);
  for (let i = 0; i < order.length; i++) {
    const {mesh, chunk, printLayer, printRegion} = objects[order[i]];
    const world = mesh.matrixWorld;
    const at = i * objectWidth;
    packed.set(world.elements, at);
    packed.set(world.clone().invert().elements, at + 16);
    packed[at + 32] = chunk.nodeOffset / 8;
    packed[at + 33] = chunk.triangleOffset / triangleWidth;
    packed[at + 34] = chunk.hierarchy.nodes.length / 8;
    packed[at + 35] = printLayer;
    if (printRegion) packed.set(printRegion, at + 36);
  }
  return packed;
}

function packTriangles(chunk, packed) {
  const {data, hierarchy, triangleOffset} = chunk;
  for (let i = 0; i < hierarchy.order.length; i++) {
    const source = hierarchy.order[i] * triangleWidth;
    const target = triangleOffset + i * triangleWidth;
    for (let value = 0; value < triangleWidth; value++) packed[target + value] = data[source + value];
  }
}

function createRayGeometryBuffers(update, write) {
  let layout, triangles = new Float32Array(0), nodes = new Float32Array(0);
  return objects => {
    const chunks = objects.map(({chunk}) => chunk);
    const shifted = layout?.length !== chunks.length || layout.some((chunk, i) => chunk !== chunks[i]);
    if (shifted) {
      let trianglesUsed = 0, nodesUsed = 0;
      for (const chunk of chunks) {
        chunk.triangleOffset = trianglesUsed;
        chunk.nodeOffset = nodesUsed;
        trianglesUsed += chunk.data.length;
        nodesUsed += chunk.hierarchy.nodes.length;
      }
      if (triangles.length < trianglesUsed) triangles = new Float32Array(trianglesUsed);
      if (nodes.length < nodesUsed) nodes = new Float32Array(nodesUsed);
      for (const chunk of chunks) {
        packTriangles(chunk, triangles);
        nodes.set(chunk.hierarchy.nodes, chunk.nodeOffset);
      }
      update(1, nodes.subarray(0, nodesUsed));
      update(2, triangles.subarray(0, trianglesUsed));
      layout = chunks;
    } else {
      for (const chunk of chunks) {
        if (!chunk.changed) continue;
        packTriangles(chunk, triangles);
        write(1, chunk.nodeOffset, chunk.hierarchy.nodes);
        write(2, chunk.triangleOffset, triangles.subarray(chunk.triangleOffset, chunk.triangleOffset + chunk.data.length));
      }
    }
  };
}

export async function createModelicaRayViewport(canvas, signal) {
  const [adapter, response, waterOptics] = await Promise.all([
    navigator.gpu?.requestAdapter({powerPreference: 'high-performance'}),
    fetch(new URL('./assets/modelica-render/ray-triangle.wgsl', import.meta.url), {signal}),
    loadWaterOptics(signal),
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
  const module = device.createShaderModule({label: 'Modelica Ocean ray tracing', code: await response.text() + waterOptics + shader});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'pixel', targets: [{format}]},
  });
  const frame = new Float32Array(48);
  const uniform = device.createBuffer({size: frame.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const buffers = [uniform, null, null, null, null, null, null];
  const textures = rayTextures(device);
  const sceneCache = createRayScene(340000, textures.layer);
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
    render(scene, camera, {sun, tide = 0, simulationTime = 0, water} = {}) {
      if (pending >= 2) return;
      camera.updateMatrixWorld();
      const {objects: capture, count} = sceneCache.capture(scene, camera);
      uploadGeometry(capture);
      const top = rayTriangleHierarchy(rayObjectBounds(capture), 1);
      update(3, top.nodes);
      update(6, packedObjects(capture, top.order));
      frame[36] = count;
      frame[38] = top.nodes.length / 8;
      bindings ??= device.createBindGroup({layout: pipeline.getBindGroupLayout(0),
        entries: [...[0, 1, 2, 3, 6].map(binding => ({binding, resource: {buffer: buffers[binding]}})),
          ...textures.bindings]});
      frame.set(camera.matrixWorld.elements, 0);
      frame.set(camera.projectionMatrixInverse.elements, 16);
      if (sun) sun.toArray(frame, 32);
      frame[35] = tide;
      frame[37] = simulationTime;
      water?.swell.toArray(frame, 40);
      water?.center.toArray(frame, 44);
      frame[46] = water?.wind ?? 0;
      frame[47] = Number(water?.reflections ?? true);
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
