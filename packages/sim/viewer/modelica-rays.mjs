import {loadWaterOptics} from './modelica-water-optics.mjs';
import {clampLayerOffset, layerStride, rayTextures} from './modelica-ray-textures.mjs';
import {createRayScene, rayObjectBounds, rayTriangleHierarchy, refitRayHierarchy, triangleWidth} from './modelica-ray-scene.mjs';
import {rayWaterBindings, rayWaterShader} from './modelica-ray-water.mjs';
import {rayCaustics} from './modelica-ray-caustics.mjs';
import {rayCoverageTile, rayCoverageTiles} from './modelica-ray-sampling.mjs';

const settings = (name, source) => ['X', 'Y', 'Z'].map((axis, i) =>
  'p[rumoca_p_' + name + axis.toLowerCase() + '] = ' + source + '[' + i + '];').join('\n');

const shader = `
struct Camera {
    world: mat4x4<f32>,
    inverseProjection: mat4x4<f32>,
    sunAndTide: vec4<f32>,
    countAndTime: vec4<f32>,
    optics: vec4<f32>,
    coverage: vec4<f32>,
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
    instanceTint: vec4<f32>,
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
@group(0) @binding(9) var<storage, read> coverageTiles: array<u32>;
@group(0) @binding(10) var clamped_image_sampler: sampler;

const layerStride = ${layerStride}u;
const clampLayerOffset = ${clampLayerOffset}u;

fn map_sample_with(uv: vec2<f32>, id: u32, filtering: sampler) -> vec4<f32> {
    let index = i32(id % layerStride);
    switch (id / layerStride) {
        case 1u: { return textureSampleLevel(wideLayers, filtering, uv, index, 0.0); }
        case 2u: { return textureSampleLevel(tallLayers, filtering, uv, index, 0.0); }
        default: { return textureSampleLevel(layers, filtering, uv, index, 0.0); }
    }
}

fn map_sample(uv: vec2<f32>, encoded: f32) -> vec4<f32> {
    let id = u32(encoded);
    if (id >= clampLayerOffset) {
        return map_sample_with(uv, id - clampLayerOffset, clamped_image_sampler);
    }
    return map_sample_with(uv, id, imageSampler);
}

fn world_sun() -> vec3<f32> {
    let s = camera.sunAndTide.xyz;
    return select(s, vec3<f32>(s.x, s.z, -s.y), camera.optics.w > 0.5);
}

fn triangle_hit(ray: Ray, triangle: Triangle, world: mat4x4<f32>) -> vec4<f32> {
    let a = (world * vec4<f32>(triangle.a.xyz, 1.0)).xyz;
    let bWorld = (world * vec4<f32>(triangle.b.xyz, 1.0)).xyz;
    let cWorld = (world * vec4<f32>(triangle.c.xyz, 1.0)).xyz;
    let sun = world_sun();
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

fn sky(direction: vec3<f32>, footprint: f32) -> vec3<f32> {
    let color = cloudy_sky(direction, footprint);
    return pow(max(vec3<f32>(0.0), color), vec3<f32>(2.2));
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

fn filtered_map_with(ray: Ray, hit: Hit, surface: Triangle, footprint: Footprint,
    id: u32, filtering: sampler) -> vec4<f32> {
    if (id < layerStride) { return map_sample_with(hit.uv, id, filtering); }
    let inverse = objects[hit.objectIndex].inverseWorld;
    let direction = (inverse * vec4<f32>(ray.direction, 0.0)).xyz;
    let delta = footprint.origin + hit.distance * footprint.direction;
    let dx = texture_gradient((inverse * vec4<f32>(delta[0], 0.0)).xyz, direction, surface);
    let dy = texture_gradient((inverse * vec4<f32>(delta[1], 0.0)).xyz, direction, surface);
    let index = i32(id % layerStride);
    if (id < 2u * layerStride) {
        return textureSampleGrad(wideLayers, filtering, hit.uv, index, dx, dy);
    }
    return textureSampleGrad(tallLayers, filtering, hit.uv, index, dx, dy);
}

fn filtered_map(ray: Ray, hit: Hit, surface: Triangle, footprint: Footprint) -> vec4<f32> {
    let id = u32(surface.b.w);
    if (id >= clampLayerOffset) {
        return filtered_map_with(ray, hit, surface, footprint, id - clampLayerOffset, clamped_image_sampler);
    }
    return filtered_map_with(ray, hit, surface, footprint, id, imageSampler);
}

fn shade_surface(ray: Ray, hit: Hit, shadows: bool, submerged: bool, footprint: Footprint) -> vec4<f32> {
    let surface = triangles[hit.triangle];
    let material = surface.material;
    let base = filtered_map(ray, hit, surface, footprint);
    let ink = surface_print(ray, hit, surface);
    let color = mix(material.rgb * base.rgb * objects[hit.objectIndex].instanceTint.rgb, ink.rgb, ink.a);
    let sun = world_sun();
    var sunlight = hit.diffuse * smoothstep(-0.10, 0.12, camera.sunAndTide.z);
    if (shadows && !submerged && sunlight > 0.0) {
        let point = ray.origin + ray.direction * (hit.distance - 0.003);
        if (trace(Ray(point, sun), 0.0, 500.0, true).triangle != 0xFFFFFFFFu) { sunlight = 0.0; }
    }
    let day = smoothstep(-0.13, 0.11, camera.sunAndTide.z);
    let ambient = mix(vec3<f32>(0.012, 0.017, 0.028) * (0.13 + 0.87 * water_camera.moonlight),
        vec3<f32>(0.32), day);
    let alpha = select(1.0, base.a * surface.uvC.w, surface.uvC.w >= 0.0);
    if (submerged) {
        let point = ray.origin + ray.direction * hit.distance;
        let transform = objects[hit.objectIndex].world;
        let b = (transform * vec4<f32>(surface.b.xyz - surface.a.xyz, 0.0)).xyz;
        let c = (transform * vec4<f32>(surface.c.xyz - surface.a.xyz, 0.0)).xyz;
        let outward = normalize(cross(b, c));
        let normal = select(outward, -outward, dot(outward, ray.direction) > 0.0);
        let depth = max(0.0, camera.sunAndTide.w - point.z);
        let illumination = mix(0.012 + 0.028 * water_camera.moonlight, 1.0, day);
        let direct = solar_irradiance(point, normal);
        // The directional ray bundle supplies the direct term. Surface supplies ambient and attenuation.
        return vec4<f32>(water_color(color * illumination, point, normal, 0.55 * direct, hit.distance, depth), alpha);
    }
    return vec4<f32>(color * (ambient + 0.68 * sunlight + material.a), alpha);
}

fn shade_layers(ray: Ray, first: Hit, limit: f32, shadows: bool, submerged: bool, footprint: Footprint) -> vec4<f32> {
    var hit = first;
    var color = vec3<f32>(0.0);
    var transmittance = 1.0;
    for (var layer = 0u; layer < 8u; layer++) {
        if (hit.triangle == 0xFFFFFFFFu || hit.distance >= limit) { break; }
        let sample = shade_surface(ray, hit, shadows, submerged, footprint);
        color += transmittance * sample.a * sample.rgb;
        transmittance *= 1.0 - sample.a;
        if (transmittance <= 0.004) { break; }
        hit = trace(ray, hit.distance + max(1e-5, 2e-6 * hit.distance), limit, false);
    }
    return vec4<f32>(color, transmittance);
}

fn through_water(ray: Ray, hit: Hit, optical: array<f32, environment_y_count>, footprint: Footprint) -> vec3<f32> {
    let distance = optical[environment_y_distance];
    let seesSurface = distance > 0.0 && distance < 1200.0;
    let viewLimit = select(1200.0, distance, seesSurface);
    let foreground = shade_layers(ray, hit, viewLimit, true, true, footprint);
    var background = vec3<f32>(0.0);
    if (seesSurface && foreground.a > 0.004) {
        let normal = normalize(vec3<f32>(-optical[environment_y_slopeEast], -optical[environment_y_slopeNorth], 1.0));
        let point = ray.origin + distance * ray.direction;
        let incoming = optical[environment_y_incidentCos];
        let outgoing = optical[environment_y_refractedCos];
        let transmitted = optical[environment_y_transmission];
        if (transmitted > 0.004) {
            let air = Ray(point + 0.006 * normal,
                normalize(1.333 * ray.direction + (outgoing - 1.333 * incoming) * normal));
            let beyond = trace(air, 0.0, 700.0, false);
            let scene = shade_layers(air, beyond, 700.0, false, false, footprint);
            if (scene.a > 0.004) {
                let cone = max(length(footprint.direction[0]), length(footprint.direction[1]));
                background = transmitted * (scene.rgb + scene.a * sky(air.direction, cone));
            } else {
                background = transmitted * scene.rgb;
            }
        }
    }
    let waterColor = water_color(background, ray.origin + min(34.0, viewLimit) * ray.direction,
        vec3<f32>(0.0), 0.0, viewLimit, 0.0);
    let shafts = water_sun_beam(ray.origin, ray.direction, min(viewLimit, hit.distance),
        camera.sunAndTide.xyz, camera.sunAndTide.w, water_camera.wave_time, u32(water_camera.reflection_enabled.z));
    return foreground.rgb + foreground.a * waterColor + shafts;
}

struct Pixel {
    @builtin(position) clip: vec4<f32>,
    @location(0) screen: vec2<f32>,
};
@vertex fn fullscreen(@builtin(vertex_index) i: u32) -> Pixel {
    let screen = array(vec2<f32>(-1.0,-1.0), vec2<f32>(3.0,-1.0), vec2<f32>(-1.0,3.0))[i];
    return Pixel(vec4<f32>(screen, 0.0, 1.0), screen);
}
fn camera_direction(screen: vec2<f32>) -> vec3<f32> {
    return normalize((camera.inverseProjection * vec4<f32>(screen, 1.0, 1.0)).xyz);
}
fn ray_pixel(cameraRay: vec3<f32>, footprint: Footprint) -> vec3<f32> {
    let direction = normalize((camera.world * vec4<f32>(cameraRay, 0.0)).xyz);
    if (camera.optics.w > 0.5) {
        let landRay = Ray(camera.world[3].xyz, direction);
        let near = camera.optics.z / max(0.001, -cameraRay.z);
        let first = trace(landRay, near, 20000.0, false);
        let land = shade_layers(landRay, first, 20000.0, true, false, footprint);
        let cone = max(length(footprint.direction[0]), length(footprint.direction[1]));
        let horizon = sky(vec3<f32>(direction.x, -direction.z, direction.y), cone);
        return land.rgb + land.a * horizon;
    }
    let start = water_ray_origin(camera.world[3].xyz, direction, camera.optics.z / max(0.001, -cameraRay.z));
    let ray = Ray(start.xyz, direction);
    let dx = footprint.direction[0];
    let dy = footprint.direction[1];
    let hit = trace(ray, 0.0, 1200.0, false);
    let water = sample_water(ray.origin, ray.direction, start.w);
    let optical = ocean_sample(ray.origin, ray.direction, water, start.w);
    if (start.w > 0.0) {
        return through_water(ray, hit, optical, footprint);
    }
    let waterDepth = optical[environment_y_distance];
    let seesWater = ray.direction.z < -1e-7 && waterDepth > 0.0 && waterDepth < 1200.0;
    let viewLimit = select(1200.0, waterDepth, seesWater);
    let foreground = shade_layers(ray, hit, viewLimit, true, false, footprint);
    if (foreground.a <= 0.004) { return foreground.rgb; }
    let cone = max(length(dx), length(dy));
    var background = vec3<f32>(0.0);
    if (seesWater) {
        let point = ray.origin + waterDepth * ray.direction;
        let normal = normalize(vec3<f32>(-water.geometry.yz, 1.0));
        let reflected = reflect(ray.direction, normal);
        let weights = water_optics(camera.optics.x, length(water.geometry.yz), dot(-ray.direction, normal));
        let sceneWeight = weights.y * camera.optics.y;
        var reflection = sky(reflected, cone);
        if (reflected.z > 0.0 && sceneWeight > 0.004) {
            let secondary = Ray(point + vec3<f32>(0.0,0.0,0.006), reflected);
            let mirror = trace(secondary, 0.0, 300.0, false);
            if (mirror.triangle != 0xFFFFFFFFu) {
                let waterDx = waterDepth * (dx - ray.direction * (dx.z / ray.direction.z));
                let waterDy = waterDepth * (dy - ray.direction * (dy.z / ray.direction.z));
                let mirrorFootprint = Footprint(mat2x3<f32>(waterDx, waterDy),
                    mat2x3<f32>(reflect(dx, normal), reflect(dy, normal)));
                let seen = shade_layers(secondary, mirror, 300.0, false, false, mirrorFootprint);
                reflection = mix(reflection, seen.rgb + seen.a * reflection, sceneWeight);
            }
        }
        let fresnel = weights.x;
        let shallows = optical[environment_y_shallows];
        let day = optical[environment_y_daylight];
        let body = mix(vec3<f32>(0.015, 0.095, 0.17), vec3<f32>(0.075, 0.27, 0.27), shallows)
            * (day * day) * mix(0.13 + 0.87 * water_camera.moonlight, 1.0,
                smoothstep(-0.12, 0.1, camera.sunAndTide.z));
        background = mix(body, reflection, fresnel);
        if (water_camera.wave_modes.w > 0.0) {
            background = mix(background, vec3<f32>(0.62, 0.73, 0.76) * day * day, optical[environment_y_foam]);
        }
    } else {
        background = sky(ray.direction, cone);
    }
    return foreground.rgb + foreground.a * background;
}

@fragment fn pixel(in: Pixel) -> @location(0) vec4<f32> {
    let ray = camera_direction(in.screen);
    let world = normalize((camera.world * vec4<f32>(ray, 0.0)).xyz);
    let footprint = Footprint(mat2x3<f32>(), mat2x3<f32>(dpdx(world), dpdy(world)));
    let tile = vec2<u32>(in.clip.xy) / ${rayCoverageTile}u;
    let covered = coverageTiles[tile.y * u32(camera.coverage.z) + tile.x] != 0u;
    let samples = select(1u, 4u, covered);
    // Rotating these positions gives four distinct samples along either screen axis.
    let offsets = array(vec2<f32>(-0.375, -0.125), vec2<f32>(0.125, -0.375),
        vec2<f32>(0.375, 0.125), vec2<f32>(-0.125, 0.375));
    var color = vec3<f32>(0.0);
    for (var i = 0u; i < samples; i++) {
        let sample = select(ray, camera_direction(in.screen + offsets[i] * camera.coverage.xy), covered);
        color += ray_pixel(sample, footprint);
    }
    return vec4<f32>(pow(clamp(color / f32(samples), vec3<f32>(0.0), vec3<f32>(1.0)), vec3<f32>(1.0/2.2)), 1.0);
}
`;

const objectWidth = 44;
const neutralInstanceTint = [1, 1, 1];

function createRayObjectBuffer() {
  let packed, previous, layout;
  return (objects, order) => {
    if (layout !== order) {
      packed = new Float32Array(order.length * objectWidth);
      previous = new Array(order.length);
      layout = order;
    }
    for (let i = 0; i < order.length; i++) {
      const object = objects[order[i]];
      const {mesh, chunk, printLayer, printRegion, world = mesh.matrixWorld, inverseWorld,
        instanceTint = neutralInstanceTint} = object;
      const at = i * objectWidth;
      const node = chunk.nodeOffset / 8, triangle = chunk.triangleOffset / triangleWidth;
      if (previous[i] === object && packed[at + 32] === node && packed[at + 33] === triangle) continue;
      packed.set(world.elements, at);
      packed.set((inverseWorld ?? world.clone().invert()).elements, at + 16);
      packed[at + 32] = node;
      packed[at + 33] = triangle;
      packed[at + 34] = chunk.hierarchy.nodes.length / 8;
      packed[at + 35] = printLayer;
      if (printRegion) packed.set(printRegion, at + 36);
      packed.set(instanceTint, at + 40);
      previous[i] = object.world && !printLayer ? object : undefined;
    }
    return packed;
  };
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
    const chunks = [...new Set(objects.map(({chunk}) => chunk))];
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

function sceneHierarchy() {
  let hierarchy, layout, refits = 0;
  return objects => {
    const bounds = rayObjectBounds(objects);
    // A changed roster needs new leaf indices. Periodically regroup moving
    // objects so their bounds can rejoin nearby static geometry.
    if (layout?.length !== objects.length || refits >= 120 ||
        objects.some(({mesh, chunk}, index) => mesh !== layout[index].mesh || chunk !== layout[index].chunk)) {
      hierarchy = rayTriangleHierarchy(bounds, 1);
      layout = objects;
      refits = 0;
    } else {
      refitRayHierarchy(hierarchy, bounds);
      refits++;
    }
    return hierarchy;
  };
}

export async function createModelicaRayViewport(canvas, signal, {ocean = true} = {}) {
  const [adapter, response, waterOptics, waterShader] = await Promise.all([
    navigator.gpu?.requestAdapter({powerPreference: 'high-performance'}),
    fetch(new URL('./assets/modelica-render/ray-triangle.wgsl', import.meta.url), {signal}),
    loadWaterOptics(signal),
    rayWaterShader(signal),
  ]);
  if (!adapter || !response.ok) throw new Error('Ray tracing needs WebGPU and the Modelica ray shader.');
  const device = await adapter.requestDevice();
  if (signal.aborted) {
    device.destroy();
    signal.throwIfAborted();
  }
  signal.addEventListener('abort', () => device.destroy(), {once: true});
  const format = navigator.gpu.getPreferredCanvasFormat(), context = canvas.getContext('webgpu');
  context.configure({device, format, alphaMode: 'premultiplied'});
  const module = device.createShaderModule({
    label: 'Modelica Ocean ray tracing', code: await response.text() + waterOptics + waterShader + rayCaustics + shader,
  });
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'pixel', targets: [{format}]},
  });
  const frame = new Float32Array(48);
  const uniform = device.createBuffer({size: frame.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const buffers = [uniform, null, null, null, null, null, null];
  const textures = rayTextures(device);
  const waterBindings = await rayWaterBindings(device, pipeline);
  const storageLimit = Math.min(device.limits.maxStorageBufferBindingSize, device.limits.maxBufferSize);
  // Buffers grow by powers of two. Use the largest size that can still be bound.
  const triangleLimit = Math.floor(2 ** Math.floor(Math.log2(storageLimit)) /
    (triangleWidth * Float32Array.BYTES_PER_ELEMENT));
  const sceneCache = createRayScene(triangleLimit, textures.layer, Math.min(600000, Math.floor(.65 * triangleLimit)));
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
  const buildHierarchy = sceneHierarchy();
  const packedObjects = createRayObjectBuffer();
  const coverage = rayCoverageTiles();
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
    render(scene, camera, oceanFrame = {}) {
      if (pending >= 2) return;
      const {sun, tide = 0, simulationTime = 0, water} = oceanFrame;
      camera.updateMatrixWorld();
      const {objects: capture, count} = sceneCache.capture(scene, camera);
      uploadGeometry(capture);
      const top = buildHierarchy(capture);
      update(3, top.nodes);
      update(6, packedObjects(capture, top.order));
      update(9, coverage(capture, camera, canvas.width, canvas.height));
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
      frame[40] = water?.wind ?? oceanFrame.waves?.wind ?? 0;
      frame[41] = Number(water?.reflections ?? true);
      frame[42] = camera.near;
      frame[43] = Number(!ocean);
      frame.set([2 / canvas.width, 2 / canvas.height, Math.ceil(canvas.width / rayCoverageTile)], 44);
      device.queue.writeBuffer(uniform, 0, frame);
      const encoder = device.createCommandEncoder();
      const waterGroup = waterBindings(encoder, camera.position, oceanFrame);
      const pass = encoder.beginRenderPass({colorAttachments: [{
        view: context.getCurrentTexture().createView(), loadOp: 'clear', storeOp: 'store',
      }]});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindings);
      pass.setBindGroup(1, waterGroup);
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
