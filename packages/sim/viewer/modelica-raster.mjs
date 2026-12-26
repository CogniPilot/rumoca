import {loadWaterOptics} from './modelica-water-optics.mjs';
// Three.js supplies asset objects and transforms. WebGPU owns the draw and
// Rumoca's generated Modelica function evaluates each shaded sample.
import {BackSide, Color, FrontSide, Frustum, Matrix3, Matrix4, SRGBColorSpace, Vector3} from './vendor/three.module.mjs';
import {modelicaDiagnostics} from './modelica-diagnostics.mjs';
import {modelicaMeshBuffers} from './modelica-mesh-buffers.mjs';
import {presentedGeometry} from './presented-geometry.mjs';
import {modelicaColorTextures, modelicaTextureAddress, modelicaTextureSamplers} from './modelica-textures.mjs';
import {modelicaShadows, shadowEntries} from './modelica-shadows.mjs';
import {modelicaReflections} from './modelica-reflections.mjs';
import {modelicaWaterTarget} from './modelica-water-target.mjs';
import {modelicaSpray} from './modelica-spray.mjs';
import {underwaterLight} from './modelica-underwater-light.mjs';

const raster = `
struct Frame {
    view_projection: mat4x4<f32>,
    up: vec4<f32>,
    sun_and_tide: vec4<f32>,
    eye_and_depth: vec4<f32>,
    lamps: array<Lamp, 2>,
    optics: vec4<f32>,
    sun_projection: mat4x4<f32>,
    day_lighting: vec4<f32>,
    local_lamps: array<LocalLamp, 4>,
    beacon_origin: vec4<f32>,
    beacon_axis: vec4<f32>,
    rain: vec4<f32>,
    moonlight: vec4<f32>,
};
struct Lamp {
    position_and_power: vec4<f32>,
    axis_and_cone: vec4<f32>,
};
struct LocalLamp {
    position_and_intensity: vec4<f32>,
    color_and_range: vec4<f32>,
    direction_and_cone: vec4<f32>,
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
    shadow_receiver: f32,
    bump_scale: f32,
    surface_side: f32,
    normal_scale: vec2<f32>,
    winding: f32,
};
@group(0) @binding(0) var<uniform> frame: Frame;
@group(0) @binding(1) var<storage, read> objects: array<Object>;
@group(0) @binding(2) var shadow_map: texture_depth_2d;
@group(0) @binding(3) var shadow_sampler: sampler_comparison;
@group(1) @binding(0) var image: texture_2d<f32>;
@group(1) @binding(1) var image_sampler: sampler;
@group(1) @binding(2) var relief_image: texture_2d<f32>;
@group(1) @binding(3) var print_image: texture_2d<f32>;
@group(1) @binding(4) var normal_image: texture_2d<f32>;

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

fn sun_visibility(point: vec3<f32>, normal: vec3<f32>) -> f32 {
    let offset = point + frame.optics.z * normal;
    let clip = frame.sun_projection * vec4<f32>(offset, 1.0);
    let uv = 0.5 + clip.xy * vec2<f32>(0.5, -0.5);
    let z = 0.5 * (1.0 + clip.z) - 0.00022;
    let edge = min(min(uv.x, uv.y), min(1.0 - uv.x, 1.0 - uv.y));
    if (edge <= 0.002 || z <= 0.0 || z >= 1.0) { return 1.0; }
    let texel = 0.8 * frame.optics.y;
    let a = textureSampleCompareLevel(shadow_map, shadow_sampler, uv + vec2<f32>(texel, texel), z);
    let b = textureSampleCompareLevel(shadow_map, shadow_sampler, uv + vec2<f32>(-texel, texel), z);
    let c = textureSampleCompareLevel(shadow_map, shadow_sampler, uv + vec2<f32>(texel, -texel), z);
    let d = textureSampleCompareLevel(shadow_map, shadow_sampler, uv - vec2<f32>(texel), z);
    return mix(1.0, 0.25 * (a + b + c + d), smoothstep(0.002, 0.08, edge));
}

fn bump_normal(n: vec3<f32>, uv: vec2<f32>, ux: vec2<f32>, uy: vec2<f32>,
    px: vec3<f32>, py: vec3<f32>, scale: f32) -> vec3<f32> {
    let h = textureSampleGrad(relief_image, image_sampler, uv, ux, uy).r;
    let hx = textureSampleGrad(relief_image, image_sampler, uv + ux, ux, uy).r - h;
    let hy = textureSampleGrad(relief_image, image_sampler, uv + uy, ux, uy).r - h;
    let tx = cross(py, n);
    let ty = cross(n, px);
    let det = dot(px, tx);
    if (abs(det) < 1e-10) { return n; }
    return normalize(abs(det) * n - sign(det) * scale * (hx * tx + hy * ty));
}

fn mapped_normal(n: vec3<f32>, uv: vec2<f32>, ux: vec2<f32>, uy: vec2<f32>,
    px: vec3<f32>, py: vec3<f32>, scale: vec2<f32>) -> vec3<f32> {
    let a = cross(py, n);
    let b = cross(n, px);
    let tangent = a * ux.x + b * uy.x;
    let bitangent = a * ux.y + b * uy.y;
    let length_squared = max(dot(tangent, tangent), dot(bitangent, bitangent));
    if (length_squared < 1e-12) { return n; }
    let sample = textureSampleGrad(normal_image, image_sampler, uv, ux, uy).rgb * 2.0 - 1.0;
    let surface = (tangent * sample.x * scale.x + bitangent * sample.y * scale.y) * inverseSqrt(length_squared);
    return normalize(surface + n * sample.z);
}

fn local_lighting(point: vec3<f32>, normal: vec3<f32>) -> vec3<f32> {
    var result = vec3<f32>(0.0);
    for (var i = 0u; i < 4u; i++) {
        let lamp = frame.local_lamps[i];
        if (lamp.position_and_intensity.w <= 0.0) { continue; }
        let offset = point - lamp.position_and_intensity.xyz;
        let range = max(0.01, length(offset));
        let max_range = lamp.color_and_range.w;
        if (range >= max_range) { continue; }
        let direction = offset / range;
        let cosine = dot(direction, lamp.direction_and_cone.xyz);
        let cone = select(smoothstep(lamp.direction_and_cone.w, min(1.0, lamp.direction_and_cone.w + 0.09), cosine),
            1.0, lamp.direction_and_cone.w < 0.0);
        let falloff = 1.0 - smoothstep(0.68 * max_range, max_range, range);
        let irradiance = lamp.position_and_intensity.w * max(0.0, -dot(normal, direction)) * cone * falloff / (1.0 + range * range);
        result += lamp.color_and_range.rgb * irradiance;
    }
    return result;
}

@fragment fn fragment(in: SurfaceVertex, @builtin(front_facing) raster_front: bool) -> @location(0) vec4<f32> {
    let object = objects[in.object_index];
    let front = raster_front == (object.winding > 0.0);
    let vertex_color = mix(vec3<f32>(1.0), in.vertex_color, object.vertex_color_weight);
    let p = in.world_position;
    let normal = normalize(in.normal) * select(-1.0, 1.0, front);
    let uv_dx = dpdx(in.uv);
    let uv_dy = dpdy(in.uv);
    let dx = dpdx(p);
    let dy = dpdy(p);
    if (object.surface_side * select(-1.0, 1.0, front) < 0.0) { discard; }
    var base = textureSampleGrad(image, image_sampler, in.uv, uv_dx, uv_dy) * object.tint * vec4<f32>(vertex_color, 1.0);
    var shading_normal = normal;
    if (object.terrain > 0.5) {
        let transform = mat2x2<f32>(vec2<f32>(0.78, -0.626), vec2<f32>(0.626, 0.78));
        let coarse = 0.094 * p.xy + vec2<f32>(0.74, 0.23);
        let fine = 0.19 * (transform * p.xy) + vec2<f32>(0.38, 0.77);
        let coarse_sample = textureSampleGrad(image, image_sampler, coarse, 0.094 * dx.xy, 0.094 * dy.xy).rgb;
        let fine_sample = textureSampleGrad(image, image_sampler, fine, 0.19 * (transform * dx.xy), 0.19 * (transform * dy.xy)).rgb;
        let blend = smoothstep(-0.6, 0.6, sin(0.29 * p.x) * sin(0.34 * p.y));
        base = vec4<f32>(mix(coarse_sample, fine_sample, blend) * mix(vec3<f32>(1.0), vertex_color, 0.58), 1.0);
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
    } else if (any(object.normal_scale != vec2<f32>(0.0))) {
        shading_normal = mapped_normal(normal, in.uv, uv_dx, uv_dy, dx, dy, object.normal_scale);
    } else if (object.bump_scale != 0.0) {
        shading_normal = bump_normal(normal, in.uv, uv_dx, uv_dy, dx, dy, object.bump_scale);
    }
    let shore_height = in.height - frame.sun_and_tide.w;
    if (base.a < object.alpha_cutoff || shore_height * frame.optics.w < 0.0) { discard; }
    var fabric = vec2<f32>(0.0);
    if (object.woven_fabric > 0.0) {
        fabric = vec2<f32>(base.a, textureSampleGrad(relief_image, image_sampler, in.uv, uv_dx, uv_dy).r);
    }
    let ink = sample_print(in.uv, uv_dx, uv_dy, object.print_uv, front);
    let depth = frame.up.w * max(0.0, -shore_height);
    let eye_depth = frame.eye_and_depth.w;
    let water_segment = abs(in.height - dot(frame.eye_and_depth.xyz, frame.up.xyz));
    let submerged = select(depth, eye_depth, eye_depth > 0.0);
    let fraction = select(clamp(submerged / max(0.0001, water_segment), 0.0, 1.0), 1.0, depth > 0.0 && eye_depth > 0.0);
    let water_path = fraction * distance(p, frame.eye_and_depth.xyz);
    let daylight = mix(0.15, 1.0, smoothstep(-0.10, 0.08, frame.sun_and_tide.z));
    let lunar_fill = mix(0.3 + 0.7 * frame.moonlight.x, 1.0, smoothstep(-0.10, 0.08, frame.sun_and_tide.z));
    let water_light = daylight * lunar_fill * exp(-0.045 * frame.eye_and_depth.w);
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
    var facing = dot(shading_normal, normalize(frame.sun_and_tide.xyz));
    if (object.shadow_receiver > 0.0 && frame.optics.y > 0.0 && facing > 0.0) {
        facing *= sun_visibility(p, normal);
    }
    let normal_up = dot(shading_normal, frame.up.xyz);
    let indoor_lights = local_lighting(p, shading_normal);
    let local = max(max(indoor_lights.r, indoor_lights.g), indoor_lights.b);
    let sun_amount = frame.day_lighting.w;
    let moon = frame.moonlight.x * (1.0 - sun_amount) * max(0.0, -facing) * 0.048;
    let direct = 0.64 * max(0.0, facing);
    let ambient = 0.48 + 0.18 * normal_up;
    let night = vec3<f32>(0.026, 0.035, 0.056) * (0.13 + 0.87 * frame.moonlight.x);
    let day_color = ambient * mix(night, vec3<f32>(1.0), sun_amount) +
        direct * sun_amount * frame.day_lighting.rgb + vec3<f32>(0.51, 0.68, 1.0) * moon;
    let gain = (day_color + indoor_lights + vec3<f32>(object.emission + lamp_light)) /
        (ambient + direct + object.emission + lamp_light + local);
    let color = shade_surface(base.rgb, normal_up, facing, object,
        shore_height, water_path, depth, water_light, lamp_light + local, p.xy, fabric, ink);
    let illumination = pow(max(vec3<f32>(0.0), gain), vec3<f32>(1.0 / 2.2));
    var shaft = vec3<f32>(0.0);
    if (eye_depth > 0.0 && water_path > 0.0) {
        shaft = water_sun_beam(frame.eye_and_depth.xyz, normalize(p - frame.eye_and_depth.xyz), water_path,
            frame.sun_and_tide.xyz, frame.sun_and_tide.w, frame.optics.x, u32(frame.beacon_axis.w));
    }
    return vec4<f32>(color * illumination + shaft, base.a);
}
struct BeaconVertex {
    @builtin(position) clip: vec4<f32>,
    @location(0) position: vec2<f32>,
};

@vertex fn beacon_vertex(@builtin(vertex_index) vertex: u32) -> BeaconVertex {
    let points = array<vec2<f32>, 4>(vec2<f32>(0.0, -1.0), vec2<f32>(0.0, 1.0),
        vec2<f32>(68.0, -1.0), vec2<f32>(68.0, 1.0));
    let p = points[vertex];
    let origin = frame.beacon_origin.xyz;
    let axis = frame.beacon_axis.xyz;
    let plane = cross(axis, origin - frame.eye_and_depth.xyz);
    let lateral = plane / max(0.0001, length(plane));
    let world = origin + p.x * axis + lateral * p.y * (0.52 + 0.069 * p.x);
    var clip = frame.view_projection * vec4<f32>(world, 1.0);
    clip.z = 0.5 * (clip.z + clip.w);
    return BeaconVertex(clip, p);
}

@fragment fn beacon_fragment(in: BeaconVertex) -> @location(0) vec4<f32> {
    let haze = exp(-4.8 * in.position.y * in.position.y - 0.062 * in.position.x) *
        (1.0 - smoothstep(45.0, 68.0, in.position.x));
    return vec4<f32>(vec3<f32>(1.0, 0.91, 0.68) * haze * frame.beacon_origin.w, 0.0);
}

struct RainVertex {
    @builtin(position) clip: vec4<f32>,
    @location(0) opacity: f32,
};

@vertex fn rain_vertex(@location(0) seed: vec3<f32>, @builtin(vertex_index) index: u32) -> RainVertex {
    let span = vec3<f32>(28.0, 28.0, 18.0);
    let snow = frame.moonlight.y;
    let speed = mix(9.0 + 4.0 * seed.x, 0.7 + 0.65 * seed.x, snow);
    let eye = frame.eye_and_depth.xyz;
    let drift = vec3<f32>(frame.rain.zw, -frame.optics.x * speed);
    let volume = seed + (drift - eye) / span + 0.5;
    var point = eye + (fract(volume) - 0.5) * span;
    point += f32(index & 1u) * mix(vec3<f32>(-frame.rain.xy, speed) * 0.017, vec3<f32>(0.045, 0.0, 0.055), snow);
    var clip = frame.view_projection * vec4<f32>(point, 1.0);
    clip.z = 0.5 * (clip.z + clip.w);
    let opacity = frame.moonlight.z * (0.23 + 0.16 * seed.y + 0.21 * snow) * (1.0 - smoothstep(10.0, 14.0, distance(point, eye))) *
        smoothstep(0.0, 0.12, point.z - frame.sun_and_tide.w);
    return RainVertex(clip, opacity);
}

@fragment fn rain_fragment(in: RainVertex) -> @location(0) vec4<f32> {
    return vec4<f32>(0.67, 0.76, 0.83, in.opacity);
}
`;

function upload(device, data, kind) {
  const buffer = device.createBuffer({size: data.byteLength, usage: kind | GPUBufferUsage.COPY_DST});
  device.queue.writeBuffer(buffer, 0, data);
  return buffer;
}

// Storage-array stride of the WGSL Object, including the final alignment padding.
const objectFloats = 48;

function materialValues(material) {
  const {color, emissive, emissiveIntensity, alphaTest, opacity, vertexColors} = material;
  const {terrainTextures, surfaceAppearance} = material.userData;
  const {print, wovenFabric} = surfaceAppearance ?? {};
  return [color?.r, color?.g, color?.b, emissive?.r, emissive?.g, emissive?.b,
    emissiveIntensity, alphaTest, opacity, vertexColors, terrainTextures?.ready.value, wovenFabric, material.bumpMap?.image, material.bumpScale,
    material.normalMap?.image, material.normalScale?.x, material.normalScale?.y, material.side, ...(print?.uv ?? [])];
}

function writeObject(world, material, data, at, normalTransform, tint, receiveShadow) {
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
  data[at + 41] = Number(receiveShadow);
  data[at + 42] = material.bumpMap?.image && !appearance?.wovenFabric ? material.bumpScale : 0;
  const side = material.side === FrontSide ? 1 : material.side === BackSide ? -1 : 0;
  data[at + 43] = side;
  data[at + 44] = material.normalMap?.image ? material.normalScale.x : 0;
  data[at + 45] = material.normalMap?.image ? material.normalScale.y : 0;
  data[at + 46] = world.determinant() < 0 ? -1 : 1;
}

export async function createModelicaRaster(canvas, {up = [0, 1, 0], ocean = false, signal, sampleCount = 1} = {}) {
  const shaderUrl = new URL('./assets/modelica-render/surface.wgsl', import.meta.url);
  const requests = [navigator.gpu?.requestAdapter({powerPreference: 'high-performance'}), fetch(shaderUrl)];
  if (ocean) requests.push(fetch(new URL('./assets/modelica-render/ocean.wgsl', import.meta.url)), loadWaterOptics(signal));
  const [adapter, response, oceanResponse, waterOptics] = await Promise.all(requests);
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
  const module = device.createShaderModule({code: await response.text() + underwaterLight + raster + shadowEntries});
  const visibility = GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT;
  const objectBindings = [
    {binding: 0, visibility, buffer: {type: 'uniform'}},
    {binding: 1, visibility, buffer: {type: 'read-only-storage'}},
  ];
  const shadowFrameLayout = device.createBindGroupLayout({entries: objectBindings});
  const frameLayout = device.createBindGroupLayout({entries: [...objectBindings,
    {binding: 2, visibility: GPUShaderStage.FRAGMENT, texture: {sampleType: 'depth'}},
    {binding: 3, visibility: GPUShaderStage.FRAGMENT, sampler: {type: 'comparison'}},
  ]});
  const fragmentVisibility = GPUShaderStage.FRAGMENT;
  const textureLayout = device.createBindGroupLayout({entries: [
    {binding: 0, visibility: fragmentVisibility, texture: {}},
    {binding: 1, visibility: fragmentVisibility, sampler: {}},
    {binding: 2, visibility: fragmentVisibility, texture: {}},
    {binding: 3, visibility: fragmentVisibility, texture: {}},
    {binding: 4, visibility: fragmentVisibility, texture: {}},
  ]});
  const layout = device.createPipelineLayout({bindGroupLayouts: [frameLayout, textureLayout]});
  const makePipeline = (depthWriteEnabled, samples = sampleCount) => device.createRenderPipelineAsync({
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
    multisample: {count: samples},
    depthStencil: {format: 'depth24plus', depthWriteEnabled, depthCompare: 'less'},
  });
  const shadowLayout = device.createPipelineLayout({bindGroupLayouts: [shadowFrameLayout, textureLayout]});
  const shadowPipeline = device.createRenderPipelineAsync({layout: shadowLayout,
    vertex: {module, entryPoint: 'shadow_vertex', buffers: [{arrayStride: 44, attributes: [
      {shaderLocation: 0, offset: 0, format: 'float32x3'},
      {shaderLocation: 2, offset: 24, format: 'float32x2'},
    ]}]},
    fragment: {module, entryPoint: 'shadow_alpha', targets: []},
    depthStencil: {format: 'depth24plus', depthWriteEnabled: true, depthCompare: 'less'},
  });
  const environmentPipeline = ocean ? import('./modelica-environment.mjs').then(async ({createModelicaEnvironment}) =>
    createModelicaEnvironment(device, format, await oceanResponse.text(), waterOptics, sampleCount)) : undefined;
  const lightBeam = ocean && device.createRenderPipelineAsync({label: 'Modelica lighthouse beam', layout,
    vertex: {module, entryPoint: 'beacon_vertex'},
    fragment: {module, entryPoint: 'beacon_fragment', targets: [{format, blend: {
      color: {srcFactor: 'one', dstFactor: 'one'}, alpha: {srcFactor: 'zero', dstFactor: 'one'},
    }}]},
    primitive: {topology: 'triangle-strip'}, multisample: {count: sampleCount},
    depthStencil: {format: 'depth24plus', depthCompare: 'less-equal', depthWriteEnabled: false},
  });
  const precipitation = ocean && device.createRenderPipelineAsync({label: 'Modelica storm rain', layout,
    vertex: {module, entryPoint: 'rain_vertex', buffers: [{arrayStride: 12,
      attributes: [{shaderLocation: 0, offset: 0, format: 'float32x3'}]}]},
    fragment: {module, entryPoint: 'rain_fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'}, alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    primitive: {topology: 'line-list'}, multisample: {count: sampleCount},
    depthStencil: {format: 'depth24plus', depthCompare: 'less-equal', depthWriteEnabled: false},
  });
  const surfacePipeline = makePipeline(true), blendedPipeline = makePipeline(false);
  const capture = ocean && (sampleCount === 1 ? surfacePipeline : makePipeline(true, 1));
  const captureBlended = ocean && (sampleCount === 1 ? blendedPipeline : makePipeline(false, 1));
  const [pipeline, transparentPipeline, shadowDepthPipeline, environment, capturePipeline, captureTransparentPipeline,
    beamPipeline, rainPipeline, drawSpray] =
    await Promise.all([surfacePipeline, blendedPipeline, shadowPipeline, environmentPipeline,
      capture, captureBlended, lightBeam, precipitation, ocean && modelicaSpray(device, format, sampleCount)]);
  const projection = new Matrix4(), normal = new Matrix3(), frame = new Float32Array(132);
  const frustum = new Frustum();
  const position = new Vector3(), direction = new Vector3();
  frame.set(up, 16);
  frame[19] = Number(ocean);
  frame.set([.4, .8, .3], 20);
  frame.set([1, 1, 1, 1], 64);
  const background = {r: .62, g: .76, b: .9};
  const frameBuffer = upload(device, frame, GPUBufferUsage.UNIFORM);
  const reflectedFrame = ocean ? new Float32Array(frame.length) : undefined;
  const reflectedBuffer = ocean ? upload(device, reflectedFrame, GPUBufferUsage.UNIFORM) : undefined;
  const transmittedFrame = ocean ? new Float32Array(frame.length) : undefined;
  const transmittedBuffer = ocean ? upload(device, transmittedFrame, GPUBufferUsage.UNIFORM) : undefined;
  const meshBuffers = modelicaMeshBuffers(device), materialBindings = new WeakMap();
  const draws = [], transparent = [], casters = [], reflected = [], reflectedTransparent = [], packedDraws = [];
  const shadows = modelicaShadows(device);
  const reflections = ocean ? modelicaReflections(device, format) : undefined;
  const transmission = ocean ? modelicaWaterTarget(device, format, 'Modelica water refraction') : undefined;
  const instanceTint = new Color(), instanceMatrix = new Matrix4(), instanceWorld = new Matrix4();
  let instanceCount = 0;
  const instanceRows = new WeakMap();
  const whiteTint = new Color();
  let data, objectBuffer, frameBindings, shadowFrameBindings, reflectedBindings, transmittedBindings;
  const colorTexture = modelicaColorTextures(device);
  const reliefTexture = modelicaColorTextures(device, 'rgba8unorm');
  const textureSampler = modelicaTextureSamplers(device);
  let depth, depthView, multisampled, multisampledView, target, diagnostics, ratio = Math.min(devicePixelRatio, 1.5);

  function resizePixels(width, height) {
    if (depth && width === canvas.width && height === canvas.height) return;
    canvas.width = Math.max(1, width);
    canvas.height = Math.max(1, height);
    depth?.destroy();
    depth = device.createTexture({size: [canvas.width, canvas.height], format: 'depth24plus', sampleCount, usage: GPUTextureUsage.RENDER_ATTACHMENT});
    depthView = depth.createView();
    if (sampleCount > 1) {
      multisampled?.destroy();
      multisampled = device.createTexture({size: [canvas.width, canvas.height], sampleCount, format,
        usage: GPUTextureUsage.RENDER_ATTACHMENT});
      multisampledView = multisampled.createView();
    }
  }

  function setSize(width, height) {
    resizePixels(Math.round(width * ratio), Math.round(height * ratio));
  }

  function textureBindings(material) {
    const {terrainTextures, surfaceAppearance} = material.userData;
    const {print} = surfaceAppearance ?? {};
    const sand = terrainTextures?.ready.value;
    const map = sand ? terrainTextures.sand : material.map;
    const color = colorTexture(map);
    const sampler = textureSampler(...modelicaTextureAddress(map));
    const relief = reliefTexture(sand ? terrainTextures.height : material.bumpMap);
    const ink = colorTexture(print?.map);
    const normal = reliefTexture(material.normalMap);
    let cached = materialBindings.get(material);
    if (cached?.color === color && cached.relief === relief && cached.ink === ink &&
        cached.normal === normal && cached.sampler === sampler) return cached.bind;
    const bind = device.createBindGroup({layout: textureLayout, entries: [
      {binding: 0, resource: color},
      {binding: 1, resource: sampler},
      {binding: 2, resource: relief},
      {binding: 3, resource: ink},
      {binding: 4, resource: normal},
    ]});
    materialBindings.set(material, {color, relief, ink, normal, sampler, bind});
    return bind;
  }

  function reserveObjects(count) {
    if (data?.length >= count * objectFloats) return;
    const capacity = Math.max(64, 2 ** Math.ceil(Math.log2(count)));
    data = new Float32Array(capacity * objectFloats);
    objectBuffer?.destroy();
    objectBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
    shadowFrameBindings = undefined;
    frameBindings = undefined;
  }

  function bindFrame() {
    const buffers = frameUniform => [
      {binding: 0, resource: {buffer: frameUniform}}, {binding: 1, resource: {buffer: objectBuffer}},
    ];
    shadowFrameBindings ??= device.createBindGroup({layout: shadowFrameLayout, entries: buffers(frameBuffer)});
    if (!frameBindings) {
      const entries = shadows.entries();
      frameBindings = device.createBindGroup({layout: frameLayout, entries: [...buffers(frameBuffer), ...entries]});
      if (reflectedBuffer) {
        reflectedBindings = device.createBindGroup({layout: frameLayout, entries: [...buffers(reflectedBuffer), ...entries]});
        transmittedBindings = device.createBindGroup({layout: frameLayout, entries: [...buffers(transmittedBuffer), ...entries]});
      }
    }
  }

  const meshGeometry = presentedGeometry();
  function collectMesh(object) {
    const {material} = object;
    if (!object.isMesh || !object.geometry?.getAttribute('position')?.count) return;
    const visible = !object.frustumCulled || frustum.intersectsObject(object);
    const casts = shadows.intersects(object);
    const reflects = reflections?.intersects(object);
    if (!visible && !casts && !reflects) return;
    const geometry = meshGeometry(object);
    const buffers = meshBuffers(geometry);
    const addDraw = (material, start, count) => {
      if (!material?.visible || material.isShaderMaterial || count < 3) return;
      const bind = textureBindings(material);
      const instances = object.isInstancedMesh ? object.count : 1;
      if (!instances) return;
      const draw = {buffers, object, material, start, count, instances, first: instanceCount, bind};
      const castsMaterial = casts && !material.transparent && material.depthWrite;
      if (castsMaterial) casters.push(draw);
      if (material.transparent && (visible || reflects)) {
        if (!geometry.boundingSphere) geometry.computeBoundingSphere();
        position.copy(geometry.boundingSphere.center).applyMatrix4(object.matrixWorld);
        if (reflects) {
          draw.mirrorDepth = reflections.depth(position);
          reflectedTransparent.push(draw);
        }
        if (visible) {
          draw.depth = position.applyMatrix4(view).z;
          transparent.push(draw);
        }
      } else {
        if (visible) draws.push(draw);
        if (reflects) reflected.push(draw);
      }
      if (castsMaterial || visible || reflects) {
        packedDraws.push(draw);
        instanceCount += instances;
      }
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
      writeObject(object.matrixWorld, material, data, at, normal, whiteTint, object.receiveShadow);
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
        cached.receiveShadow !== object.receiveShadow || !cached.world.equals(object.matrixWorld) || values.some((value, i) => value !== cached.values[i])) {
      const rows = cached?.rows.length === instances * objectFloats ? cached.rows : new Float32Array(instances * objectFloats);
      for (let i = 0; i < instances; i++) {
        object.getMatrixAt(i, instanceMatrix);
        if (object.instanceColor) object.getColorAt(i, instanceTint);
        const world = instanceWorld.multiplyMatrices(object.matrixWorld, instanceMatrix);
        writeObject(world, material, rows, i * objectFloats, normal, object.instanceColor ? instanceTint : whiteTint, object.receiveShadow);
      }
      cached = {rows, matrices: object.instanceMatrix, matrixVersion: object.instanceMatrix.version,
        colors: object.instanceColor, colorVersion: object.instanceColor?.version,
        world: object.matrixWorld.clone(), receiveShadow: object.receiveShadow, values};
      materials.set(material, cached);
    }
    data.set(cached.rows, at);
  }

  function submitDraw(pass, {buffers, start, count, bind, instances, first}) {
    pass.setVertexBuffer(0, buffers.vertex);
    pass.setBindGroup(1, bind);
    if (buffers.index) {
      pass.setIndexBuffer(buffers.index, 'uint32');
      pass.drawIndexed(count, instances, start, 0, first);
    } else {
      pass.draw(count, instances, start, first);
    }
  }

  function submitTransparent(pass, layers, depth, withDepth, withoutDepth) {
    layers.sort((a, b) => a.object.renderOrder - b.object.renderOrder || a[depth] - b[depth]);
    let depthWrite = true;
    for (const draw of layers) {
      if (depthWrite !== draw.material.depthWrite) {
        depthWrite = draw.material.depthWrite;
        pass.setPipeline(depthWrite ? withDepth : withoutDepth);
      }
      submitDraw(pass, draw);
    }
  }

  const view = new Matrix4(), lampPosition = new Vector3();
  let rainGeometry, rainBuffer;
  const localLights = [], sprayMeshes = [];

  function writeLocalLights() {
    localLights.sort((a, b) => a.distance - b.distance);
    frame.fill(0, 68, 116);
    for (let i = 0; i < Math.min(4, localLights.length); i++) {
      const {light} = localLights[i], at = 68 + i * 12;
      light.getWorldPosition(lampPosition).toArray(frame, at);
      frame[at + 3] = light.intensity;
      light.color.toArray(frame, at + 4);
      frame[at + 7] = light.distance || 24;
      if (light.isSpotLight) {
        light.target.getWorldPosition(direction).sub(lampPosition).normalize().toArray(frame, at + 8);
        frame[at + 11] = Math.cos(light.angle);
      } else frame[at + 11] = -1;
    }
  }
  function render(scene, camera, {yUp, tide, sun, waves, bed, eyeHeight = 0, waveTime = 0, lights = [], sunLight, clouds, beacon, rain, breakers, shafts, water, moonlight = 1, reflectionScale = 0, refractionScale = 0} = {}) {
    if (!depth) setSize(canvas.clientWidth, canvas.clientHeight);
    camera.updateMatrixWorld();
    view.copy(camera.matrixWorldInverse);
    projection.multiplyMatrices(camera.projectionMatrix, view).toArray(frame);
    frustum.setFromProjectionMatrix(projection);
    const reflection = reflections?.prepare(camera, tide, reflectionScale);
    const refraction = transmission?.resize(Math.max(1, Math.round(512 * refractionScale)),
      Math.max(1, Math.round(320 * refractionScale)));
    environment?.update(projection, camera, {tide, sun, waves, bed, eyeHeight, waveTime, clouds,
      reflection, refraction, refractionEnabled: refractionScale > 0, breakers, shafts, water, moonlight});
    scene.background?.getRGB?.(background, SRGBColorSpace);
    if (sun && yUp) frame.set([sun.x, sun.z, -sun.y], 20);
    else if (sun) sun.toArray(frame, 20);
    if (tide !== undefined) frame[23] = tide;
    frame.set(camera.matrixWorld.elements.slice(12, 15), 24);
    frame[27] = Math.max(0, -eyeHeight);
    frame[44] = waveTime;
    frame[123] = clouds?.storm ? 0 : shafts ?? 0;
    frame[128] = moonlight;
    if (sunLight) {
      const altitude = Math.min(1, Math.max(0, ((sun?.z ?? frame[22]) + .04) / .66));
      const daylight = altitude * altitude * (3 - 2 * altitude);
      const dusk = daylight * (1 - Math.min(1, Math.max(0, ((sun?.z ?? frame[22]) - .045) / .35)));
      frame.set([1 + .18 * dusk, 1 - .20 * dusk, 1 - .42 * dusk,
        daylight * (clouds?.storm ? .52 : 1)], 64);
    }
    for (let index = 0; index < 2; index++) {
      const light = lights[index], offset = 28 + 8 * index;
      frame[offset + 3] = light?.visible ? light.intensity : 0;
      if (frame[offset + 3] <= 0) continue;
      light.getWorldPosition(position).toArray(frame, offset);
      light.target.getWorldPosition(direction).sub(position).normalize().toArray(frame, offset + 4);
      frame[offset + 7] = Math.cos(light.angle);
    }
    if (shadows.prepare(sunLight, frame)) frameBindings = undefined;
    packedDraws.length = 0;
    casters.length = 0;
    reflected.length = 0;
    reflectedTransparent.length = 0;
    draws.length = 0;
    transparent.length = 0;
    instanceCount = 0;
    scene.updateWorldMatrix(true, true);
    localLights.length = 0;
    sprayMeshes.length = 0;
    scene.traverseVisible(object => {
      if (!camera.layers.test(object.layers)) return;
      if ((ocean || yUp) && (object.isPointLight || object.isSpotLight) && object.intensity > 0 && !lights.includes(object)) {
        object.getWorldPosition(lampPosition);
        const distance = lampPosition.distanceTo(camera.position);
        if (distance < (object.distance || 24) + 8) localLights.push({light: object, distance});
      }
      if (drawSpray && object.userData.waterSpray) sprayMeshes.push(object);
      else collectMesh(object);
    });
    writeLocalLights();
    if (beacon?.intensity > 0) {
      beacon.getWorldPosition(position).toArray(frame, 116);
      beacon.target.getWorldPosition(direction).sub(position).normalize().toArray(frame, 120);
      const towardEye = lampPosition.copy(camera.position).sub(position).normalize().dot(direction);
      frame[119] = beacon.intensity / 720 * (.22 + .40 * Math.max(0, towardEye) ** 112);
    }
    const rainSeeds = rain?.geometry.attributes.position;
    if (rainSeeds && rainSeeds !== rainGeometry) {
      rainBuffer?.destroy();
      rainGeometry = rainSeeds;
      rainBuffer = upload(device, rainSeeds.array, GPUBufferUsage.VERTEX);
    }
    if (rainSeeds) {
      rain.material.uniforms.rainWind.value.toArray(frame, 124);
      frame[129] = rain.material.uniforms.precipitationSnow?.value ?? 0;
      frame[130] = rain.material.uniforms.precipitationGain?.value ?? 1;
      clouds.travel.toArray(frame, 126);
    }
    device.queue.writeBuffer(frameBuffer, 0, frame);
    reserveObjects(instanceCount);
    bindFrame();
    for (const draw of packedDraws) packDraw(draw);
    if (instanceCount) device.queue.writeBuffer(objectBuffer, 0, data, 0, instanceCount * objectFloats);

    const commands = device.createCommandEncoder();
    environment?.prepare(commands);
    if (frame[45] > 0) {
      const pass = shadows.begin(commands);
      pass.setPipeline(shadowDepthPipeline);
      pass.setBindGroup(0, shadowFrameBindings);
      for (const draw of casters) submitDraw(pass, draw);
      pass.end();
    }
    if (reflection?.enabled) {
      reflections.write(frame, reflectedFrame);
      device.queue.writeBuffer(reflectedBuffer, 0, reflectedFrame);
      const pass = reflections.begin(commands);
      pass.setPipeline(capturePipeline);
      pass.setBindGroup(0, reflectedBindings);
      for (const draw of reflected) submitDraw(pass, draw);
      submitTransparent(pass, reflectedTransparent, 'mirrorDepth', capturePipeline, captureTransparentPipeline);
      pass.end();
    }
    if (refractionScale > 0) {
      transmittedFrame.set(frame);
      transmittedFrame[47] = Math.abs(eyeHeight) < camera.near ? 0 : eyeHeight < 0 ? 1 : -1;
      device.queue.writeBuffer(transmittedBuffer, 0, transmittedFrame);
      const pass = transmission.begin(commands, true);
      pass.setPipeline(capturePipeline);
      pass.setBindGroup(0, transmittedBindings);
      for (const draw of draws) submitDraw(pass, draw);
      pass.end();
    }
    target = context.getCurrentTexture().createView();
    const pass = commands.beginRenderPass({
      colorAttachments: [{view: multisampledView ?? target, resolveTarget: multisampledView ? target : undefined,
        clearValue: {...background, a: 1}, loadOp: 'clear', storeOp: multisampledView ? 'discard' : 'store'}],
      depthStencilAttachment: {view: depthView, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard'},
    });
    environment?.draw(pass);
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, frameBindings);
    for (const draw of draws) submitDraw(pass, draw);
    submitTransparent(pass, transparent, 'depth', pipeline, transparentPipeline);
    if (frame[119] > 0) {
      pass.setPipeline(beamPipeline);
      pass.setBindGroup(0, frameBindings);
      pass.draw(4);
    }
    if (drawSpray) drawSpray(pass, sprayMeshes, frame, canvas.width, canvas.height, camera.fov, clouds?.storm);
    if (rainSeeds && frame[27] === 0) {
      pass.setPipeline(rainPipeline);
      pass.setBindGroup(0, frameBindings);
      pass.setVertexBuffer(0, rainBuffer);
      pass.draw(rainSeeds.count);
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
