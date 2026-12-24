import {Matrix4} from './vendor/three.module.mjs';
import {underwaterLight} from './modelica-underwater-light.mjs';

// WebGPU supplies the camera-ray inputs and depth attachment to the generated
// Modelica pixel model. Distances are in the same ENU frame as scene meshes.
const entryPoints = `
struct Camera {
    projection: mat4x4<f32>,
    inverse_projection: mat4x4<f32>,
    eye_and_tide: vec4<f32>,
    sun_and_blend: vec4<f32>,
    swell: vec4<f32>,
    swell_center: vec2<f32>,
    incident_ready: f32,
    wave_time: f32,
    bed_bounds: vec4<f32>,
    wind: vec4<f32>,
    short_modes: array<vec4<f32>, 12>,
    clouds: vec4<f32>,
    mirror_projection: mat4x4<f32>,
    reflection_enabled: vec4<f32>,
    wave_drift: vec4<f32>,
    vessel: vec4<f32>,
    wave_modes: vec4<f32>,
    stern_region: vec4<f32>,
};
@group(0) @binding(0) var<uniform> camera: Camera;
@group(0) @binding(1) var incident: texture_2d<f32>;
@group(0) @binding(2) var incident_sampler: sampler;
@group(0) @binding(3) var seabed: texture_2d<f32>;
@group(0) @binding(4) var seabed_sampler: sampler;
@group(0) @binding(5) var vapor: texture_3d<f32>;
@group(0) @binding(6) var reflected_scene: texture_2d<f32>;
@group(0) @binding(7) var transmitted_scene: texture_2d<f32>;
@group(0) @binding(8) var transmitted_depth: texture_depth_2d;
@group(0) @binding(9) var spectrum: texture_2d<f32>;
@group(0) @binding(10) var base_spectrum: texture_2d<f32>;
@group(0) @binding(11) var stern: texture_2d<f32>;
@group(0) @binding(12) var bow: texture_2d<f32>;

fn decode_spectrum(values: vec4<f32>) -> f32 {
    return (mix(dot(values.rg, vec2<f32>(65280.0, 255.0)),
        dot(values.ba, vec2<f32>(65280.0, 255.0)), camera.wave_drift.w) - 32768.0) / 8192.0;
}

fn vessel_waves(point: vec2<f32>) -> f32 {
    let period = camera.wave_drift.z;
    if (period <= 0.0) { return 0.0; }
    let uv = (point - camera.wave_drift.xy) / period + 0.5 / 64.0;
    let full = decode_spectrum(textureSampleLevel(spectrum, incident_sampler, uv, 0.0));
    let delta = point - camera.vessel.xy;
    let range = length(delta);
    var low = full;
    if (camera.wave_modes.x > 0.0) {
        low = decode_spectrum(textureSampleLevel(base_spectrum, incident_sampler, uv, 0.0));
        if (camera.wave_modes.y > 0.0) { low = 0.0; }
        low = mix(low, full, 1.0 - smoothstep(0.35, 0.49, range / period));
    }
    if (camera.wave_modes.z > 0.0 && range < 0.5 * camera.vessel.w) {
        let axis = vec2<f32>(cos(camera.vessel.z), sin(camera.vessel.z));
        let local = vec2<f32>(dot(delta, axis), dot(delta, vec2<f32>(-axis.y, axis.x)));
        let cell = local * 32.0 / camera.vessel.w + vec2<f32>(16.5);
        let uv_bow = clamp(cell, vec2<f32>(0.5), vec2<f32>(31.5)) + vec2<f32>(1.0, 1.0);
        let packed = textureSampleLevel(bow, seabed_sampler, uv_bow / vec2<f32>(textureDimensions(bow)), 0.0);
        low += decode_spectrum(packed) * (1.0 - smoothstep(0.40, 0.50, range / camera.vessel.w));
    }
    return low;
}

fn wave_height(point: vec2<f32>) -> f32 {
    let encoded = textureSampleLevel(incident, incident_sampler, point / 64.0 + vec2<f32>(0.5 / 32.0), 0.0);
    let packed = mix(dot(encoded.rg, vec2<f32>(65280.0, 255.0)),
        dot(encoded.ba, vec2<f32>(65280.0, 255.0)), camera.sun_and_blend.w);
    let swell_phase = camera.swell.y + dot(point - camera.swell_center, camera.swell.zw);
    let harbor = 0.32 + 0.68 * smoothstep(0.45, 1.10,
        length((point - vec2<f32>(46.0, 17.0)) / vec2<f32>(27.0, 16.0)));
    return harbor * (camera.incident_ready * (packed * (16.0 / 65535.0) - 8.0)
        + camera.swell.x * sin(swell_phase) + vessel_waves(point));
}

fn water_depth(point: vec2<f32>, surface: f32) -> f32 {
    let uv = (point - camera.bed_bounds.xy) / max(vec2<f32>(1.0), camera.bed_bounds.zw);
    if (any(uv < vec2<f32>(0.0)) || any(uv > vec2<f32>(1.0))) { return 15.0; }
    let texels = vec2<f32>(textureDimensions(seabed));
    let sampled = textureSampleLevel(seabed, seabed_sampler, (uv * (texels - 1.0) + 0.5) / texels, 0.0);
    return surface - (18.0 * sampled.r - 13.7);
}

fn short_sea(point: vec2<f32>, distance: f32) -> vec3<f32> {
    let weight = (1.0 - smoothstep(12.0, 56.0, distance)) * smoothstep(2.0, 5.0, camera.wind.z);
    if (weight <= 0.0) { return vec3<f32>(0.0); }
    let along = camera.wind.xy;
    let across = vec2<f32>(-along.y, along.x);
    let local = vec2<f32>(dot(point, along), dot(point, across));
    var sum = vec3<f32>(0.0);
    for (var i = 0u; i < 12u; i++) {
        let mode = camera.short_modes[i];
        let phase = dot(local, mode.xy) + mode.w;
        let slope = -mode.z * sin(phase) * (mode.x * along + mode.y * across);
        sum += vec3<f32>(mode.z * cos(phase), slope);
    }
    return weight * sum;
}

fn vapor_noise(point: vec3<f32>) -> f32 {
    let f = fract(point);
    let position = floor(point) + f * f * (3.0 - 2.0 * f) + 0.5;
    return textureSampleLevel(vapor, incident_sampler, position / vec3<f32>(textureDimensions(vapor)), 0.0).r;
}

fn cloud_density(p: vec3<f32>, height: f32) -> f32 {
    let q = p * vec3<f32>(1.52, 1.52, 2.85) + vec3<f32>(0.35, -0.24, 0.0) * height;
    let moisture = 0.54 * vapor_noise(q) + 0.28 * vapor_noise(q * 2.08 + 13.2) + 0.18 * vapor_noise(q.zxy * 4.14 - 9.4);
    let edge = 0.627 + 0.21 * height * height + 0.13 * (1.0 - smoothstep(0.0, 0.16, height)) - 0.14 * camera.clouds.z;
    return smoothstep(edge - 0.047, edge + 0.064, moisture);
}

fn clear_sky(day_sky: vec3<f32>, ray: vec3<f32>) -> vec3<f32> {
    let sun = camera.sun_and_blend.xyz;
    let daylight = smoothstep(-0.12, 0.09, sun.z);
    let dusk = (1.0 - smoothstep(0.03, 0.48, abs(sun.z))) * daylight;
    let height = 1.0 - exp(-3.6 * pow(max(ray.z, 0.0), 0.83));
    let sunward = smoothstep(-0.65, 1.0, dot(normalize(vec3<f32>(ray.xy, 0.0001)), normalize(vec3<f32>(sun.xy, 0.0001))));
    let horizon = mix(vec3<f32>(0.63, 0.48, 0.43), vec3<f32>(1.0, 0.66, 0.41), sunward);
    let dusk_sky = mix(horizon, vec3<f32>(0.27, 0.40, 0.61), height);
    let night_sky = mix(vec3<f32>(0.115, 0.17, 0.25), vec3<f32>(0.031, 0.060, 0.13), height);
    let moon = clamp(dot(ray, -sun), 0.0, 1.0) * smoothstep(0.0, 0.025, -sun.z);
    let moon_disk = smoothstep(0.99989, 0.99996, moon);
    let moon_glow = 0.12 * pow(moon, 160.0);
    let star_grid = vec2<f32>(atan2(ray.y, ray.x) * 0.15915494, ray.z) * vec2<f32>(680.0, 280.0);
    let star_cell = vec3<f32>(floor(star_grid), 39.0);
    let stars = select(0.0, 0.19, vapor_noise(star_cell) > 0.996) *
        (1.0 - smoothstep(0.07, 0.17, distance(fract(star_grid), vec2<f32>(0.5)))) *
        smoothstep(0.12, 0.36, ray.z);
    let color = mix(night_sky + vec3<f32>(0.67, 0.78, 0.97) * (moon_disk + moon_glow + stars),
        mix(day_sky, dusk_sky, dusk), daylight);
    return clamp(color, vec3<f32>(0.0), vec3<f32>(1.0));
}

fn cloudy_sky(clear: vec3<f32>, ray: vec3<f32>, steps: u32) -> vec3<f32> {
    if (ray.z < 0.018 || camera.clouds.w == 0.0) { return clear; }
    let mu = 260.0 * ray.z;
    let base = 521.0;
    let top = 1.42 * 521.42;
    let lower = base / (sqrt(mu * mu + base) + mu);
    let upper = top / (sqrt(mu * mu + top) + mu);
    let step = (upper - lower) / f32(steps);
    let sun = camera.sun_and_blend.xyz;
    let daylight = smoothstep(-0.12, 0.09, sun.z);
    let forward = pow(max(0.0, dot(ray, sun)), 11.0);
    let offset = mix(0.15, 0.85, vapor_noise(ray * 106.0));
    var light = vec3<f32>(0.0);
    var through = 1.0;
    for (var i = 0u; i < steps; i++) {
        let path = lower + (f32(i) + offset) * step;
        let h = clamp((path * (2.0 * mu + path) - base) / (top - base), 0.0, 1.0);
        let p = vec3<f32>(ray.xy * path - camera.clouds.xy * 0.001, 4.15 + 0.36 * h);
        let density = cloud_density(p, h);
        if (density < 0.002) { continue; }
        let shade = cloud_density(p + 0.055 * sun, h + 0.131 * sun.z);
        let glow = exp(-1.55 * shade - 0.32 * density);
        let lit = (vec3<f32>(0.31, 0.37, 0.48) + h * vec3<f32>(0.44, 0.43, 0.40) +
            vec3<f32>(0.56, 0.55, 0.51) * glow * (1.0 + 0.65 * forward)) * (0.23 + 0.77 * daylight);
        let dusk = (1.0 - smoothstep(0.03, 0.48, abs(sun.z))) * daylight;
        let radiance = mix(vec3<f32>(0.085, 0.117, 0.17) * (0.8 + 0.7 * glow), lit, daylight) *
            mix(vec3<f32>(1.0), vec3<f32>(1.05, 0.77, 0.63), dusk) * (1.0 - 0.44 * camera.clouds.z);
        let opacity = 1.0 - exp(-density * step * 18.0);
        light += through * opacity * radiance;
        through *= 1.0 - opacity;
        if (through < 0.009) { break; }
    }
    let visibility = exp(-0.095 * lower) * smoothstep(0.018, 0.094, ray.z);
    return clamp(mix(clear, light + through * clear, visibility), vec3<f32>(0.0), vec3<f32>(1.0));
}

struct WaterSample {
    geometry: vec4<f32>,
    point: vec2<f32>,
};

fn sample_water(eye: vec3<f32>, ray: vec3<f32>) -> WaterSample {
    let side = select(1.0, -1.0, camera.wind.w > 0.0);
    if (ray.z * side >= 0.0) { return WaterSample(vec4<f32>(0.0), eye.xy); }
    let tide = camera.eye_and_tide.w;
    let divisor = max(0.0001, -ray.z * side);
    let distance = clamp((eye.z - tide) * side / divisor, 0.01, 5000.0);
    let fade = 1.0 - smoothstep(75.0, 260.0, distance);
    let estimate = eye.xy + distance * ray.xy;
    let first = fade * wave_height(estimate);
    let point = eye.xy + max(0.01, distance - side * first / divisor) * ray.xy;
    let detail = short_sea(point, distance);
    let height = fade * wave_height(point) + detail.x;
    let east = 0.5 * fade * (wave_height(point + vec2<f32>(1.0, 0.0)) - wave_height(point - vec2<f32>(1.0, 0.0)));
    let north = 0.5 * fade * (wave_height(point + vec2<f32>(0.0, 1.0)) - wave_height(point - vec2<f32>(0.0, 1.0)));
    return WaterSample(vec4<f32>(height, east + detail.y, north + detail.z, water_depth(point, tide + height)), point);
}

struct ViewRay {
    @builtin(position) position: vec4<f32>,
    @location(0) clip_xy: vec2<f32>,
};

@vertex fn fullscreen(@builtin(vertex_index) vertex: u32) -> ViewRay {
    let corner = array<vec2<f32>, 3>(vec2<f32>(-1.0, -1.0), vec2<f32>(3.0, -1.0), vec2<f32>(-1.0, 3.0))[vertex];
    return ViewRay(vec4<f32>(corner, 1.0, 1.0), corner);
}

struct EnvironmentPixel {
    @location(0) color: vec4<f32>,
    @builtin(frag_depth) depth: f32,
};

fn shade_environment(eye: vec3<f32>, ray: vec3<f32>, water: WaterSample) -> vec4<f32> {
    var p: array<f32, rumoca_p_count>;
    for (var axis = 0; axis < 3; axis++) {
        p[rumoca_p_eye + axis] = eye[axis];
        p[rumoca_p_ray + axis] = ray[axis];
        p[rumoca_p_sun + axis] = camera.sun_and_blend[axis];
    }
    for (var lane = 0; lane < 4; lane++) {
        p[rumoca_p_water + lane] = water.geometry[lane];
    }
    p[rumoca_p_surfacePoint] = water.point.x;
    p[rumoca_p_surfacePoint + 1] = water.point.y;
    p[rumoca_p_waveTime] = camera.wave_time;
    p[rumoca_p_tide] = camera.eye_and_tide.w;
    p[rumoca_p_eyeDepth] = camera.wind.w;
    let y = rumoca_evaluate(p, 0.0);
    return vec4<f32>(y[rumoca_y_rgb], y[rumoca_y_rgb + 1], y[rumoca_y_rgb + 2], y[rumoca_y_distance]);
}

fn wind_facets(point: vec2<f32>, footprint: f32, range: f32) -> vec2<f32> {
    let along = camera.wind.xy;
    let across = vec2<f32>(-along.y, along.x);
    let wind = smoothstep(2.0, 12.0, camera.wind.z);
    let p = vec2<f32>(dot(point, along), dot(point, across));
    let drift = vec2<f32>(0.39, 0.08) * camera.wave_time;
    let q = p - drift;
    let fine = (1.0 - smoothstep(0.047, 0.27, footprint));
    let coarse = (1.0 - smoothstep(0.18, 1.25, footprint));
    let streaks = vec2<f32>(vapor_noise(vec3<f32>(q * vec2<f32>(6.9, 1.8), 8.5)),
        vapor_noise(vec3<f32>(q * vec2<f32>(4.2, 3.5), 21.3))) - 0.5;
    let ripples = vec2<f32>(vapor_noise(vec3<f32>(q * vec2<f32>(1.7, 0.8), 4.0)),
        vapor_noise(vec3<f32>(q * vec2<f32>(1.1, 2.2), 13.6))) - 0.5;
    let slope = (0.61 * fine * streaks + 0.34 * coarse * ripples) * wind * (1.0 - smoothstep(90.0, 300.0, range));
    return slope.x * along + slope.y * across;
}

fn coastal_water(color: vec3<f32>, water: WaterSample, fresnel: f32, range: f32) -> vec3<f32> {
    let depth = water.geometry.w;
    let point = water.point;
    if (depth > 7.0) { return color; }
    let grain = vapor_noise(vec3<f32>(point * 0.93, 19.2));
    let shelf = vapor_noise(vec3<f32>(point * 0.23, 27.6));
    let variation = smoothstep(0.30, 0.73, shelf + 0.30 * (grain - 0.5));
    let shoal = (1.0 - smoothstep(0.08, 4.8, depth)) * (1.0 - fresnel);
    let daylight = smoothstep(-0.10, 0.18, camera.sun_and_blend.z);
    let substrate = mix(vec3<f32>(0.20, 0.55, 0.51), vec3<f32>(0.43, 0.73, 0.66), variation);
    let clarity = daylight * (1.0 - smoothstep(70.0, 180.0, range));
    let sea = mix(color, substrate * (0.94 + 0.12 * grain), shoal * clarity * 0.72);
    let wash = vapor_noise(vec3<f32>(point * 3.0, 3.0 + camera.wave_time * 0.54));
    let foam = smoothstep(0.35, 0.74, grain + 0.40 * wash) *
        smoothstep(-0.04, 0.11, depth) * (1.0 - smoothstep(0.12, 0.58, depth));
    return mix(sea, vec3<f32>(0.78, 0.88, 0.89), foam * clarity * 0.57);
}

fn water_reflection(point: vec2<f32>, ray: vec3<f32>, range: f32) -> vec4<f32> {
    if (camera.reflection_enabled.x == 0.0) { return vec4<f32>(0.0); }
    let surface = vec3<f32>(point, camera.eye_and_tide.w);
    let reflected_clip = camera.mirror_projection * vec4<f32>(surface - ray * clamp(range * 0.065, 0.2, 1.0), 1.0);
    if (reflected_clip.w <= 0.0) { return vec4<f32>(0.0); }
    let uv = 0.5 + reflected_clip.xy / reflected_clip.w * vec2<f32>(0.5, -0.5);
    let edge = min(min(uv.x, uv.y), min(1.0 - uv.x, 1.0 - uv.y));
    if (edge <= 0.0) { return vec4<f32>(0.0); }
    return textureSampleLevel(reflected_scene, seabed_sampler, uv, 0.0) * smoothstep(0.0, 0.028, edge);
}

fn water_foam(point: vec2<f32>, slope: vec2<f32>, height: f32) -> f32 {
    var cover = 0.0;
    if (camera.stern_region.z > 0.0) {
        let transported = point - camera.wave_drift.xy;
        let eddy = 0.16 * sin(transported.yx * 2.6 + vec2<f32>(0.8, -0.6) * camera.wave_time);
        let uv = (transported - camera.stern_region.xy + eddy) * camera.stern_region.zw;
        if (all(uv > vec2<f32>(0.0)) && all(uv < vec2<f32>(1.0))) {
            let field = textureSampleLevel(stern, seabed_sampler, uv, 0.0).r;
            let bubbles = vapor_noise(vec3<f32>(1.75 * transported, 4.1));
            cover = smoothstep(0.015, 0.65, field) * mix(0.35, 1.0, bubbles);
        }
    }
    if (camera.wave_modes.w > 0.0) {
        let wind = smoothstep(6.5, 12.0, camera.wind.z);
        let crest = smoothstep(0.11, 0.32, -dot(slope, camera.wind.xy)) * smoothstep(0.045, 0.31, height);
        let flecks = vapor_noise(vec3<f32>(point * 0.65, camera.wave_time * 0.47));
        cover = max(cover, crest * wind * smoothstep(0.30, 0.68, flecks));
    }
    return min(1.0, cover);
}

struct TransmittedHit {
    color: vec4<f32>,
    path: f32,
};

fn refracted_sample(uv: vec2<f32>, surface: vec3<f32>, ray: vec3<f32>, side: f32) -> TransmittedHit {
    if (any(uv <= vec2<f32>(0.0)) || any(uv >= vec2<f32>(1.0))) {
        return TransmittedHit(vec4<f32>(0.0), 0.0);
    }
    let size = vec2<f32>(textureDimensions(transmitted_depth));
    let pixel = vec2<i32>(uv * size);
    let z = textureLoad(transmitted_depth, pixel, 0);
    if (z >= 1.0) { return TransmittedHit(vec4<f32>(0.0), 0.0); }
    let center = (vec2<f32>(pixel) + 0.5) / size;
    let clip = camera.inverse_projection * vec4<f32>(center * vec2<f32>(2.0, -2.0) + vec2<f32>(-1.0, 1.0),
        2.0 * z - 1.0, 1.0);
    let hit = clip.xyz / clip.w;
    let path = dot(hit - surface, ray);
    if (path <= 0.0 || side * (surface.z - hit.z) < -0.11) {
        return TransmittedHit(vec4<f32>(0.0), 0.0);
    }
    // Resolve color and depth from the same texel at hull and shoreline edges.
    return TransmittedHit(textureLoad(transmitted_scene, pixel, 0), path);
}

fn water_transmission(uv: vec2<f32>, surface: vec3<f32>, ray: vec3<f32>, n: vec3<f32>) -> vec4<f32> {
    if (camera.reflection_enabled.y == 0.0) { return vec4<f32>(0.0); }
    let underwater = camera.wind.w > 0.0;
    let side = select(1.0, -1.0, underwater);
    let normal = n * side;
    let eta = select(1.0 / 1.333, 1.333, underwater);
    let bent = refract(ray, normal, eta);
    if (dot(bent, bent) < 0.001) { return vec4<f32>(0.0); }
    let straight = refracted_sample(uv, surface, ray, side);
    let path = select(min(3.0, max(0.22, water_depth(surface.xy, surface.z))), straight.path, straight.color.a > 0.0);
    let probe = surface + bent * min(10.0, path);
    let clip = camera.projection * vec4<f32>(probe, 1.0);
    let sample_uv = vec2<f32>(0.5) + clip.xy * vec2<f32>(0.5, -0.5) / max(0.001, clip.w);
    let offset = 0.5 / vec2<f32>(textureDimensions(transmitted_scene));
    let a = refracted_sample(sample_uv - offset, surface, ray, side);
    let b = refracted_sample(sample_uv + vec2<f32>(offset.x, -offset.y), surface, ray, side);
    let c = refracted_sample(sample_uv + vec2<f32>(-offset.x, offset.y), surface, ray, side);
    let d = refracted_sample(sample_uv + offset, surface, ray, side);
    var color = (a.color + b.color + c.color + d.color) * 0.25;
    color += straight.color * (1.0 - color.a);
    let incident = max(0.0, dot(-ray, normal));
    let transmitted = max(0.0, dot(-bent, normal));
    let perpendicular = (eta * incident - transmitted) / max(0.001, eta * incident + transmitted);
    let parallel = (incident - eta * transmitted) / max(0.001, incident + eta * transmitted);
    let fresnel = min(1.0, 0.5 * (perpendicular * perpendicular + parallel * parallel));
    let visibility = select(exp(-0.095 * path), exp(-0.045 * camera.wind.w), underwater);
    return color * (1.0 - fresnel) * visibility * 0.85;
}

@fragment fn environment(in: ViewRay) -> EnvironmentPixel {
    let eye = camera.eye_and_tide.xyz;
    let far = camera.inverse_projection * vec4<f32>(in.clip_xy, 1.0, 1.0);
    let ray = normalize(far.xyz / far.w - eye);
    let footprint = max(length(dpdx(ray)), length(dpdy(ray)));
    var water = sample_water(eye, ray);
    if (ray.z < -0.015 && camera.wind.w == 0.0 && camera.clouds.w > 0.0) {
        let range = distance(eye.xy, water.point);
        let sample_width = footprint * range / max(0.20, -ray.z);
        let facets = wind_facets(water.point, sample_width, range);
        water.geometry = vec4<f32>(water.geometry.x, water.geometry.yz + facets, water.geometry.w);
    }
    let sample = shade_environment(eye, ray, water);
    if (sample.a <= 0.0) {
        let cloud_steps = select(7u, 14u, camera.clouds.w >= 2.0);
        if (camera.wind.w > 0.0) {
            let shaft = water_sun_beam(eye, ray, 34.0, camera.sun_and_blend.xyz, camera.eye_and_tide.w,
                camera.wave_time, u32(camera.reflection_enabled.z));
            return EnvironmentPixel(vec4<f32>(sample.rgb + shaft, 1.0), 1.0);
        }
        return EnvironmentPixel(vec4<f32>(cloudy_sky(clear_sky(sample.rgb, ray), ray, cloud_steps), 1.0), 1.0);
    }
    let clip = camera.projection * vec4<f32>(eye + sample.a * ray, 1.0);
    var color = sample.rgb;
    if (camera.wind.w == 0.0 && (camera.clouds.w > 0.0 || camera.reflection_enabled.x > 0.0)) {
        let normal = normalize(vec3<f32>(-water.geometry.yz, 1.0));
        let reflected = reflect(ray, normal);
        let optics = water_optics(camera.reflection_enabled.w, length(water.geometry.yz), dot(-ray, normal));
        let fresnel = optics.x;
        color = coastal_water(color, water, fresnel, sample.a);
        let mirror_ray = vec3<f32>(reflected.xy, max(0.0, reflected.z));
        let unlit_sky = shade_environment(eye, mirror_ray, water).rgb;
        let sky = cloudy_sky(clear_sky(unlit_sky, reflected), reflected, 5u);
        var mirrored = vec4<f32>(0.0);
        if (optics.y > 0.004) {
            mirrored = optics.y * water_reflection(water.point,
                reflect(ray, vec3<f32>(0.0, 0.0, 1.0)) - reflected, sample.a);
        }
        let daylight = smoothstep(-0.12, 0.09, camera.sun_and_blend.z);
        let dusk = (1.0 - smoothstep(0.03, 0.48, abs(camera.sun_and_blend.z))) * daylight;
        let remaining = max(vec3<f32>(0.0), color - unlit_sky * fresnel);
        let moon_glint = 0.44 * pow(max(0.0, dot(reflected, -camera.sun_and_blend.xyz)), 110.0);
        let moonlight = vec3<f32>(0.55, 0.70, 0.98) * moon_glint * (1.0 - daylight);
        let reflection = mirrored.rgb + (1.0 - mirrored.a) * sky;
        let solar = smoothstep(-0.065, 0.69, camera.sun_and_blend.z);
        let evening = mix(vec3<f32>(0.08, 0.11, 0.17), vec3<f32>(0.37, 0.42, 0.50), daylight);
        let body = remaining * mix(evening, vec3<f32>(1.0), solar);
        let haze = 1.0 - exp(-sample.a / 285.0);
        let horizon = clear_sky(vec3<f32>(0.74, 0.82, 0.89), vec3<f32>(normalize(ray.xy + vec2<f32>(0.0001)), 0.0));
        color = clamp(mix(body + reflection * fresnel + moonlight, horizon, haze * (1.0 - daylight)),
            vec3<f32>(0.0), vec3<f32>(1.0));
    }
    if (camera.wind.w <= 0.0) {
        let foam = water_foam(water.point, water.geometry.yz, water.geometry.x);
        let daylight = smoothstep(-0.10, 0.23, camera.sun_and_blend.z);
        color = mix(color, vec3<f32>(0.79, 0.87, 0.91) * (0.22 + 0.78 * daylight), foam);
    }
    let sample_uv = 0.5 + in.clip_xy * vec2<f32>(0.5, -0.5);
    let transmission = water_transmission(sample_uv, eye + sample.a * ray, ray, normalize(vec3<f32>(-water.geometry.yz, 1.0)));
    color = color * (1.0 - transmission.a) + transmission.rgb;
    if (camera.wind.w > 0.0) {
        color += water_sun_beam(eye, ray, sample.a, camera.sun_and_blend.xyz,
            camera.eye_and_tide.w, camera.wave_time, u32(camera.reflection_enabled.z));
    }
    return EnvironmentPixel(vec4<f32>(color, 1.0), clamp(0.5 * (clip.z / clip.w + 1.0), 0.0, 1.0));
}
`;

export async function createModelicaEnvironment(device, format, source, waterOptics, sampleCount = 1) {
  const module = device.createShaderModule({label: 'Modelica Ocean environment', code: source + waterOptics + underwaterLight + entryPoints});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'environment', targets: [{format}]},
    multisample: {count: sampleCount},
    depthStencil: {format: 'depth24plus', depthCompare: 'less-equal', depthWriteEnabled: true},
  });
  const data = new Float32Array(144), inverse = new Matrix4();
  const cameraBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const repeated = device.createSampler({addressModeU: 'repeat', addressModeV: 'repeat', minFilter: 'linear', magFilter: 'linear'});
  const clamped = device.createSampler({minFilter: 'linear', magFilter: 'linear'});
  let waveTile, seaFloor, wakeMap, incidentMap, sternMap, bowMap, vaporTexture, mirrorView, throughView, throughDepth, group;
  function syncVapor(volume) {
    if (vaporTexture && vaporTexture.source === volume) return;
    const {width = 1, height = 1, depth = 1, data} = volume?.image ?? {};
    const size = [width, height, depth];
    vaporTexture?.texture.destroy();
    const texture = device.createTexture({dimension: '3d', size, format: 'r8unorm',
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
    device.queue.writeTexture({texture}, data ?? new Uint8Array([0]), {bytesPerRow: width, rowsPerImage: height}, size);
    vaporTexture = {source: volume, texture, view: texture.createView()};
    group = undefined;
  }
  function syncTexture(prior, source) {
    const image = source?.image;
    const width = image?.width ?? 1, height = image?.height ?? 1;
    if (!prior || width !== prior.width || height !== prior.height) {
      prior?.texture.destroy();
      const texture = device.createTexture({size: [width, height], format: 'rgba8unorm',
        usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
      prior = {texture, view: texture.createView(), width, height};
      group = undefined;
    }
    if (image && (prior.source !== source || prior.version !== source.version)) {
      device.queue.writeTexture({texture: prior.texture}, image.data, {bytesPerRow: 4 * width}, [width, height]);
      prior.source = source;
      prior.version = source.version;
    }
    return prior;
  }

  return {
    update(projection, camera, {tide, sun, waves, bed, eyeHeight, waveTime, clouds, reflection, refraction, refractionEnabled, breakers, shafts, water}) {
      waveTile = syncTexture(waveTile, waves?.tile);
      seaFloor = syncTexture(seaFloor, bed?.texture);
      wakeMap = syncTexture(wakeMap, waves?.period > 0 ? waves.spectrum : null);
      incidentMap = syncTexture(incidentMap, waves?.period > 0 && waves.wakeAvailable ? waves.incident : null);
      sternMap = syncTexture(sternMap, waves?.sternRegion?.z > 0 ? waves.sternFoam : null);
      bowMap = syncTexture(bowMap, waves?.bowAvailable ? waves.bow : null);
      syncVapor(clouds?.volume);
      if (mirrorView !== reflection.view || throughView !== refraction.view) {
        mirrorView = reflection.view;
        throughView = refraction.view;
        throughDepth = refraction.depth;
        group = undefined;
      }
      group ??= device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
        {binding: 0, resource: {buffer: cameraBuffer}},
        {binding: 1, resource: waveTile.view},
        {binding: 2, resource: repeated},
        {binding: 3, resource: seaFloor.view},
        {binding: 4, resource: clamped},
        {binding: 5, resource: vaporTexture.view},
        {binding: 6, resource: mirrorView},
        {binding: 7, resource: throughView},
        {binding: 8, resource: throughDepth},
        {binding: 9, resource: wakeMap.view},
        {binding: 10, resource: incidentMap.view},
        {binding: 11, resource: sternMap.view},
        {binding: 12, resource: bowMap.view},
      ]});
      projection.toArray(data, 0);
      inverse.copy(projection).invert().toArray(data, 16);
      data.set(camera.matrixWorld.elements.slice(12, 15), 32);
      data[35] = tide;
      sun.toArray(data, 36);
      data[39] = waves?.blend ?? 0;
      waves?.swell.toArray(data, 40);
      waves?.center.toArray(data, 44);
      data[46] = Number(Boolean(waves?.tile));
      data[47] = waveTime;
      bed?.bounds.toArray(data, 48);
      data[55] = Math.max(0, -eyeHeight);
      if (waves) {
        data[52] = Math.cos(waves.bearing);
        data[53] = Math.sin(waves.bearing);
        data[54] = waves.wind;
        data.set(waves.shortModes, 56);
      }
      data[104] = clouds?.travel.x ?? 0;
      data[105] = clouds?.travel.y ?? 0;
      data[106] = Number(Boolean(clouds?.storm));
      data[107] = clouds?.detail ?? 0;
      reflection.projection.toArray(data, 108);
      data[124] = Number(reflection.enabled);
      data[125] = Number(refractionEnabled);
      data[126] = shafts ?? 0;
      data[127] = water?.wind ?? waves?.wind ?? 0;
      data.set([waves?.drift?.x ?? 0, waves?.drift?.y ?? 0, waves?.period ?? 0, waves?.spectrumBlend ?? 0], 128);
      data.set([waves?.boat?.x ?? 0, waves?.boat?.y ?? 0, waves?.boat?.z ?? 0, waves?.bowLength ?? 1], 132);
      data.set([waves?.wakeAvailable ?? 0, waves?.hullSpectrumOnly ?? 0, waves?.bowAvailable ?? 0, Number(Boolean(breakers))], 136);
      waves?.sternRegion?.toArray(data, 140);
      device.queue.writeBuffer(cameraBuffer, 0, data);
    },
    draw(pass) {
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
    },
  };
}
