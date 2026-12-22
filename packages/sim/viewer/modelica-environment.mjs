import {Matrix4} from './vendor/three.module.mjs';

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
};
@group(0) @binding(0) var<uniform> camera: Camera;
@group(0) @binding(1) var incident: texture_2d<f32>;
@group(0) @binding(2) var incident_sampler: sampler;
@group(0) @binding(3) var seabed: texture_2d<f32>;
@group(0) @binding(4) var seabed_sampler: sampler;

fn wave_height(point: vec2<f32>) -> f32 {
    let encoded = textureSampleLevel(incident, incident_sampler, point / 64.0 + vec2<f32>(0.5 / 32.0), 0.0);
    let packed = mix(dot(encoded.rg, vec2<f32>(65280.0, 255.0)),
        dot(encoded.ba, vec2<f32>(65280.0, 255.0)), camera.sun_and_blend.w);
    let swell_phase = camera.swell.y + dot(point - camera.swell_center, camera.swell.zw);
    return camera.incident_ready * (packed * (16.0 / 65535.0) - 8.0)
        + camera.swell.x * sin(swell_phase);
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

@fragment fn environment(in: ViewRay) -> EnvironmentPixel {
    let eye = camera.eye_and_tide.xyz;
    let far = camera.inverse_projection * vec4<f32>(in.clip_xy, 1.0, 1.0);
    let ray = normalize(far.xyz / far.w - eye);
    let sample = shade_environment(eye, ray, sample_water(eye, ray));
    if (sample.a <= 0.0) {
        return EnvironmentPixel(vec4<f32>(sample.rgb, 1.0), 1.0);
    }
    let clip = camera.projection * vec4<f32>(eye + sample.a * ray, 1.0);
    return EnvironmentPixel(vec4<f32>(sample.rgb, 1.0), clamp(0.5 * (clip.z / clip.w + 1.0), 0.0, 1.0));
}
`;

export async function createModelicaEnvironment(device, format, source) {
  const module = device.createShaderModule({label: 'Modelica Ocean environment', code: source + entryPoints});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'environment', targets: [{format}]},
    depthStencil: {format: 'depth24plus', depthCompare: 'less-equal', depthWriteEnabled: true},
  });
  const data = new Float32Array(104), inverse = new Matrix4();
  const cameraBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const repeated = device.createSampler({addressModeU: 'repeat', addressModeV: 'repeat', minFilter: 'linear', magFilter: 'linear'});
  const clamped = device.createSampler({minFilter: 'linear', magFilter: 'linear'});
  let waveTile, seaFloor, group;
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
    update(projection, camera, {tide, sun, waves, bed, eyeHeight, waveTime}) {
      waveTile = syncTexture(waveTile, waves?.tile);
      seaFloor = syncTexture(seaFloor, bed?.texture);
      group ??= device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
        {binding: 0, resource: {buffer: cameraBuffer}},
        {binding: 1, resource: waveTile.view},
        {binding: 2, resource: repeated},
        {binding: 3, resource: seaFloor.view},
        {binding: 4, resource: clamped},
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
      device.queue.writeBuffer(cameraBuffer, 0, data);
    },
    draw(pass) {
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
    },
  };
}
