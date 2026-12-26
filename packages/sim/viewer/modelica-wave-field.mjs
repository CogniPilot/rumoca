// Water frame layout and wave sampling shared by the WebGPU presentation passes.
export const oceanCameraLayout = `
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
    moonlight: f32,
    eye_height: f32,
    bow_origin: vec2<f32>,
};
`;

export const oceanWaveSampling = `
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
        let cell = local * 32.0 / camera.vessel.w;
        let uv_bow = cell - floor(cell / 32.0) * 32.0 + camera.bow_origin;
        let packed = textureSampleLevel(bow, seabed_sampler, uv_bow / vec2<f32>(textureDimensions(bow)), 0.0);
        low += decode_spectrum(packed);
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
`;

export const oceanWaterSample = `
struct WaterSample {
    geometry: vec4<f32>,
    point: vec2<f32>,
};

fn wave_at(point: vec2<f32>, distance: f32, fade: f32) -> vec3<f32> {
    let detail = short_sea(point, distance);
    let height = fade * wave_height(point) + detail.x;
    let east = 0.5 * fade * (wave_height(point + vec2<f32>(1.0, 0.0)) - wave_height(point - vec2<f32>(1.0, 0.0)));
    let north = 0.5 * fade * (wave_height(point + vec2<f32>(0.0, 1.0)) - wave_height(point - vec2<f32>(0.0, 1.0)));
    return vec3<f32>(height, east + detail.y, north + detail.z);
}

fn water_ray_origin(eye: vec3<f32>, ray: vec3<f32>, near_range: f32) -> vec4<f32> {
    let center_height = camera.eye_height;
    if (abs(center_height) > near_range + 0.10) {
        return vec4<f32>(eye, max(0.0, -center_height));
    }
    let point = eye + near_range * ray;
    let entry = wave_height(point.xy) + short_sea(point.xy, near_range).x;
    let center = wave_height(eye.xy) + short_sea(eye.xy, 0.0).x;
    return vec4<f32>(point, max(0.0, entry - center - center_height - near_range * ray.z));
}

fn sample_water(eye: vec3<f32>, ray: vec3<f32>, eye_depth: f32) -> WaterSample {
    let side = select(1.0, -1.0, eye_depth > 0.0);
    if (ray.z * side >= 0.0) { return WaterSample(vec4<f32>(0.0), eye.xy); }
    let tide = camera.eye_and_tide.w;
    let divisor = max(0.0001, -ray.z * side);
    let distance = clamp((eye.z - tide) * side / divisor, 0.01, 5000.0);
    let fade = 1.0 - smoothstep(75.0, 260.0, distance);
    let estimate = eye.xy + distance * ray.xy;
    let first = fade * wave_height(estimate);
    let point = eye.xy + max(0.01, distance - side * first / divisor) * ray.xy;
    let wave = wave_at(point, distance, fade);
    return WaterSample(vec4<f32>(wave, water_depth(point, tide + wave.x)), point);
}
`;

export function writeOceanWaveInputs(data, {waves, bed, eyeHeight, waveTime, breakers, moonlight = 1}) {
  data[39] = waves?.blend ?? 0;
  data.fill(0, 40, 46);
  waves?.swell.toArray(data, 40);
  waves?.center.toArray(data, 44);
  data[46] = Number(Boolean(waves?.tile));
  data[47] = waveTime;
  data.fill(0, 48, 55);
  bed?.bounds.toArray(data, 48);
  data[55] = Math.max(0, -eyeHeight);
  data.fill(0, 56, 104);
  if (waves) {
    data[52] = Math.cos(waves.bearing);
    data[53] = Math.sin(waves.bearing);
    data[54] = waves.wind;
    data.set(waves.shortModes, 56);
  }
  data.set([waves?.drift?.x ?? 0, waves?.drift?.y ?? 0, waves?.period ?? 0, waves?.spectrumBlend ?? 0], 128);
  data.set([waves?.boat?.x ?? 0, waves?.boat?.y ?? 0, waves?.boat?.z ?? 0, waves?.bowLength ?? 1], 132);
  data.set([waves?.wakeAvailable ?? 0, waves?.hullSpectrumOnly ?? 0, waves?.bowAvailable ?? 0, Number(Boolean(breakers))], 136);
  data.fill(0, 140, 144);
  waves?.sternRegion?.toArray(data, 140);
  data[144] = moonlight;
  data[145] = eyeHeight;
  data.fill(0, 146, 148);
  waves?.bowOrigin?.toArray(data, 146);
}

export function oceanWaveTextures(device) {
  const repeated = device.createSampler({addressModeU: 'repeat', addressModeV: 'repeat', minFilter: 'linear', magFilter: 'linear'});
  const clamped = device.createSampler({minFilter: 'linear', magFilter: 'linear'});
  const textures = new Map();
  let revision = 0;
  function upload(binding, source) {
    const {width = 1, height = 1, data} = source?.image ?? {};
    let prior = textures.get(binding);
    if (!prior || width !== prior.width || height !== prior.height) {
      prior?.texture.destroy();
      const texture = device.createTexture({size: [width, height], format: 'rgba8unorm',
        usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
      prior = {texture, view: texture.createView(), width, height};
      textures.set(binding, prior);
      revision++;
    }
    if (data && (prior.source !== source || prior.version !== source.version)) {
      device.queue.writeTexture({texture: prior.texture}, data, {bytesPerRow: 4 * width}, [width, height]);
      prior.source = source;
      prior.version = source.version;
    }
  }
  return {
    update(waves, bed, stern = false) {
      upload(1, waves?.tile);
      upload(3, bed?.texture);
      upload(9, waves?.period > 0 ? waves.spectrum : undefined);
      upload(10, waves?.wakeAvailable ? waves.incident : undefined);
      upload(12, waves?.bowAvailable ? waves.bow : undefined);
      if (stern) upload(11, waves?.sternRegion?.z > 0 ? waves.sternFoam : undefined);
      return revision;
    },
    entries() {
      return [{binding: 2, resource: repeated}, {binding: 4, resource: clamped},
        ...Array.from(textures, ([binding, {view}]) => ({binding, resource: view}))];
    },
  };
}
