import {oceanCameraLayout, oceanWaveSampling, oceanWaterSample, oceanWaveTextures, writeOceanWaveInputs} from './modelica-wave-field.mjs';
import {underwaterLight} from './modelica-underwater-light.mjs';
import {createOceanCloudMap, loadOceanSky, oceanSkySampling, oceanVaporTexture, writeOceanCloudInputs} from './modelica-sky.mjs';

export async function rayWaterShader(signal) {
  const names = [['ocean', 'environment'], ['surface', 'underwater'], ['caustics', 'caustic']];
  const kernels = await Promise.all([...names.map(async ([file, prefix]) => {
    const url = new URL('./assets/modelica-render/' + file + '.wgsl', import.meta.url);
    const response = await fetch(url, {signal});
    if (!response.ok) throw new Error('The Modelica ' + file + ' shader is unavailable.');
    return (await response.text()).replace(/\brumoca_/g, prefix + '_');
  }), loadOceanSky(signal)]);
  const field = (oceanCameraLayout + oceanWaveSampling + oceanWaterSample + oceanSkySampling)
    .replace(/\bCamera\b/g, 'OceanCamera').replace(/\bcamera\b/g, 'water_camera');
  return kernels.join('\n') + underwaterLight + field + waterBindings + samples;
}

const waterBindings = `
@group(1) @binding(0) var<uniform> water_camera: OceanCamera;
@group(1) @binding(1) var incident: texture_2d<f32>;
@group(1) @binding(2) var incident_sampler: sampler;
@group(1) @binding(3) var seabed: texture_2d<f32>;
@group(1) @binding(4) var seabed_sampler: sampler;
@group(1) @binding(5) var vapor: texture_3d<f32>;
@group(1) @binding(6) var cloud_map: texture_2d<f32>;
@group(1) @binding(7) var cloud_sampler: sampler;
@group(1) @binding(9) var spectrum: texture_2d<f32>;
@group(1) @binding(10) var base_spectrum: texture_2d<f32>;
@group(1) @binding(12) var bow: texture_2d<f32>;
`;

const samples = `
fn ocean_sample(eye: vec3<f32>, ray: vec3<f32>, water: WaterSample, eye_depth: f32) -> array<f32, environment_y_count> {
    var p: array<f32, environment_p_count>;
    for (var axis = 0; axis < 3; axis++) {
        p[environment_p_eye + axis] = eye[axis];
        p[environment_p_ray + axis] = ray[axis];
        p[environment_p_sun + axis] = water_camera.sun_and_blend[axis];
    }
    for (var axis = 0; axis < 4; axis++) {
        p[environment_p_water + axis] = water.geometry[axis];
    }
    p[environment_p_surfacePoint] = water.point.x;
    p[environment_p_surfacePoint + 1] = water.point.y;
    p[environment_p_waveTime] = water_camera.wave_time;
    p[environment_p_tide] = water_camera.eye_and_tide.w;
    p[environment_p_eyeDepth] = eye_depth;
    return environment_evaluate(p, 0.0);
}

fn water_color(base: vec3<f32>, point: vec3<f32>, normal: vec3<f32>, direct_light: f32,
    path: f32, depth: f32) -> vec3<f32> {
    var p: array<f32, underwater_p_count>;
    p[underwater_p_red] = base.r;
    p[underwater_p_green] = base.g;
    p[underwater_p_blue] = base.b;
    p[underwater_p_normalUp] = normal.z;
    p[underwater_p_lampLight] = direct_light;
    p[underwater_p_waterPath] = path;
    p[underwater_p_objectDepth] = depth;
    p[underwater_p_shoreElevation] = -depth;
    p[underwater_p_waterLight] = mix(0.15, 1.0, smoothstep(-0.10, 0.08, water_camera.sun_and_blend.z))
        * exp(-0.045 * water_camera.wind.w)
        * mix(0.3 + 0.7 * water_camera.moonlight, 1.0, smoothstep(-0.10, 0.08, water_camera.sun_and_blend.z));
    p[underwater_p_east] = point.x;
    p[underwater_p_north] = point.y;
    p[underwater_p_waveTime] = water_camera.wave_time;
    let y = underwater_evaluate(p, 0.0);
    return pow(vec3<f32>(y[underwater_y_outRed], y[underwater_y_outGreen], y[underwater_y_outBlue]), vec3<f32>(2.2));
}
`;

export async function rayWaterBindings(device, pipeline) {
  const data = new Float32Array(148);
  const buffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const textures = oceanWaveTextures(device);
  const getVapor = oceanVaporTexture(device);
  const cloudMap = await createOceanCloudMap(device, buffer);
  let revision, vaporView, group;
  return (encoder, eye, frame) => {
    const {tide = 0, sun, waves, bed, eyeHeight = eye.z - tide, waveTime = 0, breakers, clouds, shafts = 0, moonlight} = frame;
    const updated = textures.update(waves, bed);
    const vapor = getVapor(clouds?.volume);
    if (updated !== revision || vapor !== vaporView) {
      revision = updated;
      vaporView = vapor;
      group = device.createBindGroup({layout: pipeline.getBindGroupLayout(1),
        entries: [{binding: 0, resource: {buffer}}, {binding: 5, resource: vapor},
          {binding: 6, resource: cloudMap.view}, {binding: 7, resource: cloudMap.sampler}, ...textures.entries()]});
    }
    if (frame.yUp) data.set([eye.x, -eye.z, eye.y], 32);
    else eye.toArray(data, 32);
    data[35] = tide;
    sun?.toArray(data, 36);
    writeOceanWaveInputs(data, {waves, bed, eyeHeight, waveTime, breakers, moonlight});
    writeOceanCloudInputs(data, clouds);
    data[126] = shafts;
    device.queue.writeBuffer(buffer, 0, data);
    cloudMap.draw(encoder, vaporView, data);
    return group;
  };
}
