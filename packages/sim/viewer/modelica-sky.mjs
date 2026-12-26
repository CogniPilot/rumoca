import {oceanCameraLayout} from './modelica-wave-field.mjs';

// Both WebGPU methods use the same cloud volume and Modelica clear sky.
export async function loadOceanSky(signal) {
  const url = new URL('./assets/modelica-render/sky.wgsl', import.meta.url);
  const response = await fetch(url, {signal});
  if (!response.ok) throw new Error('The Modelica Ocean sky shader is unavailable.');
  return (await response.text()).replace(/\brumoca_/g, 'sky_');
}

export function oceanVaporTexture(device) {
  let source, texture, view;
  return volume => {
    if (view && source === volume) return view;
    const {width = 1, height = 1, depth = 1, data} = volume?.image ?? {};
    const size = [width, height, depth];
    texture?.destroy();
    texture = device.createTexture({dimension: '3d', size, format: 'r8unorm',
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
    device.queue.writeTexture({texture}, data ?? new Uint8Array([0]),
      {bytesPerRow: width, rowsPerImage: height}, size);
    source = volume;
    view = texture.createView();
    return view;
  };
}

export function writeOceanCloudInputs(data, clouds) {
  // Two metres of advection move the sampled cloud field by 0.002.
  data[104] = 2 * Math.round((clouds?.travel.x ?? 0) / 2);
  data[105] = 2 * Math.round((clouds?.travel.y ?? 0) / 2);
  data[106] = Number(Boolean(clouds?.storm));
  data[107] = clouds?.detail ?? 0;
}

const vaporNoise = `
fn vapor_noise(point: vec3<f32>) -> f32 {
    let f = fract(point);
    let position = floor(point) + f * f * (3.0 - 2.0 * f) + 0.5;
    return textureSampleLevel(vapor, incident_sampler, position / vec3<f32>(textureDimensions(vapor)), 0.0).r;
}

`;

export const oceanSkySampling = `
${vaporNoise}
fn clear_sky(ray: vec3<f32>, footprint: f32) -> vec3<f32> {
    var p: array<f32, sky_p_count>;
    p[sky_p_rayEast] = ray.x;
    p[sky_p_rayNorth] = ray.y;
    p[sky_p_rayUp] = ray.z;
    p[sky_p_sunEast] = camera.sun_and_blend.x;
    p[sky_p_sunNorth] = camera.sun_and_blend.y;
    p[sky_p_sunUp] = camera.sun_and_blend.z;
    p[sky_p_moonlight] = camera.moonlight;
    p[sky_p_footprint] = footprint;
    let y = sky_evaluate(p, 0.0);
    let star_grid = vec2<f32>(atan2(ray.y, ray.x) * 0.15915494, ray.z) * vec2<f32>(680.0, 280.0);
    let stars = select(0.0, 0.19, vapor_noise(vec3<f32>(floor(star_grid), 39.0)) > 0.996) *
        (1.0 - smoothstep(0.07, 0.17, distance(fract(star_grid), vec2<f32>(0.5)))) *
        smoothstep(0.12, 0.36, ray.z) * (1.0 - smoothstep(-0.12, 0.09, camera.sun_and_blend.z));
    return vec3<f32>(y[sky_y_red], y[sky_y_green], y[sky_y_blue]) + vec3<f32>(0.67, 0.78, 0.97) * stars;
}

fn cloudy_sky(ray: vec3<f32>, footprint: f32) -> vec3<f32> {
    let clear = clear_sky(ray, footprint);
    if (ray.z < 0.018 || camera.clouds.w == 0.0) { return clear; }
    let phi = atan2(ray.y, ray.x);
    let altitude = asin(clamp(ray.z, -1.0, 1.0));
    let uv = vec2<f32>(phi / 6.2831853 + 0.5, altitude / 1.5707963);
    let cloud = textureSampleLevel(cloud_map, cloud_sampler, uv, 0.0);
    return cloud.rgb + cloud.a * clear;
}
`;

const cloudPass = `
${oceanCameraLayout}
@group(0) @binding(0) var<uniform> camera: Camera;
@group(0) @binding(1) var vapor: texture_3d<f32>;
@group(0) @binding(2) var incident_sampler: sampler;
${vaporNoise}
fn cloud_density(p: vec3<f32>, height: f32) -> f32 {
    let q = p * vec3<f32>(1.52, 1.52, 2.85) + vec3<f32>(0.35, -0.24, 0.0) * height;
    let moisture = 0.54 * vapor_noise(q) + 0.28 * vapor_noise(q * 2.08 + 13.2) + 0.18 * vapor_noise(q.zxy * 4.14 - 9.4);
    let edge = 0.627 + 0.21 * height * height + 0.13 * (1.0 - smoothstep(0.0, 0.16, height)) - 0.14 * camera.clouds.z;
    return smoothstep(edge - 0.047, edge + 0.064, moisture);
}


fn cloud_transfer(ray: vec3<f32>, steps: u32) -> vec4<f32> {
    if (ray.z < 0.018 || camera.clouds.w == 0.0) { return vec4<f32>(0.0, 0.0, 0.0, 1.0); }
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
        let radiance = mix(vec3<f32>(0.085, 0.117, 0.17) * (0.8 + 0.7 * glow) * (0.13 + 0.87 * camera.moonlight), lit, daylight) *
            mix(vec3<f32>(1.0), vec3<f32>(1.05, 0.77, 0.63), dusk) * (1.0 - 0.44 * camera.clouds.z);
        let opacity = 1.0 - exp(-density * step * 18.0);
        light += through * opacity * radiance;
        through *= 1.0 - opacity;
        if (through < 0.009) { break; }
    }
    let visibility = exp(-0.095 * lower) * smoothstep(0.018, 0.094, ray.z);
    return vec4<f32>(visibility * light, mix(1.0, through, visibility));
}

struct CloudPixel {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
};
@vertex fn vertex(@builtin(vertex_index) index: u32) -> CloudPixel {
    let uv = array(vec2<f32>(0.0, 0.0), vec2<f32>(2.0, 0.0), vec2<f32>(0.0, 2.0))[index];
    return CloudPixel(vec4<f32>(2.0 * uv - 1.0, 0.0, 1.0), vec2<f32>(uv.x, 1.0 - uv.y));
}
@fragment fn pixel(in: CloudPixel) -> @location(0) vec4<f32> {
    let phi = (in.uv.x - 0.5) * 6.2831853;
    let altitude = in.uv.y * 1.5707963;
    let direction = vec3<f32>(cos(phi) * cos(altitude), sin(phi) * cos(altitude), sin(altitude));
    return cloud_transfer(direction, select(7u, 14u, camera.clouds.w >= 2.0));
}
`;

export async function createOceanCloudMap(device, cameraBuffer) {
  const format = 'rgba16float';
  const texture = device.createTexture({size: [512, 192], format,
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.RENDER_ATTACHMENT});
  const view = texture.createView();
  const module = device.createShaderModule({label: 'Ocean cloud transfer', code: cloudPass});
  const pipeline = await device.createRenderPipelineAsync({layout: 'auto',
    vertex: {module, entryPoint: 'vertex'}, fragment: {module, entryPoint: 'pixel', targets: [{format}]}});
  const vaporSampler = device.createSampler({magFilter: 'linear', minFilter: 'linear',
    addressModeU: 'repeat', addressModeV: 'repeat', addressModeW: 'repeat'});
  const sampler = device.createSampler({magFilter: 'linear', minFilter: 'linear', addressModeU: 'repeat'});
  let source, group, previous;
  return {
    view, sampler,
    draw(encoder, vapor, frame) {
      if (!frame[107]) return;
      const inputs = [frame[36], frame[37], frame[38], frame[104], frame[105], frame[106], frame[107], frame[144]];
      if (source === vapor && inputs.every((value, index) => value === previous[index])) return;
      if (source !== vapor) {
        source = vapor;
        group = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
          {binding: 0, resource: {buffer: cameraBuffer}}, {binding: 1, resource: vapor},
          {binding: 2, resource: vaporSampler},
        ]});
      }
      previous = inputs;
      const pass = encoder.beginRenderPass({colorAttachments: [{view, loadOp: 'clear', storeOp: 'store'}]});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
      pass.end();
    },
  };
}
