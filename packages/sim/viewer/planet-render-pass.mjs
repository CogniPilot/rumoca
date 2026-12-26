// Bindings, texture sampling, and quadrature for the generated PlanetRay and PlanetAir functions.
export const planetRenderPass = `
struct View {
  eye: vec4<f32>,
  right: vec4<f32>,
  up: vec4<f32>,
  forward: vec4<f32>,
  sun: vec4<f32>,
  shape: vec4<f32>,
  origin: vec4<f32>,
  east: vec4<f32>,
  north: vec4<f32>,
  weather: vec4<f32>,
  cloud_settings: vec4<f32>,
}
@group(0) @binding(0) var<uniform> camera: View;
@group(0) @binding(1) var earth: texture_2d<f32>;
@group(0) @binding(2) var vapor: texture_3d<f32>;
@group(0) @binding(3) var surface_sampler: sampler;
@group(0) @binding(4) var vapor_sampler: sampler;
@group(0) @binding(5) var satellite_cloud: texture_2d<f32>;

struct Pixel {
  @builtin(position) position: vec4<f32>,
  @location(0) screen: vec2<f32>,
}

@vertex fn vertex(@builtin(vertex_index) index: u32) -> Pixel {
  let screen = array(vec2(-1.0, -1.0), vec2(3.0, -1.0), vec2(-1.0, 3.0))[index];
  return Pixel(vec4(screen, 0.0, 1.0), screen);
}

fn ellipsoid(position: vec3<f32>) -> vec3<f32> {
  return vec3(position.xy, position.z / camera.shape.x);
}

fn normal_at(position: vec3<f32>) -> vec3<f32> {
  return normalize(ellipsoid(ellipsoid(position)));
}

fn geodetic_uv(point: vec3<f32>) -> vec2<f32> {
  return vec2(0.5 + atan2(point.y, point.x) / 6.2831853,
    0.5 - asin(clamp(normal_at(point).z, -1.0, 1.0)) / 3.14159265);
}

fn get_intervals(ray: vec3<f32>) -> array<f32, intervals_y_count> {
  let scaled = ellipsoid(ray);
  let eye = ellipsoid(camera.eye.xyz);
  let crossProduct = cross(eye, scaled);
  var p: array<f32, intervals_p_count>;
  p[intervals_p_raySquared] = dot(scaled, scaled);
  p[intervals_p_eyeDotRay] = dot(eye, scaled);
  p[intervals_p_impactSquared] = dot(crossProduct, crossProduct) / p[intervals_p_raySquared];
  p[intervals_p_eyeSquaredOffset] = camera.eye.w;
  p[intervals_p_atmosphereOffset] = camera.shape.y;
  p[intervals_p_cloudBaseOffset] = camera.shape.z;
  p[intervals_p_cloudTopOffset] = camera.shape.w;
  return intervals_evaluate(p, 0.0);
}

fn noise(point: vec3<f32>) -> f32 {
  let f = fract(point);
  let pos = floor(point) + f * f * (3.0 - 2.0 * f) + 0.5;
  return textureSampleLevel(vapor, vapor_sampler, pos / vec3<f32>(textureDimensions(vapor)), 0.0).r;
}

fn cloud_moisture(point: vec3<f32>, height: f32) -> vec3<f32> {
  let uv = geodetic_uv(point);
  let size = vec2<f32>(textureDimensions(satellite_cloud));
  let aligned = (uv * vec2(size.x, size.y - 1.0) + 0.5) / size;
  let coverage = textureSampleLevel(satellite_cloud, surface_sampler, select(uv, aligned, camera.cloud_settings.y > 0.0), 0.0).r;
  let relative = (point - camera.origin.xyz) * camera.sun.w * 0.001;
  let local = vec2(dot(relative, camera.east.xyz), dot(relative, camera.north.xyz));
  let footprint = camera.weather.w * distance(point, camera.eye.xyz) * camera.sun.w * 0.001;
  let weight = (1.0 - smoothstep(12.0, 120.0, length(local))) *
    (1.0 - smoothstep(0.035, 0.32, footprint));
  if (weight == 0.0) { return vec3(coverage * camera.cloud_settings.z, 0.0, 0.0); }
  let q = vec3((local - camera.weather.xy) * 1.52, 11.83 + height * 1.65);
  let coarse = noise(q);
  let middle = mix(coarse, noise(q * 2.08 + 13.2), 1.0 - smoothstep(0.045, 0.15, footprint));
  let fine = mix(middle, noise(q.zxy * 4.14 - 9.4), 1.0 - smoothstep(0.018, 0.075, footprint));
  let localMoisture = 0.54 * coarse + 0.28 * middle + 0.18 * fine;
  let weatherMoisture = select(localMoisture, localMoisture + 0.26 * (camera.cloud_settings.w - 0.5), camera.cloud_settings.w >= 0.0);
  return vec3(coverage * camera.cloud_settings.z, weight, weatherMoisture);
}

fn optical_sample(position: vec3<f32>, ray: vec3<f32>, step: f32, cloud: bool) -> array<f32, air_y_count> {
  let h = max(0.0, (length(ellipsoid(position)) - 1.0) * camera.sun.w);
  let height = clamp((h - camera.east.w) / (camera.north.w - camera.east.w), 0.0, 1.0);
  var p: array<f32, air_p_count>;
  p[air_p_height_m] = h;
  p[air_p_planetRadius_m] = camera.sun.w;
  p[air_p_cloudThickness_m] = camera.north.w - camera.east.w;
  p[air_p_step_m] = step * camera.sun.w;
  p[air_p_solarZenithCosine] = dot(normal_at(position), camera.sun.xyz);
  p[air_p_scatteringCosine] = dot(ray, camera.sun.xyz);
  p[air_p_cloudHeight] = height;
  if (cloud) {
    let vaporSample = cloud_moisture(position, height);
    p[air_p_satelliteCloud] = vaporSample.x;
    p[air_p_detailWeight] = vaporSample.y;
    p[air_p_moisture] = vaporSample.z;
    p[air_p_storm] = camera.weather.z;
  }
  return air_evaluate(p, 0.0);
}

struct Radiance {
  light: vec3<f32>,
  remaining: vec3<f32>,
}

fn integrate(ray: vec3<f32>, start: f32, end: f32, samples: u32, cloud: bool, incoming: Radiance) -> Radiance {
  var result = incoming;
  if (end <= start) { return result; }
  for (var i = 0u; i < samples; i++) {
    // Concentrate clear-air samples near the lower atmosphere on ascent and descent.
    let a = f32(i) / f32(samples);
    let b = f32(i + 1u) / f32(samples);
    let eye = camera.eye.xyz;
    let outward = dot(eye + ray * (start + end) * 0.5, ray) > 0.0;
    let lower = select(a, select(1.0 - (1.0 - a) * (1.0 - a), a * a, outward), !cloud);
    let upper = select(b, select(1.0 - (1.0 - b) * (1.0 - b), b * b, outward), !cloud);
    let point = eye + ray * mix(start, end, (lower + upper) * 0.5);
    let y = optical_sample(point, ray, (end - start) * (upper - lower), cloud);
    result.light += result.remaining * vec3(y[air_y_lightRed], y[air_y_lightGreen], y[air_y_lightBlue]);
    result.remaining *= vec3(y[air_y_throughRed], y[air_y_throughGreen], y[air_y_throughBlue]);
    if (max(max(result.remaining.r, result.remaining.g), result.remaining.b) < 0.005) { break; }
  }
  return result;
}

@fragment fn fragment(pixel: Pixel) -> @location(0) vec4<f32> {
  let ray = normalize(camera.forward.xyz + pixel.screen.x * camera.right.xyz + pixel.screen.y * camera.up.xyz);
  let bounds = get_intervals(ray);
  let ground = bounds[intervals_y_groundDistance];
  let start = bounds[intervals_y_atmosphereStart];
  let end = bounds[intervals_y_atmosphereEnd];
  if (ground < 0.0 && end <= start) { return vec4(0.0, 0.0, 0.0, 1.0); }
  let cloudStart = bounds[intervals_y_cloudStart];
  let cloudEnd = bounds[intervals_y_cloudEnd];
  var background = vec3(0.0);
  if (ground >= 0.0) {
    let point = camera.eye.xyz + ray * ground;
    let source = optical_sample(point, ray, 0.0, false);
    let albedo = textureSampleLevel(earth, surface_sampler, geodetic_uv(point), 0.0).rgb;
    background = albedo * source[air_y_groundLight];
  }
  var color = Radiance(vec3(0.0), vec3(1.0));
  if (cloudEnd > cloudStart && camera.cloud_settings.x > 0.0) {
    color = integrate(ray, start, cloudStart, 8u, false, color);
    let footprint = camera.weather.w * cloudStart * camera.sun.w;
    let samples = u32(mix(24.0, 7.0, smoothstep(50.0, 320.0, footprint)));
    color = integrate(ray, cloudStart, cloudEnd, samples, true, color);
    color = integrate(ray, cloudEnd, end, 8u, false, color);
  } else {
    color = integrate(ray, start, end, 12u, false, color);
  }
  let linear = max(vec3(0.0), color.light + background * color.remaining);
  return vec4(pow(linear, vec3(1.0 / 2.2)), 1.0);
}
`;
