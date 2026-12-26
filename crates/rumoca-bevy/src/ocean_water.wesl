import bevy_pbr::render::{forward_io::VertexOutput, mesh_view_bindings::{view, globals}};

struct Water {
    sun: vec4<f32>,
    conditions: vec4<f32>,
}
@group(constants::MATERIAL_BIND_GROUP) @binding(0) var<uniform> water: Water;

fn ripple(position: vec2<f32>, time: f32, direction: vec2<f32>, frequency: f32, speed: f32) -> vec2<f32> {
    return direction * cos(dot(position, direction) * frequency + time * speed);
}

fn water_space(vector: vec3<f32>) -> vec3<f32> {
    return select(vector, vec3(vector.x, vector.z, -vector.y), water.conditions.z > 0.5);
}

@fragment
fn fragment(in: VertexOutput) -> @location(0) vec4<f32> {
    let point = water_space(in.world_position.xyz);
    let eye = water_space(view.world_position) - point;
    let ray = normalize(eye);
    let distance = length(eye);
    let time = globals.time;
    let sun = normalize(water_space(water.sun.xyz));
    let day = water.conditions.x;
    let swell = max(0.08, water.conditions.y);
    let p = point.xz;
    let detail = 1.0 - smoothstep(20.0, 220.0, distance);
    var wave = 0.067 * ripple(p, time, vec2(0.80, -0.60), 0.42, -1.8);
    wave += 0.058 * ripple(p, time, vec2(-0.38, -0.925), 1.2, -2.9);
    wave += detail * 0.067 * ripple(p, time, vec2(0.90, -0.436), 3.8, -5.2);
    wave += detail * 0.027 * ripple(p, time, vec2(0.82, 0.573), 8.9, -9.8);
    let normal = normalize(vec3(wave.x * swell, 1.0, wave.y * swell));
    let reflected = reflect(-ray, normal);
    let zenith = max(0.0, reflected.y);
    let dusk = (1.0 - smoothstep(0.035, 0.29, sun.y)) * smoothstep(-0.22, -0.025, sun.y);
    let horizon = mix(vec3(0.014, 0.027, 0.048), vec3(0.55, 0.68, 0.76), day);
    let blue = mix(vec3(0.001, 0.008, 0.025), vec3(0.10, 0.29, 0.53), day);
    let warm = pow(max(0.0, dot(normalize(vec3(reflected.x, 0.001, reflected.z)), normalize(vec3(sun.x, 0.001, sun.z)))), 4.0);
    let sky = mix(horizon, blue, smoothstep(0.0, 0.65, zenith)) + dusk * warm * vec3(0.57, 0.15, 0.03) * (1.0 - zenith);
    let fresnel = 0.045 + 0.955 * pow(1.0 - clamp(dot(normal, ray), 0.0, 1.0), 5.0);
    let light = select(-sun, sun, sun.y > -0.02);
    let glint = pow(max(0.0, dot(reflected, light)), 115.0);
    let body = mix(vec3(0.004, 0.020, 0.035), vec3(0.021, 0.30, 0.38), day);
    var color = mix(body, sky, fresnel) + glint * mix(vec3(0.11, 0.21, 0.45), vec3(0.95, 0.78, 0.51), day);
    color = mix(color, horizon, smoothstep(290.0, 2300.0, distance));
    return vec4(color, mix(0.76, 1.0, fresnel));
}
