// Trace the local bundle of refracted solar rays that reaches a receiving point.
// Solve IR supplies Snell refraction and Fresnel transmission at each wave sample.
export const rayCaustics = `
struct SolarEntry {
    entry: vec3<f32>,
    landing: vec2<f32>,
    power: f32,
};

fn solar_entry(entry: vec2<f32>, receiver: vec3<f32>, sun: vec3<f32>) -> SolarEntry {
    let wave = wave_at(entry, 0.0, 1.0);
    let height = water_camera.eye_and_tide.w + wave.x;
    var p: array<f32, caustic_p_count>;
    p[caustic_p_sunEast] = sun.x;
    p[caustic_p_sunNorth] = sun.y;
    p[caustic_p_sunUp] = sun.z;
    p[caustic_p_slopeEast] = wave.y;
    p[caustic_p_slopeNorth] = wave.z;
    p[caustic_p_depth] = height - receiver.z;
    let y = caustic_evaluate(p, 0.0);
    return SolarEntry(vec3<f32>(entry, height), entry + vec2<f32>(y[caustic_y_east], y[caustic_y_north]),
        y[caustic_y_incidence]);
}

fn solar_irradiance(receiver: vec3<f32>, normal: vec3<f32>) -> f32 {
    let sun = water_camera.sun_and_blend.xyz;
    let depth = water_camera.eye_and_tide.w - receiver.z;
    if (sun.z <= 0.05 || depth <= 0.0 || depth > 16.0) { return 0.0; }
    var entry = receiver.xy;
    var center = solar_entry(entry, receiver, sun);
    entry += receiver.xy - center.landing;
    var area = 1.0;
    // Follow one local branch of the refraction map using two neighbouring rays.
    let spacing = 0.12;
    for (var step = 0; step < 3; step++) {
        center = solar_entry(entry, receiver, sun);
        let east = solar_entry(entry + vec2<f32>(spacing, 0.0), receiver, sun);
        let north = solar_entry(entry + vec2<f32>(0.0, spacing), receiver, sun);
        let a = (east.landing - center.landing) / spacing;
        let b = (north.landing - center.landing) / spacing;
        area = a.x * b.y - a.y * b.x;
        let error = receiver.xy - center.landing;
        if (length(error) < 0.015 || abs(area) < 1e-3 || step == 2) { break; }
        let delta = (mat2x2<f32>(b.y, -a.y, -b.x, a.x) * error) / area;
        entry += delta * min(1.0, 0.8 / max(1e-4, length(delta)));
    }
    let offset = center.entry - receiver;
    let path = length(offset);
    let light = offset / max(path, 0.001);
    let facing = max(0.0, dot(normal, light));
    let convergence = 1.0 - smoothstep(0.04, 0.22, distance(center.landing, receiver.xy));
    if (facing * convergence * center.power <= 1e-4 || center.entry.z <= receiver.z) { return 0.0; }
    if (trace(Ray(receiver, light), 0.005, path, true).triangle != 0xFFFFFFFFu) { return 0.0; }
    if (trace(Ray(center.entry, sun), 0.006, 500.0, true).triangle != 0xFFFFFFFFu) { return 0.0; }
    // Cap the unresolved focus of a point sun at the finite sample footprint.
    return center.power * facing * convergence * exp(-0.18 * path)
        * (1.0 - smoothstep(9.0, 16.0, depth)) / max(abs(area), 0.20);
}
`;
