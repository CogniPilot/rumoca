// Integrate the visible portion of the sun's refracted beam along a water ray.
export const underwaterLight = `
fn water_sun_beam(eye: vec3<f32>, ray: vec3<f32>, range: f32, sun: vec3<f32>,
    tide: f32, time: f32, steps: u32) -> vec3<f32> {
    if (steps == 0u || sun.z <= 0.05 || range <= 0.0) { return vec3<f32>(0.0); }
    let toward_entry = -refract(-sun, vec3<f32>(0.0, 0.0, 1.0), 1.0 / 1.333);
    let distance = min(34.0, range);
    let step = distance / f32(steps);
    var light = 0.0;
    for (var i = 0u; i < steps; i++) {
        let along = (0.5 + f32(i)) * step;
        let point = eye + along * ray;
        let depth = tide - point.z;
        if (depth <= 0.0) { continue; }
        let entry = point.xy + toward_entry.xy * depth / max(0.06, toward_entry.z);
        let folds = sin(dot(entry, vec2<f32>(2.6, 1.5)) + 0.72 * time) +
            0.54 * cos(dot(entry, vec2<f32>(-1.2, 3.8)) - 0.48 * time) +
            0.24 * sin(dot(entry, vec2<f32>(4.1, -1.6)) + 0.31 * time);
        let focus = smoothstep(0.69, 0.98, 1.0 - abs(folds));
        light += focus * exp(-0.145 * depth - 0.081 * along) * step;
    }
    let forward = pow(max(0.0, dot(ray, toward_entry)), 4.0);
    return vec3<f32>(0.11, 0.31, 0.37) * light * (0.010 + 0.048 * forward) * smoothstep(0.05, 0.43, sun.z);
}
`;
