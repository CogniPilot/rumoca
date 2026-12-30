//! Bake a static hemisphere once. Camera translation leaves its directions unchanged.
use super::{J, create, get, set};
use std::f32::consts::{FRAC_PI_2, TAU};

pub(super) const SUN: [f64; 3] = [-1.4, 1.9, 0.95];
pub(super) const HORIZON: u32 = 0xd4e7f4;
const WIDTH: usize = 1024;
const HEIGHT: usize = WIDTH / 4;

fn smooth(t: f32) -> f32 {
    let t = t.clamp(0., 1.);
    t * t * (3. - 2. * t)
}

fn mix(a: f32, b: f32, t: f32) -> f32 {
    a + (b - a) * t
}

fn noise(x: f32, z: f32) -> f32 {
    let value = |x: i32, z: i32| {
        let k = (x as u32).wrapping_mul(0x9e3779b9) ^ (z as u32).wrapping_mul(0x85ebca6b);
        let k = (k ^ (k >> 16)).wrapping_mul(0x7feb352d);
        let k = (k ^ (k >> 15)).wrapping_mul(0x846ca68b);
        (k ^ (k >> 16)) as f32 / u32::MAX as f32
    };
    let (i, j) = (x.floor() as i32, z.floor() as i32);
    let (u, v) = (smooth(x - i as f32), smooth(z - j as f32));
    mix(
        mix(value(i, j), value(i + 1, j), u),
        mix(value(i, j + 1), value(i + 1, j + 1), u),
        v,
    )
}

// Project directions onto a horizontal layer so clouds compress at the horizon.
fn cloud(mut x: f32, mut z: f32) -> f32 {
    let mut density = 0.;
    let mut weight = 0.5;
    for _ in 0..5 {
        density += weight * noise(x, z);
        (x, z) = (1.7 * x - 1.2 * z + 7., 1.7 * z + 1.2 * x + 13.);
        weight *= 0.5;
    }
    smooth((density - 0.52) / 0.18)
}

fn pixels() -> Vec<u8> {
    let [sx, sy, sz] = SUN.map(|x| x as f32);
    let sun_length = (sx * sx + sy * sy + sz * sz).sqrt();
    let [_, r, g, b] = HORIZON.to_be_bytes();
    let horizon = [r, g, b].map(f32::from);
    let mut rgba = Vec::with_capacity(4 * WIDTH * HEIGHT);
    // SphereGeometry's azimuth starts at -X, advancing towards +Z.
    let directions: Vec<_> = (0..WIDTH)
        .map(|i| ((i as f32 + 0.5) * TAU / WIDTH as f32).sin_cos())
        .collect();
    for row in 0..HEIGHT {
        let (up, flat) = (row as f32 * FRAC_PI_2 / (HEIGHT - 1) as f32).sin_cos();
        let scale = 3. / (up + 0.08);
        let fade = smooth((up - 0.03) / 0.15);
        let zenith = up.sqrt();
        for &(sin, cos) in &directions {
            let (x, z) = (-cos * flat, sin * flat);
            let sun = ((x * sx + up * sy + z * sz) / sun_length).max(0.);
            let light = zenith * (0.38 * sun.powi(6) + 0.62 * sun.powi(125));
            let cover = fade * cloud(x * scale, z * scale);
            for i in 0..3 {
                let sky = mix(horizon[i], [58., 124., 191.][i], zenith);
                let glow = mix(sky, [255., 251., 234.][i], light);
                let lit = [241., 246., 250.][i] - cover * 19. * (1. - sun);
                rgba.push(mix(glow, lit, cover * 0.83).round() as u8);
            }
            rgba.push(255);
        }
    }
    rgba
}

pub(super) fn dome(three: &J) -> J {
    let make = |name: &str, args: &[J]| create(&get(three, name), args);
    let data = js_sys::Uint8Array::from(pixels().as_slice());
    let map = make("DataTexture", &[data.into(), WIDTH.into(), HEIGHT.into()]);
    set(&map, "colorSpace", get(three, "SRGBColorSpace"));
    set(&map, "wrapS", get(three, "RepeatWrapping"));
    set(&map, "magFilter", get(three, "LinearFilter"));
    set(&map, "minFilter", get(three, "LinearFilter"));
    set(&map, "needsUpdate", true);
    let material = make("MeshBasicMaterial", &[]);
    set(&material, "map", map);
    set(&material, "side", get(three, "BackSide"));
    set(&material, "depthWrite", false);
    set(&material, "fog", false);
    let geometry = make(
        "SphereGeometry",
        &[
            8500.into(),
            64.into(),
            16.into(),
            0.into(),
            TAU.into(),
            0.into(),
            FRAC_PI_2.into(),
        ],
    );
    let mesh = make("Mesh", &[geometry, material]);
    set(&mesh, "renderOrder", 1000);
    mesh
}
