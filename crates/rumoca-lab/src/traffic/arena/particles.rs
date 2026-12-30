//! Bake once per match. Hosts only upload the resulting sRGB texels.
#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod particle {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/particle.rs"));
}

const WIDTH: usize = 96;
const KINDS: usize = 6;

pub fn sprites() -> Result<Vec<u8>, String> {
    let channels = ["red", "green", "blue", "opacity"]
        .map(|name| particle::y_slot(name).expect("ParticleSample output"));
    let coord = |i: usize| (2 * i + 1) as f64 / WIDTH as f64 - 1.0;
    let mut pixels = Vec::with_capacity(KINDS * WIDTH * WIDTH * 4);
    let mut outputs = [0.; particle::Y_LEN];
    for kind in 0..KINDS {
        for y in 0..WIDTH {
            for x in 0..WIDTH {
                let inputs = [kind as f64, coord(x), coord(y)];
                particle::refresh_algebraics(0., &mut outputs, &inputs)
                    .map_err(|_| "Could not evaluate ParticleSample")?;
                pixels.extend(channels.map(|i| (255. * outputs[i].clamp(0., 1.)).round() as u8));
            }
        }
    }
    Ok(pixels)
}

#[test]
fn sprite_edges_disappear() {
    let rgba = sprites().unwrap();
    let stride = WIDTH * WIDTH * 4;
    assert_eq!(rgba.len(), stride * KINDS);
    for tile in rgba.chunks_exact(stride) {
        assert_eq!(tile[3], 0);
        assert!(tile[4 * (WIDTH * (WIDTH / 2) + WIDTH / 2) + 3] > 20);
    }
}
