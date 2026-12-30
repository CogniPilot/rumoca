//! Regional crown observations. Hash cell coordinates so neither traversal
//! nor a change to a neighbouring survey can move a surviving tree.
use super::{BLOCK, COLS, Heights, ROWS, raster::Raster};
use crate::rules::optical_canopy;
use sha2::{Digest, Sha256};

fn samples(col: i32, row: i32) -> [f64; 5] {
    let mut key = Sha256::new();
    key.update(b"optical-canopy");
    key.update(col.to_le_bytes());
    key.update(row.to_le_bytes());
    let bytes = key.finalize();
    std::array::from_fn(|i| {
        let value = u16::from_le_bytes([bytes[i * 2], bytes[i * 2 + 1]]);
        f64::from(value) / 65536.
    })
}

// Five samples across each axis at two metre intervals. The full patch
// measures colour, luminance spread and contrast across 40 adjacent pairs.
// The inner nine samples help distinguish foliage from the verge beside it.
fn features(mut rgb: impl FnMut(f32, f32) -> [u8; 3]) -> [f64; 7] {
    let mut light = [0.; 25];
    let (mut green, mut bias, mut excess) = (0., 0., 0.);
    let (mut core_light, mut core_green, mut contrast) = (0., 0., 0.);
    for i in 0..25 {
        let dx = (i % 5) as f32 * 2. - 4.;
        let dz = (i / 5) as f32 * 2. - 4.;
        let [r, g, b] = rgb(dx, dz).map(f64::from);
        light[i] = (r + g + b) / 3.;
        green += g;
        bias += g - r;
        excess += 2. * g - r - b;
        if dx.abs() < 4. && dz.abs() < 4. {
            core_light += light[i];
            core_green += 2. * g - r - b;
        }
        if i >= 5 {
            contrast += (light[i] - light[i - 5]).abs();
        }
        if i % 5 > 0 {
            contrast += (light[i] - light[i - 1]).abs();
        }
    }
    let mean = light.iter().sum::<f64>() / 25.;
    let variance = light.iter().map(|v| (v - mean).powi(2)).sum::<f64>() / 25.;
    [
        green / 25.,
        bias / 25.,
        excess / 25.,
        variance.sqrt(),
        contrast / 40.,
        core_light / 9.,
        core_green / 9.,
    ]
}

pub(super) fn infer(grid: &Heights, raster: &Raster) -> Vec<[f32; 5]> {
    let [pitch, jitter, ..] = optical_canopy::evaluate([0.; 10]);
    let [west, north] = grid.position(0, 0);
    let [east, south] = grid.position(COLS - 1, ROWS - 1);
    let half = grid.step() * (BLOCK / 2) as f32;
    let cells = |a, b| (f64::from(a) / pitch).floor() as i32..(f64::from(b) / pitch).ceil() as i32;
    let offset = |i, t| (pitch * (f64::from(i) + 0.5 + jitter * (t - 0.5))) as f32;
    let mut trees = Vec::new();
    for row in cells(north, south) {
        for col in cells(west, east) {
            let [u, v, draw, form, age] = samples(col, row);
            let (x, z) = (offset(col, u), offset(row, v));
            if !(west..east).contains(&x)
                || !(north..south).contains(&z)
                || x.abs().max(z.abs()) <= half
            {
                continue;
            }
            let [g, b, e, s, c, l, h] = features(|dx, dz| {
                let [mx, my] = grid.map(x + dx, z + dz);
                raster.rgb(mx, my)
            });
            let [_, _, _, plant, radius, height] =
                optical_canopy::evaluate([g, b, e, s, c, l, h, draw, form, age]);
            if plant > 0. {
                trees.push([x, -z, grid.at(x, z), radius as f32, height as f32]);
            }
        }
    }
    trees
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn smooth_lawns_and_runways_have_no_crowns() {
        for rgb in [[90, 120, 60], [180, 180, 180]] {
            let [g, b, e, s, c, l, h] = features(|_, _| rgb);
            assert_eq!([s, c], [0., 0.]);
            assert_eq!(
                optical_canopy::evaluate([g, b, e, s, c, l, h, 0., 0., 0.])[3],
                0.
            );
        }
    }

    #[test]
    fn local_texture_and_colour_guide_stable_crown_selection() {
        let stats = [121.7, -0.1, 14.2, 26., 17.7, 110.9, 13.9, 0.1, 0.5, 0.5];
        let [pitch, _, confidence, plant, radius, height] = optical_canopy::evaluate(stats);
        assert!(confidence > 0.8 && plant > 0.);
        assert!(radius > 0. && radius < pitch && height > radius);
        let mut rare = stats;
        rare[7] = 0.99;
        assert_eq!(optical_canopy::evaluate(rare)[3], 0.);
        assert_ne!(samples(-40, 12), samples(12, -40));
    }
}
