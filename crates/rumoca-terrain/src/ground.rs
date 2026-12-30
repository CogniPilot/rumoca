//! Sample a north-up survey on one vertex lattice for every level of detail.

use crate::{Grid, Photo};
use anyhow::{Context, Result, ensure};
use image::{ExtendedColorType, codecs::jpeg::JpegEncoder};

pub(crate) const MAX_LEVEL: usize = 3;
pub(crate) const CELLS: usize = 64;
pub(crate) const TEXTURE: usize = 768;
const GAP: usize = 32; // Radius in the survey's roughly one-metre grid cells.

fn sample(grid: &Grid, x: usize, y: usize) -> Result<f32> {
    let z = grid.ground[y * grid.width + x];
    if z.is_finite() {
        return Ok(z);
    }
    // Fill at the source cell, before interpolation. The row-major tie break
    // and search bounds are independent of which tile requested this vertex.
    let mut nearest = None;
    let mut best = GAP * GAP + 1;
    for row in y.saturating_sub(GAP)..=(y + GAP).min(grid.height - 1) {
        for col in x.saturating_sub(GAP)..=(x + GAP).min(grid.width - 1) {
            let d2 = x.abs_diff(col).pow(2) + y.abs_diff(row).pow(2);
            let height = grid.ground[row * grid.width + col];
            if d2 < best && height.is_finite() {
                best = d2;
                nearest = Some(height);
            }
        }
    }
    nearest.with_context(|| format!("No ground return within {GAP} cells of ({x}, {y})"))
}

/// Ground elevation in NAVD88 metres. UV runs east and south from the site's NW edge.
pub fn elevation(grid: &Grid, u: f64, v: f64) -> Result<f32> {
    ensure!(
        (0.0..=1.0).contains(&u) && (0.0..=1.0).contains(&v),
        "UV outside survey"
    );
    ensure!(
        grid.width != 0
            && grid.height != 0
            && grid.width.checked_mul(grid.height) == Some(grid.ground.len()),
        "Invalid ground grid"
    );
    let taps = |t: f64, size: usize| {
        let p = (t * size as f64 - 0.5).clamp(0., (size - 1) as f64);
        [
            (p.floor() as usize, 1. - p.fract()),
            (p.ceil() as usize, p.fract()),
        ]
    };
    let mut z = 0.;
    for (row, wy) in taps(v, grid.height) {
        for (col, wx) in taps(u, grid.width) {
            if wx * wy > 0. {
                z += wx * wy * f64::from(sample(grid, col, row)?);
            }
        }
    }
    Ok(z as f32)
}

fn vertices(grid: &Grid, count: usize, x: usize, y: usize) -> Result<Vec<u8>> {
    let mut data = Vec::with_capacity((CELLS + 1).pow(2) * 4);
    let uv = |tile: usize, step: usize| (tile * CELLS + step) as f64 / (count * CELLS) as f64;
    for row in 0..=CELLS {
        for col in 0..=CELLS {
            let cm = (100. * f64::from(elevation(grid, uv(x, col), uv(y, row))?)).round();
            let value =
                i32::try_from(cm as i64).context("Ground exceeds signed centimetre range")?;
            data.extend_from_slice(&value.to_le_bytes());
        }
    }
    Ok(data)
}

// Filter in whole-site pixel coordinates. Rounding each tile's extent to an
// integer crop would shift the imagery relative to shared elevation vertices.
fn weights(source: u32, count: usize, tile: usize) -> Vec<Vec<(usize, f32)>> {
    let step = f64::from(source) / (TEXTURE * count) as f64;
    let radius = step.max(1.);
    (tile * TEXTURE..(tile + 1) * TEXTURE)
        .map(|i| {
            let centre = (i as f64 + 0.5) * step - 0.5;
            let lo = (centre - radius).ceil() as usize;
            let hi = ((centre + radius).ceil() as usize).min(source as usize);
            let mut taps = Vec::with_capacity(hi - lo);
            let mut sum = 0.;
            for p in lo..hi {
                let weight = (1. - (p as f64 - centre).abs() / radius) as f32;
                if weight > 0. {
                    taps.push((p, weight));
                    sum += weight;
                }
            }
            for (_, weight) in &mut taps {
                *weight /= sum;
            }
            taps
        })
        .collect()
}

fn filtered_pixel(photo: &Photo, col: &[(usize, f32)], row: &[(usize, f32)]) -> [u8; 3] {
    let mut pixel = [0_f32; 3];
    for &(r, wy) in row {
        for &(c, wx) in col {
            let weight = wx * wy;
            let rgb = photo.get_pixel(c as u32, r as u32).0;
            for (dst, value) in pixel.iter_mut().zip(rgb) {
                *dst += f32::from(value) * weight;
            }
        }
    }
    pixel.map(|c| c.round() as u8)
}

fn texture(photo: &Photo, count: usize, x: usize, y: usize) -> Result<Vec<u8>> {
    ensure!(!photo.is_empty(), "Empty orthophoto");
    let cols = weights(photo.width(), count, x);
    let rows = weights(photo.height(), count, y);
    let mut rgb = Vec::with_capacity(TEXTURE * TEXTURE * 3);
    for row in rows {
        for col in &cols {
            rgb.extend(filtered_pixel(photo, col, &row));
        }
    }
    let mut jpeg = Vec::new();
    JpegEncoder::new_with_quality(&mut jpeg, 90).encode(
        &rgb,
        TEXTURE as u32,
        TEXTURE as u32,
        ExtendedColorType::Rgb8,
    )?;
    Ok(jpeg)
}

/// Return little-endian i32 centimetres on 65² vertices and the matching 768² JPEG.
pub fn tile(
    photo: &Photo,
    grid: &Grid,
    level: usize,
    x: usize,
    y: usize,
) -> Result<(Vec<u8>, Vec<u8>)> {
    ensure!(level <= MAX_LEVEL, "Unsupported terrain level {level}");
    let count = 1 << level;
    ensure!(
        x < count && y < count,
        "Tile ({x}, {y}) outside level {level}"
    );
    Ok((vertices(grid, count, x, y)?, texture(photo, count, x, y)?))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn survey(w: usize, h: usize, z: Vec<f32>) -> Grid {
        Grid {
            width: w,
            height: h,
            ground: z,
            surface: vec![0.; w * h],
        }
    }

    #[test]
    fn ground_coordinates_are_at_pixel_centres() -> Result<()> {
        let grid = survey(2, 2, vec![-1., 1., 2., 4.]);
        assert_eq!(elevation(&grid, 0., 0.)?, -1.);
        assert_eq!(elevation(&grid, 0.25, 0.25)?, -1.);
        assert_eq!(elevation(&grid, 0.5, 0.5)?, 1.5);
        assert_eq!(elevation(&grid, 1., 1.)?, 4.);
        assert!(elevation(&grid, 0., -0.1).is_err());
        Ok(())
    }

    #[test]
    fn resolve_gaps_at_source_without_extrapolating_across_large_voids() -> Result<()> {
        let grid = survey(3, 1, vec![2., f32::NAN, 6.]);
        assert_eq!(elevation(&grid, 0.5, 0.)?, 2.);
        assert_eq!(elevation(&grid, 2. / 3., 0.)?, 4.);
        let mut grid = survey(GAP + 2, 1, vec![f32::NAN; GAP + 2]);
        grid.ground[0] = 7.;
        assert_eq!(elevation(&grid, 0., 0.)?, 7.);
        assert!(elevation(&grid, 1., 0.).is_err());
        Ok(())
    }

    #[test]
    fn vertices_match_at_neighboring_edges_and_coarser_levels() -> Result<()> {
        let mut grid = survey(
            101,
            97,
            (0..101 * 97).map(|i| i as f32 / 321. - 2.).collect(),
        );
        grid.ground[24 * 101 + 50] = f32::NAN;
        let at = |tile: &[u8], x: usize, y: usize| {
            let i = ((CELLS + 1) * y + x) * 4;
            i32::from_le_bytes(tile[i..i + 4].try_into().unwrap())
        };
        let nw = vertices(&grid, 2, 0, 0)?;
        let ne = vertices(&grid, 2, 1, 0)?;
        let sw = vertices(&grid, 2, 0, 1)?;
        let parent = vertices(&grid, 1, 0, 0)?;
        assert_eq!(at(&parent, 0, 0), -200);
        for i in 0..=CELLS {
            assert_eq!(at(&nw, CELLS, i), at(&ne, 0, i));
            assert_eq!(at(&nw, i, CELLS), at(&sw, i, 0));
        }
        for r in 0..=CELLS / 2 {
            for c in 0..=CELLS / 2 {
                assert_eq!(at(&nw, 2 * c, 2 * r), at(&parent, c, r));
            }
        }
        Ok(())
    }

    #[test]
    fn photo_and_elevation_are_north_up() -> Result<()> {
        let photo = Photo::from_fn(19, 17, |x, y| {
            image::Rgb([(x * 12) as u8, (y * 12) as u8, 20])
        });
        let grid = survey(1, 1, vec![7.]);
        let (z, jpeg) = tile(&photo, &grid, 1, 1, 0)?;
        let rgb = image::load_from_memory(&jpeg)?.into_rgb8();
        assert_eq!(rgb.dimensions(), (768, 768));
        let [east, south, _] = rgb.get_pixel(384, 384).0;
        assert!(east > 150 && south < 60);
        assert_eq!(z.len(), 65 * 65 * 4);
        assert!(tile(&photo, &grid, 4, 0, 0).is_err());
        assert!(tile(&photo, &grid, 1, 2, 0).is_err());
        Ok(())
    }
}
