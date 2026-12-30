//! Visual context only. No synthetic terrain enters ground-contact queries.
use super::{
    Region, glb,
    surface::{EXTENT, Grid, STEP, Surface},
};
use crate::rules::{horizon_land, horizon_relief, horizon_ring};
use anyhow::{Context, Result};
use image::{ImageFormat, Rgb, RgbImage, codecs::jpeg::JpegEncoder};
use serde_json::json;
use std::{fs, path::Path};

const ROWS: usize = 48;
const WIDTH: usize = 1536;
const HEIGHT: usize = 640;

#[derive(Clone, Copy)]
pub(super) struct Side(pub(super) usize);

impl Side {
    // Each radial strip starts where the preceding strip ends. Front faces
    // point up with the same diagonal and glTF winding as the surveyed tiles.
    pub(super) fn sample(self, i: usize, last: usize) -> [usize; 2] {
        match self.0 {
            0 => [last - i, 0],
            1 => [0, i],
            2 => [i, last],
            _ => [last, last - i],
        }
    }

    pub(super) fn direction(self, i: usize, last: usize) -> [f64; 2] {
        self.sample(i, last)
            .map(|v| 2. * v as f64 / last as f64 - 1.)
    }

    fn vertex(
        self,
        grid: &Grid,
        mean: f64,
        [col, row]: [usize; 2],
    ) -> ([f32; 3], [f32; 3], [f32; 2]) {
        let pixel = self.sample(col, EXTENT);
        let edge = grid.z[pixel[1] * STEP + pixel[0]];
        let normal = grid.normal(pixel);
        let u = col as f64 / EXTENT as f64;
        let v = row as f64 / ROWS as f64;
        let [distance, _] = horizon_ring::evaluate([v]);
        let [x, z] = self
            .direction(col, EXTENT)
            .map(|a| a * (0.5 * f64::from(grid.size) + distance));
        let [nx, ny, nz] = normal.map(f64::from);
        let [y, a, b, c] =
            horizon_relief::evaluate([x, z, distance, edge.into(), mean, nx, ny, nz])
                .map(|v| v as f32);
        let uv = |f: f64, len: usize| ((0.5 + f * (len - 1) as f64) / len as f64) as f32;
        let n = if row == 0 { normal } else { [a, b, c] };
        ([x as f32, y, z as f32], n, [uv(u, WIDTH), uv(v, HEIGHT)])
    }

    fn texture(self, photo: &RgbImage, size: f64, settlement: f64) -> Result<Vec<u8>> {
        let mut raster = RgbImage::new(WIDTH as u32, HEIGHT as u32);
        for (row, scanline) in raster.rows_mut().enumerate() {
            let [distance, collar] = horizon_ring::evaluate([row as f64 / (HEIGHT - 1) as f64]);
            for (i, pixel) in scanline.enumerate() {
                let dir = self.direction(i, WIDTH - 1);
                let [x, z] = dir.map(|a| a * (0.5 * size + distance));
                let [u, v] = dir.map(|a| 0.5 + a * (0.5 - collar / size));
                let sample = |t: f64, n: u32| (t * f64::from(n - 1)).round() as u32;
                let [r, g, b] = photo
                    .get_pixel(sample(u, photo.width()), sample(v, photo.height()))
                    .0;
                let color = horizon_land::evaluate([
                    x,
                    z,
                    distance,
                    r.into(),
                    g.into(),
                    b.into(),
                    settlement,
                ]);
                *pixel = Rgb(color.map(|v| v.round() as u8));
            }
        }
        let mut jpeg = Vec::new();
        JpegEncoder::new_with_quality(&mut jpeg, 90).encode_image(&raster)?;
        Ok(jpeg)
    }
}

pub(super) fn export(region: &Region, dir: &Path, grid: &Grid, path: &Path) -> Result<()> {
    let root = region
        .tiles
        .iter()
        .find(|tile| tile.level == 0)
        .context("Missing survey overview")?;
    let photo = image::load_from_memory_with_format(
        &fs::read(dir.join(&root.texture))?,
        ImageFormat::Jpeg,
    )?
    .to_rgb8();
    let mean = grid.z.iter().copied().map(f64::from).sum::<f64>() / grid.z.len() as f64;
    let settlement = f64::from(region.site.name == crate::sites::HOLDOUT.name);
    let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}],
        "extras":{"synthetic":true,"name":"Distant terrain"}});
    let mut bin = Vec::new();
    for side in (0..4).map(Side) {
        let strip = Surface::patch([EXTENT, ROWS], |ij| side.vertex(grid, mean, ij));
        let texture = side.texture(&photo, grid.size.into(), settlement)?;
        strip.append(
            &texture,
            "Distant terrain",
            "image/jpeg",
            &mut doc,
            &mut bin,
        )?;
    }
    fs::write(path, glb::encode(&mut doc, &bin)?)?;
    Ok(())
}

/// Continue the outer perimeter of the rectangular region into the distance.
/// A low-resolution underlay keeps the horizon closed while recipes arrive.
pub(super) fn extend(
    heights: &super::region::Heights,
    photo: &RgbImage,
    path: &Path,
) -> Result<()> {
    use super::region::{COLS, LEFT, TOP};
    let step = heights.step();
    let size = step * (COLS - 1) as f32;
    let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
    let mut bin = vec![];
    let position = |i: usize, j: usize| {
        [
            (LEFT + i as i32) as f32 * step,
            (TOP + j as i32) as f32 * step,
        ]
    };
    let ground = Surface::patch([128, 64], |[i, j]| {
        let [x, z] = position(i * 4, j * 4);
        (
            [x, heights.at(x, z) - 8., z],
            [0., 1., 0.],
            [i as f32 / 128., j as f32 / 64.],
        )
    });
    let mut jpeg = vec![];
    JpegEncoder::new_with_quality(&mut jpeg, 85)
        .encode_image(&image::imageops::thumbnail(photo, 2048, 1024))?;
    ground.append(&jpeg, "Distant terrain", "image/jpeg", &mut doc, &mut bin)?;
    for side in (0..4).map(Side) {
        let strip = Surface::patch([EXTENT, ROWS], |[i, j]| {
            let [a, b] = side.sample(i, EXTENT);
            let [x, z] = position(a, b / 2);
            let v = j as f64 / ROWS as f64;
            let [distance, _] = horizon_ring::evaluate([v]);
            let [u, w] = side.direction(i, EXTENT);
            let (east, south) = (f64::from(x) + distance * u, f64::from(z) + distance * w);
            let [y, nx, ny, nz] = horizon_relief::evaluate([
                east,
                south,
                distance,
                heights.at(x, z).into(),
                heights.at(0., 0.).into(),
                0.,
                1.,
                0.,
            ])
            .map(|v| v as f32);
            (
                [east as f32, y, south as f32],
                [nx, ny, nz],
                [i as f32 / EXTENT as f32, v as f32],
            )
        });
        strip.append(
            &side.texture(photo, size.into(), 0.)?,
            "Distant terrain",
            "image/jpeg",
            &mut doc,
            &mut bin,
        )?;
    }
    fs::write(path, glb::encode(&mut doc, &bin)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exact_grid_seam_and_shared_corners_out_to_fog() {
        let grid = Grid {
            size: 1831.45,
            z: (0..STEP * STEP)
                .map(|i| 210. + (i % 31) as f32 * 0.03)
                .collect(),
        };
        for side in (0..4).map(Side) {
            for i in 0..=EXTENT {
                let pix = side.sample(i, EXTENT);
                let [x, z] = pix.map(|p| grid.size * (p as f32 / EXTENT as f32 - 0.5));
                let (position, n, _) = side.vertex(&grid, 210., [i, 0]);
                assert_eq!(position, [x, grid.z[pix[1] * STEP + pix[0]], z]);
                assert_eq!(n, grid.normal(pix));
            }
            let next = Side((side.0 + 1) % 4);
            for row in 0..=ROWS {
                let (p, n, _) = side.vertex(&grid, 210., [EXTENT, row]);
                let (q, m, _) = next.vertex(&grid, 210., [0, row]);
                assert_eq!(p, q);
                assert_eq!(n, m);
                assert!(n[1] > 0.);
            }
            assert!(side.vertex(&grid, 210., [0, ROWS]).0[0].abs() > 18000.);
        }
    }
}
