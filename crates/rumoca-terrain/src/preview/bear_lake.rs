//! Bear Lake, Colorado. Regional and local terrain both come from the USGS
//! elevation survey, with NAIP land cover evidence and mapped lake boundaries.
mod lakes;

use super::{
    glb, homes,
    horizon::Side,
    landscape,
    surface::{EXTENT, Grid, STEP},
    trees,
};
use crate::{
    rules::{alpine_relief, alpine_ridge, alpine_stand},
    terrain::{self, Dem},
};
use anyhow::Result;
use image::RgbImage;
use serde_json::{Value, json};
use std::{fs, path::Path};

const LAT: f64 = 40.31324;
const LON: f64 = -105.648222;
const SIZE: f32 = 4096.;
const FAR: f32 = 16000.;
const PHOTO: u32 = 3072;
const RINGS: usize = 192;
const TIMBERLINE: f32 = 3500.;

fn local(lat: f64, lon: f64) -> [f64; 2] {
    let r = 6378137. * LAT.to_radians().cos();
    [
        (lon - LON).to_radians() * r,
        (lat.to_radians().tan().asinh() - LAT.to_radians().tan().asinh()) * r,
    ]
}

fn fetch(cache: &Path, name: &str, url: &str) -> Result<Vec<u8>> {
    let path = cache.join(name);
    if path.is_file() {
        return Ok(fs::read(path)?);
    }
    let bytes = terrain::fetch(url)?;
    serde_json::from_slice::<Value>(&bytes)?;
    fs::write(path, &bytes)?;
    Ok(bytes)
}

fn relief(dem: &Dem, x: f32, z: f32, d: f32) -> [f32; 4] {
    let at = |dx, dz| dem.at(x + dx, -z - dz);
    alpine_relief::evaluate(
        [
            at(0., 0.),
            at(-d, 0.),
            at(d, 0.),
            at(0., -d),
            at(0., d),
            at(-d, -d),
            at(d, -d),
            at(-d, d),
            at(d, d),
            d,
        ]
        .map(f64::from),
    )
    .map(|v| v as f32)
}

fn ground(cache: &Path) -> Result<Grid> {
    let dem = Dem::read(cache, LAT, LON, 14, f64::from(SIZE / 2.))?;
    let position = |i: usize| SIZE * (i as f32 / EXTENT as f32 - 0.5);
    let z = (0..STEP * STEP)
        .map(|k| {
            relief(
                &dem,
                position(k % STEP),
                position(k / STEP),
                SIZE / (2. * EXTENT as f32),
            )[0]
        })
        .collect();
    Ok(Grid { size: SIZE, z })
}

fn scene() -> Value {
    json!({"asset":{"version":"2.0","copyright":"USGS elevation via Mapzen, USGS and USDA NAIP imagery"},
        "scene":0,"scenes":[{}]})
}

fn mountain(side: Side, grid: &Grid, dem: &Dem, doc: &mut Value, bin: &mut Vec<u8>) -> Result<()> {
    let vertex = |[i, j]: [usize; 2]| {
        let [u, v] = side.direction(i, EXTENT).map(|v| v as f32);
        let [ix, iy] = side.sample(i, EXTENT);
        let local = grid.z[iy * STEP + ix];
        let sample = |h: f32| {
            alpine_ridge::evaluate(
                [j as f32 / RINGS as f32, SIZE / 2., FAR, local, h].map(f64::from),
            )
            .map(|v| v as f32)
        };
        let radius = SIZE / 2. + sample(local)[0];
        let (x, z) = (u * radius, v * radius);
        let [height, nx, ny, nz] = relief(dem, x, z, 32.);
        let h = sample(height)[1];
        let normal = if j == 0 {
            grid.normal([ix, iy])
        } else {
            [nx, ny, nz]
        };
        ([x, h, z], normal, None)
    };
    // Keep each radial strip below the unsigned-short index limit.
    for start in [0, RINGS / 2] {
        landscape::append(doc, bin, [EXTENT, RINGS / 2], TIMBERLINE, |[i, j]| {
            vertex([i, start + j])
        })?;
    }
    Ok(())
}

fn horizon(cache: &Path, dir: &Path, grid: &Grid) -> Result<()> {
    let far = Dem::read(cache, LAT, LON, 11, FAR.into())?;
    let mut doc = scene();
    let mut bytes = Vec::new();
    for side in (0..4).map(Side) {
        mountain(side, grid, &far, &mut doc, &mut bytes)?;
    }
    fs::write(dir.join("horizon.glb"), glb::encode(&mut doc, &bytes)?)?;
    Ok(())
}

fn forest(dir: &Path, grid: &Grid, photo: &RgbImage, water: &[bool]) -> Result<()> {
    let mut seed = 17_u32;
    let mut random = || {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        (seed >> 8) as f32 / 16777216.
    };
    let mut groups: [Vec<[f32; 5]>; 3] = Default::default();
    for k in 0..EXTENT * EXTENT {
        let [u, v] =
            [k % EXTENT, k / EXTENT].map(|i| (i as f32 + 0.06 + 0.88 * random()) / EXTENT as f32);
        let [i, j] = [u, v].map(|s| (s * EXTENT as f32).round() as usize);
        if water[j * STEP + i] {
            continue;
        }
        let (east, north) = ((u - 0.5) * SIZE, (0.5 - v) * SIZE);
        let z = grid.at(east, -north);
        let [_, ny, nz] = grid.normal([i, j]);
        let [r, g, b] = photo
            .get_pixel((u * PHOTO as f32) as u32, (v * PHOTO as f32) as u32)
            .0;
        let [species, radius, height] = alpine_stand::evaluate(
            [
                east,
                north,
                z,
                ny,
                nz,
                r.into(),
                g.into(),
                b.into(),
                random(),
                random(),
                random(),
            ]
            .map(f64::from),
        )
        .map(|v| v as f32);
        if species > 0. {
            groups[species as usize - 1].push([east, north, z, radius, height]);
        }
    }
    let [aspen, pines, spruce] = &groups;
    eprintln!(
        "Bear Lake forest: {} aspen, {} lodgepole pine, {} spruce and fir",
        aspen.len(),
        pines.len(),
        spruce.len()
    );
    let records = groups.concat();
    trees::forest(aspen, pines, spruce, &dir.join("trees.glb"))?;
    homes::export_trees(&records, dir, vec![])
}

pub fn export(cache: &Path, destination: &Path) -> Result<()> {
    let dir = destination.join("bear-lake");
    fs::create_dir_all(&dir)?;
    let mut grid = ground(cache)?;
    let photo = terrain::orthophoto(cache, LAT, LON, f64::from(SIZE / 2.), PHOTO)?;
    let water = lakes::export(cache, &mut grid, &dir.join("river.glb"))?;
    grid.write_heights(&dir.join("ground.bin"))?;
    landscape::tiles(&dir, &grid, Some(&photo), TIMBERLINE)?;
    horizon(cache, &dir, &grid)?;
    forest(&dir, &grid, &photo, &water)?;
    fs::write(dir.join("houses.json"), b"[]")?;
    fs::write(
        destination.join("sites.json"),
        serde_json::to_vec(&json!({"bear-lake":SIZE}))?,
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stands_change_with_elevation_and_reflectance() {
        let species = |altitude, green, variation| {
            alpine_stand::evaluate([
                0., 0., altitude, 1., 0., 35., green, 28., 0.01, variation, 0.5,
            ])[0]
        };
        assert_eq!(species(2900., 94., 0.01), 1.);
        assert_eq!(species(2900., 94., 0.3), 2.);
        assert_eq!(species(3280., 94., 0.3), 3.);
        assert_eq!(species(3700., 94., 0.3), 0.);
        assert_eq!(species(2900., 170., 0.3), 0.);
    }

    #[test]
    fn remote_grid_meets_the_survey_and_reaches_the_measured_range() {
        let ridge = |u| alpine_ridge::evaluate([u, 2048., 16000., 3100., 3600.]);
        assert_eq!(ridge(0.), [0., 3100.]);
        assert_eq!(ridge(1.), [13952., 3600.]);
    }
}
