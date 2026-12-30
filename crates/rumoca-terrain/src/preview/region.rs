//! Adjoining terrain cells share one east/up/south frame, source raster and
//! elevation lattice. Both clients build the requested mesh from the same patch.
mod canopy;
mod raster;

use super::{Region, aeroway, corridor, horizon, streets, surface::Grid};
use crate::{Site, patch::Patch, roads, rules, sites::TAPAWINGO};
use anyhow::{Context, Result, ensure};
use raster::Raster;
use serde_json::{Value, json};
use std::{fs, path::Path};

use crate::patch::{CELLS, SUBDIVISIONS};
pub(super) const BLOCK: usize = 4 * CELLS;
pub(super) const COLS: usize = 4 * BLOCK + 1;
pub(super) const ROWS: usize = 2 * BLOCK + 1;
pub(super) const LEFT: i32 = -448;
pub(super) const TOP: i32 = -64;
const COVER: usize = SUBDIVISIONS * CELLS;

pub(super) struct Heights {
    spacing: f32,
    samples: Vec<f32>,
}

impl Heights {
    pub(super) fn step(&self) -> f32 {
        self.spacing
    }
    fn map(&self, x: f32, z: f32) -> [f64; 2] {
        let [w, s, e, n] = TAPAWINGO.bounds;
        [
            (w + e) * 0.5 + f64::from(x) / TAPAWINGO.scale(),
            (s + n) * 0.5 - f64::from(z) / TAPAWINGO.scale(),
        ]
    }
    fn position(&self, i: usize, j: usize) -> [f32; 2] {
        [
            (LEFT + i as i32) as f32 * self.spacing,
            (TOP + j as i32) as f32 * self.spacing,
        ]
    }
    fn new(core: &Grid, raster: &Raster) -> Result<Self> {
        let mut grid = Self {
            spacing: core.size / BLOCK as f32,
            samples: Vec::with_capacity(COLS * ROWS),
        };
        for j in 0..ROWS {
            for i in 0..COLS {
                let [x, z] = grid.position(i, j);
                let gap = x.abs().max(z.abs()) - core.size * 0.5;
                let [mx, my] = grid.map(x, z);
                let remote = raster.height(mx, my);
                let [h, _] =
                    rules::survey_join::evaluate([gap.into(), core.at(x, z).into(), remote.into()]);
                ensure!(h.is_finite(), "Missing ground at {mx},{my}");
                grid.samples.push((h * 1000.).round() as f32 * 0.001);
            }
        }
        Ok(grid)
    }
    pub(super) fn at(&self, x: f32, z: f32) -> f32 {
        let x = (x / self.spacing - LEFT as f32).clamp(0., (COLS - 1) as f32);
        let z = (z / self.spacing - TOP as f32).clamp(0., (ROWS - 1) as f32);
        let (i, j) = ((x as usize).min(COLS - 2), (z as usize).min(ROWS - 2));
        let (u, v) = (x - i as f32, z - j as f32);
        let k = i + j * COLS;
        self.samples[k] * (1. - u.max(v))
            + self.samples[k + COLS + 1] * u.min(v)
            + self.samples[k + if u >= v { 1 } else { COLS }] * (u - v).abs()
    }
    pub(super) fn lower(&mut self, x: f32, z: f32, level: f32) {
        let i = (x / self.spacing - LEFT as f32)
            .round()
            .clamp(0., (COLS - 1) as f32) as usize;
        let j = (z / self.spacing - TOP as f32)
            .round()
            .clamp(0., (ROWS - 1) as f32) as usize;
        let [px, pz] = self.position(i, j);
        if px.abs().max(pz.abs()) <= self.spacing * (BLOCK / 2) as f32 {
            return;
        }
        let sample = &mut self.samples[i + j * COLS];
        *sample = sample.min(level);
    }
    fn cover(&self, raster: &Raster, x: f32, z: f32) -> u8 {
        let [mx, my] = self.map(x, z);
        let mut sum = [0.; 3];
        let mut evidence = [0.; 11];
        for (i, r) in [0., 2.5, 6.].into_iter().enumerate() {
            for (a, b) in [(-r, -r), (r, -r), (-r, r), (r, r)] {
                let rgb = raster.rgb(mx + a, my + b);
                let [lawn, light, weight] = rules::ground_cover::evaluate(rgb.map(f64::from));
                sum[0] += lawn * weight;
                sum[1] += light * weight;
                sum[2] += weight;
            }
            let n = (4 * (i + 1)) as f64;
            evidence[i * 3..i * 3 + 3].copy_from_slice(&sum.map(|v| v / n));
        }
        rules::ground_context::evaluate(evidence)[0] as u8
    }
    fn patch(&self, raster: &Raster, i: usize, j: usize) -> Patch {
        let [west, south] = self.position(i, j);
        let step = self.spacing;
        let heights = (j..=j + CELLS)
            .flat_map(|row| {
                let k = row * COLS + i;
                self.samples[k..=k + CELLS]
                    .iter()
                    .map(|h| (h * 1000.).round() as i32)
            })
            .collect();
        let mut cover = Vec::with_capacity((COVER + 1).pow(2));
        for b in 0..=COVER {
            for a in 0..=COVER {
                let x = ((LEFT + i as i32) * 4 + a as i32) as f32 * step / 4.;
                let z = ((TOP + j as i32) * 4 + b as i32) as f32 * step / 4.;
                cover.push(self.cover(raster, x, z));
            }
        }
        Patch {
            west,
            south,
            step,
            heights,
            cover,
        }
    }
    fn tiles(&self, raster: &Raster, out: &Path) -> Result<Vec<Value>> {
        let mut tiles = vec![];
        for j in (0..ROWS - 1).step_by(CELLS) {
            for i in (0..COLS - 1).step_by(CELLS) {
                let [x, z] = self.position(i + CELLS / 2, j + CELLS / 2);
                if x.abs().max(z.abs()) < self.spacing * (BLOCK / 2) as f32 {
                    continue;
                }
                let patch = self.patch(raster, i, j);
                let id = format!(
                    "district-ground-{}-{}",
                    (LEFT + i as i32) / CELLS as i32,
                    (TOP + j as i32) / CELLS as i32
                );
                let [x1, z1] = self.position(i + CELLS, j + CELLS);
                let mut tile = corridor::recipe(out, &id, &patch, |near| patch.generate(near))?;
                tile["ground"] = json!(true);
                tile["minX"] = json!(patch.west);
                tile["minZ"] = json!(patch.south);
                tile["maxX"] = json!(x1);
                tile["maxZ"] = json!(z1);
                tile["minY"] = json!(*patch.heights.iter().min().unwrap() as f32 / 1000.);
                tile["maxY"] = json!(*patch.heights.iter().max().unwrap() as f32 / 1000.);
                tiles.push(tile);
            }
        }
        Ok(tiles)
    }
}

pub(super) fn sample() -> Site {
    let [w, s, e, n] = TAPAWINGO.bounds;
    Site {
        bounds: [w - 3. * (e - w), s - (n - s), e, n],
        ..TAPAWINGO
    }
}

pub(super) fn export(
    region: &Region,
    core: &Grid,
    cache: &Path,
    out: &Path,
    weights: &Path,
    records: &mut Vec<[f32; 5]>,
) -> Result<Heights> {
    let site = sample();
    let raster = Raster::load(cache, site.bounds)?;
    let mut grid = Heights::new(core, &raster)?;
    let network = roads::network(&site, cache, Some(&cache.join("map.geo.json")))?;
    let mut stems = canopy::infer(&grid, &raster);
    super::river::extend(&mut grid, cache, &mut stems, &out.join("river.glb"))?;
    streets::extend(&grid, region, network, out, &mut stems)?;
    aeroway::export(
        &cache.join("aeroways.geojson"),
        &out.join("aeroways.glb"),
        &grid,
        &mut stems,
    )?;
    let imagery = raster.photo();
    horizon::extend(&grid, &imagery, &out.join("horizon.glb"))?;
    let tiles = grid.tiles(&raster, out)?;
    corridor::export(&grid, out, weights, cache, imagery, tiles, &mut stems)?;
    records.extend(stems);
    fs::write(
        out.join("extent.bin"),
        grid.samples
            .iter()
            .flat_map(|h| h.to_le_bytes())
            .collect::<Vec<_>>(),
    )?;
    Ok(grid)
}

pub(super) fn read(root: &Path) -> Result<Vec<f32>> {
    let file = root.join("extent.bin");
    if !file.try_exists()? {
        return Ok(vec![]);
    }
    let bytes = fs::read(file).context("Reading regional elevations")?;
    ensure!(
        bytes.len() == 4 * COLS * ROWS,
        "Wrong regional lattice size"
    );
    let samples: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .map(|b| f32::from_le_bytes(*b))
        .collect();
    ensure!(
        samples.iter().all(|h| h.is_finite()),
        "Nonfinite regional ground"
    );
    Ok(samples)
}

pub(super) fn airfield(size: f32, samples: Vec<f32>) -> [f32; 3] {
    let grid = Heights {
        spacing: size / BLOCK as f32,
        samples,
    };
    let [mx, my] = crate::sites::lafayette([-957.30255, 116.91811]);
    let [east, north] = TAPAWINGO.local(mx, my);
    [east, north, grid.at(east, -north) + 4.]
}
