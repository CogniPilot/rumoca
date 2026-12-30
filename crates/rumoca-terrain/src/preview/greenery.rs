//! Rasterize mapped land use once, then sample the Modelica planting rule on
//! a world lattice. Only instance rows and uninterrupted lawn runs travel.
use crate::{
    geodata::{Chart, Map, Raster},
    rules, streets,
};
use anyhow::{Result, ensure};
use serde::Deserialize;
use serde_json::{Value, json};
use std::io::{self, Write};

const SIDE: usize = 256;
const BLOCKED: u8 = 6;
type Point = [f64; 2];
type Path = (u8, u8, f64, Vec<Point>);

#[derive(Deserialize)]
struct Input {
    latitude: f64,
    grid: Raster,
    paths: Vec<Path>,
    streets: Option<Map>,
    canopy: Option<Vec<u8>>,
    #[serde(default)]
    longitude: f64,
}

struct Mask {
    step: f64,
    labels: Vec<u8>,
    clearance: Vec<bool>,
}

impl Mask {
    fn new(span: f64) -> Self {
        Self {
            step: span / SIDE as f64,
            labels: vec![0; SIDE * SIDE],
            clearance: vec![false; SIDE * SIDE],
        }
    }

    fn fill(&mut self, points: &[Point], label: u8) {
        let mut rows = vec![Vec::new(); SIDE];
        for pair in points.windows(2) {
            let [x, y] = pair[0];
            let [u, v] = pair[1];
            let start = (y.min(v) / self.step - 0.5).ceil() as usize;
            let end = (y.max(v) / self.step - 0.5).ceil() as usize;
            for (j, row) in rows.iter_mut().enumerate().take(end).skip(start) {
                let t = ((j as f64 + 0.5) * self.step - y) / (v - y);
                row.push(((x + t * (u - x)) / self.step - 0.5).ceil() as usize);
            }
        }
        for (j, row) in rows.iter_mut().enumerate() {
            row.sort_unstable();
            for span in row.chunks_exact(2) {
                let line = &mut self.labels[j * SIDE..(j + 1) * SIDE];
                for cell in &mut line[span[0].min(SIDE)..span[1].min(SIDE)] {
                    *cell = label.max(*cell);
                }
            }
        }
    }

    fn exclude(&mut self, [x, y]: Point, [u, v]: Point, buffer: f64, edge: f64) {
        let (dx, dy) = (u - x, v - y);
        let length2 = (dx * dx + dy * dy).max(1e-9);
        let bounds = |a: f64, b: f64| {
            ((a.min(b) - buffer) / self.step) as usize
                ..(((a.max(b) + buffer) / self.step).ceil() as usize).min(SIDE)
        };
        for j in bounds(y, v) {
            for i in bounds(x, u) {
                let a = (i as f64 + 0.5) * self.step - x;
                let b = (j as f64 + 0.5) * self.step - y;
                let f = ((a * dx + b * dy) / length2).clamp(0., 1.);
                let distance = (a - f * dx).hypot(b - f * dy);
                let k = j * SIDE + i;
                if distance <= buffer {
                    self.clearance[k] = true;
                }
                if distance <= edge {
                    self.labels[k] = BLOCKED;
                }
            }
        }
    }

    fn add(&mut self, (label, role, width, points): Path) -> Result<()> {
        ensure!(
            label <= BLOCKED && role <= 7 && (0.0..=1000.).contains(&width),
            "Invalid mapped vegetation class"
        );
        if label > 0 && points.first() == points.last() {
            self.fill(&points, label);
        }
        if role > 0 {
            let [buffer, edge] = rules::tree_margin::evaluate([role.into(), width]);
            for pair in points.windows(2) {
                self.exclude(pair[0], pair[1], buffer, edge);
            }
        }
        Ok(())
    }

    fn boundary(&self, i: usize, j: usize) -> f64 {
        let key = j * SIDE + i;
        let mut best = usize::MAX;
        for v in j.saturating_sub(4)..(j + 5).min(SIDE) {
            for u in i.saturating_sub(4)..(i + 5).min(SIDE) {
                let k = v * SIDE + u;
                if self.clearance[k] || self.labels[k] != self.labels[key] {
                    best = best.min(i.abs_diff(u).pow(2) + j.abs_diff(v).pow(2));
                }
            }
        }
        (best as f64).sqrt() * self.step
    }
}

struct Seed(u32);
impl Seed {
    fn new(x: i32, z: i32) -> Self {
        Self((x as u32).wrapping_mul(0x8da6_b343) ^ (z as u32).wrapping_mul(0xd816_3841))
    }
    fn draw(&mut self) -> f64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9);
        let mut n = self.0;
        n = (n ^ (n >> 16)).wrapping_mul(0x7feb_352d);
        n = (n ^ (n >> 15)).wrapping_mul(0x846c_a68b);
        f64::from(n ^ (n >> 16)) / 4294967296.
    }
}

// OpenHouse.Tree scales its sections linearly in radius and height. Send
// that normalized profile once rather than four copies of each root.
fn envelope() -> Vec<[f64; 3]> {
    let section = |i| rules::tree_solid::evaluate([1., 1., i]);
    (1..=section(1.)[0] as usize)
        .map(|i| {
            let [_, z, r, h] = section(i as f64);
            [z, r, h]
        })
        .collect()
}

// One randomly selected quadrant per stand cell avoids rows of equally
// spaced crowns while leaving a gap between neighbouring stems.
fn candidate(grid: &Raster, step: f64, i: usize, j: usize) -> bool {
    let x = grid.west + (i / 4 * 4) as f64 * step;
    let z = grid.south + (j / 4 * 4) as f64 * step;
    let choice = (Seed::new(x as i32, z as i32).draw() * 4.) as usize;
    i % 4 / 2 + j % 4 == choice
}

fn page(input: Input) -> Result<Value> {
    let Input {
        latitude,
        grid,
        paths,
        streets,
        canopy,
        longitude,
    } = input;
    grid.check()?;
    ensure!(
        canopy.as_ref().is_none_or(|v| v.len() == SIDE * SIDE),
        "Invalid canopy dimensions"
    );
    let span = grid.step * (grid.side - 1) as f64;
    ensure!(
        (256.0..=4096.).contains(&span) && latitude.abs() < 86.,
        "Invalid vegetation page bounds"
    );
    let mut mask = Mask::new(span);
    for path in paths {
        mask.add(path)?;
    }
    if let Some(map) = streets {
        let chart = Chart::new(latitude, longitude);
        let roads = streets::page::sorted_spans(&map, chart, &grid)?;
        streets::amenities::Survey::read(&map, chart, &roads)?.clearings(|points| {
            let local: Vec<_> = points
                .iter()
                .map(|p| [f64::from(p.x) - grid.west, -f64::from(p.y) - grid.south])
                .collect();
            mask.fill(&local, BLOCKED);
        });
    }
    let mut lawn = Vec::new();
    let mut trees: Vec<[i32; 8]> = Vec::new();
    let step = mask.step;
    for j in 0..SIDE {
        let mut start = None;
        for i in 0..SIDE {
            let east = grid.west + i as f64 * step;
            let south = grid.south + j as f64 * step;
            let key = j * SIDE + i;
            let label = mask.labels[key];
            if label == BLOCKED || (label == 0 && canopy.is_none()) {
                if let Some(first) = start.take() {
                    lawn.push([j, first, i]);
                }
                continue;
            }
            let mut rng = Seed::new(east as i32, south as i32);
            let u = 0.35 + 1.30 * rng.draw();
            let v = 0.35 + 1.30 * rng.draw();
            let x = east + step * u;
            let z = south + step * v;
            let stem = (i + u as usize, j + v as usize);
            let plant = i % 2 == 0 && j % 2 == 0;
            let boundary = if plant && label == 3 {
                mask.boundary(stem.0, stem.1)
            } else {
                f64::MAX
            };
            let base = f64::from(grid.sample(x, z));
            let h = grid.sample(east, south);
            let dx = grid.sample(east + step * 2., south) - h;
            let dz = grid.sample(east, south + step * 2.) - h;
            let grade = f64::from(dx.hypot(dz)) / (2. * step);
            let at = stem.1 * SIDE + stem.0;
            let observation = canopy.as_ref().and_then(|v| v.get(at)).copied();
            let [grass, accept, shape, height, radius] = rules::tree_planting::evaluate([
                label.into(),
                f64::from(plant && candidate(&grid, step, i, j)),
                boundary,
                latitude,
                base,
                grade,
                rng.draw(),
                rng.draw(),
                rng.draw(),
                rng.draw(),
                observation.filter(|h| *h != u8::MAX).map_or(-1., f64::from),
            ]);
            if grass > 0. {
                start.get_or_insert(i);
            } else if let Some(first) = start.take() {
                lawn.push([j, first, i]);
            }
            // The crown clearance is already part of the rasterized margin.
            // Test the actual jittered stem rather than rejecting all four
            // possible cells when one corner touches a path.
            if plant && accept > 0. && !mask.clearance[at] && mask.labels[at] == label {
                trees.push(
                    [
                        x * 100.,
                        base * 100.,
                        z * 100.,
                        radius * 100.,
                        height * 100.,
                        shape,
                        rng.draw() * 255.,
                        rng.draw() * 255.,
                    ]
                    .map(|v| v.round() as i32),
                );
            }
        }
        if let Some(first) = start {
            lawn.push([j, first, SIDE]);
        }
    }
    Ok(json!({"trees":trees,"lawn":lawn,"side":SIDE,"envelope":envelope(),"grid":grid}))
}

pub(crate) fn write(templates: bool) -> Result<()> {
    if templates {
        io::stdout().lock().write_all(&super::trees::templates()?)?;
    } else {
        let input = serde_json::from_reader(io::stdin().lock())?;
        serde_json::to_writer(io::stdout().lock(), &page(input)?)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn wood() -> Path {
        (
            4,
            0,
            0.,
            vec![[0., 0.], [0., 1024.], [1024., 1024.], [1024., 0.], [0., 0.]],
        )
    }
    fn input(paths: Vec<Path>) -> Input {
        Input {
            latitude: 44.,
            longitude: 0.,
            streets: None,
            canopy: None,
            grid: Raster {
                west: 0.,
                south: 0.,
                step: 1024.,
                side: 2,
                heights: vec![34.; 4],
            },
            paths,
        }
    }

    #[test]
    fn park_path_has_more_stems_at_its_verges_than_in_the_open_lawn() -> Result<()> {
        let mut park = wood();
        park.0 = 3;
        let path = (0, 4, 0., vec![[512., 0.], [512., 1024.]]);
        let output = page(input(vec![park, path]))?;
        let (mut beside, mut open) = (0, 0);
        for tree in output["trees"].as_array().unwrap() {
            let dx = (tree[0].as_i64().unwrap() - 51200).abs();
            assert!(dx > 400);
            beside += usize::from(dx < 1600);
            open += usize::from((3200..4400).contains(&dx));
        }
        assert!(beside > 3 * open && open > 0);
        Ok(())
    }
    #[test]
    fn order_does_not_change_the_stand_or_expose_grass_on_the_runway() -> Result<()> {
        let runway = (0, 5, 50., vec![[512., 0.], [512., 1024.]]);
        let first = page(input(vec![wood(), runway.clone()]))?;
        let other = page(input(vec![runway, wood()]))?;
        assert_eq!(first, other);
        assert!(first["trees"].as_array().unwrap().len() > 100);
        for row in first["trees"].as_array().unwrap() {
            assert_eq!(row[1], 3400);
            assert!((row[0].as_i64().unwrap() - 51200).abs() > 8000);
        }
        for row in first["lawn"].as_array().unwrap() {
            assert!(row[1].as_u64().unwrap() > 128 || row[2].as_u64().unwrap() < 128);
        }
        Ok(())
    }
}
