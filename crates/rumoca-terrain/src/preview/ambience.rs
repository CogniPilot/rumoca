//! Sample a survey or a streamed page once into the same north-up sound map.
mod page;
use super::{
    Region, streets,
    surface::{EXTENT, Grid, STEP},
};
use anyhow::Result;
use glam::Vec2;
pub(crate) use page::Options;
use serde::Deserialize;
use serde_json::{Value, json};
use std::{fs, path::Path};

const SIDE: usize = 33;

#[derive(Deserialize)]
struct Footprint {
    outline: Vec<[f32; 2]>,
    height: f64,
}

struct Building {
    centre: Vec2,
    area: f64,
    height: f64,
}

struct Street {
    a: Vec2,
    b: Vec2,
    setback: f32,
}

impl Footprint {
    fn building(self) -> Option<Building> {
        let points: Vec<_> = self
            .outline
            .into_iter()
            .map(|[e, n]| Vec2::new(e, -n))
            .collect();
        let origin = *points.first()?;
        let centre = points.iter().copied().sum::<Vec2>() / points.len() as f32;
        let area = points
            .array_windows()
            .map(|&[p, q]| f64::from((p - origin).perp_dot(q - origin)))
            .sum::<f64>()
            .abs()
            / 2.;
        Some(Building {
            centre,
            area,
            height: self.height,
        })
    }
}

fn urbanity(p: Vec2, houses: &[Building], roads: &[Street]) -> f64 {
    let built = houses
        .iter()
        .map(|b| {
            let d = p.distance(b.centre);
            if d > 150. + b.area.sqrt() as f32 {
                return 0.;
            }
            crate::rules::built_area::evaluate([b.area, b.height, d.into()])[0]
        })
        .sum();
    let nearest = roads
        .iter()
        .map(|&Street { a, b, setback }| {
            let axis = b - a;
            let t = ((p - a).dot(axis) / axis.length_squared()).clamp(0., 1.);
            p.distance(a + t * axis) + setback
        })
        .fold(f32::MAX, f32::min);
    crate::rules::urbanity::evaluate([built, nearest.into()])[0]
}

pub(super) fn export(region: &Region, dir: &Path, grid: &Grid, path: &Path) -> Result<()> {
    let records: Vec<Footprint> = serde_json::from_slice(&fs::read(dir.join(&region.footprints))?)?;
    let houses: Vec<_> = records
        .into_iter()
        .filter_map(Footprint::building)
        .collect();
    let mut roads = streets::centerlines(region, dir, true)?;
    roads.extend(streets::centerlines(region, dir, false)?);
    let roads: Vec<_> = roads
        .into_iter()
        .filter(|&(_, _, width)| width >= 5.)
        .map(|(a, b, _)| Street { a, b, setback: 0. })
        .collect();
    let map = samples(grid, &houses, &roads);
    Ok(fs::write(path, serde_json::to_vec(&map)?)?)
}

/// Terrain-only surveys have no building or traffic evidence.
pub(super) fn landscape(grid: &Grid) -> Value {
    samples(grid, &[], &[])
}

fn samples(grid: &Grid, houses: &[Building], roads: &[Street]) -> Value {
    let mut ground = Vec::with_capacity(SIDE * SIDE);
    let mut urban = Vec::with_capacity(SIDE * SIDE);
    for j in 0..SIDE {
        for i in 0..SIDE {
            let [x, z] = [i, j].map(|k| k * EXTENT / (SIDE - 1));
            ground.push(grid.z[z * STEP + x]);
            let p = Vec2::new(x as f32, z as f32) / EXTENT as f32 - Vec2::splat(0.5);
            urban.push((urbanity(p * grid.size, houses, roads) * 1000.).round() / 1000.);
        }
    }
    layers(grid.size, ground, urban)
}

fn layers(width: f32, ground: Vec<f32>, urban: Vec<f64>) -> Value {
    let clip = |id: &str| format!("modelica://RumPakStd/Resources/Audio/Effects/{id}.opus");
    json!({"width":width,"side":SIDE,"ground":ground,"urban":urban,
        "outdoor":clip("outdoor-ambiance"),"city":clip("city-outside"),
        "wind":clip("wind-whoosh"),"gale":clip("wind1"),"crickets":clip("crickets")})
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn landscape_preserves_north_up_heights_and_uses_no_urban_cover() {
        let mut grid = Grid {
            size: 4096.,
            z: vec![2890.; STEP * STEP],
        };
        grid.z[EXTENT] = 3000.;
        grid.z[EXTENT * STEP] = -2.;
        grid.z[EXTENT / 2 * STEP + EXTENT / 2] = 3125.;
        let map = landscape(&grid);
        assert_eq!(map["width"], grid.size as f64);
        let ground = map["ground"].as_array().unwrap();
        assert_eq!(ground.len(), SIDE * SIDE);
        assert_eq!(ground[SIDE - 1], 3000.);
        assert_eq!(ground[SIDE * (SIDE - 1)], -2.);
        assert_eq!(ground[SIDE * SIDE / 2], 3125.);
        assert_eq!(map["urban"], json!(vec![0.; SIDE * SIDE]));
    }

    #[test]
    fn density_follows_the_block() {
        let p = Vec2::ZERO;
        let road = [Street {
            a: Vec2::NEG_X,
            b: Vec2::X,
            setback: 0.,
        }];
        let houses = [Building {
            centre: p,
            area: 5100.,
            height: 15.,
        }];
        assert_eq!(urbanity(p, &[], &[]), 0.);
        assert!(urbanity(p, &[], &road) > 0.5);
        assert!(urbanity(p, &houses, &[]) > 0.9);
        assert_eq!(urbanity(Vec2::Y * 350., &houses, &road), 0.);
    }
}
