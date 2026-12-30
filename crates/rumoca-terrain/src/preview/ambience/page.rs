//! Keep neighbouring observations outside the page. A building across a
//! boundary should influence listeners on both sides of the street.
use super::{Building, Footprint, SIDE, Street, layers, urbanity};
use crate::{
    geodata::{Chart, Map, Point, Raster, Way},
    preview::corridor::parcels::hints,
    rules,
    streets::page::road,
};
use anyhow::{Result, ensure};
use glam::Vec2;
use serde_json::Value;
use std::{fs, path::PathBuf};

#[derive(clap::Args)]
pub(crate) struct Options {
    #[arg(long, allow_negative_numbers = true)]
    latitude: f64,
    #[arg(long, allow_negative_numbers = true)]
    longitude: f64,
    /// Building and road ways include a buffer around the terrain page.
    #[arg(long)]
    buildings: PathBuf,
    #[arg(long)]
    roads: PathBuf,
    #[arg(long)]
    heights: PathBuf,
    #[arg(long)]
    output: PathBuf,
}

impl Options {
    pub(crate) fn write(self) -> Result<()> {
        ensure!(
            self.latitude.abs() < 90. && self.longitude.abs() <= 180.,
            "Invalid sound map origin"
        );
        let chart = Chart::new(self.latitude, self.longitude);
        let grid = serde_json::from_slice(&fs::read(self.heights)?)?;
        let houses = serde_json::from_slice(&fs::read(self.buildings)?)?;
        let roads = serde_json::from_slice(&fs::read(self.roads)?)?;
        let page = sample(chart, grid, houses, roads)?;
        Ok(fs::write(self.output, serde_json::to_vec(&page)?)?)
    }
}

fn house(chart: Chart, way: &Way) -> Option<Building> {
    if !way.tags.contains_key("building") || way.geometry.len() < 3 {
        return None;
    }
    let [measured, levels, rise] = hints(way);
    let [height, _] = rules::mapped_roof::evaluate([0., 0., measured, levels, rise]);
    let outline = way
        .geometry
        .iter()
        .map(|p| chart.local(p).map(|x| x as f32))
        .collect();
    Footprint { outline, height }.building()
}

fn streets(chart: Chart, ways: &[Way]) -> Vec<Street> {
    let mut streets = Vec::new();
    let local = |p: &Point| {
        let [x, y] = chart.local(p);
        Vec2::new(x as f32, -y as f32)
    };
    for (id, way) in ways.iter().enumerate() {
        let Some(road) = road(way, id) else { continue };
        let [offset] = rules::street_sound::evaluate([road.kind.profile_code(), road.width.into()]);
        for [start, end] in way.geometry.array_windows() {
            let (a, b) = (local(start), local(end));
            if a.distance_squared(b) > 0.0001 {
                streets.push(Street {
                    a,
                    b,
                    setback: offset as f32,
                });
            }
        }
    }
    streets
}

fn sample(chart: Chart, grid: Raster, buildings: Map, roads: Map) -> Result<Value> {
    grid.check()?;
    let width = grid.step * (grid.side - 1) as f64;
    let houses: Vec<_> = buildings
        .elements
        .iter()
        .filter_map(|w| house(chart, w))
        .collect();
    let roads = streets(chart, &roads.elements);
    let mut ground = Vec::with_capacity(SIDE * SIDE);
    let mut urban = Vec::with_capacity(SIDE * SIDE);
    for j in 0..SIDE {
        for i in 0..SIDE {
            let [dx, dz] = [i, j].map(|v| v as f64 * width / (SIDE - 1) as f64);
            let (x, z) = (grid.west + dx, grid.south + dz);
            ground.push(grid.sample(x, z));
            let value = urbanity(Vec2::new(x as f32, z as f32), &houses, &roads);
            urban.push((1000. * value).round() / 1000.);
        }
    }
    Ok(layers(width as f32, ground, urban))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn mapped(west: f64, highway: &str, storeys: u8) -> Result<Value> {
        let chart = Chart::new(0., 0.);
        let point = |x: f64, z: f64| json!({"lon":(x/chart.scale).to_degrees(), "lat":(-z/chart.scale).sinh().atan().to_degrees()});
        let buildings = serde_json::from_value(json!({"elements":[{
            "id":1, "tags":{"building":"yes", "building:levels":storeys.to_string()},
            "geometry":[point(1.,-40.),point(51.,-40.),point(51.,40.),point(1.,40.),point(1.,-40.)]
        }]}))?;
        let roads = serde_json::from_value(json!({"elements":[{
            "id":2, "tags":{"highway":highway},
            "geometry":[point(-512.,-512.),point(-512.,512.)]
        }]}))?;
        let grid = Raster {
            west,
            south: -512.,
            side: 2,
            step: 1024.,
            heights: vec![80., 80., 160., 160.],
        };
        sample(chart, grid, buildings, roads)
    }

    #[test]
    fn street_tags_and_storeys_distinguish_city_from_countryside() -> Result<()> {
        let main = mapped(-1024., "motorway", 8)?;
        let local = mapped(-1024., "residential", 1)?;
        let at = |map: &Value, i: usize| map["urban"][SIDE * (SIDE / 2) + i].as_f64().unwrap();
        assert!(at(&main, SIDE / 2) > 0.6 && at(&local, SIDE / 2) < 0.2);
        assert!(at(&main, SIDE - 1) > 0.9 && at(&local, SIDE - 1) < 0.2);
        assert_eq!(at(&main, 0), 0.);
        assert_eq!(main["ground"][SIDE * SIDE / 2], 120.);
        Ok(())
    }

    #[test]
    fn bordering_pages_share_the_same_ground_and_urban_observations() -> Result<()> {
        let left = mapped(-1024., "motorway", 8)?;
        let right = mapped(0., "motorway", 8)?;
        for field in ["urban", "ground"] {
            for i in 0..SIDE {
                assert_eq!(left[field][i * SIDE + SIDE - 1], right[field][i * SIDE]);
            }
        }
        Ok(())
    }
}
