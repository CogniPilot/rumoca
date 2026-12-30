//! Coastal survey. Raster and OSM downloads are inputs to the same ENU
//! ground, building, water and collision exporters as the other regions.
use super::{
    surface::{self, EXTENT, Grid, STEP},
    suspension,
};
pub(super) use crate::geodata::{Chart, Map, Point, Way};
use crate::{
    geometry::{self, Building, Layer, Style},
    mesh::{Mesh, encode},
    rules,
    terrain::{self, Dem},
};
use anyhow::{Result, ensure};
use geo::{Area, Centroid, Orient, Polygon, orient::Direction};
use image::RgbImage;
use serde_json::json;
use std::{fs, path::Path};
const RADIUS: f64 = 12288.;
const ZOOM: u32 = 13;
const SIDE: u32 = 256;

impl Chart {
    fn ortho(&self, cache: &Path) -> Result<RgbImage> {
        let path = cache.join("ortho");
        fs::create_dir_all(&path)?;
        let scale = f64::from(SIDE << ZOOM) / std::f64::consts::TAU;
        let pixels = (2. * RADIUS * scale / self.scale).round() as u32;
        let pixels = pixels.next_multiple_of(8);
        let start = [self.origin[0], -self.origin[1]]
            .map(|v| ((v + std::f64::consts::PI) * scale - f64::from(pixels) / 2.).round() as u32);
        let mut photo = RgbImage::new(pixels, pixels);
        for x in start[0] / SIDE..=(start[0] + pixels - 1) / SIDE {
            for y in start[1] / SIDE..=(start[1] + pixels - 1) / SIDE {
                let file = path.join(format!("{ZOOM}-{x}-{y}.jpg"));
                let tile = ortho_tile(&file, x, y)?;
                let [i, j] = [x, y].map(|a| i64::from(a * SIDE));
                image::imageops::replace(
                    &mut photo,
                    &tile,
                    i - i64::from(start[0]),
                    j - i64::from(start[1]),
                );
            }
        }
        Ok(photo)
    }
}

fn ortho_tile(file: &Path, x: u32, y: u32) -> Result<RgbImage> {
    let cached = file.is_file();
    let bytes = if cached {
        fs::read(file)?
    } else {
        terrain::fetch(&format!(
            "https://basemap.nationalmap.gov/arcgis/rest/services/USGSImageryOnly/MapServer/tile/{ZOOM}/{y}/{x}"
        ))?
    };
    let image = image::load_from_memory(&bytes)?.into_rgb8();
    ensure!(image.dimensions() == (SIDE, SIDE), "Bad ortho tile {x} {y}");
    if !cached {
        fs::write(file, bytes)?;
    }
    Ok(image)
}

fn sea(dir: &Path) -> Result<()> {
    let mut mesh = Mesh::default();
    let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[0]}],"nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
    let mut bin = Vec::new();
    let [r, east, north, bend, shelter, red, green, blue, roughness] =
        rules::bay_water::evaluate([]).map(|x| x as f32);
    let [a, b, c, d] = [[-r, -r, 0.], [r, -r, 0.], [r, r, 0.], [-r, r, 0.]];
    for tri in [[a, b, c], [a, c, d]] {
        mesh.tri([red, green, blue], tri);
    }
    mesh.append_solid(&mut doc, &mut bin, "Tidal water");
    doc["materials"][0]["extras"]["waterFlow"] = json!([east, north, bend, shelter]);
    doc["materials"][0]["pbrMetallicRoughness"]["roughnessFactor"] = json!(roughness);
    fs::write(dir.join("river.glb"), encode(&mut doc, &bin)?)?;
    Ok(())
}

fn tower(way: Way, chart: &Chart, grid: &Grid) -> Option<Building> {
    let h = way
        .tags
        .get("height")?
        .trim_end_matches('m')
        .trim()
        .parse::<f64>()
        .ok()?;
    if !(20.0..=500.0).contains(&h) || way.geometry.len() < 4 {
        return None;
    }
    let coords = way
        .geometry
        .iter()
        .map(|p| chart.local(p))
        .collect::<Vec<_>>();
    let poly = Polygon::new(coords.into(), vec![]).orient(Direction::Default);
    let c = poly.centroid()?;
    let base = grid.at(c.x() as f32, -c.y() as f32);
    let seed = way.id.to_le_bytes();
    let (style, colors) = Style::select(
        true,
        poly.unsigned_area(),
        [h, h],
        [seed[0], seed[1]],
        [seed[2], seed[3]],
        crate::bake::labels::program(&way.tags),
    );
    Some(Building {
        outline: geometry::ring(poly.exterior()),
        holes: vec![],
        street: None,
        base: base - 3.,
        height: h as f32 + 3.,
        rise: 0.,
        colors,
        style,
        seed: way.id,
        layer: Layer::Whole,
        roof: [0.51, 0.49, 0.45],
    })
}

fn skyline(file: &Path, dir: &Path, chart: &Chart, grid: &Grid) -> Result<()> {
    let mut map: Map = serde_json::from_slice(&fs::read(file)?)?;
    map.elements.sort_by_key(|w| w.id);
    map.elements.dedup_by_key(|w| w.id);
    let mut mesh = Mesh::default();
    for b in map
        .elements
        .into_iter()
        .filter_map(|w| tower(w, chart, grid))
    {
        geometry::building(&mut mesh, &b, false);
    }
    fs::write(dir.join("skyline.glb"), mesh.glb())?;
    Ok(())
}

pub fn export(cache: &Path, destination: &Path, buildings: &Path) -> Result<()> {
    let dir = destination.join("golden-gate");
    fs::create_dir_all(&dir)?;
    let [_, _, lon, lat, _, axis] = rules::suspension_alignment::evaluate([]);
    let chart = Chart::new(lat, lon);
    let broad = Dem::read(cache, lat, lon, 11, RADIUS)?;
    let close = Dem::read(cache, lat, lon, 13, 4400.)?;
    let mut grid = Grid {
        size: 2. * RADIUS as f32,
        z: Vec::with_capacity(STEP * STEP),
    };
    let mut contact = Vec::with_capacity(STEP * STEP);
    let pos = |i: usize| grid.size * (i as f32 / EXTENT as f32 - 0.5);
    for j in 0..STEP {
        for i in 0..STEP {
            let (x, y) = (pos(i), -pos(j));
            let [bed, h] = rules::coastal_channel::evaluate([
                x.into(),
                y.into(),
                axis,
                broad.at(x, y).into(),
                close.at(x, y).into(),
            ]);
            grid.z.push(bed as f32);
            contact.push(h as f32);
        }
    }
    Grid {
        z: contact,
        size: grid.size,
    }
    .write_heights(&dir.join("ground.bin"))?;
    super::shore::write(&dir, &grid, 0.)?;
    surface::tiles(&dir, &grid, &chart.ortho(cache)?)?;
    sea(&dir)?;
    skyline(buildings, &dir, &chart, &grid)?;
    suspension::export(&dir)?;
    fs::write(dir.join("houses.json"), b"[]")?;
    fs::write(
        destination.join("sites.json"),
        serde_json::to_vec(&json!({"golden-gate":grid.size}))?,
    )?;
    Ok(())
}
