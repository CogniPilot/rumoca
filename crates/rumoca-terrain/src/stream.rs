//! One addressable patch. Adjacent requests sample the same Mercator pixel
//! lattice independently of the viewer, the flight path and request order.
mod inland;
use crate::{preview::landscape, terrain::Dem};
use anyhow::{Result, ensure};
use serde::Deserialize;
use std::{
    fs,
    path::{Path, PathBuf},
};

const SIDE: usize = 65;

#[derive(clap::Args)]
pub(crate) struct Cell {
    #[arg(long)]
    cache: PathBuf,
    #[arg(long, allow_negative_numbers = true)]
    latitude: f64,
    #[arg(long, allow_negative_numbers = true)]
    longitude: f64,
    #[arg(long, allow_negative_numbers = true)]
    west: i32,
    #[arg(long, allow_negative_numbers = true)]
    south: i32,
    #[arg(long)]
    span: u32,
    #[arg(long)]
    departures: Option<PathBuf>,
    #[arg(long, allow_negative_numbers = true)]
    elevation: Option<f32>,
    /// Row-major sea mask on the same lattice as the emitted ground samples.
    #[arg(long)]
    water: Option<PathBuf>,
    /// Inland water polygons in the departure chart (east, south).
    #[arg(long)]
    inland: Option<PathBuf>,
    #[arg(long)]
    output: PathBuf,
}

fn water_mask(path: Option<&Path>) -> Result<Vec<u8>> {
    let Some(path) = path else {
        return Ok(vec![0; SIDE * SIDE]);
    };
    let bytes = fs::read(path)?;
    ensure!(
        bytes.len() == SIDE * SIDE && bytes.iter().all(|&class| class <= 2),
        "Invalid shoreline mask"
    );
    Ok(bytes)
}

fn grade(raw: f32, margin: f64, level: f32, coast: u8, step: f64) -> f32 {
    let [height] = crate::rules::landscape_grade::evaluate([
        raw.into(),
        margin.min(10000.),
        level.into(),
        coast.into(),
        step,
    ]);
    if height == f64::from(level) {
        level
    } else {
        (height * 100.).round() as f32 / 100.
    }
}

#[derive(Deserialize)]
struct Runway {
    east: f64,
    north: f64,
    length: f64,
    width: f64,
    heading: f64,
    elevation: Option<f32>,
}
impl Runway {
    fn margin(&self, x: f64, y: f64) -> f64 {
        let (s, c) = self.heading.to_radians().sin_cos();
        let (dx, dy) = (x - self.east, y - self.north);
        let station = dx * s + dy * c;
        let side = (dx * c - dy * s).abs() - 0.5 * self.width;
        side.max(0.)
            .hypot((-station).max(station - self.length).max(0.))
    }
}

fn nearest_runway(strips: &[Runway], east: f64, north: f64, datum: f32) -> (f64, f32) {
    strips.iter().fold((f64::INFINITY, datum), |best, strip| {
        let margin = strip.margin(east, north);
        if margin < best.0 {
            (margin, strip.elevation.unwrap_or(datum))
        } else {
            best
        }
    })
}

impl Cell {
    pub(crate) fn write(self) -> Result<()> {
        ensure!(
            self.span.is_power_of_two() && (256..=32768).contains(&self.span),
            "Invalid cell width"
        );
        let mid = f64::from(self.span) * 0.5;
        let lat0 = self.latitude.to_radians();
        let scale = 6378137. * lat0.cos();
        let x = f64::from(self.west) + mid;
        let z = f64::from(self.south) + mid;
        let lat = (lat0.tan().asinh() - z / scale).sinh().atan();
        let lon = self.longitude + (x / scale).to_degrees();
        let ratio = lat.cos() / lat0.cos();
        let dem = Dem::read(
            &self.cache,
            lat.to_degrees(),
            (lon + 180.).rem_euclid(360.) - 180.,
            11,
            mid * ratio + 1.,
        )?;
        let strips: Vec<Runway> = if let Some(path) = self.departures {
            serde_json::from_slice(&fs::read(path)?)?
        } else {
            vec![]
        };
        let water = water_mask(self.water.as_deref())?;
        let step = f64::from(self.span) / (SIDE - 1) as f64;
        let level = self.elevation.unwrap_or_default();
        let mut heights = Vec::with_capacity(SIDE * SIDE);
        for j in 0..SIDE {
            for i in 0..SIDE {
                let (u, v) = (i as f64 * step - mid, j as f64 * step - mid);
                let raw = dem.at((u * ratio) as f32, (-v * ratio) as f32);
                let (margin, field) = nearest_runway(&strips, x + u, -z - v, level);
                heights.push(grade(raw, margin, field, water[j * SIDE + i], step));
            }
        }
        let west = self.west as f32;
        let south = self.south as f32;
        let timberline = (4900. - (lat.to_degrees().abs() as f32 - 20.).max(0.) * 73.).max(0.);
        let patch = landscape::patch(west, south, step as f32, &heights, timberline)?;
        let patch = if let Some(path) = self.inland {
            inland::append(
                patch,
                &fs::read(path)?,
                &crate::geodata::Raster {
                    west: west.into(),
                    south: south.into(),
                    side: SIDE,
                    step,
                    heights: heights.clone(),
                },
            )?
        } else {
            patch
        };
        let raster = serde_json::json!({"west":west,"south":south,"step":step,"heights":heights,"side":SIDE});
        fs::write(
            self.output.with_extension("json"),
            serde_json::to_vec(&raster)?,
        )?;
        fs::write(self.output, patch)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn mapped_coast_overrides_noisy_elevation_and_keeps_the_runway_flat() {
        for margin in [100., 150., 210., 295., 480.] {
            assert!(grade(3., margin, 4., 2, 64.) < -1.);
            assert!(grade(-3., margin, 4., 1, 64.) >= 1.5);
        }
        let level = 3.9624;
        for class in 0..=2 {
            assert_eq!(grade(-8., 90., level, class, 64.), level);
        }
        assert_eq!(grade(-30., 1000., level, 2, 64.), -30.);
        assert_eq!(grade(1523., 1000., level, 1, 64.), 1523.);
        assert!(grade(0., 1000., level, 0, 64.) < 0.);
    }

    #[test]
    fn rejects_misaligned_or_corrupt_coast_masks() -> Result<()> {
        let file = tempfile::NamedTempFile::new()?;
        assert!(water_mask(Some(file.path())).is_err());
        fs::write(file.path(), vec![3; SIDE * SIDE])?;
        assert!(water_mask(Some(file.path())).is_err());
        Ok(())
    }

    #[test]
    fn sea_level_cell_renders_the_same_shore_as_its_collision_grid() -> Result<()> {
        // Centre on a synthetic zero-elevation Terrarium tile.
        let root = tempfile::tempdir()?;
        let cache = root.path().join("terrarium");
        fs::create_dir(&cache)?;
        image::RgbImage::from_pixel(256, 256, image::Rgb([128, 0, 0]))
            .save(cache.join("11-1024-1024.png"))?;
        let mask = root.path().join("water");
        let coast: Vec<_> = (0..SIDE * SIDE)
            .map(|p| if p % SIDE < SIDE / 2 { 1 } else { 2 })
            .collect();
        fs::write(&mask, &coast)?;
        let output = root.path().join("ground.glb");
        Cell {
            cache: root.path().to_path_buf(),
            latitude: -(std::f64::consts::PI / 2048.).sinh().atan().to_degrees(),
            longitude: 180. / 2048.,
            west: -128,
            south: -128,
            span: 256,
            departures: None,
            elevation: None,
            water: Some(mask),
            inland: None,
            output: output.clone(),
        }
        .write()?;
        let raster: serde_json::Value =
            serde_json::from_slice(&fs::read(output.with_extension("json"))?)?;
        let (doc, data) = crate::preview::glb::decode(&fs::read(output)?)?;
        let id = doc["meshes"][0]["primitives"][0]["attributes"]["POSITION"]
            .as_u64()
            .unwrap();
        let a = &doc["accessors"][id as usize];
        let v = &doc["bufferViews"][a["bufferView"].as_u64().unwrap() as usize];
        let top = v["byteOffset"].as_u64().unwrap_or(0) + a["byteOffset"].as_u64().unwrap_or(0);
        let stride = v["byteStride"].as_u64().unwrap() as usize;
        for (i, class) in coast.iter().enumerate() {
            let start = top as usize + i * stride + 4;
            let y = f32::from_le_bytes(data[start..start + 4].try_into()?);
            assert_eq!(f64::from(y), raster["heights"][i].as_f64().unwrap());
            assert_eq!(y < 0., *class == 2);
        }
        Ok(())
    }

    #[test]
    fn adjacent_airports_keep_their_own_elevations() -> Result<()> {
        let strips: Vec<Runway> = serde_json::from_str(
            r#"[
          {"east":0,"north":0,"heading":0,"length":1200,"width":30},
          {"east":800,"north":0,"heading":0,"length":1200,"width":30,"elevation":215.75}
        ]"#,
        )?;
        assert_eq!(nearest_runway(&strips, 0., 400., 50.), (0., 50.));
        assert_eq!(nearest_runway(&strips, 800., 400., 50.), (0., 215.75));
        assert_eq!(nearest_runway(&[], 0., 0., 50.), (f64::INFINITY, 50.));
        Ok(())
    }

    #[test]
    fn margin_includes_width_and_caps() {
        let strip = Runway {
            east: 500.,
            north: 20.,
            length: 2200.,
            width: 40.,
            heading: 90.,
            elevation: None,
        };
        assert!(strip.margin(2000., 21.) < 1e-8);
        assert!((strip.margin(2000., 60.) - 20.).abs() < 1e-8);
        assert!((strip.margin(2800., 20.) - 100.).abs() < 1e-8);
    }
}
