//! Origin and terrain samples shared by building and road pages.
use anyhow::{Result, ensure};
use serde::Deserialize;
use std::collections::BTreeMap;

#[derive(Clone, Copy)]
pub(crate) struct Chart {
    pub(crate) origin: [f64; 2],
    pub(crate) scale: f64,
}

impl Chart {
    pub(crate) fn new(lat: f64, lon: f64) -> Self {
        Self {
            origin: [lon.to_radians(), lat.to_radians().tan().asinh()],
            scale: 6378137. * lat.to_radians().cos(),
        }
    }
    pub(crate) fn local(&self, p: &Point) -> [f64; 2] {
        [
            (p.lon.to_radians() - self.origin[0]) * self.scale,
            (p.lat.to_radians().tan().asinh() - self.origin[1]) * self.scale,
        ]
    }
}

#[derive(Deserialize)]
pub(crate) struct Map {
    pub(crate) elements: Vec<Way>,
}
#[derive(Deserialize)]
pub(crate) struct Way {
    pub(crate) id: u64,
    #[cfg(terrain_survey)]
    #[serde(default, rename = "type")]
    pub(crate) kind: String,
    #[serde(default)]
    pub(crate) tags: BTreeMap<String, String>,
    #[serde(default)]
    pub(crate) geometry: Vec<Point>,
    pub(crate) abutments: Option<[Raster; 2]>,
    #[cfg(terrain_survey)]
    pub(crate) lat: Option<f64>,
    #[cfg(terrain_survey)]
    pub(crate) lon: Option<f64>,
}
#[derive(Clone, Copy, Deserialize)]
pub(crate) struct Point {
    pub(crate) lat: f64,
    pub(crate) lon: f64,
}

#[derive(Deserialize, serde::Serialize)]
pub(crate) struct Raster {
    pub(crate) west: f64,
    pub(crate) south: f64,
    pub(crate) step: f64,
    pub(crate) side: usize,
    pub(crate) heights: Vec<f32>,
}

impl Raster {
    pub(crate) fn check(&self) -> Result<()> {
        ensure!(
            self.step > 0.
                && self.side >= 2
                && self.side.checked_mul(self.side) == Some(self.heights.len())
                && self.heights.iter().all(|h| h.is_finite()),
            "Invalid elevation grid"
        );
        Ok(())
    }

    pub(crate) fn sample(&self, east: f64, south: f64) -> f32 {
        let limit = (self.side - 1) as f64;
        let x = ((east - self.west) / self.step).clamp(0., limit);
        let y = ((south - self.south) / self.step).clamp(0., limit);
        let col = (x as usize).min(self.side - 2);
        let row = (y as usize).min(self.side - 2);
        let i = row * self.side + col;
        let (dx, dy) = (x - col as f64, y - row as f64);
        let at = |offset: usize| f64::from(self.heights[offset]);
        let other = i + if dx >= dy { 1 } else { self.side };
        (at(i) * (1. - dx.max(dy))
            + at(i + self.side + 1) * dx.min(dy)
            + at(other) * (dx - dy).abs()) as f32
    }
}
