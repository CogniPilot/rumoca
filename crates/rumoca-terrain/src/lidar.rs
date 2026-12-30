//! North-up labels from Indiana's statewide QL2 COPC surveys.
//! Preserve NAVD88 for bare earth and subtract it only for height labels.

use std::{
    io,
    path::{Path, PathBuf},
    time::Duration,
};

use crate::{Grid, Site};

use anyhow::{Context, Result, ensure};
use las::{Point, PointDataBuilder, Reader, point::Classification};
use proj::Proj;

const US_FOOT: f64 = 1200.0 / 3937.0;
const MERCATOR: &str = "EPSG:3857";

#[derive(Clone)]
struct Cell {
    ground_sum: f64,
    ground_count: u32,
    surface: f32,
}

impl Cell {
    fn empty() -> Self {
        Self {
            ground_sum: 0.,
            ground_count: 0,
            surface: f32::NAN,
        }
    }

    fn add(&mut self, point: &Point) {
        // Unclassified returns include the roofs and trees in these surveys.
        if point.is_withheld || !matches!(u8::from(point.classification), 1..=6 | 8 | 10 | 11) {
            return;
        }
        let metres = point.z * US_FOOT;
        self.surface = self.surface.max(metres as f32);
        if point.classification == Classification::Ground {
            self.ground_count += 1;
            self.ground_sum += metres;
        }
    }

    fn ground(&self) -> f32 {
        (self.ground_sum / f64::from(self.ground_count)) as f32
    }
}

// The DEM needs ground observations beyond the survey boundary, particularly
// beneath large roofs. Restrict interpolation to this distance in cells.
const HALO: usize = 96;

struct Bins {
    width: usize,
    height: usize,
    bounds: [f64; 4],
    cells: Vec<Cell>,
}

impl Bins {
    fn new(site: &Site) -> Result<Self> {
        let [w, s, e, n] = site.bounds;
        let width = ((e - w) * site.scale()).ceil() as usize;
        let height = ((n - s) * site.scale()).ceil() as usize;
        ensure!(width > 0 && height > 0, "Invalid LiDAR bounds");
        let dx = (e - w) / width as f64 * HALO as f64;
        let dy = (n - s) / height as f64 * HALO as f64;
        let width = width + 2 * HALO;
        let height = height + 2 * HALO;
        Ok(Self {
            width,
            height,
            bounds: [w - dx, s - dy, e + dx, n + dy],
            cells: vec![Cell::empty(); width * height],
        })
    }

    fn index(&self, (x, y): (f64, f64)) -> Option<usize> {
        let [w, s, e, n] = self.bounds;
        let col = ((x - w) / (e - w) * self.width as f64).floor();
        let row = ((n - y) / (n - s) * self.height as f64).floor();
        if (0.0..self.width as f64).contains(&col) && (0.0..self.height as f64).contains(&row) {
            Some(row as usize * self.width + col as usize)
        } else {
            None
        }
    }

    fn read(&mut self, path: &Path, epsg: u16, to_map: &Proj, native: [f64; 4]) -> Result<()> {
        let mut reader = Reader::from_path(path)?;
        let wkt = reader
            .header()
            .get_wkt_crs_bytes()
            .context("Missing LiDAR CRS")?;
        let wkt = std::str::from_utf8(wkt)?;
        for code in [epsg, 6360] {
            ensure!(
                wkt.contains(&format!(r#"AUTHORITY["EPSG","{code}"]"#)),
                "Expected EPSG:{code}"
            );
        }
        let mut batch = PointDataBuilder::new().for_header(reader.header()).build();
        while reader.fill_points(65536, &mut batch)? != 0 {
            for point in batch.points() {
                self.add_point(&point?, to_map, native)?;
            }
        }
        Ok(())
    }

    fn add_point(&mut self, p: &Point, to_map: &Proj, [w, s, e, n]: [f64; 4]) -> Result<()> {
        if p.x < w || p.x > e || p.y < s || p.y > n {
            return Ok(());
        }
        if let Some(i) = self.index(to_map.convert((p.x, p.y))?) {
            self.cells[i].add(p);
        }
        Ok(())
    }

    fn nearest_ground(&self, i: usize, step: isize, unit: f32) -> Option<(f32, f32)> {
        for distance in 1..=(HALO as f32 / unit) as isize {
            let cell = &self.cells[i.wrapping_add_signed(step * distance)];
            if cell.ground_count != 0 {
                return Some((cell.ground(), distance as f32 * unit));
            }
        }
        None
    }

    // Inverse-distance weighting of the nearest measured ground on eight
    // rays. Never propagate an estimated value into another estimate.
    fn elevation(&self, i: usize) -> f32 {
        if self.cells[i].ground_count > 0 {
            return self.cells[i].ground();
        }
        let w = self.width as isize;
        let mut sum = 0.;
        let mut total = 0.;
        for step in [1, -1, w, -w, w + 1, -w - 1, w - 1, 1 - w] {
            let unit = if step.abs() == 1 || step.abs() == w {
                1.
            } else {
                std::f32::consts::SQRT_2
            };
            if let Some((ground, distance)) = self.nearest_ground(i, step, unit) {
                let weight = 1. / distance;
                sum += ground * weight;
                total += weight;
            }
        }
        if total > 0. { sum / total } else { f32::NAN }
    }

    fn grid(&self) -> Result<Grid> {
        let width = self.width - 2 * HALO;
        let height = self.height - 2 * HALO;
        let mut ground = Vec::with_capacity(width * height);
        let mut surface = Vec::with_capacity(width * height);
        for row in HALO..self.height - HALO {
            let start = self.width * row + HALO;
            for i in start..start + width {
                let z = self.elevation(i);
                ground.push(z);
                // No return does not imply an unobstructed patch of ground.
                let h = self.cells[i].surface - z;
                surface.push(h.clamp(0., f32::INFINITY));
            }
        }
        ensure!(surface.iter().any(|h| h.is_finite()), "No LiDAR coverage");
        Ok(Grid {
            width,
            height,
            surface,
            ground,
        })
    }
}

// Indiana GIO, CC0, https://registry.opendata.aws/in-elevation/
fn tile(cache: &Path, folder: &str, name: &str) -> Result<PathBuf> {
    let path = cache.join(name);
    if !path.is_file() {
        let url = format!(
            "https://giselevationingov.s3.amazonaws.com/copc/statewide/{folder}/ql2/{name}"
        );
        let response = ureq::get(&url).timeout(Duration::from_secs(180)).call()?;
        let length: u64 = response
            .header("Content-Length")
            .context("Missing tile size")?
            .parse()?;
        let mut tmp = tempfile::NamedTempFile::new_in(cache)?;
        let size = io::copy(&mut response.into_reader(), &mut tmp)?;
        ensure!(size == length, "Incomplete LiDAR tile {name}");
        tmp.persist(&path)?;
    }
    Ok(path)
}

// Tile names encode the southwest corner in thousands of US survey feet.
fn corners(min: f64, max: f64) -> impl Iterator<Item = i32> {
    ((min / 5000.).floor() as i32..(max / 5000.).ceil() as i32).map(|i| 5 * i)
}

pub fn load(site: &Site, cache: &Path) -> Result<Grid> {
    let (epsg, folder) = match site.year {
        2018 => (2968, "2018/SPW"),
        2016 => (6459, "2016/SPE"),
        _ => anyhow::bail!("Unsupported LiDAR survey for {}", site.name),
    };
    let cache = cache.join("lidar");
    std::fs::create_dir_all(&cache)?;
    let mut bins = Bins::new(site)?;
    let crs = format!("EPSG:{epsg}");
    let to_map = Proj::new_known_crs(&crs, MERCATOR, None)?;
    let [w, s, e, n] = bins.bounds;
    let native = Proj::new_known_crs(MERCATOR, &crs, None)?.transform_bounds(w, s, e, n, 21)?;
    for x in corners(native[0], native[2]) {
        for y in corners(native[1], native[3]) {
            let name = if site.year == 2018 {
                format!("in2018_{x:04}{y:04}_12.copc.laz")
            } else {
                format!("MC_{x:04}{y:04}.copc.laz")
            };
            let path = tile(&cache, folder, &name)?;
            bins.read(&path, epsg, &to_map, native)
                .with_context(|| name)?;
        }
    }
    bins.grid()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn point(classification: Classification, feet: f64) -> Point {
        Point {
            classification,
            z: feet,
            ..Point::default()
        }
    }

    #[test]
    fn ground_is_the_mean_of_ground_returns_and_surface_is_the_valid_peak() {
        let mut cell = Cell::empty();
        use Classification::*;
        for p in [
            point(Ground, 498.),
            point(Ground, 502.),
            point(Unclassified, 527.),
            point(Building, 525.),
            point(LowPoint, 530.),
            point(Water, 540.),
            point(BridgeDeck, 550.),
            point(HighNoise, 560.),
            Point {
                is_withheld: true,
                ..point(Ground, 570.)
            },
        ] {
            cell.add(&p);
        }
        assert!((cell.ground() - 152.4003).abs() < 0.0001);
        assert!((cell.surface - 160.6299).abs() < 0.0001);
    }

    #[test]
    fn north_up_labels_interpolate_ground_only_and_preserve_missing_observations() -> Result<()> {
        let site = Site {
            name: "sample",
            year: 2018,
            bounds: [0., 0., 2., 2.],
        };
        let mut bins = Bins::new(&site)?;
        assert!(bins.elevation(bins.index((0.5, 1.5)).unwrap()).is_nan());
        assert!(bins.grid().is_err());
        // Two flanking ground observations, one outside the requested footprint.
        for (x, y, class, feet) in [
            (-0.5, 1.5, Classification::Ground, 500.),
            (0.5, 1.5, Classification::Building, 540.),
            (1.5, 1.5, Classification::Ground, 520.),
        ] {
            let i = bins.index((x, y)).unwrap();
            bins.cells[i].add(&point(class, feet));
        }
        let grid = bins.grid()?;
        assert_eq!((grid.width, grid.height), (2, 2));
        assert!((grid.ground[0] - (510. * US_FOOT) as f32).abs() < 1e-4);
        assert!((grid.surface[0] - (30. * US_FOOT) as f32).abs() < 1e-4);
        assert_eq!(grid.surface[1], 0.);
        assert!(grid.ground[2].is_finite());
        assert!(grid.surface[2].is_nan());
        Ok(())
    }

    #[test]
    fn tile_boundaries_do_not_add_neighbors() {
        assert_eq!(corners(190000., 200000.).collect::<Vec<_>>(), [190, 195]);
        assert_eq!(
            corners(3005499., 3011200.).collect::<Vec<_>>(),
            [3005, 3010]
        );
    }
}
