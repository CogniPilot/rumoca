//! Indiana GIO orthophotos and hydro-flattened bare earth in the same
//! EPSG:3857 rectangle. Sample once across the region, including tile joins.
use crate::{
    Site,
    imagery::{self, PhotoGrid},
};
use anyhow::{Context, Result, bail, ensure};
use std::{
    fs,
    io::{Cursor, Write},
    path::Path,
};
use tiff::decoder::DecodingResult;

const YEAR: u16 = 2018;
const US_FOOT: f32 = 1200. / 3937.;

pub(super) struct Raster {
    ground: Layer<f32>,
    photo: Layer<[u8; 3]>,
}

impl Raster {
    pub(super) fn load(cache: &Path, bounds: [f64; 4]) -> Result<Self> {
        let site = Site {
            name: "region",
            year: YEAR,
            bounds,
        };
        let cache = cache.join("region");
        fs::create_dir_all(&cache)?;
        let agent = ureq::agent();
        let ground = Layer::load(&cache, &agent, &site, Source::Ground, elevation)?;
        let photo = Layer::load(&cache, &agent, &site, Source::Photo, imagery_rgb)?;
        Ok(Self { ground, photo })
    }

    pub(super) fn height(&self, x: f64, y: f64) -> f32 {
        let [u, v] = self.ground.pixel(x, y);
        let at = |a: f64, b: f64| self.ground.at(a as usize, b as usize);
        let row = |b| {
            let left = at(u, b);
            left + (at(u.ceil(), b) - left) * u.fract() as f32
        };
        let top = row(v);
        top + (row(v.ceil()) - top) * v.fract() as f32
    }

    pub(super) fn rgb(&self, x: f64, y: f64) -> [u8; 3] {
        let [u, v] = self.photo.pixel(x, y);
        self.photo.at(u.round() as usize, v.round() as usize)
    }

    pub(super) fn photo(&self) -> crate::Photo {
        let PhotoGrid { width, height, .. } = self.photo.grid;
        crate::Photo::from_raw(
            width as u32,
            height as u32,
            self.photo.data.as_flattened().to_vec(),
        )
        .expect("Validated RGB grid dimensions")
    }
}

#[derive(Clone, Copy)]
enum Source {
    Ground,
    Photo,
}

impl Source {
    fn settings(self) -> (String, Option<u16>, f64, usize) {
        // Larger DEM windows exceed the server's mosaic limit and return
        // whole strips of NoData even for HTTP 200 responses.
        match self {
            Self::Ground => ("Indiana_2016_2020_DEM".into(), None, 3., 1024),
            Self::Photo => (
                format!("Indiana_{YEAR}_Imagery"),
                Some(YEAR),
                1.,
                imagery::STEP,
            ),
        }
    }
}

type Decode<T> = fn(&[u8], PhotoGrid) -> Result<Vec<T>>;

struct Layer<T> {
    grid: PhotoGrid,
    data: Vec<T>,
}

impl<T: Default + Copy> Layer<T> {
    fn load(
        cache: &Path,
        agent: &ureq::Agent,
        site: &Site,
        source: Source,
        decode: Decode<T>,
    ) -> Result<Self> {
        let (service, year, resolution, step) = source.settings();
        let grid = PhotoGrid::at_resolution(site, resolution)?;
        let PhotoGrid {
            width,
            height,
            bounds: [w, s, e, n],
        } = grid;
        let key = format!("{service}_{w}_{s}_{e}_{n}_{width}_{height}");
        let url = format!("{}/{service}/ImageServer/exportImage", imagery::SERVICE);
        let mut data = vec![T::default(); width.checked_mul(height).context("Oversized region")?];
        for y in (0..height).step_by(step) {
            for x in (0..width).step_by(step) {
                let tile = grid.window(x, y, step);
                let path = cache.join(format!("{key}_{x}_{y}.tif"));
                let pixels = window(&path, tile, decode, || {
                    imagery::fetch(agent, &url, year, tile)
                })
                .with_context(|| format!("Reading {}", path.display()))?;
                for (j, line) in pixels.chunks_exact(tile.width).enumerate() {
                    let start = (y + j) * width + x;
                    data[start..start + tile.width].copy_from_slice(line);
                }
            }
        }
        Ok(Self { grid, data })
    }

    // The GeoTIFF tie point identifies the outer NW edge. A sample lives
    // half a pixel inside it, with row indices increasing towards the south.
    fn pixel(&self, x: f64, y: f64) -> [f64; 2] {
        let PhotoGrid {
            width,
            height,
            bounds: [w, s, e, n],
        } = self.grid;
        let offset = |t: f64, count: usize| (t * count as f64 - 0.5).clamp(0., (count - 1) as f64);
        [
            offset((x - w) / (e - w), width),
            offset((n - y) / (n - s), height),
        ]
    }

    fn at(&self, col: usize, row: usize) -> T {
        self.data[row * self.grid.width + col]
    }
}

fn window<T>(
    path: &Path,
    grid: PhotoGrid,
    decode: Decode<T>,
    fetch: impl FnOnce() -> Result<Vec<u8>>,
) -> Result<Vec<T>> {
    if path.is_file() {
        return decode(&fs::read(path)?, grid);
    }
    let bytes = fetch()?;
    let data = decode(&bytes, grid)?;
    let mut tmp =
        tempfile::NamedTempFile::new_in(path.parent().context("Missing raster directory")?)?;
    tmp.write_all(&bytes)?;
    tmp.persist(path)?;
    Ok(data)
}

fn imagery_rgb(bytes: &[u8], grid: PhotoGrid) -> Result<Vec<[u8; 3]>> {
    let rgb = imagery::decode(Cursor::new(bytes), grid, None)?;
    Ok(rgb.as_chunks::<3>().0.to_vec())
}

fn elevation(bytes: &[u8], grid: PhotoGrid) -> Result<Vec<f32>> {
    let mut tiff = imagery::geotiff(Cursor::new(bytes), grid)?;
    let DecodingResult::F32(mut values) = tiff.read_image()? else {
        bail!("Expected Indiana bare earth in floating-point US survey feet");
    };
    ensure!(values.len() == grid.width * grid.height, "Incomplete DEM");
    fill_seams(&mut values, grid.width)?;
    for z in &mut values {
        *z *= US_FOOT;
    }
    Ok(values)
}

// Some survey joins have a one-pixel NoData stripe. Interpolate only
// across observed neighbours, never extrapolate into missing coverage.
fn fill_seams(values: &mut [f32], width: usize) -> Result<()> {
    let valid = |z: f32| z.is_finite() && z != f32::MIN;
    let mut fixes = Vec::new();
    for (i, &z) in values.iter().enumerate().filter(|(_, z)| !valid(**z)) {
        let across = |step: usize| {
            let a = *values.get(i.checked_sub(step)?)?;
            let b = *values.get(i + step)?;
            (valid(a) && valid(b)).then_some((a + b) * 0.5)
        };
        let row = || {
            (i % width > 0 && i % width + 1 < width)
                .then(|| across(1))
                .flatten()
        };
        let height = across(width)
            .or_else(row)
            .with_context(|| format!("Missing DEM coverage at pixel {i} ({z})"))?;
        fixes.push((i, height));
    }
    for (i, z) in fixes {
        values[i] = z;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn regional_sampling_uses_pixel_centres_and_north_up_rows() {
        let grid = PhotoGrid {
            width: 2,
            height: 2,
            bounds: [-5., 0., -1., 6.],
        };
        let raster = Raster {
            ground: Layer {
                grid,
                data: vec![1., 2., 4., 5.],
            },
            photo: Layer {
                grid,
                data: vec![[20; 3], [40; 3], [50; 3], [80; 3]],
            },
        };
        assert_eq!(raster.height(-4., 4.5), 1.);
        assert_eq!(raster.height(-3., 3.), 3.);
        assert_eq!(raster.height(-1., 0.), 5.);
        assert_eq!(raster.rgb(-4., 0.), [50; 3]);
        assert_eq!(raster.photo().get_pixel(1, 0).0, [40; 3]);
    }

    #[test]
    fn repairs_only_seams_bounded_by_measurements() -> Result<()> {
        let mut sample = [1., 2., 3., f32::MIN, f32::MIN, f32::MIN, 3., 4., 5.];
        fill_seams(&mut sample, 3)?;
        assert_eq!(sample[3..6], [2., 3., 4.]);
        assert!(fill_seams(&mut [f32::MIN; 9], 3).is_err());
        Ok(())
    }
}
