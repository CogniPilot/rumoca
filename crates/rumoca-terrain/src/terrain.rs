//! USGS elevation from Mapzen's Terrarium tiles on the AWS public data registry.
//! Pixel centres are in spherical Web Mercator, returned elevations in metres.
use anyhow::{Context, Result, ensure};
use image::ImageFormat;
use std::{
    f64::consts::PI,
    fs,
    io::{Read, Write},
    path::Path,
    time::Duration,
};

const SIDE: usize = 256;
const ROOT: &str = "https://s3.amazonaws.com/elevation-tiles-prod/terrarium";
pub(crate) fn fetch(url: &str) -> Result<Vec<u8>> {
    let mut bytes = Vec::new();
    ureq::get(url)
        .set(
            "User-Agent",
            "Rumoca-Terrain/0.1 (https://github.com/Rumoca/rumoca)",
        )
        .timeout(Duration::from_secs(90))
        .call()
        .with_context(|| url.to_string())?
        .into_reader()
        .take(32 * 1024 * 1024)
        .read_to_end(&mut bytes)?;
    Ok(bytes)
}

fn tile(dir: &Path, zoom: u32, x: usize, y: usize) -> Result<Vec<f32>> {
    let file = dir.join(format!("{zoom}-{x}-{y}.png"));
    let cached = file.is_file();
    let bytes = if cached {
        fs::read(&file)?
    } else {
        fetch(&format!("{ROOT}/{zoom}/{x}/{y}.png"))?
    };
    let image = image::load_from_memory_with_format(&bytes, ImageFormat::Png)?.into_rgb8();
    ensure!(
        image.dimensions() == (SIDE as u32, SIDE as u32),
        "Invalid terrain tile {zoom}/{x}/{y}"
    );
    if !cached {
        let mut tmp = tempfile::NamedTempFile::new_in(dir)?;
        tmp.write_all(&bytes)?;
        tmp.persist(file)?;
    }
    Ok(image
        .pixels()
        .map(|p| {
            let [r, g, b] = p.0.map(f32::from);
            r * 256. + g + b / 256. - 32768.
        })
        .collect())
}

pub(crate) struct Dem {
    origin: [f64; 2],
    scale: f64,
    stride: usize,
    z: Vec<f32>,
}
impl Dem {
    pub(crate) fn read(
        cache: &Path,
        lat: f64,
        lon: f64,
        zoom: u32,
        half_extent_m: f64,
    ) -> Result<Self> {
        ensure!(
            lat.abs() < 85. && lon.abs() < 180. && zoom <= 15 && half_extent_m > 0.,
            "Invalid terrain extent"
        );
        let dir = cache.join("terrarium");
        fs::create_dir_all(&dir)?;
        let lat = lat.to_radians();
        let pixels = (SIDE << zoom) as f64;
        let scale = pixels / (2. * PI * 6378137. * lat.cos());
        let center =
            [lon.to_radians(), -lat.tan().asinh()].map(|a| (0.5 + a / (2. * PI)) * pixels - 0.5);
        let radius = half_extent_m * scale + 2.;
        ensure!(
            center.iter().all(|&x| x >= radius && x + radius < pixels),
            "Terrain must lie inside the map extent"
        );
        let first = center.map(|x| (x - radius) as usize / SIDE);
        let last = center.map(|x| (x + radius) as usize / SIDE);
        let stride = (last[0] + 1 - first[0]) * SIDE;
        let rows = (last[1] + 1 - first[1]) * SIDE;
        let mut z = vec![0.; stride * rows];
        let cols = first[0]..=last[0];
        let strip = |y| cols.clone().map(move |x| (x, y));
        for (x, y) in (first[1]..=last[1]).flat_map(strip) {
            let heights = tile(&dir, zoom, x, y)?;
            let start = ((y - first[1]) * stride + (x - first[0])) * SIDE;
            for (row, samples) in heights.as_chunks::<SIDE>().0.iter().enumerate() {
                let i = start + row * stride;
                z[i..i + SIDE].copy_from_slice(samples);
            }
        }
        let origin = std::array::from_fn(|i| center[i] - (first[i] * SIDE) as f64);
        Ok(Self {
            origin,
            scale,
            stride,
            z,
        })
    }
    pub(crate) fn at(&self, east: f32, north: f32) -> f32 {
        let indices = |i: usize, d: f32, n: usize| {
            let v = (self.origin[i] + f64::from(d) * self.scale).clamp(0., (n - 1) as f64);
            let base = (v as usize).min(n - 2);
            (base, (v - base as f64) as f32)
        };
        let (x, u) = indices(0, east, self.stride);
        let (y, v) = indices(1, -north, self.z.len() / self.stride);
        let row = |r: usize| {
            let k = r * self.stride + x;
            self.z[k] * (1. - u) + self.z[k + 1] * u
        };
        row(y) * (1. - v) + row(y + 1) * v
    }
}

pub(crate) fn orthophoto(
    cache: &Path,
    lat: f64,
    lon: f64,
    half_extent_m: f64,
    pixels: u32,
) -> Result<image::RgbImage> {
    ensure!(
        lat.abs() < 85. && lon.abs() < 180. && half_extent_m > 0. && (1..=4000).contains(&pixels),
        "Invalid orthophoto extent"
    );
    let path = cache.join(format!(
        "naip-{lat:.6}-{lon:.6}-{half_extent_m:.1}-{pixels}.jpg"
    ));
    let cached = path.is_file();
    let bytes = if cached {
        fs::read(&path)?
    } else {
        let r = 6378137.;
        let x = lon.to_radians() * r;
        let y = lat.to_radians().tan().asinh() * r;
        let d = half_extent_m / lat.to_radians().cos();
        let bounds = format!("{:.4},{:.4},{:.4},{:.4}", x - d, y - d, x + d, y + d);
        fetch(&format!(
            "https://imagery.nationalmap.gov/arcgis/rest/services/USGSNAIPImagery/ImageServer/exportImage?bbox={bounds}&bboxSR=3857&imageSR=3857&size={pixels},{pixels}&format=jpg&compressionQuality=94&f=image"
        ))?
    };
    let photo = image::load_from_memory_with_format(&bytes, ImageFormat::Jpeg)?.into_rgb8();
    ensure!(
        photo.dimensions() == (pixels, pixels),
        "Unexpected NAIP coverage"
    );
    if !cached {
        fs::create_dir_all(cache)?;
        let mut tmp = tempfile::NamedTempFile::new_in(cache)?;
        tmp.write_all(&bytes)?;
        tmp.persist(path)?;
    }
    Ok(photo)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn elevation_interpolates_toward_north_and_east() {
        let dem = Dem {
            origin: [0.5; 2],
            scale: 1.,
            stride: 2,
            z: vec![4., 6., 0., 2.],
        };
        assert_eq!(dem.at(0., 0.), 3.);
        assert_eq!(dem.at(0.5, 0.5), 6.);
        assert_eq!(dem.at(-0.5, -0.5), 0.);
    }
}
