//! Indiana GIO statewide orthophotography (CC0, https://registry.opendata.aws/in-imagery/).

use crate::{Photo, Site};
use anyhow::{Context, Result, bail, ensure};
use std::fs::{self, File};
use std::io::{BufReader, Cursor, Read, Seek};
use std::path::Path;
use std::time::Duration;
use tiff::{
    ColorType,
    decoder::{Decoder, DecodingResult},
    encoder::{Compression, DeflateLevel, TiffEncoder, colortype::RGB8},
    tags::Tag,
};

pub(crate) const SERVICE: &str =
    "https://di-ingov.img.arcgis.com/arcgis/rest/services/DynamicWebMercator";
const METADATA: Tag = Tag::Unknown(42112); // TIFFTAG_GDAL_METADATA
pub(crate) const STEP: usize = 3072; // ImageServer restricts each request to 4100 rows.
const MAX_BYTES: u64 = 64 * 1024 * 1024;

#[derive(Clone, Copy)]
pub(crate) struct PhotoGrid {
    pub width: usize,
    pub height: usize,
    pub bounds: [f64; 4],
}

impl PhotoGrid {
    fn new(site: &Site) -> Result<Self> {
        Self::at_resolution(site, 0.30)
    }

    pub fn at_resolution(site: &Site, metres: f64) -> Result<Self> {
        let bounds = site.bounds;
        let [west, south, east, north] = bounds;
        ensure!(
            west < east && south < north && bounds.iter().all(|x| x.is_finite()),
            "Invalid imagery bounds"
        );
        let step = metres / site.scale();
        let width = ((east - west) / step).round() as usize;
        let height = ((north - south) / step).round() as usize;
        ensure!(width > 0 && height > 0, "Empty image grid");
        Ok(Self {
            width,
            height,
            bounds,
        })
    }

    fn scale(self) -> [f64; 3] {
        let [w, s, e, n] = self.bounds;
        [
            (e - w) / self.width as f64,
            (n - s) / self.height as f64,
            0.,
        ]
    }

    fn corner(self) -> [f64; 6] {
        [0., 0., 0., self.bounds[0], self.bounds[3], 0.]
    }

    pub fn window(self, x: usize, y: usize, step: usize) -> Self {
        let width = step.min(self.width - x);
        let height = step.min(self.height - y);
        let [dx, dy, _] = self.scale();
        let col = |i: usize| self.bounds[0] + dx * i as f64;
        let row = |i: usize| self.bounds[3] - dy * i as f64;
        Self {
            width,
            height,
            bounds: [col(x), row(y + height), col(x + width), row(y)],
        }
    }
}

pub(crate) fn geotiff<R: Read + Seek>(reader: R, grid: PhotoGrid) -> Result<Decoder<R>> {
    let mut image = Decoder::new(reader)?;
    let (width, height) = image.dimensions()?;
    ensure!(
        width as usize == grid.width && height as usize == grid.height,
        "Unexpected GeoTIFF dimensions"
    );
    let keys = image.get_tag_u16_vec(Tag::GeoKeyDirectoryTag)?;
    ensure!(
        keys.as_chunks::<4>().0.contains(&[3072, 0, 1, 3857]),
        "Expected EPSG:3857"
    );
    for (tag, expected) in [
        (Tag::ModelPixelScaleTag, &grid.scale()[..]),
        (Tag::ModelTiepointTag, &grid.corner()[..]),
    ] {
        let values = image.get_tag_f64_vec(tag)?;
        ensure!(
            values.len() == expected.len()
                && values
                    .iter()
                    .zip(expected)
                    .all(|(a, b)| (a - b).abs() < 1e-5),
            "Wrong GeoTIFF transform at {tag:?}"
        );
    }
    Ok(image)
}

pub(crate) fn decode(
    reader: impl Read + Seek,
    grid: PhotoGrid,
    cached_source: Option<&str>,
) -> Result<Vec<u8>> {
    let mut image = geotiff(reader, grid)?;
    ensure!(
        image.colortype()? == ColorType::RGB(8),
        "Expected 8-bit RGB"
    );
    if let Some(url) = cached_source {
        let tags = image.get_tag_ascii_string(METADATA)?;
        ensure!(
            tags.contains(&format!(r#"<Item name="source">{url}</Item>"#)),
            "Wrong orthophoto source year"
        );
    }
    let DecodingResult::U8(rgb) = image.read_image()? else {
        bail!("Expected unsigned byte orthophoto");
    };
    ensure!(
        rgb.len() == grid.width * grid.height * 3 && rgb.iter().any(|&v| v != 0),
        "Empty or incomplete orthophoto coverage"
    );
    Ok(rgb)
}

/// Download one Indiana GIO window. A year selects an orthophoto mosaic,
/// while bare-earth exports retain their floating point elevation samples.
pub(crate) fn fetch(
    agent: &ureq::Agent,
    url: &str,
    year: Option<u16>,
    grid: PhotoGrid,
) -> Result<Vec<u8>> {
    let bounds = grid.bounds.map(|v| v.to_string()).join(",");
    let request = agent
        .get(url)
        .query("bbox", &bounds)
        .query("bboxSR", "3857")
        .query("imageSR", "3857")
        .query("size", &format!("{},{}", grid.width, grid.height))
        .query("adjustAspectRatio", "false");
    let request = if let Some(year) = year {
        let rule = format!(r#"{{"where":"Image_Year={year} AND Category=1"}}"#);
        request.query("mosaicRule", &rule).query("bandIds", "0,1,2")
    } else {
        request.query("pixelType", "F32")
    };
    let response = request
        .query("interpolation", "RSP_BilinearInterpolation")
        .query("format", "tiff")
        // ImageServer returned malformed LZW strips for some 2018 riverfront
        // extents. Each uncompressed window is under 28 MiB. Compress locally.
        .query("compression", "None")
        .query("f", "image")
        .timeout(Duration::from_secs(120))
        .call()?;
    let mut bytes = Vec::new();
    response
        .into_reader()
        .take(MAX_BYTES)
        .read_to_end(&mut bytes)?;
    Ok(bytes)
}

fn save(path: &Path, url: &str, year: u16, grid: PhotoGrid, rgb: &[u8]) -> Result<()> {
    let dir = path.parent().context("Expected an image path")?;
    fs::create_dir_all(dir)?;
    let mut file = tempfile::NamedTempFile::new_in(dir)?;
    {
        let mut encoder = TiffEncoder::new(file.as_file_mut())?
            .with_compression(Compression::Deflate(DeflateLevel::Fast));
        let mut image =
            encoder.new_image::<RGB8>(grid.width.try_into()?, grid.height.try_into()?)?;
        let tags = image.encoder();
        // Projected CRS, pixels represent areas, EPSG:3857, SI metres.
        let keys = [
            1_u16, 1, 0, 4, 1024, 0, 1, 1, 1025, 0, 1, 1, 3072, 0, 1, 3857, 3076, 0, 1, 9001,
        ];
        tags.write_tag(Tag::GeoKeyDirectoryTag, &keys[..])?;
        tags.write_tag(Tag::ModelPixelScaleTag, &grid.scale()[..])?;
        tags.write_tag(Tag::ModelTiepointTag, &grid.corner()[..])?;
        let provenance = format!(
            r#"<GDALMetadata>
  <Item name="image_year">{year}</Item>
  <Item name="license">CC0-1.0</Item>
  <Item name="provider">Indiana GIO</Item>
  <Item name="source">{url}</Item>
</GDALMetadata>"#
        );
        tags.write_tag(METADATA, provenance.as_str())?;
        image.write_data(rgb)?;
    }
    file.persist(path)?;
    Ok(())
}

fn copy_tile(rgb: &mut [u8], width: usize, x: usize, y: usize, tile: &[u8], tile_width: usize) {
    for (r, line) in tile.chunks_exact(tile_width * 3).enumerate() {
        let i = ((r + y) * width + x) * 3;
        rgb[i..i + line.len()].copy_from_slice(line);
    }
}

/// Fetch a north-up orthophoto at roughly 30 cm per ground pixel over EPSG:3857 bounds.
pub fn load(site: &Site, cache: &Path) -> Result<Photo> {
    let path = cache.join("imagery").join(format!("{}.tif", site.name));
    let year = site.year;
    let grid = PhotoGrid::new(site)?;
    let PhotoGrid { width, height, .. } = grid;
    let url = format!("{SERVICE}/Indiana_{year}_Imagery/ImageServer/exportImage");
    let rgb = if path.exists() {
        decode(BufReader::new(File::open(&path)?), grid, Some(&url))
            .with_context(|| format!("Reading {}", path.display()))?
    } else {
        let size = width
            .checked_mul(height)
            .and_then(|n| n.checked_mul(3))
            .context("Oversized orthophoto")?;
        let mut rgb = vec![0; size];
        let agent = ureq::agent();
        for y in (0..height).step_by(STEP) {
            for x in (0..width).step_by(STEP) {
                let window = grid.window(x, y, STEP);
                let bytes = fetch(&agent, &url, Some(year), window)?;
                let tile = decode(Cursor::new(bytes), window, None)
                    .with_context(|| format!("Invalid {year} export at {:?}", window.bounds))?;
                copy_tile(&mut rgb, width, x, y, &tile, window.width);
            }
        }
        save(&path, &url, year, grid, &rgb)?;
        rgb
    };
    Photo::from_raw(width.try_into()?, height.try_into()?, rgb).context("Invalid RGB dimensions")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn area() -> Site {
        Site {
            name: "sample",
            year: 2018,
            bounds: [-9673000., 4925000., -9672900., 4925100.],
        }
    }

    #[test]
    fn adjacent_exports_share_pixel_edges() {
        let full = PhotoGrid {
            width: 6200,
            height: 4900,
            bounds: [-9673000., 4925000., -9670600., 4927400.],
        };
        let a = full.window(0, 0, STEP);
        let b = full.window(STEP, 0, STEP);
        let c = full.window(0, STEP, STEP);
        let d = full.window(2 * STEP, STEP, STEP);
        assert_eq!(a.bounds[2], b.bounds[0]);
        assert_eq!(a.bounds[1], c.bounds[3]);
        assert_eq!(d.bounds[2], full.bounds[2]);
        assert_eq!(d.bounds[1], full.bounds[1]);
        assert_eq!(d.width, 6200 - 2 * STEP);
    }

    #[test]
    fn cache_preserves_rgb_and_rejects_another_survey() -> Result<()> {
        let root = tempfile::tempdir()?;
        let site = area();
        let grid = PhotoGrid::new(&site)?;
        let data = [20, 100, 44].repeat(grid.width * grid.height);
        let path = root.path().join("imagery/sample.tif");
        let url = format!("{SERVICE}/Indiana_2018_Imagery/ImageServer/exportImage");
        save(&path, &url, site.year, grid, &data)?;
        assert_eq!(load(&site, root.path())?.into_raw(), data);
        let mut shifted = area();
        shifted.bounds[0] += 1.;
        shifted.bounds[2] += 1.;
        assert!(load(&shifted, root.path()).is_err());
        assert!(load(&Site { year: 2016, ..site }, root.path()).is_err());
        Ok(())
    }
}
