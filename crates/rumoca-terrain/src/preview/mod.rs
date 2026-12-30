//! Turn a pinned survey into a self-contained set of viewer files.

pub mod aeroway;
pub(crate) mod ambience;
pub mod bay;
pub mod bear_lake;
pub(crate) mod corridor;
mod cover;
mod foundation;
mod garage;
pub(crate) mod glb;
pub(crate) mod greenery;
mod homes;
mod horizon;
mod inpaint;
mod interiors;
pub mod lab;
pub(crate) mod landscape;
pub(crate) mod parked;
mod parking;
pub(crate) mod rail;
mod region;
pub(crate) mod river;
mod shore;
mod signs;
mod sports;
pub(crate) mod streets;
mod surface;
mod suspension;
mod trees;
mod vehicles;
mod yards;

use anyhow::{Result, ensure};
use serde::Deserialize;
use serde_json::json;
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Deserialize)]
struct Manifest {
    model: String,
    regions: Vec<Region>,
}

#[derive(Deserialize)]
struct Region {
    site: Site,
    scale: f64,
    roads: String,
    footprints: String,
    trees: String,
    tiles: Vec<Tile>,
}

#[derive(Deserialize)]
struct Site {
    name: String,
    bounds: [f64; 4],
}

#[derive(Deserialize)]
struct Tile {
    level: usize,
    x: usize,
    y: usize,
    ground: String,
    texture: String,
    buildings: Option<String>,
}

impl Region {
    fn photo(
        &self,
        dir: &Path,
        tile: &Tile,
        grid: &surface::Grid,
        vehicles: &[vehicles::Vehicle],
    ) -> Result<Vec<u8>> {
        let mut photo = fs::read(dir.join(&tile.texture))?;
        if tile.level == 2 {
            let mut image =
                image::load_from_memory_with_format(&photo, image::ImageFormat::Jpeg)?.into_rgb8();
            inpaint::erase(tile, grid.size, &mut image, vehicles);
            photo.clear();
            image::codecs::jpeg::JpegEncoder::new_with_quality(&mut photo, 90)
                .encode_image(&image)?;
        }
        Ok(photo)
    }

    fn write(
        &self,
        dir: &Path,
        output: &Path,
        model: &str,
        extension: Option<&Path>,
    ) -> Result<f64> {
        let [w, s, e, n] = self.site.bounds;
        let size = [(e - w) * self.scale, (n - s) * self.scale];
        ensure!(
            size[0].is_finite() && size[0] > 0. && size[0] == size[1],
            "Expected a square survey"
        );
        let mut grid = surface::Grid::new(self, dir, size[0] as f32)?;
        fs::create_dir_all(output)?;
        let mut records: Vec<[f32; 5]> = serde_json::from_slice(&fs::read(dir.join(&self.trees))?)?;
        streets::export(
            &mut grid,
            self,
            dir,
            &output.join("streets.glb"),
            &mut records,
        )?;
        let houses = interiors::export(self, dir, output)?;
        crate::geometry::House::clear_crowns(&houses, &mut records);
        grid.recess(&houses);
        let mut obstacles =
            river::export(self, &mut grid, &mut records, &output.join("river.glb"))?;
        let mut vehicles = vehicles::detect(self, dir)?;
        obstacles.extend(garage::export(
            &dir.join(&self.footprints),
            output,
            &mut grid,
            &mut records,
            &mut vehicles,
        )?);
        grid.write_heights(&output.join("ground.bin"))?;
        let extension = extension.filter(|_| self.site.name == crate::sites::TAPAWINGO.name);
        let railway = extension
            .map(|cache| rail::Plan::read(cache, &dir.join(&self.footprints)))
            .transpose()?;
        signs::export(
            &dir.join(&self.footprints),
            &output.join("signs.glb"),
            &mut records,
            &grid,
            railway.as_ref().map(rail::Plan::boards).unwrap_or_default(),
        )?;
        ambience::export(self, dir, &grid, &output.join("ambience.json"))?;
        parked::export(&vehicles, &grid, &output.join("parked.glb"))?;
        parked::vehicle(&output.join("vehicle.glb"))?;
        parking::export(&vehicles, &grid, &output.join("parking.glb"))?;
        sports::export(self, dir, &grid, &output.join("sports.glb"))?;
        let yards = yards::Yards::read(self, dir, &records, &vehicles)?;
        let cover = cover::Cover::read(self, dir, grid.size, &vehicles, &records)?;
        cover::textures(output)?;
        let aprons = foundation::Aprons::read(self, dir)?;
        for tile in &self.tiles {
            let (mut doc, mut bin) = match (tile.level, &tile.buildings) {
                (0 | 1, None) => (
                    json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]}),
                    Vec::new(),
                ),
                (2.., Some(key)) => glb::buildings(&dir.join(key))?,
                _ => anyhow::bail!("Unexpected buildings at level {}", tile.level),
            };
            if tile.level >= 2 {
                aprons.append(tile, &grid, &mut doc, &mut bin)?;
                interiors::windows(&mut doc, &mut bin)?;
            }
            if tile.level == crate::ground::MAX_LEVEL {
                yards.append(tile, &grid, &mut doc, &mut bin)?;
                cover.append(tile, &grid, &mut doc, &mut bin)?;
            } else {
                grid.append(
                    tile,
                    &self.photo(dir, tile, &grid, &vehicles)?,
                    &mut doc,
                    &mut bin,
                )?;
            }
            let name = format!("{}-{}-{}.glb", tile.level, tile.x, tile.y);
            fs::write(output.join(name), glb::encode(&mut doc, &bin)?)?;
        }
        for record in &mut records {
            record[2] = grid.at(record[0], -record[1]);
        }
        if let (Some(cache), Some(railway)) = (extension, railway) {
            let outer = region::export(self, &grid, cache, output, &dir.join(model), &mut records)?;
            obstacles.extend(railway.export(&grid, &outer, &mut records, output)?);
        } else {
            horizon::export(self, dir, &grid, &output.join("horizon.glb"))?;
        }
        homes::export(
            &houses,
            &records,
            &dir.join(&self.footprints),
            output,
            obstacles,
        )?;
        trees::export(&records, &output.join("trees.glb"))?;
        Ok(size[0])
    }
}

pub fn export(root: &Path, id: &str, destination: &Path, extension: Option<&Path>) -> Result<()> {
    crate::store::verify(root, id)?;
    let manifest: Manifest = serde_json::from_slice(&fs::read(root.join(format!("{id}.json")))?)?;
    let dir = root.join("objects");
    let mut widths = BTreeMap::new();
    for region in &manifest.regions {
        let name = &region.site.name;
        ensure!(
            !name.is_empty()
                && name
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_'),
            "Invalid survey name"
        );
        ensure!(!widths.contains_key(name), "Repeated survey {name}");
        widths.insert(
            name,
            region.write(&dir, &destination.join(name), &manifest.model, extension)?,
        );
    }
    fs::write(destination.join("sites.json"), serde_json::to_vec(&widths)?)?;
    Ok(())
}
