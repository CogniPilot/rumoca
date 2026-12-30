//! Survey export for the same Modelica furnishings used by streamed districts.
use super::{Region, glb::buildings};
use crate::{geometry::House, interiors::Catalog};
use anyhow::Result;
use serde_json::Value;
use std::{fs, path::Path};

pub(super) fn windows(doc: &mut Value, bin: &mut Vec<u8>) -> Result<()> {
    crate::mesh::rooms::annotate(doc, bin, "image/jpeg", room_map)
}

fn room_map() -> Result<&'static [u8]> {
    static ROOM: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
    if let Some(encoded) = ROOM.get() {
        return Ok(encoded);
    }
    let pixels = image::load_from_memory(crate::mesh::rooms::IMAGE)?.into_rgb8();
    let mut encoded = Vec::new();
    image::codecs::jpeg::JpegEncoder::new_with_quality(&mut encoded, 88).encode_image(&pixels)?;
    Ok(ROOM.get_or_init(|| encoded))
}

pub(super) fn export(region: &Region, dir: &Path, destination: &Path) -> Result<Vec<House>> {
    let catalog = Catalog::new();
    let mut all = Vec::new();
    for tile in region
        .tiles
        .iter()
        .filter(|t| t.level == crate::ground::MAX_LEVEL)
    {
        let Some(name) = &tile.buildings else {
            continue;
        };
        let (mut doc, _) = buildings(&dir.join(name))?;
        let path = destination.join(format!("interiors-{}-{}.glb", tile.x, tile.y));
        let houses = doc["extras"]["houses"].take();
        if houses.is_null() {
            continue;
        }
        let houses: Vec<House> = serde_json::from_value(houses)?;
        if !houses.is_empty() {
            fs::write(path, catalog.scene(&houses)?)?;
            all.extend(houses);
        }
    }
    fs::write(destination.join("houses.json"), serde_json::to_vec(&all)?)?;
    Ok(all)
}
