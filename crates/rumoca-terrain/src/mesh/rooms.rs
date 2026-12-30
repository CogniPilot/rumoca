//! Shared closed-pane glTF contract for baked and player-generated buildings.
use super::{push, view};
use anyhow::{Result, ensure};
use serde_json::{Value, json};
use std::sync::OnceLock;

pub(crate) const IMAGE: &[u8] = include_bytes!(
    "../../../../modelica/packs/RumPakCities/Worlds/Indianapolis/Resources/Visualization/indy-city-room-color.png"
);

/// The far shader uses only the occupancy key. Bind a single texel there
/// instead of decompressing a full parallax texture for every distant tile.
pub(super) fn texture(near: bool) -> Result<&'static [u8]> {
    static NEAR: OnceLock<Vec<u8>> = OnceLock::new();
    static FAR: OnceLock<Vec<u8>> = OnceLock::new();
    if !near {
        return Ok(FAR.get_or_init(|| crate::materials::png(vec![127; 3], 1)));
    }
    if let Some(map) = NEAR.get() {
        return Ok(map);
    }
    // Average each 4x4 block using integer arithmetic in both native and Wasm.
    const SCALE: usize = 4;
    let mut reader = png::Decoder::new(std::io::Cursor::new(IMAGE)).read_info()?;
    let mut rgb = vec![0; reader.output_buffer_size().unwrap_or_default()];
    let info = reader.next_frame(&mut rgb)?;
    let width = info.width as usize;
    ensure!(
        info.color_type == png::ColorType::Rgb
            && info.bit_depth == png::BitDepth::Eight
            && info.width == info.height
            && width.is_multiple_of(SCALE),
        "Expected a square RGB room texture"
    );
    let side = width / SCALE;
    let mut sum = vec![0_u16; 3 * side * side];
    for (i, pixel) in rgb.chunks_exact(3).enumerate() {
        let cell = i / width / SCALE * side + i % width / SCALE;
        for channel in 0..3 {
            sum[cell * 3 + channel] += u16::from(pixel[channel]);
        }
    }
    let bytes = sum
        .into_iter()
        .map(|s| (s as usize / (SCALE * SCALE)) as u8)
        .collect();
    Ok(NEAR.get_or_init(|| crate::materials::png(bytes, side)))
}

/// Only closed glazing is emitted as pane quads. The operable doors and
/// windows have no triangles in this batch and retain their physical openings.
pub(crate) fn annotate(
    doc: &mut Value,
    bin: &mut Vec<u8>,
    mime: &str,
    texture: impl FnOnce() -> Result<&'static [u8]>,
) -> Result<()> {
    let Some(material) = doc["materials"]
        .as_array()
        .and_then(|m| m.iter().position(|v| v["name"] == "Glazing"))
    else {
        return Ok(());
    };
    let pieces = &doc["meshes"][0]["primitives"];
    let part = pieces
        .as_array()
        .and_then(|items| items.iter().position(|p| p["material"] == material))
        .ok_or_else(|| anyhow::anyhow!("Missing glazing faces"))?;
    let positions = pieces[part]["attributes"]["POSITION"].as_u64().unwrap() as usize;
    let count = doc["accessors"][positions]["count"].as_u64().unwrap() as usize;
    ensure!(
        count.is_multiple_of(6) && pieces[part]["indices"].is_null(),
        "Expected pane quads"
    );
    // Perspective derivatives lose enough precision on long or oblique faces
    // to select two different room lights on the same pane. Repeat one exact
    // room key at all six vertices, independent of the parallax coordinates.
    let location = &doc["accessors"][positions];
    let layout = &doc["bufferViews"][location["bufferView"].as_u64().unwrap() as usize];
    let start = (layout["byteOffset"].as_u64().unwrap_or_default()
        + location["byteOffset"].as_u64().unwrap_or_default()) as usize;
    let stride = layout["byteStride"].as_u64().unwrap_or(12) as usize;
    let mut corners = Vec::with_capacity(count * 12);
    for i in (0..count).step_by(6) {
        let at = start + i * stride;
        let xyz = bin
            .get(at..at + 12)
            .ok_or_else(|| anyhow::anyhow!("Missing pane anchor"))?;
        for _ in 0..6 {
            corners.extend_from_slice(xyz);
        }
    }
    let view_id = view(doc, bin, &corners, json!({"target":34962}));
    let anchor = push(
        doc,
        "accessors",
        json!({"bufferView":view_id,"count":count,"type":"VEC3","componentType":5126}),
    );
    doc["meshes"][0]["primitives"][part]["attributes"]["_ROOM_ANCHOR"] = json!(anchor);
    // Two normalized u16 components keep each glTF vertex four-byte aligned.
    let high = u16::MAX;
    let uv = [0, high, high, high, high, 0, 0, high, high, 0, 0, 0]
        .into_iter()
        .flat_map(u16::to_le_bytes)
        .collect::<Vec<_>>()
        .repeat(count / 6);
    let buffer = view(doc, bin, &uv, json!({"target":34962}));
    let index = push(
        doc,
        "accessors",
        json!({"bufferView":buffer,"count":count,"type":"VEC2","componentType":5123,"normalized":true}),
    );
    doc["meshes"][0]["primitives"][part]["attributes"]["TEXCOORD_0"] = json!(index);
    let index = view(doc, bin, texture()?, json!({}));
    let image = push(doc, "images", json!({"bufferView":index,"mimeType":mime}));
    let texture = push(doc, "textures", json!({"source":image}));
    let glass = &mut doc["materials"][material];
    glass["extras"]["roomAnchor"] = json!(true);
    glass["extras"]["closedWindow"] = json!(true);
    glass["emissiveTexture"] = json!({"index":texture});
    Ok(())
}
