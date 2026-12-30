//! Shared mountain terrain for measured surveys and streamed height patches.
//! Aerial samples inform land cover. Only the generated three-map finish ships.

use super::{
    glb,
    surface::{EXTENT, Grid, Surface},
};
use crate::{ground::MAX_LEVEL, materials::noise, patch::files, rules};
use anyhow::{Result, ensure};
use glam::vec3;
use image::{RgbImage, imageops};
use serde_json::{Value, json};
use std::{fs, path::Path};

const STEM: &str = "mountain";
const PERIOD: f32 = 12.;

/// The noise lattice is in metres and is independent of patch boundaries.
pub(crate) fn color(
    [east, up, south]: [f32; 3],
    [_, ny, nz]: [f32; 3],
    rgb: Option<[u8; 3]>,
    timberline: f32,
) -> [u8; 4] {
    let field = |scale: f64| {
        rules::landscape_noise::evaluate([
            east as f64 / scale,
            south as f64 / scale,
            12.9898,
            78.233,
            43758.5453,
        ])[0]
    };
    let [r, g, b] = rgb.unwrap_or_default().map(f64::from);
    let [red, green, blue] = rules::landscape_cover::evaluate([
        up.into(),
        ny.into(),
        nz.into(),
        timberline.into(),
        f64::from(rgb.is_some()),
        r,
        g,
        b,
        field(143.),
        field(36.),
        field(13.),
    ])
    .map(|v| (v * 255.).round() as u8);
    [red, green, blue, 255]
}

/// Derive albedo and packed roughness together with a periodic height field.
/// At 12 metres per repeat the normals resolve fragments about 2 cm across.
pub(crate) fn textures(dir: &Path) -> Result<()> {
    const N: usize = 512;
    let mut heights = Vec::with_capacity(N * N);
    let mut maps: [Vec<u8>; 3] = std::array::from_fn(|_| Vec::with_capacity(N * N * 3));
    for i in 0..N * N {
        let uv = [i % N, i / N].map(|x| (x as f32 + 0.5) / N as f32);
        let [tone, height, rough] = rules::landscape_grain::evaluate(
            [(509, 511), (31, 39), (9, 22), (203, 197)].map(|(u, v)| noise(uv, u, v).into()),
        );
        heights.push(height);
        maps[0].extend([(255. * tone).round() as u8; 3]);
        maps[2].extend([255, (255. * rough).round() as u8, 0]);
    }
    for i in 0..N * N {
        let (x, y) = (i % N, i / N);
        let sample = |u: usize, v: usize| heights[(v % N) * N + u % N];
        let n = rules::landscape_normal::evaluate([
            sample(x + N - 1, y),
            sample(x + 1, y),
            sample(x, y + N - 1),
            sample(x, y + 1),
        ]);
        maps[1].extend(n.map(|v| ((v + 1.) * 127.5).round() as u8));
    }
    for (file, pixels) in files(STEM).into_iter().zip(maps) {
        image::save_buffer(
            dir.join(file),
            &pixels,
            N as u32,
            N as u32,
            image::ColorType::Rgb8,
        )?;
    }
    Ok(())
}

fn material(doc: &mut Value) -> usize {
    let sampler = glb::push(
        doc,
        "samplers",
        json!({"wrapS":10497,"wrapT":10497,"minFilter":9987,"magFilter":9729}),
    );
    let [base, normal, rough] = files(STEM).map(|uri| {
        let source = glb::push(doc, "images", json!({"uri":uri}));
        glb::push(doc, "textures", json!({"source":source,"sampler":sampler}))
    });
    glb::push(
        doc,
        "materials",
        json!({
            "name":"Mountain ground","normalTexture":{"index":normal},
            "extras":{"receivesShadow":true,"castsShadow":false},
            "pbrMetallicRoughness":{"baseColorTexture":{"index":base},"metallicFactor":0.0,
                "metallicRoughnessTexture":{"index":rough}}
        }),
    )
}

pub(super) fn append(
    doc: &mut Value,
    bin: &mut Vec<u8>,
    shape: [usize; 2],
    timberline: f32,
    sample: impl Fn([usize; 2]) -> ([f32; 3], [f32; 3], Option<[u8; 3]>),
) -> Result<()> {
    let mut colors = Vec::with_capacity(4 * (shape[0] + 1) * (shape[1] + 1));
    let surface = Surface::patch(shape, |pixel| {
        let (p, n, rgb) = sample(pixel);
        colors.extend(color(p, n, rgb, timberline));
        (p, n, [p[0] / PERIOD, p[2] / PERIOD])
    });
    let id = if doc["materials"].is_array() {
        0
    } else {
        material(doc)
    };
    surface.append_material(id, Some(&colors), doc, bin)
}

fn encode(
    cells: usize,
    timberline: f32,
    sample: impl Fn([usize; 2]) -> ([f32; 3], [f32; 3], Option<[u8; 3]>),
) -> Result<Vec<u8>> {
    let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
    let mut bin = Vec::new();
    append(&mut doc, &mut bin, [cells; 2], timberline, sample)?;
    glb::encode(&mut doc, &bin)
}

/// North-to-south rows. At a boundary only derivatives along that edge
/// are determined by both neighbours, as in the streamed urban ground.
pub(crate) fn patch(
    west: f32,
    south: f32,
    step: f32,
    heights: &[f32],
    timberline: f32,
) -> Result<Vec<u8>> {
    let side = heights.len().isqrt();
    ensure!(
        side >= 2 && side * side == heights.len(),
        "Expected square ground samples"
    );
    ensure!(
        step > 0.
            && [west, south, step, timberline]
                .into_iter()
                .chain(heights.iter().copied())
                .all(f32::is_finite),
        "Invalid landscape grid"
    );
    let cells = side - 1;
    encode(cells, timberline, |[i, j]| {
        let p = i + j * side;
        let slope = |index: usize, stride: usize| {
            if index == 0 || index == cells {
                0.
            } else {
                heights[p - stride] - heights[p + stride]
            }
        };
        let n = vec3(slope(i, 1), 2. * step, slope(j, side)).normalize();
        (
            [west + i as f32 * step, heights[p], south + j as f32 * step],
            n.to_array(),
            None,
        )
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classification_uses_reflectance_slope_altitude_and_world_location() {
        let sample = |x, y, n, rgb| color([x, y, 0.], [0., n, 0.], rgb, 3500.);
        let forest = sample(0., 3000., 1., Some([44, 93, 28]));
        let bare = sample(0., 3000., 1., Some([170, 171, 170]));
        assert!(forest[1] > forest[0] && bare[0] > forest[0]);
        assert!(sample(0., 3000., 0.5, None)[0] > sample(0., 3000., 1., None)[0]);
        assert!(sample(0., 3800., 1., None)[0] > sample(0., 3000., 1., None)[0]);
        assert_ne!(sample(0., 3100., 1., None), sample(152., 3100., 1., None));
    }

    #[test]
    fn independent_tiles_share_pbr_maps_and_exact_graded_edges() -> Result<()> {
        let heights: Vec<_> = (0..33 * 33).map(|i| 3000. + (i / 33) as f32).collect();
        let make = |west| patch(west, -500., 31.25, &heights, 3500.);
        let west = make(-1000.)?;
        assert_eq!(west, make(-1000.)?);
        let (doc, a) = glb::decode(&west)?;
        let (_, b) = glb::decode(&make(0.)?)?;
        let m = &doc["materials"][0];
        assert_eq!(m["normalTexture"]["index"], 1);
        assert_eq!(
            m["pbrMetallicRoughness"]["metallicRoughnessTexture"]["index"],
            2
        );
        for (i, name) in files(STEM).into_iter().enumerate() {
            assert_eq!(doc["images"][i]["uri"], name);
            assert!(doc["images"][i]["bufferView"].is_null());
        }
        let attrs = &doc["meshes"][0]["primitives"][0]["attributes"];
        for (field, n) in [("POSITION", 32), ("COLOR_0", 4)] {
            let id = attrs[field].as_u64().unwrap() as usize;
            let view = doc["accessors"][id]["bufferView"].as_u64().unwrap() as usize;
            let start = doc["bufferViews"][view]["byteOffset"].as_u64().unwrap_or(0) as usize;
            for row in 0..33 {
                let j = start + row * 33 * n;
                assert_eq!(&a[j + 32 * n..j + 33 * n], &b[j..j + n]);
            }
        }
        assert!(patch(0., 0., 0., &heights, 3500.).is_err());
        assert!(patch(0., 0., 1., &heights[1..], 3500.).is_err());
        Ok(())
    }
}

pub(super) fn tiles(
    dir: &Path,
    grid: &Grid,
    photo: Option<&RgbImage>,
    timberline: f32,
) -> Result<()> {
    textures(dir)?;
    let edge = (EXTENT + 1) as u32;
    let evidence =
        photo.map(|source| imageops::resize(source, edge, edge, imageops::FilterType::Triangle));
    let count = 1 << MAX_LEVEL;
    let cells = EXTENT / count;
    for y in 0..count {
        for x in 0..count {
            let bytes = encode(cells, timberline, |[i, j]| {
                let p = [x * cells + i, y * cells + j];
                let rgb = evidence
                    .as_ref()
                    .filter(|_| !p.contains(&0) && !p.contains(&EXTENT))
                    .map(|img| img.get_pixel(p[0] as u32, p[1] as u32).0);
                (grid.position(p), grid.normal(p), rgb)
            })?;
            fs::write(dir.join(format!("{MAX_LEVEL}-{x}-{y}.glb")), bytes)?;
        }
    }
    Ok(())
}
