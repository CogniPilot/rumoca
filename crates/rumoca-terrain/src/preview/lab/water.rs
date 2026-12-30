//! Retain the water faces of the district mesh for the Modelica free-surface field.
use super::super::{glb, shore};
use anyhow::{Context, Result, ensure};
use serde_json::Value;
use std::{fs, path::Path};

pub(super) fn inland(source: &Path) -> Result<Vec<[f64; 9]>> {
    let path = source.join("river.glb");
    // Coastal packs use a full horizon plane clipped by the separate shoreline index.
    if !path.try_exists()? || source.join(shore::FILE).try_exists()? {
        return Ok(Vec::new());
    }
    let (doc, bytes) = glb::decode(&fs::read(&path)?)?;
    let mut faces = Vec::new();
    for mesh in doc["meshes"].as_array().context("Missing inland meshes")? {
        for part in mesh["primitives"]
            .as_array()
            .context("Missing water primitives")?
        {
            let Some(id) = part["material"].as_u64() else {
                continue;
            };
            if doc["materials"][id as usize]["extras"]["waterFlow"].is_array() {
                faces.extend(
                    positions(&doc, &bytes, part).with_context(|| path.display().to_string())?,
                );
            }
        }
    }
    Ok(faces)
}

// Mesh::append_solid stores unindexed triangles in glTF Y-up coordinates.
fn positions(doc: &Value, bytes: &[u8], part: &Value) -> Result<Vec<[f64; 9]>> {
    let id = part["attributes"]["POSITION"]
        .as_u64()
        .context("Missing water positions")?;
    let attr = &doc["accessors"][id as usize];
    let view =
        &doc["bufferViews"][attr["bufferView"].as_u64().context("Missing water view")? as usize];
    let count = attr["count"].as_u64().context("Missing vertex count")? as usize;
    ensure!(
        part["indices"].is_null()
            && part["mode"].as_u64().unwrap_or(4) == 4
            && attr["componentType"] == 5126
            && attr["type"] == "VEC3"
            && count.is_multiple_of(3)
            && view["buffer"] == 0,
        "Expected unindexed float3 water triangles"
    );
    let stride = view["byteStride"].as_u64().unwrap_or(12) as usize;
    let start = view["byteOffset"].as_u64().unwrap_or(0) as usize;
    let len = view["byteLength"].as_u64().context("Missing view length")? as usize;
    let offset = attr["byteOffset"].as_u64().unwrap_or(0) as usize;
    let buffer = bytes
        .get(start..)
        .and_then(|b| b.get(..len))
        .and_then(|b| b.get(offset..))
        .context("Truncated water buffer")?;
    ensure!(
        stride >= 12
            && count > 0
            && buffer.len() >= 12
            && count - 1 <= (buffer.len() - 12) / stride,
        "Truncated water positions"
    );
    let mut faces = vec![[0.; 9]; count / 3];
    for (i, bytes) in buffer.chunks(stride).take(count).enumerate() {
        let [east, up, south] = std::array::from_fn(|j| {
            f64::from(f32::from_le_bytes(
                bytes[4 * j..4 * j + 4].try_into().unwrap(),
            ))
        });
        ensure!(
            east.is_finite() && up.is_finite() && south.is_finite(),
            "Invalid water vertex"
        );
        let at = (i % 3) * 3;
        faces[i / 3][at..at + 3].copy_from_slice(&[east, -south, up]);
    }
    Ok(faces)
}

#[test]
fn water_only_retains_slope_beneath_a_dry_bridge() -> Result<()> {
    use crate::mesh::Mesh;
    use serde_json::json;
    let dir = tempfile::tempdir()?;
    let mut doc = json!({"asset":{"version":"2.0"},"meshes":[{"primitives":[]}]});
    let mut bin = Vec::new();
    for level in [10., 1.] {
        let mut mesh = Mesh::default();
        mesh.tri(
            [0.; 3],
            [[1., 2., level], [3., 2., level], [1., 4., level + 0.5]],
        );
        mesh.append_solid(&mut doc, &mut bin, "surface");
    }
    doc["materials"][1]["extras"]["waterFlow"] = json!([0, 0, 0, 0]);
    fs::write(dir.path().join("river.glb"), glb::encode(&mut doc, &bin)?)?;
    assert_eq!(inland(dir.path())?, [[1., 2., 1., 3., 2., 1., 1., 4., 1.5]]);
    assert!(
        positions(
            &doc,
            &bin[..bin.len() - 1],
            &doc["meshes"][0]["primitives"][1]
        )
        .is_err()
    );
    fs::write(dir.path().join(shore::FILE), "[]")?;
    assert!(inland(dir.path())?.is_empty());
    Ok(())
}
