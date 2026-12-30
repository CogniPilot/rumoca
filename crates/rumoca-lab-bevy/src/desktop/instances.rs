//! Read glTF placements when the native loader does not decode EXT_mesh_gpu_instancing.
use rumoca_lab_bevy::Result;
use serde_json::{Value, json};
use std::io;

const EXTENSION: &str = "EXT_mesh_gpu_instancing";

fn invalid() -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        "Invalid glTF instance attribute",
    )
}

fn index(value: &Value) -> io::Result<usize> {
    value
        .as_u64()
        .and_then(|n| usize::try_from(n).ok())
        .ok_or_else(invalid)
}

fn attribute(doc: &Value, data: &[u8], id: &Value, kind: &str) -> Result<Vec<Value>> {
    let a = &doc["accessors"][index(id)?];
    let v = &doc["bufferViews"][index(&a["bufferView"])?];
    let n = index(&a["count"])?;
    let width = if kind == "ROTATION" { 4 } else { 3 };
    let expected = if width == 4 { "VEC4" } else { "VEC3" };
    if a["type"] != expected
        || a["componentType"] != 5126
        || v["buffer"] != 0
        || !a["sparse"].is_null()
    {
        return Err(invalid().into());
    }
    let offset = |value: &Value| if value.is_null() { Ok(0) } else { index(value) };
    let start = offset(&v["byteOffset"])?;
    let len = index(&v["byteLength"])?;
    let view = data
        .get(start..)
        .and_then(|b| b.get(..len))
        .ok_or_else(invalid)?;
    let start = offset(&a["byteOffset"])?;
    let stride = if v["byteStride"].is_null() {
        width * 4
    } else {
        index(&v["byteStride"])?
    };
    if stride < width * 4 || n > view.len() / (width * 4) {
        return Err(invalid().into());
    }
    let mut rows = Vec::with_capacity(n);
    for i in 0..n {
        let pos = i
            .checked_mul(stride)
            .and_then(|n| n.checked_add(start))
            .ok_or_else(invalid)?;
        let bytes = view
            .get(pos..)
            .and_then(|b| b.get(..width * 4))
            .ok_or_else(invalid)?;
        let mut values = Vec::with_capacity(width);
        for chunk in bytes.chunks_exact(4) {
            let number = f32::from_le_bytes(chunk.try_into()?);
            if !number.is_finite() {
                return Err(invalid().into());
            }
            values.push(number);
        }
        rows.push(json!(values));
    }
    Ok(rows)
}

pub fn expand(doc: &mut Value, chunk: &[u8]) -> Result<bool> {
    let count = doc["nodes"].as_array().map_or(0, Vec::len);
    let mut changed = false;
    for i in 0..count {
        let Some(attrs) = doc["nodes"][i]["extensions"][EXTENSION]["attributes"].as_object() else {
            continue;
        };
        let data = chunk
            .get(8..)
            .filter(|_| &chunk[4..8] == b"BIN\0")
            .ok_or_else(invalid)?;
        let mesh = index(&doc["nodes"][i]["mesh"])?;
        let mut instances = Vec::new();
        for key in ["TRANSLATION", "ROTATION", "SCALE"] {
            let Some(id) = attrs.get(key) else { continue };
            let rows = attribute(doc, data, id, key)?;
            if instances.is_empty() {
                instances.resize(rows.len(), json!({"mesh":mesh}));
            }
            if instances.len() != rows.len() {
                return Err(invalid().into());
            }
            let field = key.to_ascii_lowercase();
            for (node, values) in instances.iter_mut().zip(rows) {
                node[&field] = values;
            }
        }
        if instances.is_empty() {
            return Err(invalid().into());
        }
        if let Some(id) = attrs.get("_COLOR_0") {
            paint(doc, data, id, &mut instances)?;
        }
        let nodes = doc["nodes"].as_array_mut().ok_or_else(invalid)?;
        let first = nodes.len();
        let parent = nodes[i].as_object_mut().ok_or_else(invalid)?;
        parent.remove("mesh");
        parent["extensions"]
            .as_object_mut()
            .ok_or_else(invalid)?
            .remove(EXTENSION);
        parent
            .entry("children")
            .or_insert_with(|| json!([]))
            .as_array_mut()
            .ok_or_else(invalid)?
            .extend((first..first + instances.len()).map(Value::from));
        nodes.extend(instances);
        changed = true;
    }
    if changed {
        for key in ["extensionsUsed", "extensionsRequired"] {
            if let Some(names) = doc.get_mut(key).and_then(Value::as_array_mut) {
                names.retain(|e| e != EXTENSION);
            }
        }
    }
    Ok(changed)
}

// The exporter attaches colours only to the parts that take a tint. Keep
// the same attribute for all detail levels, independent of material names.
fn paint(doc: &Value, data: &[u8], id: &Value, instances: &mut [Value]) -> Result<()> {
    let colors = attribute(doc, data, id, "_COLOR_0")?;
    if colors.len() != instances.len() {
        return Err(invalid().into());
    }
    for (instance, color) in instances.iter_mut().zip(colors) {
        instance["extras"]["instanceColor"] = color;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn painted_instances_share_geometry_and_keep_their_own_tints() -> Result<()> {
        let mut doc = json!({
            "nodes":[
                {"mesh":0,"extensions":{(EXTENSION):{"attributes":{"TRANSLATION":0,"_COLOR_0":1}}}},
                {"mesh":1,"extensions":{(EXTENSION):{"attributes":{"TRANSLATION":0,"_COLOR_0":1}}}},
                {"mesh":2,"extensions":{(EXTENSION):{"attributes":{"TRANSLATION":0}}}},
                {"mesh":3,"extensions":{(EXTENSION):{"attributes":{"TRANSLATION":0,"_COLOR_0":1}}}}
            ],
            "meshes":(0..4).map(|i| json!({"primitives":[{"material":i}]})).collect::<Vec<_>>(),
            "materials":[{"name":"Conifer canopy"},{"name":"Needle sprays"},{"name":"Bark"},{"name":"Enamel"}],
            "bufferViews":[{"buffer":0,"byteLength":48}],
            "accessors":[{"bufferView":0,"componentType":5126,"count":2,"type":"VEC3"},
                {"bufferView":0,"byteOffset":24,"componentType":5126,"count":2,"type":"VEC3"}]
        });
        let mut data = b"\x30\0\0\0BIN\0".to_vec();
        data.extend(
            [1f32, 2., 3., 4., 5., 6., 1., 0., 0., 0., 0.5, 1.]
                .into_iter()
                .flat_map(f32::to_le_bytes),
        );
        assert!(expand(&mut doc, &data)?);
        for start in [4, 6, 10] {
            let instances = &doc["nodes"];
            assert_eq!(instances[start]["mesh"], instances[start + 1]["mesh"]);
            assert_eq!(
                instances[start]["extras"]["instanceColor"],
                json!([1., 0., 0.])
            );
            assert_eq!(
                instances[start + 1]["extras"]["instanceColor"],
                json!([0., 0.5, 1.])
            );
        }
        assert!(doc["nodes"][8]["extras"].is_null());
        assert!(doc["nodes"][9]["extras"].is_null());
        Ok(())
    }
    #[test]
    fn places_mesh_at_each_instance_without_a_copy_at_origin() -> Result<()> {
        let mut doc = json!({
            "nodes":[{"mesh":0,"extensions":{(EXTENSION):{"attributes":{"TRANSLATION":0}}}}],
            "bufferViews":[{"buffer":0,"byteLength":24}],
            "accessors":[{"bufferView":0,"componentType":5126,"count":2,"type":"VEC3"}]
        });
        let mut data = b"\x18\0\0\0BIN\0".to_vec();
        data.extend(
            [12.0f32, 1., -2., -14., 0., 3.]
                .into_iter()
                .flat_map(f32::to_le_bytes),
        );
        assert!(expand(&mut doc, &data[..20]).is_err());
        assert!(expand(&mut doc, &data)?);
        assert!(doc["nodes"][0].get("mesh").is_none());
        assert_eq!(doc["nodes"][0]["children"], json!([1, 2]));
        assert_eq!(doc["nodes"][2]["translation"], json!([-14., 0., 3.]));
        assert!(!expand(&mut doc, &data)?);
        Ok(())
    }
}
