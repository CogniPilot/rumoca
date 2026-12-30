//! Append geometry without moving any of the building mesh or texture data.

use anyhow::{Context, Result, ensure};
use flate2::read::GzDecoder;
use serde_json::Value;
use std::{fs::File, io::Read, path::Path};

pub(super) use crate::mesh::{encode, push, view};

pub(super) fn buildings(path: &Path) -> Result<(Value, Vec<u8>)> {
    let mut bytes = Vec::new();
    GzDecoder::new(File::open(path)?).read_to_end(&mut bytes)?;
    decode(&bytes)
}

pub(crate) fn decode(bytes: &[u8]) -> Result<(Value, Vec<u8>)> {
    let word = |offset| u32::from_le_bytes(bytes[offset..offset + 4].try_into().unwrap()) as usize;
    ensure!(
        bytes.len() >= 20
            && &bytes[..4] == b"glTF"
            && word(4) == 2
            && word(8) == bytes.len()
            && &bytes[16..20] == b"JSON",
        "Invalid GLB header"
    );
    let end = 20 + word(12);
    ensure!(
        end <= bytes.len() && end.is_multiple_of(4),
        "Invalid GLB JSON length"
    );
    let mut doc: Value = serde_json::from_slice(&bytes[20..end])?;
    if end == bytes.len() {
        // Early packs serialized an absent materials list as null on empty
        // river and field tiles. These tiles still need a ground primitive.
        if doc.get("materials").is_some_and(Value::is_null) {
            doc.as_object_mut().unwrap().remove("materials");
        }
        return Ok((doc, Vec::new()));
    }
    ensure!(
        bytes.len() >= end + 8
            && &bytes[end + 4..end + 8] == b"BIN\0"
            && word(end) == bytes.len() - end - 8,
        "Invalid GLB binary chunk"
    );
    let bin = &bytes[end + 8..];
    let buffers = doc["buffers"].as_array().context("Missing GLB buffer")?;
    ensure!(
        buffers.len() == 1 && buffers[0]["byteLength"].as_u64() == Some(bin.len() as u64),
        "Unexpected building buffer layout"
    );
    Ok((doc, bin.to_vec()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn explicit_shadow_roles_survive_reencoding() -> Result<()> {
        let mut doc = json!({"asset":{"version":"2.0"},"materials":[
            {"name":"Road stripe","extras":{"castsShadow":false}},
            {"name":"Ground","extras":{"castsShadow":true,"receivesShadow":false}},
            {"name":"Wall"}
        ]});
        let (result, _) = decode(&encode(&mut doc, &[])?)?;
        let roles = &result["materials"];
        assert_eq!(
            roles[0]["extras"],
            json!({"castsShadow":false,"receivesShadow":true})
        );
        assert_eq!(
            roles[1]["extras"],
            json!({"castsShadow":true,"receivesShadow":false})
        );
        assert_eq!(
            roles[2]["extras"],
            json!({"castsShadow":true,"receivesShadow":true})
        );
        Ok(())
    }

    #[test]
    fn an_appended_view_preserves_the_original_payload_and_alignment() -> Result<()> {
        let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
        let mut bin = vec![1, 2, 3, 4];
        let (mut doc, mut bytes) = decode(&encode(&mut doc, &bin)?)?;
        view(&mut doc, &mut bytes, &[5, 6, 7], json!({}));
        let merged = encode(&mut doc, &bytes)?;
        let (read, data) = decode(&merged)?;
        bin.extend([5, 6, 7, 0]);
        assert_eq!(data, bin);
        assert_eq!(read["bufferViews"][0]["byteLength"], 3);
        assert_eq!(read["bufferViews"][0]["byteOffset"], 4);
        assert!(decode(&merged[..merged.len() - 1]).is_err());
        Ok(())
    }
}
