//! Pin the manifest once per mission. All payload references are hashes of
//! the encoded bytes, independent of the viewer and of which tiles it loads.
use anyhow::{Context, Result, ensure};
use serde::Serialize;
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::{fs, io::Write, path::Path};

pub fn digest(bytes: &[u8]) -> String {
    format!("{:x}", Sha256::digest(bytes))
}

fn valid_id(s: &str) -> bool {
    s.len() == 64
        && s.bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn publish(dir: &Path, name: &str, bytes: &[u8]) -> Result<()> {
    let target = dir.join(name);
    if !target.exists() {
        let mut tmp = tempfile::NamedTempFile::new_in(dir)?;
        tmp.write_all(bytes)?;
        if let Err(error) = tmp.persist_noclobber(&target) {
            if error.error.kind() != std::io::ErrorKind::AlreadyExists {
                return Err(error.into());
            }
        } else {
            return Ok(());
        }
    }
    ensure!(fs::read(target)? == bytes, "Corrupt object {name}");
    Ok(())
}

pub struct Store<'a> {
    root: &'a Path,
}

impl<'a> Store<'a> {
    pub fn new(root: &'a Path) -> Result<Self> {
        fs::create_dir_all(root.join("objects"))?;
        Ok(Self { root })
    }

    pub fn put(&self, extension: &str, bytes: &[u8]) -> Result<String> {
        let key = format!("{}.{extension}", digest(bytes));
        publish(&self.root.join("objects"), &key, bytes)?;
        Ok(key)
    }

    pub fn json(&self, value: &impl Serialize) -> Result<String> {
        self.put("json", &serde_json::to_vec(value)?)
    }

    pub fn finish(&self, manifest: &Value) -> Result<String> {
        let bytes = serde_json::to_vec_pretty(manifest)?;
        let id = digest(&bytes);
        publish(self.root, &format!("{id}.json"), &bytes)?;
        Ok(id)
    }
}

fn check_object(dir: &Path, value: &Value, extension: &str) -> Result<()> {
    object(dir, value.as_str().context("Missing object")?, extension)?;
    Ok(())
}

pub(crate) fn object(dir: &Path, name: &str, extension: &str) -> Result<Vec<u8>> {
    let id = name
        .strip_suffix(extension)
        .and_then(|s| s.strip_suffix('.'))
        .context("Wrong object type")?;
    ensure!(valid_id(id), "Invalid object ID");
    let data = fs::read(dir.join(name)).with_context(|| name.to_owned())?;
    ensure!(digest(&data) == id, "Payload mismatch in {name}");
    Ok(data)
}

pub fn verify(root: &Path, id: &str) -> Result<()> {
    ensure!(valid_id(id), "Invalid mission ID");
    let data = fs::read(root.join(format!("{id}.json")))?;
    ensure!(digest(&data) == id, "Manifest mismatch");
    let manifest: Value = serde_json::from_slice(&data)?;
    ensure!(manifest["version"] == 1, "Unsupported manifest");
    let dir = root.join("objects");
    check_object(&dir, &manifest["model"], "json")?;
    let regions = manifest["regions"].as_array().context("Missing regions")?;
    ensure!(!regions.is_empty(), "No regions");
    for region in regions {
        crate::bake::landmarks::verify(&dir, region)?;
        for key in ["roads", "footprints", "trees"] {
            check_object(&dir, &region[key], "json")?;
        }
        let mut cells = std::collections::BTreeSet::new();
        for tile in region["tiles"].as_array().context("Missing terrain")? {
            let [l, x, y] = ["level", "x", "y"].map(|key| tile[key].as_u64().unwrap_or(u64::MAX));
            ensure!(
                l <= 3 && x < 1 << l && y < 1 << l && cells.insert((l, x, y)),
                "Invalid tile index"
            );
            check_object(&dir, &tile["ground"], "bin")?;
            check_object(&dir, &tile["texture"], "jpg")?;
            if l >= 2 {
                check_object(&dir, &tile["buildings"], "glb.gz")?;
            }
            if let Some(key) = tile.get("recipe") {
                let recipe =
                    crate::recipe::read(&dir, key.as_str().context("Invalid recipe key")?)?;
                ensure!(
                    recipe.matches(&manifest["model"], &region["site"]["name"], [l, x, y]),
                    "Recipe does not match its mission tile"
                );
            }
        }
        ensure!(cells.len() == 85, "Incomplete pyramid");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn changed_or_untrusted_objects_are_rejected() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = Store::new(root.path())?;
        let key = store.put("bin", b"survey")?;
        assert_eq!(key, store.put("bin", b"survey")?);
        let dir = root.path().join("objects");
        check_object(&dir, &Value::String(key.clone()), "bin")?;
        fs::write(dir.join(&key), b"changed")?;
        assert!(check_object(&dir, &Value::String(key), "bin").is_err());
        assert!(store.put("bin", b"survey").is_err());
        assert!(verify(root.path(), "../test").is_err());
        Ok(())
    }
}
