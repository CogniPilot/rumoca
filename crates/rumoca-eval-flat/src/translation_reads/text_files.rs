//! Numbered lines from the read-only resources of one translation.

use std::path::{Component, Path, PathBuf};
use std::sync::Mutex;

use rumoca_core::resource_roots::ResourceRoots;
use rustc_hash::FxHashMap;

use super::Value;

#[derive(Debug, Default)]
pub(crate) struct TextFiles(Mutex<Inputs>);

#[derive(Debug, Default)]
struct Inputs {
    /// Only a package URI resolved by fullPathName can introduce an alias.
    aliases: FxHashMap<String, String>,
    lines: FxHashMap<PathBuf, Result<Vec<String>, String>>,
}

impl TextFiles {
    pub(super) fn remember(&self, roots: &ResourceRoots, uri: &str, full: &str) {
        if roots.package_directory(uri).is_some()
            && let Ok(mut inputs) = self.0.lock()
        {
            inputs.aliases.insert(full.to_owned(), uri.to_owned());
        }
    }

    pub(super) fn read_line(
        &self,
        roots: &ResourceRoots,
        name: &str,
        index: usize,
    ) -> Result<Vec<Value>, String> {
        let mut inputs = self.0.lock().map_err(|_| "unavailable text input")?;
        let uri = inputs.aliases.get(name).map_or(name, String::as_str);
        let directory = roots
            .package_directory(uri)
            .ok_or("expected a loaded package resource")?;
        let path = roots.file_name(uri)?;
        let lines = inputs
            .lines
            .entry(path)
            .or_insert_with_key(|file| snapshot(directory, file));
        let lines = lines.as_ref().map_err(Clone::clone)?;
        let line = lines.get(index);
        // External output arguments precede the C return value.
        Ok(vec![
            Value::Bool(line.is_none()),
            Value::String(line.cloned().unwrap_or_default()),
        ])
    }
}

fn snapshot(directory: &Path, path: &Path) -> Result<Vec<String>, String> {
    let refused = "expected a regular file inside the package Resources directory";
    let relative = path
        .strip_prefix(directory.join("Resources"))
        .map_err(|_| refused)?;
    if !relative
        .components()
        .all(|part| matches!(part, Component::Normal(_)))
    {
        return Err(refused.into());
    }
    let root = directory
        .canonicalize()
        .map_err(|_| refused)?
        .join("Resources");
    let file = path.canonicalize().map_err(|_| refused)?;
    if !file.starts_with(&root) || !file.is_file() {
        return Err(refused.into());
    }
    let text =
        std::fs::read_to_string(file).map_err(|e| format!("cannot read text resource: {e}"))?;
    if text.contains('\0') {
        return Err("NUL in text resource".into());
    }
    Ok(text.lines().map(str::to_owned).collect())
}
