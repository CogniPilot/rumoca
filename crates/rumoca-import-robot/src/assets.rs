// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A local capability shared by includes, geometry and texture references.
//! The source file's directory and explicit search roots are the only roots.
use crate::{
    assembly::{Mesh, Shape},
    geometry,
    scene_mesh::{self, Surface},
};
use anyhow::{Context, Result, bail, ensure};
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    sync::Arc,
};

#[derive(Default, Debug, Clone)]
pub struct Roots(Vec<PathBuf>);

impl Roots {
    pub fn new(file: &Path, extra: &[PathBuf]) -> Result<Self> {
        let mut roots = Self::default();
        let source = file
            .canonicalize()
            .with_context(|| format!("opening {}", file.display()))?;
        roots.add(source.parent().context("missing source directory")?)?;
        for path in extra {
            roots.add(path)?;
        }
        Ok(roots)
    }
    pub fn add(&mut self, path: &Path) -> Result<()> {
        let root = path
            .canonicalize()
            .with_context(|| format!("opening {}", path.display()))?;
        ensure!(
            root.is_dir(),
            "expected an asset directory at {}",
            root.display()
        );
        if !self.0.contains(&root) {
            self.0.push(root)
        }
        Ok(())
    }

    fn contained(&self, path: &Path) -> Option<PathBuf> {
        let f = path.canonicalize().ok()?;
        (self.0.iter().any(|r| f.starts_with(r)) && f.is_file()).then_some(f)
    }

    pub fn resolve(&self, base: Option<&Path>, uri: &str) -> Result<PathBuf> {
        let path = uri
            .strip_prefix("model://")
            .or_else(|| uri.strip_prefix("package://"))
            .or_else(|| uri.strip_prefix("file://"))
            .unwrap_or(uri);
        ensure!(
            !path.contains("://") && !path.is_empty(),
            "requires a local asset: {uri}"
        );
        let key = Path::new(path);
        if let Some(p) = base.and_then(|b| self.contained(&b.join(key))) {
            return Ok(p);
        }
        for root in &self.0 {
            if let Some(p) = self.contained(&root.join(key)) {
                return Ok(p);
            }
            if let Some(name) = root.file_name()
                && let Ok(relative) = key.strip_prefix(name)
                && let Some(p) = self.contained(&root.join(relative))
            {
                return Ok(p);
            }
        }
        bail!("missing file or outside the allowed asset directories: {uri}")
    }

    pub fn read(&self, base: Option<&Path>, uri: &str) -> Result<(PathBuf, Vec<u8>)> {
        let path = self.resolve(base, uri)?;
        let bytes = fs::read(&path).with_context(|| format!("reading {}", path.display()))?;
        Ok((path, bytes))
    }
}

type AssetKey = (PathBuf, [u64; 3], Option<String>);

#[derive(Default)]
pub(crate) struct Cache {
    pub roots: Roots,
    files: BTreeMap<AssetKey, Arc<[Surface]>>,
}

impl Cache {
    pub(crate) fn new(roots: Roots) -> Self {
        Self {
            roots,
            ..Self::default()
        }
    }
    pub(crate) fn shapes(&mut self, shape: &Shape) -> Result<Arc<[Surface]>> {
        shape.validate()?;
        if let Shape::Mesh(mesh) = shape {
            self.load(mesh)
        } else {
            Ok(Arc::from([Surface::plain(geometry::triangulate(shape)?)]))
        }
    }
    fn load(&mut self, mesh: &Mesh) -> Result<Arc<[Surface]>> {
        let path = self.roots.resolve(None, &mesh.uri)?;
        let key = (
            path.clone(),
            mesh.scale.to_array().map(f64::to_bits),
            mesh.digest.clone(),
        );
        if let Some(loaded) = self.files.get(&key) {
            return Ok(loaded.clone());
        }
        let bytes = fs::read(&path)?;
        if let Some(raw) = &mesh.digest {
            let expected = raw.strip_prefix("sha256:").unwrap_or(raw);
            let actual = format!("{:x}", Sha256::digest(&bytes));
            ensure!(
                expected.eq_ignore_ascii_case(&actual),
                "SHA-256 mismatch for {} (got {actual})",
                mesh.uri
            );
        }
        let name = path
            .file_name()
            .context("missing filename")?
            .to_string_lossy();
        let glb = match path
            .extension()
            .and_then(|s| s.to_str())
            .unwrap_or("")
            .to_ascii_lowercase()
            .as_str()
        {
            "glb" => bytes,
            "gltf" => hcdformat::pack_gltf_to_glb(&bytes, |uri| {
                self.roots.read(path.parent(), uri).ok().map(|f| f.1)
            })?,
            _ => hcdformat::to_glb_bytes(&bytes, &name, None, None)?,
        };
        let loaded: Arc<[Surface]> = scene_mesh::decode(&glb, mesh.scale)?.into();
        self.files.insert(key, loaded.clone());
        Ok(loaded)
    }
}
