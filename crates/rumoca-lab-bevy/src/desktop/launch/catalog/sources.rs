//! Resolve selected pack assets on Bevy's I/O pool. Only generated tiles
//! and local runtime assets need the session's writable directory.
use super::Catalog;
use bevy::{
    asset::io::{
        AssetReader, AssetReaderError, AssetSource, AssetSourceBuilder, AssetSourceId,
        ErasedAssetReader, PathStream, Reader, VecReader,
    },
    prelude::*,
};
use std::{
    collections::BTreeMap,
    io,
    path::{Path, PathBuf},
    sync::Arc,
};

#[derive(Default)]
pub(in crate::launch) struct Sources(BTreeMap<PathBuf, Input>);

struct Input {
    path: PathBuf,
    digest: Option<String>,
}

impl Sources {
    pub(in crate::launch) fn add(&mut self, name: String, path: PathBuf) -> io::Result<String> {
        self.add_first(name, &[&path])
    }

    pub(in crate::launch) fn add_first(
        &mut self,
        name: String,
        paths: &[&Path],
    ) -> io::Result<String> {
        let path = crate::assets::scene_source(paths)?;
        self.0.insert(
            PathBuf::from(&name),
            Input {
                path: path.to_owned(),
                digest: None,
            },
        );
        Ok(name)
    }

    pub(super) fn add_layer(&mut self, name: &str, path: PathBuf, digest: &str) {
        self.0.insert(
            PathBuf::from(name),
            Input {
                path,
                digest: Some(digest.to_owned()),
            },
        );
    }

    pub(in crate::launch) fn read(&self, key: &Path) -> io::Result<Option<VecReader>> {
        let Some(Input { path, digest }) = self.0.get(key) else {
            return Ok(None);
        };
        // Validate the decoded publication before native GLB conversion, on first use.
        let bytes = if digest.is_some() {
            super::recipe::read_tile(path.clone(), digest.clone())
                .map_err(|err| {
                    io::Error::new(
                        io::ErrorKind::InvalidData,
                        format!("{}: {err}", path.display()),
                    )
                })?
                .into()
        } else {
            crate::assets::scene_bytes(path)?
        };
        let data = if key.extension().is_some_and(|ext| ext == "glb") {
            crate::assets::native_glb(bytes).map_err(|err| {
                io::Error::new(
                    io::ErrorKind::InvalidData,
                    format!("{}: {err}", path.display()),
                )
            })?
        } else {
            bytes.into_owned()
        };
        Ok(Some(VecReader::new(data)))
    }
}

struct PackReader {
    inputs: Arc<Sources>,
    generated: Box<dyn ErasedAssetReader>,
}

impl Catalog {
    pub(in crate::launch) fn register_sources(&mut self, app: &mut App, dir: &Path) {
        let mut inputs = Sources::default();
        for item in self.worlds.iter_mut().chain(&mut self.entities) {
            inputs.0.append(&mut item.sources.0);
        }
        let inputs = Arc::new(inputs);
        let mut reader = AssetSource::get_default_reader(dir.display().to_string());
        app.register_asset_source(
            AssetSourceId::Default,
            AssetSourceBuilder::new(move || {
                Box::new(PackReader {
                    inputs: inputs.clone(),
                    generated: reader(),
                })
            }),
        );
    }
}

impl AssetReader for PackReader {
    async fn read<'a>(&'a self, path: &'a Path) -> Result<impl Reader + 'a, AssetReaderError> {
        if let Some(asset) = self.inputs.read(path)? {
            return Ok(Box::new(asset) as Box<dyn Reader>);
        }
        self.generated.read(path).await
    }

    async fn read_meta<'a>(&'a self, path: &'a Path) -> Result<impl Reader + 'a, AssetReaderError> {
        self.generated.read_meta(path).await
    }

    async fn read_directory<'a>(
        &'a self,
        path: &'a Path,
    ) -> Result<Box<PathStream>, AssetReaderError> {
        self.generated.read_directory(path).await
    }

    async fn is_directory<'a>(&'a self, path: &'a Path) -> Result<bool, AssetReaderError> {
        self.generated.is_directory(path).await
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn discovery_defers_decoding_and_restricts_lookups_to_registered_files() -> io::Result<()> {
        let folder = tempfile::tempdir()?;
        let broken = folder.path().join("scene.glb");
        std::fs::write(&broken, b"unopened")?;
        let mut inputs = Sources::default();
        let key = inputs.add("Airport/scene.glb".into(), broken)?;
        assert!(inputs.read(Path::new("Other/scene.glb"))?.is_none());
        assert!(inputs.read(Path::new("../scene.glb"))?.is_none());
        assert!(inputs.read(Path::new(&key)).is_err());
        assert!(
            inputs
                .add("missing.png".into(), folder.path().join("missing.png"))
                .is_err()
        );
        Ok(())
    }
}
