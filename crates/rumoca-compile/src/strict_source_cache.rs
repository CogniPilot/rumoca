//! Reuse a strict compiler selection in a fresh native session. An entry is
//! valid only for the same complete source inventories and compiler inputs.

use std::collections::HashMap;
use std::fs::File;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, ensure};
use bincode::Options;
use indexmap::IndexSet;

use crate::cache::record_cache_file_access;
use crate::cache_store::{CacheFamily, FamilyDir, discard_cache_entry, publish_cache_entry};
use crate::parsed_artifact_cache::{
    cache_entry_digest, parse_file_from_hashed_source, persist_selected_artifact,
    resolve_parsed_artifact_cache_dir_from_root,
};
use crate::session::{Session, SourceRootKind};
use crate::source_root_cache::{
    HashedSourceRootFile, fingerprint_source_root, resolve_source_root_cache_dir,
    source_root_cache_compiler_version,
};

const SCHEMA: u32 = 3;
const MAX_ENTRY_BYTES: u64 = 8 * 1024 * 1024;

/// The files and fully qualified definitions retained by strict compilation.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct StrictSourceSelection {
    pub(crate) files: IndexSet<String>,
    pub(crate) definitions: IndexSet<String>,
}

impl StrictSourceSelection {
    pub fn file_count(&self) -> usize {
        self.files.len()
    }
}

/// On-disk selection and the current inventory against which it can be read.
pub struct StrictSourceCache {
    root: PathBuf,
    selections: FamilyDir,
    key: String,
    entry: PathBuf,
    library_files: HashMap<String, HashedSourceRootFile>,
}

impl StrictSourceCache {
    /// Bind a selection to ordered configured roots, their contents, the local
    /// compile unit, and the parameters of the native compiler entry point.
    pub fn open(
        roots: &[String],
        local: &[(String, String)],
        model: &str,
        retain_parameter_guards: bool,
    ) -> Result<Self> {
        let root = resolve_source_root_cache_dir().context("compiler cache disabled")?;
        let compiler = source_root_cache_compiler_version()?;
        let mut libraries = Vec::with_capacity(roots.len());
        let mut library_files = HashMap::new();
        for path in roots {
            let input = fingerprint_source_root(Path::new(path))?;
            libraries.push((path, input.cache_key));
            for file in input.files {
                library_files.insert(file.path().to_string_lossy().into_owned(), file);
            }
        }
        let local_keys: Vec<_> = local
            .iter()
            .map(|(uri, text)| (uri, blake3::hash(text.as_bytes()).to_hex().to_string()))
            .collect();
        let key = bincode::serialize(&(
            SCHEMA,
            compiler,
            model,
            retain_parameter_guards,
            libraries,
            local_keys,
        ))?;
        let key = blake3::hash(&key).to_hex().to_string();
        let selections = CacheFamily::StrictSourceClosures.dir(&root);
        let entry = selections.entry_path(&key);
        Ok(Self {
            root,
            selections,
            key,
            entry,
            library_files,
        })
    }

    /// Populate an empty session with just the inputs a previous strict
    /// invocation selected. Files are opened only through the current inventory.
    ///
    /// A selection that cannot be restored is removed: the compile that
    /// follows publishes under the same key, and an entry that is already
    /// there is kept.
    pub fn restore(
        &self,
        session: &mut Session,
        local: &[(String, String)],
    ) -> Result<StrictSourceSelection> {
        let restored = self.restore_selection(session, local);
        if restored.is_err() {
            discard_cache_entry(&self.entry);
        }
        restored
    }

    fn restore_selection(
        &self,
        session: &mut Session,
        local: &[(String, String)],
    ) -> Result<StrictSourceSelection> {
        let file = File::open(&self.entry)?;
        ensure!(
            file.metadata()?.len() <= MAX_ENTRY_BYTES,
            "selection too large"
        );
        let mut bytes = Vec::new();
        file.take(MAX_ENTRY_BYTES + 1).read_to_end(&mut bytes)?;
        ensure!(bytes.len() as u64 <= MAX_ENTRY_BYTES, "selection too large");
        let (digest, payload) = bytes
            .split_at_checked(blake3::OUT_LEN)
            .context("missing selection digest")?;
        ensure!(
            digest == cache_entry_digest(&self.key, payload).as_bytes(),
            "invalid selection digest"
        );
        let selection: StrictSourceSelection = bincode::options()
            .with_limit(MAX_ENTRY_BYTES)
            .deserialize(payload)?;
        let local: HashMap<_, _> = local.iter().map(|(uri, text)| (uri, text)).collect();
        let artifacts = resolve_parsed_artifact_cache_dir_from_root(Some(&self.root));
        let mut definitions = Vec::new();
        for uri in &selection.files {
            if let Some(text) = local.get(uri) {
                ensure!(
                    session.update_document(uri, text).is_none(),
                    "parse selected local file {uri}"
                );
                continue;
            }
            let file = self
                .library_files
                .get(uri)
                .with_context(|| format!("missing selected file {uri}"))?;
            let (document, _) =
                parse_file_from_hashed_source(file.read_verified()?, artifacts.as_ref(), true)?;
            definitions.push(document);
        }
        session.replace_in_memory_source_set(
            "strict-source-closure",
            SourceRootKind::External,
            definitions,
            None,
        );
        record_cache_file_access(&self.entry);
        Ok(selection)
    }

    /// Publish a selection only when the compile inputs are still identical.
    pub fn publish(
        &self,
        checked: &Self,
        selection: &StrictSourceSelection,
        session: &Session,
    ) -> Result<()> {
        ensure!(
            self.entry == checked.entry,
            "source inputs changed during compile"
        );
        let payload = bincode::options()
            .with_limit(MAX_ENTRY_BYTES - blake3::OUT_LEN as u64)
            .serialize(selection)?;
        self.persist_selected_files(selection, session)?;
        publish_cache_entry(&self.selections, &self.key, |writer| {
            writer.write_all(cache_entry_digest(&self.key, &payload).as_bytes())?;
            writer.write_all(&payload)?;
            Ok(())
        })?;
        Ok(())
    }

    fn persist_selected_files(
        &self,
        selection: &StrictSourceSelection,
        session: &Session,
    ) -> Result<()> {
        let artifacts = resolve_parsed_artifact_cache_dir_from_root(Some(&self.root))
            .context("missing parsed artifact cache directory")?;
        for uri in &selection.files {
            let Some(file) = self.library_files.get(uri) else {
                continue;
            };
            let source = session
                .document_source_text(uri)
                .with_context(|| format!("missing selected source {uri}"))?;
            ensure!(
                blake3::hash(source.as_bytes()).to_hex().as_str() == file.source_hash(),
                "selected source differs from its input inventory: {uri}"
            );
            let definition = session
                .get_document(uri)
                .and_then(|document| document.parsed())
                .with_context(|| format!("missing selected parsed source {uri}"))?;
            persist_selected_artifact(&artifacts, uri, file.source_hash(), definition)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn valid_selection_under_another_input_key_is_rejected() {
        let temp = tempfile::tempdir().unwrap();
        let selections = CacheFamily::StrictSourceClosures.dir(temp.path());
        let cache = |key: &str| StrictSourceCache {
            root: temp.path().to_owned(),
            selections: selections.clone(),
            key: key.to_owned(),
            entry: selections.entry_path(key),
            library_files: HashMap::new(),
        };
        let original = cache("original");
        let other = cache("other");
        let selection = StrictSourceSelection {
            files: IndexSet::from(["M.mo".to_owned()]),
            definitions: IndexSet::from(["M".to_owned()]),
        };
        let local = [("M.mo".to_owned(), "model M end M;".to_owned())];
        original
            .publish(&original, &selection, &Session::default())
            .unwrap();
        let bytes = std::fs::read(&original.entry).unwrap();
        publish_cache_entry(&selections, &other.key, |writer| {
            writer.write_all(&bytes)?;
            Ok(())
        })
        .unwrap();

        assert!(other.restore(&mut Session::default(), &local).is_err());
        assert!(!other.entry.exists());
        assert!(original.restore(&mut Session::default(), &local).is_ok());
    }

    /// The compile that follows a failed restore publishes under the same
    /// key, and a publish keeps an entry that is already there.
    #[test]
    fn a_selection_that_cannot_be_restored_is_removed() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().to_path_buf();
        let selections = CacheFamily::StrictSourceClosures.dir(&root);
        let key = "selection".to_string();
        let entry = publish_cache_entry(&selections, &key, |writer| {
            writer.write_all(b"not a selection")?;
            Ok(())
        })
        .expect("publish a damaged selection");
        let cache = StrictSourceCache {
            root,
            selections,
            key,
            entry: entry.clone(),
            library_files: HashMap::new(),
        };

        assert!(cache.restore(&mut Session::default(), &[]).is_err());
        assert!(!entry.exists());
        // With no entry a restore is a plain miss.
        assert!(cache.restore(&mut Session::default(), &[]).is_err());
    }
}
