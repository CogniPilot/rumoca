use anyhow::{Context, Result};
use indexmap::IndexMap;
use rumoca_ir_ast::StoredDefinition;
use std::fs;
use std::fs::File;
use std::io::{BufReader, BufWriter, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

use crate::instrumentation::{
    record_parsed_file_artifact_cache_hit, record_parsed_file_artifact_cache_miss,
    record_parsed_file_parse, record_parsed_file_parse_duration,
};
use crate::session::ParsedSourceDocument;
use crate::source_root_cache::{
    HashedSourceRootFile, resolve_source_root_cache_dir, source_root_cache_compiler_version,
};

const PARSED_ARTIFACT_CACHE_SCHEMA_VERSION: u32 = 9;
const PARSED_ARTIFACT_CACHE_DIR: &str = "parsed-files";
const MAX_IN_MEMORY_PARSED_ARTIFACTS: usize = 256;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ParsedArtifactCacheStatus {
    Hit,
    Miss,
}

type ParsedArtifact = Arc<StoredDefinition>;
type ParsedArtifacts = IndexMap<String, ParsedArtifact>;

static IN_MEMORY_PARSED_ARTIFACTS: OnceLock<Mutex<ParsedArtifacts>> = OnceLock::new();

fn in_memory_parsed_artifacts() -> &'static Mutex<ParsedArtifacts> {
    IN_MEMORY_PARSED_ARTIFACTS.get_or_init(|| Mutex::new(IndexMap::new()))
}

fn content_hash(source: &str) -> String {
    blake3::hash(source.as_bytes()).to_hex().to_string()
}

fn artifact_cache_key(file_name: &str, source_hash: &str) -> Result<String> {
    let mut hasher = blake3::Hasher::new();
    hasher.update(format!("schema={PARSED_ARTIFACT_CACHE_SCHEMA_VERSION}\n").as_bytes());
    hasher.update(format!("compiler={}\n", source_root_cache_compiler_version()?).as_bytes());
    hasher.update(file_name.as_bytes());
    hasher.update(b"\n");
    hasher.update(source_hash.as_bytes());
    Ok(hasher.finalize().to_hex().to_string())
}

fn cache_file_path(cache_dir: &Path, cache_key: &str) -> PathBuf {
    cache_dir.join(format!("{cache_key}.bin"))
}

fn try_read_cache(path: &Path) -> Option<StoredDefinition> {
    let file = File::open(path).ok()?;
    bincode::deserialize_from::<_, StoredDefinition>(BufReader::new(file)).ok()
}

fn write_cache(path: &Path, definition: &StoredDefinition) -> Result<()> {
    static SEQUENCE: AtomicUsize = AtomicUsize::new(0);
    let sequence = SEQUENCE.fetch_add(1, Ordering::Relaxed);
    let tmp_path = path.with_extension(format!("{}.{sequence}.tmp", std::process::id()));
    let file = File::create(&tmp_path).with_context(|| format!("create {}", tmp_path.display()))?;
    let mut writer = BufWriter::new(file);
    bincode::serialize_into(&mut writer, definition)
        .context("serialize parsed artifact payload")?;
    writer
        .flush()
        .with_context(|| format!("flush {}", tmp_path.display()))?;
    if let Err(rename_err) = fs::rename(&tmp_path, path) {
        fs::copy(&tmp_path, path)
            .with_context(|| format!("copy {} -> {}", tmp_path.display(), path.display()))?;
        let _ = fs::remove_file(&tmp_path);
        if !path.is_file() {
            return Err(rename_err).context("finalize parsed artifact cache file");
        }
    }
    Ok(())
}

fn get_in_memory(cache_key: &str) -> Result<Option<ParsedArtifact>> {
    let mut cache = in_memory_parsed_artifacts()
        .lock()
        .map_err(|_| anyhow::anyhow!("parsed artifact cache poisoned"))?;
    let Some((key, definition)) = cache.shift_remove_entry(cache_key) else {
        return Ok(None);
    };
    cache.insert(key, Arc::clone(&definition));
    Ok(Some(definition))
}

fn insert_in_memory(cache_key: String, definition: ParsedArtifact) -> Result<()> {
    let mut cache = in_memory_parsed_artifacts()
        .lock()
        .map_err(|_| anyhow::anyhow!("parsed artifact cache poisoned"))?;
    cache.shift_remove(&cache_key);
    cache.insert(cache_key, definition);
    while cache.len() > MAX_IN_MEMORY_PARSED_ARTIFACTS {
        let oldest = cache.keys().next().cloned();
        if let Some(oldest) = oldest {
            cache.shift_remove(&oldest);
        } else {
            break;
        }
    }
    Ok(())
}

pub(crate) fn resolve_parsed_artifact_cache_dir_from_root(root: Option<&Path>) -> Option<PathBuf> {
    root.map(|root| root.join(PARSED_ARTIFACT_CACHE_DIR))
}

pub(crate) fn resolve_parsed_artifact_cache_dir() -> Option<PathBuf> {
    let root = resolve_source_root_cache_dir();
    resolve_parsed_artifact_cache_dir_from_root(root.as_deref())
}

pub(crate) fn parse_file_with_artifact_cache(
    path: &Path,
    cache_dir: Option<&Path>,
) -> Result<(String, StoredDefinition)> {
    let (file_name, definition, _) = parse_file_with_artifact_cache_status(path, cache_dir)?;
    Ok((file_name, definition))
}

pub(crate) fn parse_file_with_artifact_cache_status(
    path: &Path,
    cache_dir: Option<&Path>,
) -> Result<(String, StoredDefinition, ParsedArtifactCacheStatus)> {
    let source = std::fs::read_to_string(path)
        .with_context(|| format!("Failed to read file: {}", path.display()))?;
    parse_file_with_preloaded_source_status(path, source, cache_dir)
}

pub(crate) fn parse_file_from_hashed_source(
    file: HashedSourceRootFile<Vec<u8>>,
    cache_dir: Option<&Path>,
    write_miss: bool,
) -> Result<(ParsedSourceDocument, ParsedArtifactCacheStatus)> {
    let file_name = file.path().to_string_lossy().to_string();
    let cache_key = artifact_cache_key(&file_name, file.source_hash())?;
    let source = file.into_source()?;
    let (definition, status) =
        parse_with_cache_key(&file_name, cache_key, cache_dir, &source, write_miss)?;
    Ok((
        ParsedSourceDocument::from_parsed(file_name, source.into(), definition),
        status,
    ))
}

fn parse_file_with_preloaded_source_status(
    path: &Path,
    source: String,
    cache_dir: Option<&Path>,
) -> Result<(String, StoredDefinition, ParsedArtifactCacheStatus)> {
    let file_name = path.to_string_lossy().to_string();
    let cache_key = artifact_cache_key(&file_name, &content_hash(&source))?;
    let (definition, status) =
        parse_with_cache_key(&file_name, cache_key, cache_dir, &source, true)?;
    Ok((file_name, Arc::unwrap_or_clone(definition), status))
}

fn parse_with_cache_key(
    file_name: &str,
    cache_key: String,
    cache_dir: Option<&Path>,
    source: &str,
    write_miss: bool,
) -> Result<(ParsedArtifact, ParsedArtifactCacheStatus)> {
    if let Some(definition) = get_in_memory(&cache_key)? {
        record_parsed_file_artifact_cache_hit();
        return Ok((definition, ParsedArtifactCacheStatus::Hit));
    }

    if let Some(cache_dir) = cache_dir {
        let cache_file = cache_file_path(cache_dir, &cache_key);
        if let Some(definition) = try_read_cache(&cache_file) {
            crate::cache::record_cache_file_access(&cache_file);
            let definition = Arc::new(definition);
            insert_in_memory(cache_key, Arc::clone(&definition))?;
            record_parsed_file_artifact_cache_hit();
            return Ok((definition, ParsedArtifactCacheStatus::Hit));
        }
    }

    let parse_started = rumoca_core::maybe_start_timer();
    let definition = Arc::new(
        rumoca_phase_parse::parse_to_ast(source, file_name)
            .with_context(|| format!("Failed to parse file: {file_name}"))?,
    );
    record_parsed_file_artifact_cache_miss();
    record_parsed_file_parse();
    if let Some(elapsed) = rumoca_core::maybe_elapsed_duration(parse_started) {
        record_parsed_file_parse_duration(elapsed);
    }
    insert_in_memory(cache_key.clone(), Arc::clone(&definition))?;

    if write_miss
        && let Some(cache_dir) = cache_dir
        && fs::create_dir_all(cache_dir).is_ok()
    {
        let cache_file = cache_file_path(cache_dir, &cache_key);
        if write_cache(&cache_file, &definition).is_ok() {
            crate::cache::record_cache_file_access(&cache_file);
        }
    }

    Ok((definition, ParsedArtifactCacheStatus::Miss))
}

pub(crate) fn persist_selected_artifact(
    cache_dir: &Path,
    file_name: &str,
    source_hash: &str,
    definition: &StoredDefinition,
) -> Result<()> {
    let key = artifact_cache_key(file_name, source_hash)?;
    let path = cache_file_path(cache_dir, &key);
    if !path.is_file() {
        write_cache(&path, definition)?;
        crate::cache::record_cache_file_access(&path);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn binary_cache_round_trip_preserves_optional_redeclare_identity_layout() {
        let mut definition =
            rumoca_phase_parse::parse_to_ast("model M\n  Real x;\nend M;\n", "redeclare-layout.mo")
                .expect("test source should parse");
        let class = definition.classes.get_mut("M").expect("model M");
        class.redeclare_target_def_id = Some(rumoca_core::DefId::new(42));
        let temp = tempfile::tempdir().expect("temporary cache directory");
        let cache_file = temp.path().join("artifact.bin");

        write_cache(&cache_file, &definition).expect("cache write should succeed");
        let restored = try_read_cache(&cache_file).expect("cache read should succeed");

        assert_eq!(restored, definition);
    }

    #[test]
    fn binary_cache_round_trip_preserves_an_unannotated_external_function() {
        let definition = rumoca_phase_parse::parse_to_ast(
            "function f\n  input Real x;\n  output Real y;\nexternal \"C\" y = f(x);\nend f;\n",
            "external-unannotated.mo",
        )
        .expect("test source should parse");
        let temp = tempfile::tempdir().expect("temporary cache directory");
        let cache_file = temp.path().join("artifact.bin");

        write_cache(&cache_file, &definition).expect("cache write should succeed");
        let restored = try_read_cache(&cache_file).expect("cache read should succeed");

        assert_eq!(restored, definition);
    }
}
