use anyhow::{Context, Result};
use bincode::Options;
use indexmap::IndexMap;
use rumoca_ir_ast::StoredDefinition;
use std::fs;
use std::io::Write;
use std::path::Path;
use std::sync::{Arc, Mutex, OnceLock};

use crate::cache_store::{CacheFamily, FamilyDir, discard_cache_entry, publish_cache_entry};
use crate::instrumentation::{
    record_parsed_file_artifact_cache_hit, record_parsed_file_artifact_cache_miss,
    record_parsed_file_parse, record_parsed_file_parse_duration,
};
use crate::session::ParsedSourceDocument;
use crate::source_root_cache::{
    HashedSourceRootFile, resolve_source_root_cache_dir, source_root_cache_compiler_version,
};

const PARSED_ARTIFACT_CACHE_SCHEMA_VERSION: u32 = 10;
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

/// Bind the bytes to the requested compiler inputs. A valid artifact copied
/// to another input's path must fail the same check as a damaged payload.
pub(crate) fn cache_entry_digest(key: &str, payload: &[u8]) -> blake3::Hash {
    let mut hasher = blake3::Hasher::new();
    hasher.update(&(key.len() as u64).to_le_bytes());
    hasher.update(key.as_bytes());
    hasher.update(payload);
    hasher.finalize()
}

fn try_read_cache(cache_dir: &FamilyDir, key: &str) -> Option<StoredDefinition> {
    let path = cache_dir.entry_path(key);
    let bytes = fs::read(&path).ok()?;
    let definition = bytes
        .split_at_checked(blake3::OUT_LEN)
        .filter(|(digest, payload)| *digest == cache_entry_digest(key, payload).as_bytes())
        .and_then(|(_, payload)| {
            bincode::options()
                .with_fixint_encoding()
                .deserialize(payload)
                .ok()
        });
    if definition.is_none() {
        discard_cache_entry(&path);
    } else {
        crate::cache::record_cache_file_access(&path);
    }
    definition
}

fn write_cache(cache_dir: &FamilyDir, key: &str, definition: &StoredDefinition) -> Result<()> {
    publish_cache_entry(cache_dir, key, |writer| {
        let mut payload = Vec::new();
        bincode::serialize_into(&mut payload, definition)
            .context("serialize parsed artifact payload")?;
        writer.write_all(cache_entry_digest(key, &payload).as_bytes())?;
        writer.write_all(&payload)?;
        Ok(())
    })
    .map(|_| ())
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

pub(crate) fn resolve_parsed_artifact_cache_dir_from_root(
    root: Option<&Path>,
) -> Option<FamilyDir> {
    root.map(|root| CacheFamily::ParsedFiles.dir(root))
}

pub(crate) fn resolve_parsed_artifact_cache_dir() -> Option<FamilyDir> {
    let root = resolve_source_root_cache_dir();
    resolve_parsed_artifact_cache_dir_from_root(root.as_deref())
}

pub(crate) fn parse_file_with_artifact_cache(
    path: &Path,
    cache_dir: Option<&FamilyDir>,
) -> Result<(String, StoredDefinition)> {
    let (file_name, definition, _) = parse_file_with_artifact_cache_status(path, cache_dir)?;
    Ok((file_name, definition))
}

pub(crate) fn parse_file_with_artifact_cache_status(
    path: &Path,
    cache_dir: Option<&FamilyDir>,
) -> Result<(String, StoredDefinition, ParsedArtifactCacheStatus)> {
    let source = std::fs::read_to_string(path)
        .with_context(|| format!("Failed to read file: {}", path.display()))?;
    parse_file_with_preloaded_source_status(path, source, cache_dir)
}

pub(crate) fn parse_file_from_hashed_source(
    file: HashedSourceRootFile<Vec<u8>>,
    cache_dir: Option<&FamilyDir>,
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
    cache_dir: Option<&FamilyDir>,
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
    cache_dir: Option<&FamilyDir>,
    source: &str,
    write_miss: bool,
) -> Result<(ParsedArtifact, ParsedArtifactCacheStatus)> {
    if let Some(definition) = get_in_memory(&cache_key)? {
        record_parsed_file_artifact_cache_hit();
        return Ok((definition, ParsedArtifactCacheStatus::Hit));
    }

    if let Some(cache_dir) = cache_dir
        && let Some(definition) = try_read_cache(cache_dir, &cache_key)
    {
        let definition = Arc::new(definition);
        insert_in_memory(cache_key, Arc::clone(&definition))?;
        record_parsed_file_artifact_cache_hit();
        return Ok((definition, ParsedArtifactCacheStatus::Hit));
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

    // A write that fails is skipped: the next compile misses this entry.
    if write_miss && let Some(cache_dir) = cache_dir {
        let _ = write_cache(cache_dir, &cache_key, &definition);
    }

    Ok((definition, ParsedArtifactCacheStatus::Miss))
}

pub(crate) fn persist_selected_artifact(
    cache_dir: &FamilyDir,
    file_name: &str,
    source_hash: &str,
    definition: &StoredDefinition,
) -> Result<()> {
    let key = artifact_cache_key(file_name, source_hash)?;
    if !cache_dir.entry_path(&key).is_file() {
        write_cache(cache_dir, &key, definition)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn valid_artifact_under_another_source_key_is_reparsed_and_replaced() {
        let temp = tempfile::tempdir().unwrap();
        let cache = CacheFamily::ParsedFiles.dir(temp.path());
        let path = temp.path().join("M.mo");
        let file_name = path.to_str().unwrap();
        let old = "model M Real x; end M;";
        let current = "model M Real y; end M;";
        let old_key = artifact_cache_key(file_name, &content_hash(old)).unwrap();
        let key = artifact_cache_key(file_name, &content_hash(current)).unwrap();
        let stale = rumoca_phase_parse::parse_to_ast(old, file_name).unwrap();
        write_cache(&cache, &old_key, &stale).unwrap();
        let old_bytes = fs::read(cache.entry_path(&old_key)).unwrap();
        publish_cache_entry(&cache, &key, |writer| {
            writer.write_all(&old_bytes)?;
            Ok(())
        })
        .unwrap();

        let (_, parsed, status) =
            parse_file_with_preloaded_source_status(&path, current.to_owned(), Some(&cache))
                .unwrap();
        assert_eq!(status, ParsedArtifactCacheStatus::Miss);
        assert!(parsed.classes["M"].components.contains_key("y"));
        assert_eq!(try_read_cache(&cache, &key).unwrap(), parsed);
        assert_eq!(try_read_cache(&cache, &old_key).unwrap(), stale);
    }

    #[test]
    fn damaged_artifact_is_rejected_before_decoding() {
        let temp = tempfile::tempdir().unwrap();
        let cache = CacheFamily::ParsedFiles.dir(temp.path());
        let ast = rumoca_phase_parse::parse_to_ast("model M end M;", "M.mo").unwrap();
        write_cache(&cache, "artifact", &ast).unwrap();
        let path = cache.entry_path("artifact");
        let mut bytes = fs::read(&path).unwrap();
        bytes[blake3::OUT_LEN] ^= 1;
        fs::write(&path, bytes).unwrap();
        assert!(try_read_cache(&cache, "artifact").is_none());
        assert!(!path.exists());
    }

    #[test]
    fn binary_cache_round_trip_preserves_optional_redeclare_identity_layout() {
        let mut definition =
            rumoca_phase_parse::parse_to_ast("model M\n  Real x;\nend M;\n", "redeclare-layout.mo")
                .expect("test source should parse");
        let class = definition.classes.get_mut("M").expect("model M");
        class.redeclare_target_def_id = Some(rumoca_core::DefId::new(42));
        let temp = tempfile::tempdir().expect("temporary cache directory");
        let cache_dir = CacheFamily::ParsedFiles.dir(temp.path());

        write_cache(&cache_dir, "artifact", &definition).expect("cache write should succeed");
        let restored = try_read_cache(&cache_dir, "artifact").expect("cache read should succeed");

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
        let cache_dir = CacheFamily::ParsedFiles.dir(temp.path());

        write_cache(&cache_dir, "artifact", &definition).expect("cache write should succeed");
        let restored = try_read_cache(&cache_dir, "artifact").expect("cache read should succeed");

        assert_eq!(restored, definition);
    }
}
