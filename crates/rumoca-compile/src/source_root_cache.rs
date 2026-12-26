use anyhow::{Context, Result};
use rayon::prelude::*;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::OnceLock;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use crate::cache_store::FamilyDir;
use crate::instrumentation::record_source_root_cache_result;
use crate::package_layout::{
    collect_source_root_source_files, invalid_modelica_child_dirs,
    validate_source_root_package_layout,
};
use crate::parsed_artifact_cache::{
    ParsedArtifactCacheStatus, parse_file_from_hashed_source,
    resolve_parsed_artifact_cache_dir_from_root,
};
use crate::session::ParsedSourceDocument;

const SOURCE_ROOT_CACHE_SCHEMA_VERSION: u32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceRootCacheStatus {
    Hit,
    Miss,
    Disabled,
}

#[derive(Debug, Clone)]
pub struct ParsedSourceRoot {
    pub documents: Vec<ParsedSourceDocument>,
    pub file_count: usize,
    pub cache_status: SourceRootCacheStatus,
    pub cache_key: String,
    pub cache_file: Option<PathBuf>,
    pub timing: SourceRootCacheTiming,
    /// Unknown string escapes accepted by
    /// [`parse_source_root_with_string_escape_policy`], in file order. Empty
    /// for a strict parse.
    pub string_escape_warnings: Vec<rumoca_phase_parse::StringEscapeWarning>,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct SourceRootCacheTiming {
    pub collect_files_ms: u64,
    pub hash_inputs_ms: u64,
    pub cache_lookup_ms: u64,
    pub cache_deserialize_ms: u64,
    pub parse_files_ms: u64,
    pub validate_layout_ms: u64,
    pub cache_write_ms: u64,
    pub total_ms: u64,
}

#[derive(Debug, Clone)]
pub(crate) struct HashedSourceRootFile<Contents = ()> {
    path: PathBuf,
    source_hash: String,
    contents: Contents,
}

impl<Contents> HashedSourceRootFile<Contents> {
    pub(crate) fn path(&self) -> &Path {
        &self.path
    }

    pub(crate) fn source_hash(&self) -> &str {
        &self.source_hash
    }
}

impl HashedSourceRootFile {
    /// Restore the bytes only while they still match this file inventory.
    pub(crate) fn read_verified(&self) -> Result<HashedSourceRootFile<Vec<u8>>> {
        let contents = fs::read(&self.path)
            .with_context(|| format!("Failed to read file: {}", self.path.display()))?;
        anyhow::ensure!(
            blake3::hash(&contents).to_hex().as_str() == self.source_hash,
            "selected source changed after fingerprinting: {}",
            self.path.display(),
        );
        Ok(HashedSourceRootFile {
            path: self.path.clone(),
            source_hash: self.source_hash.clone(),
            contents,
        })
    }
}

impl HashedSourceRootFile<Vec<u8>> {
    pub(crate) fn into_source(self) -> Result<String> {
        String::from_utf8(self.contents)
            .with_context(|| format!("Failed to read file: {}", self.path.display()))
    }
}

#[derive(Debug, Clone)]
pub(crate) struct SourceRootInputHash<Contents = ()> {
    pub(crate) cache_key: String,
    pub(crate) files: Vec<HashedSourceRootFile<Contents>>,
}

fn cache_exe_fingerprint() -> Result<String> {
    let path = std::env::current_exe().context("resolve current executable")?;
    let metadata = fs::metadata(&path)
        .with_context(|| format!("read compiler executable metadata: {}", path.display()))?;
    let modified = metadata
        .modified()
        .with_context(|| format!("read compiler executable modified time: {}", path.display()))
        .and_then(system_time_to_nanos)?;
    Ok(format!(
        "{}:{}:{}:{}",
        path.display(),
        metadata.len(),
        modified.as_secs(),
        modified.subsec_nanos()
    ))
}

// The compiler's source digest, fixed when this binary was built (build.rs);
// "packaged" for a build without the repository (#995).
include!(concat!(env!("OUT_DIR"), "/compiler_build_key.rs"));

/// The digest of the sources this binary was built from, if it was built
/// from the repository.
fn compiler_source_fingerprint() -> Option<&'static str> {
    (COMPILER_BUILD_FINGERPRINT != "packaged").then_some(COMPILER_BUILD_FINGERPRINT)
}

pub(crate) fn source_root_cache_compiler_version() -> Result<String> {
    static CACHED: OnceLock<Result<String, String>> = OnceLock::new();

    match CACHED.get_or_init(|| {
        source_root_cache_compiler_version_uncached().map_err(|error| format!("{error:#}"))
    }) {
        Ok(version) => Ok(version.clone()),
        Err(error) => Err(anyhow::anyhow!(error.clone())),
    }
}

fn source_root_cache_compiler_version_uncached() -> Result<String> {
    if let Some(source_fingerprint) = compiler_source_fingerprint() {
        return Ok(format!(
            "rumoca-compile/{}/src:{}",
            env!("CARGO_PKG_VERSION"),
            source_fingerprint
        ));
    }

    Ok(format!(
        "rumoca-compile/{}/exe:{}",
        env!("CARGO_PKG_VERSION"),
        cache_exe_fingerprint()?
    ))
}

fn system_time_to_nanos(time: SystemTime) -> Result<Duration> {
    time.duration_since(UNIX_EPOCH).map_err(|error| {
        anyhow::anyhow!(
            "compiler timestamp precedes Unix epoch by {:?}",
            error.duration()
        )
    })
}

/// Strict replay skips layout validation. A new entity below a child missing
/// package.mo can change that validation without changing any selected file.
fn layout_inputs(root: &Path, files: &[PathBuf]) -> Result<Vec<PathBuf>> {
    let mut invalid = Vec::new();
    if root.is_dir() {
        for file in files {
            if file.file_name().is_some_and(|name| name == "package.mo")
                && let Some(dir) = file.parent()
            {
                invalid.extend(invalid_modelica_child_dirs(dir)?);
            }
        }
    }
    Ok(invalid)
}

fn collect_modelica_files(path: &Path) -> std::io::Result<Vec<PathBuf>> {
    collect_source_root_source_files(path).map_err(|err| std::io::Error::other(err.to_string()))
}

/// A file or directory's key path relative to the source root. Everything the
/// walk found is spelled under `path`, so the root is canonicalized once and the
/// prefix stripped as written; canonicalizing every entry cost one `readlink`
/// per path component per file (#152: about 80k per MSL compile). Only a path
/// not spelled under the root is canonicalized.
fn source_root_relative(path: &Path, canonical_root: &Path, entry: &Path) -> String {
    if let Ok(rel) = entry.strip_prefix(path) {
        return rel.to_string_lossy().to_string();
    }
    let canonical = fs::canonicalize(entry).unwrap_or_else(|_| entry.to_path_buf());
    canonical
        .strip_prefix(canonical_root)
        .unwrap_or(&canonical)
        .to_string_lossy()
        .to_string()
}

fn hash_source_root_inputs<Contents: Send>(
    path: &Path,
    files: &[PathBuf],
    capture: impl Fn(Vec<u8>) -> Contents + Sync,
) -> Result<SourceRootInputHash<Contents>> {
    let canonical_root = fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
    let invalid_dirs = layout_inputs(path, files)?;
    crate::parallelism::ensure_worker_pool();
    let entries = files
        .par_iter()
        .map(|file| {
            let rel = source_root_relative(path, &canonical_root, file);
            let bytes = fs::read(file)?;
            let digest = blake3::hash(&bytes);
            let size = bytes.len() as u64;
            let input = HashedSourceRootFile {
                path: file.clone(),
                source_hash: digest.to_hex().to_string(),
                contents: capture(bytes),
            };
            Ok((input, rel, size, digest))
        })
        .collect::<std::io::Result<Vec<_>>>()?;
    let mut sorted = entries.iter().collect::<Vec<_>>();
    sorted.sort_by(|a, b| a.1.cmp(&b.1));

    let mut hasher = blake3::Hasher::new();
    hasher.update(format!("schema={}\n", SOURCE_ROOT_CACHE_SCHEMA_VERSION).as_bytes());
    hasher.update(format!("compiler={}\n", source_root_cache_compiler_version()?).as_bytes());
    let root = canonical_root.as_os_str().as_encoded_bytes();
    hasher.update(&(root.len() as u64).to_le_bytes());
    hasher.update(root);
    hasher.update(&(invalid_dirs.len() as u64).to_le_bytes());
    for dir in invalid_dirs {
        let rel = source_root_relative(path, &canonical_root, &dir);
        hasher.update(&(rel.len() as u64).to_le_bytes());
        hasher.update(rel.as_bytes());
    }
    for (_, rel, size, digest) in sorted {
        hasher.update(&(rel.len() as u64).to_le_bytes());
        hasher.update(rel.as_bytes());
        hasher.update(&size.to_le_bytes());
        hasher.update(digest.as_bytes());
    }

    Ok(SourceRootInputHash {
        cache_key: hasher.finalize().to_hex().to_string(),
        files: entries.into_iter().map(|(file, ..)| file).collect(),
    })
}

/// Fingerprint a root's complete inventory before opening any parsed artifacts.
pub(crate) fn fingerprint_source_root(path: &Path) -> Result<SourceRootInputHash> {
    let files = collect_modelica_files(path)
        .with_context(|| format!("collect .mo files under {}", path.display()))?;
    hash_source_root_inputs(path, &files, drop)
        .with_context(|| format!("fingerprint {}", path.display()))
}

fn absolutize_cache_path(path: PathBuf) -> PathBuf {
    if path.is_absolute() {
        return path;
    }
    match std::env::current_dir() {
        Ok(cwd) => cwd.join(path),
        Err(_) => path,
    }
}

#[cfg(any(target_os = "windows", target_os = "macos", unix))]
fn home_dir() -> Option<PathBuf> {
    #[cfg(windows)]
    {
        if let Some(profile) = std::env::var_os("USERPROFILE") {
            let profile = PathBuf::from(profile);
            if !profile.as_os_str().is_empty() {
                return Some(profile);
            }
        }

        let drive = std::env::var_os("HOMEDRIVE");
        let path = std::env::var_os("HOMEPATH");
        if let (Some(drive), Some(path)) = (drive, path) {
            let mut root = PathBuf::from(drive);
            root.push(path);
            if !root.as_os_str().is_empty() {
                return Some(root);
            }
        }
        None
    }
    #[cfg(not(windows))]
    {
        std::env::var_os("HOME")
            .map(PathBuf::from)
            .filter(|path| !path.as_os_str().is_empty())
    }
}

fn default_cache_root_dir() -> PathBuf {
    #[cfg(target_os = "windows")]
    {
        if let Some(local_app_data) = std::env::var_os("LOCALAPPDATA") {
            let base = PathBuf::from(local_app_data);
            if !base.as_os_str().is_empty() {
                return base.join("Rumoca");
            }
        }
        if let Some(home) = home_dir() {
            return home.join("AppData").join("Local").join("Rumoca");
        }
    }

    #[cfg(target_os = "macos")]
    {
        if let Some(home) = home_dir() {
            return home.join("Library").join("Caches").join("rumoca");
        }
    }

    #[cfg(all(unix, not(target_os = "macos")))]
    {
        if let Some(xdg_cache_home) = std::env::var_os("XDG_CACHE_HOME") {
            let base = PathBuf::from(xdg_cache_home);
            if !base.as_os_str().is_empty() {
                return absolutize_cache_path(base).join("rumoca");
            }
        }
        if let Some(home) = home_dir() {
            return home.join(".cache").join("rumoca");
        }
    }

    std::env::temp_dir().join("rumoca")
}

pub(crate) fn resolve_cache_root_dir_from_override(
    override_dir: Option<PathBuf>,
) -> Option<PathBuf> {
    if let Some(path) = override_dir {
        if path.as_os_str().is_empty() {
            return None;
        }
        return Some(absolutize_cache_path(path));
    }
    Some(default_cache_root_dir())
}

/// Process-wide cache-root override, set once from the CLI (`--cache-dir`)
/// instead of an environment variable. `None` (unset) means the platform default.
static CACHE_ROOT_OVERRIDE: OnceLock<PathBuf> = OnceLock::new();

/// Set the cache-root override for this process. Call once at startup, before
/// any compilation touches the cache. A later call is ignored.
pub fn set_cache_root_override(dir: PathBuf) {
    let _ = CACHE_ROOT_OVERRIDE.set(dir);
}

fn cache_root_override() -> Option<PathBuf> {
    CACHE_ROOT_OVERRIDE.get().cloned()
}

pub(crate) fn resolve_cache_root_dir() -> PathBuf {
    resolve_cache_root_dir_from_override(cache_root_override())
        .unwrap_or_else(default_cache_root_dir)
}

fn resolve_source_root_cache_dir_from_override(override_dir: Option<PathBuf>) -> Option<PathBuf> {
    resolve_cache_root_dir_from_override(override_dir)
        .map(|root| root.join(crate::cache_store::STORE_DIR))
}

pub fn resolve_source_root_cache_dir() -> Option<PathBuf> {
    resolve_source_root_cache_dir_from_override(cache_root_override())
}

fn elapsed_ms(started: Instant) -> u64 {
    started.elapsed().as_millis() as u64
}

fn usable_cache_dir(cache_dir: Option<FamilyDir>) -> Option<FamilyDir> {
    let cache_dir = cache_dir?;
    fs::create_dir_all(cache_dir.path()).ok()?;
    Some(cache_dir)
}

fn load_source_root_documents_from_artifact_cache(
    files: Vec<HashedSourceRootFile<Vec<u8>>>,
    cache_dir: Option<&FamilyDir>,
    write_misses: bool,
) -> Result<(Vec<ParsedSourceDocument>, usize)> {
    let docs = files
        .into_par_iter()
        .map(|file| parse_file_from_hashed_source(file, cache_dir, write_misses))
        .collect::<Result<Vec<_>>>()?;
    let parsed_files = docs
        .iter()
        .filter(|(_, status)| *status == ParsedArtifactCacheStatus::Miss)
        .count();
    Ok((
        docs.into_iter().map(|(document, _)| document).collect(),
        parsed_files,
    ))
}

pub fn parse_source_root_with_cache_in(
    path: &Path,
    cache_dir: Option<&Path>,
) -> Result<ParsedSourceRoot> {
    parse_source_root_with_artifacts(path, cache_dir, true)
}

/// Load the full root for a strict compile whose checked selection will
/// publish the parsed artifacts it used.
pub fn parse_source_root_for_selection(path: &Path) -> Result<ParsedSourceRoot> {
    let cache_dir = resolve_source_root_cache_dir();
    parse_source_root_with_artifacts(path, cache_dir.as_deref(), false)
}

fn parse_source_root_with_artifacts(
    path: &Path,
    cache_dir: Option<&Path>,
    write_misses: bool,
) -> Result<ParsedSourceRoot> {
    let total_started = Instant::now();
    let mut timing = SourceRootCacheTiming::default();

    let collect_started = Instant::now();
    let files = collect_modelica_files(path)
        .with_context(|| format!("collect .mo files under {}", path.display()))?;
    timing.collect_files_ms = elapsed_ms(collect_started);

    let hash_started = Instant::now();
    let input_hash = hash_source_root_inputs(path, &files, std::convert::identity)
        .with_context(|| format!("fingerprint {}", path.display()))?;
    timing.hash_inputs_ms = elapsed_ms(hash_started);
    let parsed_artifact_cache_dir =
        usable_cache_dir(resolve_parsed_artifact_cache_dir_from_root(cache_dir));
    let load_started = Instant::now();
    let (docs, parsed_files) = load_source_root_documents_from_artifact_cache(
        input_hash.files,
        parsed_artifact_cache_dir.as_ref(),
        write_misses,
    )
    .with_context(|| format!("parse source-root files under {}", path.display()))?;
    let load_ms = elapsed_ms(load_started);
    if parsed_files == 0 {
        timing.cache_deserialize_ms = load_ms;
    } else {
        timing.parse_files_ms = load_ms;
    }
    let validate_started = Instant::now();
    validate_source_root_package_layout(path, &docs)?;
    timing.validate_layout_ms = elapsed_ms(validate_started);
    let cache_status = match (parsed_artifact_cache_dir.is_some(), parsed_files == 0) {
        (true, true) => SourceRootCacheStatus::Hit,
        (true, false) => SourceRootCacheStatus::Miss,
        (false, _) => SourceRootCacheStatus::Disabled,
    };
    record_source_root_cache_result(cache_status, parsed_files);
    timing.total_ms = elapsed_ms(total_started);
    Ok(ParsedSourceRoot {
        documents: docs,
        file_count: files.len(),
        cache_status,
        cache_key: input_hash.cache_key,
        cache_file: None,
        timing,
        string_escape_warnings: Vec::new(),
    })
}

pub fn parse_source_root_with_cache(path: &Path) -> Result<ParsedSourceRoot> {
    parse_source_root_with_cache_in(path, resolve_source_root_cache_dir().as_deref())
}

/// Parse a source root with an explicit string-escape policy.
///
/// A strict parse is the regular loader without an on-disk cache directory.
/// An OpenModelica parse bypasses the strict parsed-artifact cache and
/// reparses every collected file with the requested policy.
/// File collection, source-root hashing, per-file parsing (without document
/// extension expansion), and package-layout validation match the regular
/// source-root loader. The accepted escapes are returned in
/// [`ParsedSourceRoot::string_escape_warnings`]; source bytes are never
/// rewritten.
pub fn parse_source_root_with_string_escape_policy(
    path: &Path,
    policy: rumoca_phase_parse::StringEscapePolicy,
) -> Result<ParsedSourceRoot> {
    if policy == rumoca_phase_parse::StringEscapePolicy::Strict {
        return parse_source_root_with_cache_in(path, None);
    }

    let total_started = Instant::now();
    let mut timing = SourceRootCacheTiming::default();

    let collect_started = Instant::now();
    let files = collect_modelica_files(path)
        .with_context(|| format!("collect .mo files under {}", path.display()))?;
    timing.collect_files_ms = elapsed_ms(collect_started);

    let hash_started = Instant::now();
    let input_hash = hash_source_root_inputs(path, &files, std::convert::identity)
        .with_context(|| format!("fingerprint {}", path.display()))?;
    timing.hash_inputs_ms = elapsed_ms(hash_started);

    let parse_started = Instant::now();
    let parsed = input_hash
        .files
        .into_par_iter()
        .map(|file| {
            let file_name = file.path.to_string_lossy().to_string();
            let source = file.into_source()?;
            let (definition, warnings) =
                rumoca_phase_parse::parse_to_ast_with_string_escape_policy(
                    &source, &file_name, policy,
                )
                .map_err(|errors| {
                    anyhow::anyhow!(
                        "{}",
                        rumoca_phase_parse::format_parse_errors(&errors, &file_name, &source)
                    )
                })
                .with_context(|| format!("Failed to parse file: {file_name}"))?;
            Ok((
                ParsedSourceDocument::from_parsed(file_name, source.into(), definition),
                warnings,
            ))
        })
        .collect::<Result<Vec<_>>>()
        .with_context(|| format!("parse source-root files under {}", path.display()))?;
    let (docs, string_escape_warnings): (Vec<_>, Vec<_>) = parsed.into_iter().unzip();
    let string_escape_warnings = string_escape_warnings.into_iter().flatten().collect();
    timing.parse_files_ms = elapsed_ms(parse_started);

    let validate_started = Instant::now();
    validate_source_root_package_layout(path, &docs)?;
    timing.validate_layout_ms = elapsed_ms(validate_started);

    record_source_root_cache_result(SourceRootCacheStatus::Disabled, files.len());
    timing.total_ms = elapsed_ms(total_started);
    Ok(ParsedSourceRoot {
        documents: docs,
        file_count: files.len(),
        cache_status: SourceRootCacheStatus::Disabled,
        cache_key: input_hash.cache_key,
        cache_file: None,
        timing,
        string_escape_warnings,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse::parse_files_parallel_with_cache_statuses;
    use crate::source_roots::PackageLayoutError;

    #[test]
    fn a_root_snapshot_parses_the_bytes_it_fingerprinted() {
        let root = tempfile::tempdir().unwrap();
        let path = root.path().join("Probe.mo");
        fs::write(&path, "model Probe Real before; end Probe;").unwrap();
        let inventory = fingerprint_source_root(&path).unwrap();
        let snapshot =
            hash_source_root_inputs(&path, std::slice::from_ref(&path), std::convert::identity)
                .unwrap();
        assert_eq!(inventory.cache_key, snapshot.cache_key);

        fs::write(&path, "model Probe Real after; end Probe;").unwrap();
        assert!(inventory.files[0].read_verified().is_err());
        let (parsed, _) =
            load_source_root_documents_from_artifact_cache(snapshot.files, None, false).unwrap();
        assert_eq!(parsed[0].source(), "model Probe Real before; end Probe;");
        let class = &parsed[0].definition().classes["Probe"];
        assert!(class.components.contains_key("before"));
        assert!(!class.components.contains_key("after"));

        let mut session = crate::session::Session::default();
        session.replace_in_memory_source_set(
            "probe",
            crate::session::SourceRootKind::External,
            parsed,
            None,
        );
        let source = session
            .document_source_text(&path.to_string_lossy())
            .unwrap();
        assert_eq!(source.as_ref(), "model Probe Real before; end Probe;");
    }

    #[test]
    fn strict_inventory_tracks_layout_failures_without_invalidating_for_resources() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("Lib");
        let child = root.join("Resources");
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join("package.mo"), "package Lib end Lib;").unwrap();
        let valid = fingerprint_source_root(&root).unwrap();

        fs::create_dir_all(child.join("Images")).unwrap();
        fs::write(child.join("Images/logo.svg"), "<svg/>").unwrap();
        assert_eq!(
            valid.cache_key,
            fingerprint_source_root(&root).unwrap().cache_key
        );

        let unowned = child.join("Probe.mo");
        fs::write(&unowned, "model Probe end Probe;").unwrap();
        let broken = fingerprint_source_root(&root).unwrap();
        assert_eq!(broken.files.len(), valid.files.len());
        assert_ne!(broken.cache_key, valid.cache_key);
        let error = parse_source_root_with_cache_in(&root, None).unwrap_err();
        let layout = error.downcast_ref::<PackageLayoutError>().unwrap();
        assert_eq!(layout.diagnostics()[0].code.as_deref(), Some("PKG-006"));

        fs::remove_file(unowned).unwrap();
        assert_eq!(
            valid.cache_key,
            fingerprint_source_root(&root).unwrap().cache_key
        );
    }

    #[test]
    fn partial_root_reload_counts_only_freshly_parsed_sources() {
        let root = tempfile::tempdir().unwrap();
        let store = tempfile::tempdir().unwrap();
        let cache = resolve_parsed_artifact_cache_dir_from_root(Some(store.path()));
        let files = [root.path().join("A.mo"), root.path().join("B.mo")];
        fs::write(&files[0], "model A end A;").unwrap();
        fs::write(&files[1], "model B Real x; end B;").unwrap();
        let reload = || {
            let inputs =
                hash_source_root_inputs(root.path(), &files, std::convert::identity).unwrap();
            load_source_root_documents_from_artifact_cache(inputs.files, cache.as_ref(), true)
                .unwrap()
        };
        assert_eq!(reload().1, 2);
        fs::write(&files[1], "model B Real y; end B;").unwrap();
        let (docs, parsed) = reload();
        assert_eq!(parsed, 1);
        assert!(
            docs[1].definition().classes["B"]
                .components
                .contains_key("y")
        );
        assert_eq!(reload().1, 0);
    }

    #[test]
    fn compiler_timestamp_rejects_pre_epoch_time() {
        let error = system_time_to_nanos(SystemTime::UNIX_EPOCH - Duration::from_secs(1))
            .expect_err("pre-epoch compiler timestamp should fail");

        assert!(format!("{error:#}").contains("compiler timestamp precedes Unix epoch"));
    }

    /// #995: the cache key names the compiler this binary was built from. A
    /// source file added to the tree after the build (as when a worktree
    /// moves to another commit under a built binary) must not change it, or
    /// two different compilers would share cache entries.
    #[test]
    fn compiler_cache_key_is_fixed_at_build_and_ignores_the_tree_on_disk() {
        let before = source_root_cache_compiler_version_uncached().expect("key");
        assert!(
            before.contains(&format!("/src:{COMPILER_BUILD_FINGERPRINT}")),
            "a repository build keys on its build-time digest: {before}"
        );
        let crates = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("crates/")
            .to_path_buf();
        let probe = tempfile::Builder::new()
            .prefix(".cache-key-probe-")
            .tempdir_in(&crates)
            .expect("probe dir under crates/");
        std::fs::write(probe.path().join("moved.rs"), "pub fn moved() {}\n").expect("probe");
        let after = source_root_cache_compiler_version_uncached().expect("key");
        drop(probe);
        assert_eq!(before, after, "the key followed the tree, not the binary");
    }

    #[test]
    fn source_root_cache_hits_after_first_parse() {
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("lib");
        let cache_dir = temp.path().join("cache");
        std::fs::create_dir_all(&lib_dir).expect("mkdir");
        std::fs::write(
            lib_dir.join("package.mo"),
            "package Lib\n  model M\n    Real x;\n  equation\n    der(x)=1;\n  end M;\nend Lib;",
        )
        .expect("write package");

        let first =
            parse_source_root_with_cache_in(&lib_dir, Some(&cache_dir)).expect("first parse");
        assert_eq!(first.cache_status, SourceRootCacheStatus::Miss);
        assert_eq!(first.file_count, 1);
        assert!(
            first.timing.total_ms
                >= first.timing.collect_files_ms
                    + first.timing.hash_inputs_ms
                    + first.timing.parse_files_ms
                    + first.timing.validate_layout_ms
                    + first.timing.cache_write_ms
        );

        let second =
            parse_source_root_with_cache_in(&lib_dir, Some(&cache_dir)).expect("second parse");
        assert_eq!(second.cache_status, SourceRootCacheStatus::Hit);
        assert_eq!(second.file_count, 1);
        assert!(
            second.timing.total_ms
                >= second.timing.collect_files_ms
                    + second.timing.hash_inputs_ms
                    + second.timing.cache_lookup_ms
                    + second.timing.cache_deserialize_ms
                    + second.timing.validate_layout_ms
        );
        assert!(second.cache_file.is_none());
    }

    #[test]
    fn explicit_escape_policy_source_root_bypasses_strict_ast_cache_and_keeps_text() {
        use rumoca_phase_parse::StringEscapePolicy;

        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("lib");
        std::fs::create_dir_all(&lib_dir).expect("mkdir");
        let package_path = lib_dir.join("package.mo");
        let source = "package Lib\n  model Text\n    parameter String label = \"café\\q\";\n  end Text;\nend Lib;\n";
        std::fs::write(&package_path, source).expect("write package");

        let compatible =
            parse_source_root_with_string_escape_policy(&lib_dir, StringEscapePolicy::OpenModelica)
                .expect("OpenModelica source-root parser accepts unknown escape");
        assert_eq!(compatible.file_count, 1);
        assert_eq!(compatible.documents.len(), 1);
        assert_eq!(compatible.cache_status, SourceRootCacheStatus::Disabled);
        assert_eq!(std::fs::read_to_string(&package_path).unwrap(), source);
        assert!(
            compatible.documents[0]
                .definition()
                .classes
                .contains_key("Lib")
        );
        let escape_start = source.find("\\q").expect("unknown escape");
        assert_eq!(compatible.string_escape_warnings.len(), 1);
        let warning = &compatible.string_escape_warnings[0];
        assert_eq!(warning.file_name, package_path.to_string_lossy());
        assert_eq!(
            (warning.byte_start, warning.byte_end),
            (escape_start, escape_start + 2)
        );
        assert!(parse_source_root_with_cache_in(&lib_dir, None).is_err());

        let strict_dir = temp.path().join("strict-lib");
        std::fs::create_dir_all(&strict_dir).expect("mkdir strict root");
        let strict_path = strict_dir.join("package.mo");
        let strict_source = "package StrictLib\n  model Text\n    parameter String label = \"line\\n\";\n  end Text;\nend StrictLib;\n";
        std::fs::write(&strict_path, strict_source).expect("write strict package");
        let existing = parse_source_root_with_cache_in(&strict_dir, None)
            .expect("existing strict source-root parser");
        let explicit =
            parse_source_root_with_string_escape_policy(&strict_dir, StringEscapePolicy::Strict)
                .expect("explicit strict source-root parser");
        assert_eq!(explicit.cache_status, SourceRootCacheStatus::Disabled);
        assert!(explicit.string_escape_warnings.is_empty());
        assert_eq!(explicit.file_count, existing.file_count);
        assert_eq!(explicit.documents.len(), existing.documents.len());
        assert_eq!(
            explicit.documents[0].definition(),
            existing.documents[0].definition()
        );
    }

    #[test]
    fn explicit_escape_policy_source_root_parses_files_like_the_strict_loader() {
        use rumoca_phase_parse::StringEscapePolicy;

        // Source-root files are parsed as written: the strict loader does not
        // expand document extensions such as `jacobian(...)`.
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("JacLib");
        std::fs::create_dir_all(&lib_dir).expect("mkdir");
        let source = "package JacLib\n  function f\n    input Real x;\n    output Real y;\n  algorithm\n    y := 2*x;\n  end f;\n  model Probe\n    Real x = 1;\n    Real J[1, 1] = jacobian(f(x), x);\n  end Probe;\nend JacLib;\n";
        std::fs::write(lib_dir.join("package.mo"), source).expect("write package");

        let strict = parse_source_root_with_cache_in(&lib_dir, None).expect("strict loader");
        let compatible =
            parse_source_root_with_string_escape_policy(&lib_dir, StringEscapePolicy::OpenModelica)
                .expect("OpenModelica source-root parser");
        assert_eq!(
            format!("{:?}", compatible.documents),
            format!("{:?}", strict.documents)
        );
    }

    #[test]
    fn resolve_source_root_cache_dir_is_absolute_and_stable() {
        let path = resolve_source_root_cache_dir().expect("cache dir should resolve by default");
        assert!(path.is_absolute(), "cache dir must be absolute: {path:?}");
        assert_eq!(
            path.file_name().and_then(|name| name.to_str()),
            Some(crate::cache_store::STORE_DIR)
        );
    }

    #[test]
    fn resolve_source_root_cache_dir_uses_override_and_appends_source_root_dir() {
        let path =
            resolve_source_root_cache_dir_from_override(Some(PathBuf::from("custom-cache-root")))
                .expect("override should resolve");
        assert!(
            path.is_absolute(),
            "override should resolve to absolute path"
        );
        assert_eq!(
            path.file_name().and_then(|name| name.to_str()),
            Some(crate::cache_store::STORE_DIR)
        );
        assert_eq!(
            path.parent()
                .and_then(|parent| parent.file_name())
                .and_then(|name| name.to_str()),
            Some("custom-cache-root")
        );
    }

    #[test]
    fn resolve_source_root_cache_dir_empty_override_disables_cache() {
        let path = resolve_source_root_cache_dir_from_override(Some(PathBuf::new()));
        assert!(path.is_none(), "empty override should disable cache");
    }

    #[test]
    fn parse_source_root_with_cache_falls_back_when_cache_path_is_unusable() {
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("lib");
        std::fs::create_dir_all(&lib_dir).expect("mkdir");
        std::fs::write(
            lib_dir.join("package.mo"),
            "package Lib model M Real x; equation der(x)=1; end M; end Lib;",
        )
        .expect("write package");

        let blocked_path = temp.path().join("blocked-cache-path");
        std::fs::write(&blocked_path, "this is a file, not a directory").expect("write file");

        let parsed = parse_source_root_with_cache_in(&lib_dir, Some(&blocked_path))
            .expect("cache failure should not fail parsing");
        assert_eq!(parsed.cache_status, SourceRootCacheStatus::Disabled);
        assert_eq!(parsed.file_count, 1);
        assert!(parsed.cache_file.is_none());
    }

    #[test]
    fn parse_source_root_with_cache_ignores_non_package_resource_mo_files() {
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("lib");
        let cache_dir = temp.path().join("cache");
        std::fs::create_dir_all(lib_dir.join("Resources/Images/Docs")).expect("mkdir");
        std::fs::write(lib_dir.join("package.mo"), "package Lib\nend Lib;").expect("write package");
        std::fs::write(lib_dir.join("A.mo"), "within Lib;\nmodel A\nend A;").expect("write child");
        std::fs::write(
            lib_dir.join("Resources/Images/Docs/Demo.mo"),
            "model Demo\nend Demo;",
        )
        .expect("write resource demo");

        let parsed = parse_source_root_with_cache_in(&lib_dir, Some(&cache_dir)).expect("parse");
        assert_eq!(parsed.file_count, 2);
        assert_eq!(parsed.documents.len(), 2);
        assert!(
            parsed
                .documents
                .iter()
                .all(|document| !document.uri().contains("Resources/Images/Docs/Demo.mo")),
            "resource .mo outside package tree must not be parsed as a source-root entity"
        );
    }

    #[test]
    fn parse_source_root_with_cache_keeps_top_level_wrapper_mo_files() {
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("lib");
        let cache_dir = temp.path().join("cache");
        std::fs::create_dir_all(lib_dir.join("Pkg")).expect("mkdir");
        std::fs::write(
            lib_dir.join("Complex.mo"),
            "within ; operator record Complex end Complex;",
        )
        .expect("write wrapper root file");
        std::fs::write(
            lib_dir.join("Pkg/package.mo"),
            "within ; package Pkg end Pkg;",
        )
        .expect("write package");
        std::fs::write(lib_dir.join("Pkg/A.mo"), "within Pkg; model A end A;")
            .expect("write child");

        let parsed = parse_source_root_with_cache_in(&lib_dir, Some(&cache_dir)).expect("parse");
        assert_eq!(parsed.file_count, 3);
        assert!(
            parsed
                .documents
                .iter()
                .any(|document| document.uri().ends_with("Complex.mo")),
            "top-level wrapper-root .mo files must be kept"
        );
    }

    #[test]
    fn parse_source_root_with_cache_preserves_package_layout_error_type() {
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("Pkg");
        std::fs::create_dir_all(&lib_dir).expect("mkdir");
        std::fs::write(lib_dir.join("package.mo"), "package Pkg end Pkg;").expect("write package");
        std::fs::write(lib_dir.join("A.mo"), "model A end A;").expect("write child");

        let err =
            parse_source_root_with_cache_in(&lib_dir, None).expect_err("missing within must fail");
        let layout = err
            .downcast_ref::<PackageLayoutError>()
            .expect("package layout error type must be preserved");
        assert_eq!(layout.diagnostics()[0].code.as_deref(), Some("PKG-009"));
    }

    #[test]
    fn source_root_miss_reuses_unchanged_parsed_file_artifacts() {
        let temp = tempfile::tempdir().expect("tempdir");
        let lib_dir = temp.path().join("Lib");
        let cache_dir = temp.path().join("cache");
        std::fs::create_dir_all(&lib_dir).expect("mkdir");
        std::fs::write(
            lib_dir.join("package.mo"),
            "package Lib\n  model A\n    Real x;\n  end A;\nend Lib;",
        )
        .expect("write package");
        std::fs::write(
            lib_dir.join("B.mo"),
            "within Lib;\nmodel B\n  Real y;\nend B;",
        )
        .expect("write B");

        let first =
            parse_source_root_with_cache_in(&lib_dir, Some(&cache_dir)).expect("first parse");
        assert_eq!(first.cache_status, SourceRootCacheStatus::Miss);

        std::fs::write(
            lib_dir.join("B.mo"),
            "within Lib;\nmodel B\n  Real y;\n  Real z;\nend B;",
        )
        .expect("update B");
        let parsed_artifact_cache_dir =
            resolve_parsed_artifact_cache_dir_from_root(Some(&cache_dir))
                .expect("parsed artifact cache dir");
        let files = [lib_dir.join("package.mo"), lib_dir.join("B.mo")];
        let statuses =
            parse_files_parallel_with_cache_statuses(&files, Some(&parsed_artifact_cache_dir))
                .expect("parse with statuses");
        assert_eq!(
            statuses
                .iter()
                .map(|(_, _, status)| *status)
                .collect::<Vec<_>>(),
            vec![
                crate::parsed_artifact_cache::ParsedArtifactCacheStatus::Hit,
                crate::parsed_artifact_cache::ParsedArtifactCacheStatus::Miss
            ],
            "the changed source-root file should be reparsed while unchanged files reuse cached ASTs"
        );
    }
}
