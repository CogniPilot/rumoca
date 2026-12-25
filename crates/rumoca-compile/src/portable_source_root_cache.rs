//! Portable source-root cache construction for detached compiler clients.
//!
//! Unlike the compiler's fingerprinted on-disk cache, this cache is a
//! self-contained, versioned snapshot wrapped in gzip. It carries each
//! document's retained text and, optionally, its parsed tree:
//! - a cache scoped to one model (`write_model_source_root_cache`) keeps the
//!   trees, so a client loads that model's library without parsing it;
//! - a whole-roots cache keeps text only (trees are about 8 times the text,
//!   and a library-wide download would grow by that much), and its documents
//!   are parsed on load.
//!
//! Either way the snapshot is keyed to the compiler that wrote it, and one
//! from any other compiler is refused by name, never re-parsed in silence.
//!
//! Trust boundary: a decoded tree is taken as is. Its spans aren't checked
//! against the text it carries. That holds while a snapshot comes from the
//! same build as the compiler reading it and is served beside it (the tree
//! key, plus the manifest's digest of the file). A snapshot from anywhere
//! else is not an input this module validates.

use std::ffi::OsStr;
use std::fs;
use std::io::Write;
use std::path::{Component, Path, PathBuf};
use std::sync::Arc;

use anyhow::{Context, Result, bail, ensure};
use bincode::Options;
use flate2::{Compression, write::GzEncoder};
use rayon::prelude::*;
use rumoca_ir_ast::StoredDefinition;

use crate::session::ParsedSourceDocument;

const SNAPSHOT_HEADER: &[u8] = b"rumoca-source-roots\0\x02";

// The compiler identity a snapshot's parsed trees belong to: the compiler
// version and a digest of the syntax tree and parser crates (build.rs).
include!(concat!(env!("OUT_DIR"), "/snapshot_tree_key.rs"));

/// Whether a snapshot keeps each document's parsed tree beside its text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SnapshotTrees {
    /// Text only: small, and parsed on load (a whole-roots cache).
    Text,
    /// Text and trees: loaded without parsing (a cache scoped to one model).
    Parsed,
}

/// Parse `sources` (uri, text), refusing any that doesn't parse, and encode
/// their text in the current wire format.
pub fn encode_source_root_snapshot(sources: &[(String, String)]) -> Result<Vec<u8>> {
    let documents = sources
        .iter()
        .map(|(uri, source)| ParsedSourceDocument::parse(uri.clone(), source.clone()))
        .collect::<Result<Vec<_>>>()?;
    encode_parsed_source_documents(&documents, SnapshotTrees::Text)
}

/// Encode parsed documents in the current wire format, with their trees or not.
pub fn encode_parsed_source_documents(
    documents: &[ParsedSourceDocument],
    trees: SnapshotTrees,
) -> Result<Vec<u8>> {
    let entries: Vec<(&str, &str, Option<&StoredDefinition>)> = documents
        .iter()
        .map(|document| {
            let tree = (trees == SnapshotTrees::Parsed).then(|| document.definition());
            (document.uri(), document.source(), tree)
        })
        .collect();
    let mut bytes = SNAPSHOT_HEADER.to_vec();
    bytes.extend(
        bincode::serialize(&(SNAPSHOT_TREE_KEY, entries)).context("encode source-root snapshot")?,
    );
    Ok(bytes)
}

/// Decode a current snapshot into its documents. An entry with a tree is
/// taken as is; one without is parsed, and if any fails to parse the whole
/// snapshot is refused and none of its documents is returned.
pub fn decode_source_root_snapshot(bytes: &[u8]) -> Result<Vec<ParsedSourceDocument>> {
    let payload = bytes
        .strip_prefix(SNAPSHOT_HEADER)
        .context("unsupported source-root snapshot format; rebuild the source-root cache")?;
    let options = bincode::DefaultOptions::new()
        .with_fixint_encoding()
        .with_limit(payload.len() as u64);
    // The key comes first, so a snapshot from another compiler is refused
    // before any entry is read, whether it carries trees or text only.
    let key: String = options
        .deserialize_from(&mut &payload[..])
        .context("decode source-root snapshot key")?;
    ensure!(
        key == SNAPSHOT_TREE_KEY,
        "source-root snapshot was written by {key}, and this is {SNAPSHOT_TREE_KEY}; rebuild the source-root cache"
    );
    let (_, entries): (String, Vec<(String, String, Option<StoredDefinition>)>) = options
        .reject_trailing_bytes()
        .deserialize(payload)
        .context("decode source-root snapshot")?;
    let mut seen = std::collections::BTreeSet::new();
    entries
        .into_iter()
        .map(|(uri, source, definition)| {
            ensure!(seen.insert(uri.clone()), "duplicate source-root URI: {uri}");
            match definition {
                Some(definition) => Ok(ParsedSourceDocument::from_parsed(
                    uri,
                    Arc::from(source),
                    definition,
                )),
                None => ParsedSourceDocument::parse(uri, source),
            }
        })
        .collect()
}

/// A validated source root included in a portable cache.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PortableSourceRoot {
    key: String,
    path: PathBuf,
}

impl PortableSourceRoot {
    /// Create a source-root specification.
    pub fn new(key: impl Into<String>, path: impl Into<PathBuf>) -> Result<Self> {
        let key = key.into();
        let path = path.into();
        if key.is_empty() {
            bail!("portable source-root key must not be empty");
        }
        if path.as_os_str().is_empty() {
            bail!("portable source-root path must not be empty");
        }
        Ok(Self { key, path })
    }

    pub fn key(&self) -> &str {
        &self.key
    }

    pub fn path(&self) -> &Path {
        &self.path
    }
}

/// A source that could not be included in a portable cache.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PortableSourceRootCacheIssue {
    MissingRoot { key: String, path: PathBuf },
    ParseFailed { uri: String, message: String },
}

/// Complete result of a portable-cache construction attempt.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PortableSourceRootCacheReport {
    pub definition_count: usize,
    pub wrote_cache: bool,
    pub issues: Vec<PortableSourceRootCacheIssue>,
}

#[derive(Debug, Clone)]
struct PortableModelicaFile {
    source_path: PathBuf,
    uri: String,
}

/// Parse `roots` and write a portable source-root cache to `output`.
///
/// Missing roots and Modelica syntax failures are explicit in the returned
/// report. Filesystem and serialization failures abort the operation. When no
/// source parses successfully, `output` is removed so its absence remains the
/// unambiguous empty-cache signal.
pub fn write_portable_source_root_cache(
    output: &Path,
    roots: &[PortableSourceRoot],
) -> Result<PortableSourceRootCacheReport> {
    write_source_root_cache(output, roots, None)
}

/// Parse `roots` and write a cache of only the documents a strict compile
/// of `model` reads (`Session::strict_target_source_files`). A client loading
/// it compiles `model` exactly as from the whole roots, without loading the
/// rest.
///
/// `entries` are files the client supplies itself (an editable example and
/// its neighbours): they're read to find the closure but left out of the
/// cache. A model that is in neither the roots nor the entries, or an entry
/// that doesn't parse, is refused by name.
pub fn write_model_source_root_cache(
    output: &Path,
    roots: &[PortableSourceRoot],
    model: &str,
    entries: &[PathBuf],
) -> Result<PortableSourceRootCacheReport> {
    write_source_root_cache(output, roots, Some((model, entries)))
}

fn write_source_root_cache(
    output: &Path,
    roots: &[PortableSourceRoot],
    model: Option<(&str, &[PathBuf])>,
) -> Result<PortableSourceRootCacheReport> {
    let mut files = Vec::new();
    let mut issues = Vec::new();
    for root in roots {
        if !root.path.exists() {
            issues.push(PortableSourceRootCacheIssue::MissingRoot {
                key: root.key.clone(),
                path: root.path.clone(),
            });
            continue;
        }
        collect_modelica_sources(&root.path, &root.path, &root.key, &mut files)?;
    }

    let parsed = parse_modelica_files(&files)?;
    let mut definitions = Vec::with_capacity(parsed.len());
    for result in parsed {
        match result {
            ParsedFile::Definition(definition) => definitions.push(definition),
            ParsedFile::Failed { uri, message } => {
                issues.push(PortableSourceRootCacheIssue::ParseFailed { uri, message });
            }
        }
    }

    if let Some((model, entries)) = model {
        definitions = model_closure(definitions, &parse_entries(entries)?, model)?;
    }

    // A model's cache is written even when empty: it then says the model
    // reads none of the roots, which a client can rely on. Only a whole-roots
    // cache with nothing in it is left unwritten.
    if definitions.is_empty() && model.is_none() {
        if output.is_file() {
            fs::remove_file(output)
                .with_context(|| format!("failed to remove stale {}", output.display()))?;
        }
        return Ok(PortableSourceRootCacheReport {
            definition_count: 0,
            wrote_cache: false,
            issues,
        });
    }

    if let Some(parent) = output.parent() {
        fs::create_dir_all(parent)
            .with_context(|| format!("failed to create {}", parent.display()))?;
    }
    let file = fs::File::create(output)
        .with_context(|| format!("failed to create {}", output.display()))?;
    let mut encoder = GzEncoder::new(file, Compression::best());
    encoder
        .write_all(&encode_parsed_source_documents(
            &definitions,
            if model.is_some() {
                SnapshotTrees::Parsed
            } else {
                SnapshotTrees::Text
            },
        )?)
        .with_context(|| format!("failed to write {}", output.display()))?;
    encoder
        .finish()
        .with_context(|| format!("failed to finish {}", output.display()))?;

    Ok(PortableSourceRootCacheReport {
        definition_count: definitions.len(),
        wrote_cache: true,
        issues,
    })
}

/// The entry files, parsed under their own `entry:` URIs so none can be
/// mistaken for a root document.
fn parse_entries(entries: &[PathBuf]) -> Result<Vec<ParsedSourceDocument>> {
    entries
        .iter()
        .map(|path| {
            let source = fs::read_to_string(path)
                .with_context(|| format!("failed to read entry {}", path.display()))?;
            ParsedSourceDocument::parse(format!("entry:{}", path.display()), source)
                .with_context(|| format!("entry {} does not parse", path.display()))
        })
        .collect()
}

/// The root documents among `documents` that a strict compile of `model`
/// reads, with `entries` loaded beside them and left out of the result.
fn model_closure(
    documents: Vec<ParsedSourceDocument>,
    entries: &[ParsedSourceDocument],
    model: &str,
) -> Result<Vec<ParsedSourceDocument>> {
    let mut session = crate::Session::new(crate::SessionConfig::default());
    session.add_in_memory_parsed_batch(documents.iter().chain(entries).cloned().collect());
    let files: std::collections::BTreeSet<String> = session
        .strict_target_source_files(model)?
        .into_iter()
        .collect();
    ensure!(
        !files.is_empty(),
        "{model} is not a class in these source roots or entries"
    );
    let from_entries = entries
        .iter()
        .filter(|entry| files.contains(entry.uri()))
        .count();
    let kept: Vec<_> = documents
        .into_iter()
        .filter(|document| files.contains(document.uri()))
        .collect();
    ensure!(
        kept.len() + from_entries == files.len(),
        "{model} reads {} files, but only {} are documents of these source roots or entries",
        files.len(),
        kept.len() + from_entries
    );
    Ok(kept)
}

fn collect_modelica_sources(
    root: &Path,
    dir: &Path,
    source_root_key: &str,
    files: &mut Vec<PortableModelicaFile>,
) -> Result<()> {
    if dir.is_file() {
        ensure!(
            dir.extension() == Some(OsStr::new("mo")),
            "source root file must be Modelica: {}",
            dir.display()
        );
        let name = dir.file_name().context("source root file lacks a name")?;
        files.push(PortableModelicaFile {
            source_path: dir.to_path_buf(),
            uri: format!("{source_root_key}/{}", name.to_string_lossy()),
        });
        return Ok(());
    }
    for entry in sorted_dir_entries(dir)? {
        let path = entry.path();
        let file_type = entry
            .file_type()
            .with_context(|| format!("failed to stat {}", path.display()))?;
        if file_type.is_dir() {
            collect_modelica_sources(root, &path, source_root_key, files)?;
        } else if file_type.is_file() && path.extension() == Some(OsStr::new("mo")) {
            let relative = path
                .strip_prefix(root)
                .with_context(|| format!("failed to relativize {}", path.display()))?;
            let normalized = normalize_source_root_path(relative);
            let normalized = normalized.to_string_lossy().replace('\\', "/");
            files.push(PortableModelicaFile {
                source_path: path,
                uri: format!("{source_root_key}/{normalized}"),
            });
        }
    }
    Ok(())
}

enum ParsedFile {
    Definition(ParsedSourceDocument),
    Failed { uri: String, message: String },
}

fn parse_modelica_files(files: &[PortableModelicaFile]) -> Result<Vec<ParsedFile>> {
    crate::parallelism::ensure_worker_pool();
    files.par_iter().map(parse_modelica_file).collect()
}

fn parse_modelica_file(file: &PortableModelicaFile) -> Result<ParsedFile> {
    let source = fs::read_to_string(&file.source_path)
        .with_context(|| format!("failed to read {}", file.source_path.display()))?;
    Ok(
        match ParsedSourceDocument::parse(file.uri.clone(), source) {
            Ok(document) => ParsedFile::Definition(document),
            Err(error) => ParsedFile::Failed {
                uri: file.uri.clone(),
                message: error.to_string(),
            },
        },
    )
}

fn normalize_source_root_path(relative: &Path) -> PathBuf {
    let mut components = relative.components();
    let Some(first) = components.next() else {
        return PathBuf::new();
    };
    let mut normalized = PathBuf::new();
    match first {
        Component::Normal(name) => {
            normalized.push(strip_trailing_version_suffix(&name.to_string_lossy()));
        }
        other => normalized.push(other.as_os_str()),
    }
    for component in components {
        normalized.push(component.as_os_str());
    }
    normalized
}

pub(crate) fn strip_trailing_version_suffix(name: &str) -> String {
    let Some(separator) = name.rfind([' ', '-']) else {
        return name.to_owned();
    };
    let suffix = &name[separator + 1..];
    if suffix.chars().any(|ch| ch.is_ascii_digit())
        && suffix.chars().all(|ch| ch.is_ascii_digit() || ch == '.')
    {
        name[..separator].to_owned()
    } else {
        name.to_owned()
    }
}

/// Parse the numeric components of a `Name X.Y.Z` directory suffix.
///
/// Every component is a run of ASCII digits and components are separated by
/// single dots; anything else (an empty component, a letter, a trailing dot)
/// is not a version and yields `None`.
pub(crate) fn parse_version_components(suffix: &str) -> Option<Vec<u64>> {
    let mut components = Vec::new();
    let mut current: Option<u64> = None;
    for ch in suffix.chars() {
        match ch.to_digit(10) {
            Some(digit) => {
                let value = current.unwrap_or(0);
                current = Some(value.checked_mul(10)?.checked_add(u64::from(digit))?);
            }
            None if ch == '.' => components.push(current.take()?),
            None => return None,
        }
    }
    components.push(current?);
    Some(components)
}

fn sorted_dir_entries(dir: &Path) -> Result<Vec<fs::DirEntry>> {
    let mut entries = fs::read_dir(dir)
        .with_context(|| format!("failed to read {}", dir.display()))?
        .collect::<std::result::Result<Vec<_>, _>>()
        .with_context(|| format!("failed to read entries in {}", dir.display()))?;
    entries.sort_by_key(|entry| entry.file_name());
    Ok(entries)
}

#[cfg(test)]
mod tests {
    use std::io::Read;

    #[test]
    fn version_components_parse_dotted_numbers_only() {
        assert_eq!(
            super::parse_version_components("4.1.0"),
            Some(vec![4, 1, 0])
        );
        assert_eq!(super::parse_version_components("10"), Some(vec![10]));
        assert_eq!(super::parse_version_components(""), None);
        assert_eq!(super::parse_version_components("4..1"), None);
        assert_eq!(super::parse_version_components("4.1."), None);
        assert_eq!(super::parse_version_components("4.1a"), None);
    }

    use flate2::read::GzDecoder;

    use super::*;

    #[test]
    fn text_only_snapshot_is_small_and_parses_to_the_same_trees() {
        let source = "model A Real x(start = 1); equation der(x) = -x; end A;";
        let parsed = ParsedSourceDocument::parse("A.mo", source).unwrap();
        let text =
            encode_parsed_source_documents(std::slice::from_ref(&parsed), SnapshotTrees::Text)
                .unwrap();
        let trees =
            encode_parsed_source_documents(std::slice::from_ref(&parsed), SnapshotTrees::Parsed)
                .unwrap();
        assert!(
            text.len() < trees.len(),
            "{} vs {}",
            text.len(),
            trees.len()
        );
        for bytes in [&text, &trees] {
            let documents = decode_source_root_snapshot(bytes).unwrap();
            assert_eq!(documents[0].source(), parsed.source());
            assert_eq!(documents[0].definition(), parsed.definition());
        }
        // A text-only snapshot is keyed to its compiler too.
        let mut foreign = SNAPSHOT_HEADER.to_vec();
        foreign.extend(
            bincode::serialize(&(
                "rumoca-compile/0.0.0/ast:other",
                [("A.mo", source, None::<StoredDefinition>)].as_slice(),
            ))
            .unwrap(),
        );
        assert!(decode_source_root_snapshot(&foreign).is_err());
        // A text entry that doesn't parse refuses the whole snapshot.
        let mut broken = SNAPSHOT_HEADER.to_vec();
        broken.extend(
            bincode::serialize(&(
                SNAPSHOT_TREE_KEY,
                vec![
                    ("A.mo", source, None::<StoredDefinition>),
                    ("Bad.mo", "model", None),
                ],
            ))
            .unwrap(),
        );
        let refusal = format!("{:#}", decode_source_root_snapshot(&broken).unwrap_err());
        assert!(refusal.contains("Bad.mo"), "{refusal}");
    }

    #[test]
    fn whole_roots_cache_keeps_text_and_model_cache_keeps_trees() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("Lib");
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join("package.mo"), "package Lib end Lib;").unwrap();
        fs::write(
            root.join("Plant.mo"),
            "within Lib; model Plant Real x(start = 1); equation der(x) = -x; end Plant;",
        )
        .unwrap();
        let spec = PortableSourceRoot::new("lib", &root).unwrap();
        let read = |path: &Path| {
            let mut bytes = Vec::new();
            GzDecoder::new(fs::File::open(path).unwrap())
                .read_to_end(&mut bytes)
                .unwrap();
            bytes
        };
        let has_trees = |bytes: &[u8]| {
            let payload = bytes.strip_prefix(SNAPSHOT_HEADER).unwrap();
            let (_, entries): (String, Vec<(String, String, Option<StoredDefinition>)>) =
                bincode::deserialize(payload).unwrap();
            entries
                .iter()
                .map(|entry| entry.2.is_some())
                .collect::<Vec<_>>()
        };
        let whole = temp.path().join("whole.bin.gz");
        write_portable_source_root_cache(&whole, std::slice::from_ref(&spec)).unwrap();
        assert_eq!(has_trees(&read(&whole)), [false, false]);
        let scoped = temp.path().join("plant.bin.gz");
        write_model_source_root_cache(&scoped, &[spec], "Lib.Plant", &[]).unwrap();
        assert_eq!(has_trees(&read(&scoped)), [true, true]);
    }

    #[test]
    fn snapshot_carries_trees_so_loading_does_not_parse() {
        let parsed = ParsedSourceDocument::parse(
            "A.mo",
            "model A Real x(start = 1); equation der(x) = -x; end A;",
        )
        .unwrap();
        let documents = decode_source_root_snapshot(
            &encode_parsed_source_documents(std::slice::from_ref(&parsed), SnapshotTrees::Parsed)
                .unwrap(),
        )
        .unwrap();
        assert_eq!(documents.len(), 1);
        assert_eq!(documents[0].source(), parsed.source());
        assert_eq!(documents[0].definition(), parsed.definition());
    }

    #[test]
    fn rejects_obsolete_malformed_and_ambiguous_snapshots() {
        let sources = vec![("A.mo".to_string(), "model A end A;".to_string())];
        let bytes = encode_source_root_snapshot(&sources).unwrap();
        assert!(decode_source_root_snapshot(&bytes).is_ok());
        assert!(decode_source_root_snapshot(&[0; 8]).is_err());
        let mut obsolete_text_only = bytes.clone();
        obsolete_text_only[SNAPSHOT_HEADER.len() - 1] = 1;
        assert!(decode_source_root_snapshot(&obsolete_text_only).is_err());
        let mut foreign = SNAPSHOT_HEADER.to_vec();
        foreign.extend(
            bincode::serialize(&(
                "rumoca-compile/0.0.0/ast:other",
                Vec::<(String, String, StoredDefinition)>::new(),
            ))
            .unwrap(),
        );
        let refusal = format!("{:#}", decode_source_root_snapshot(&foreign).unwrap_err());
        assert!(
            refusal.contains("written by rumoca-compile/0.0.0/ast:other"),
            "{refusal}"
        );
        assert!(decode_source_root_snapshot(&bytes[..bytes.len() - 1]).is_err());
        let mut trailing = bytes;
        trailing.push(0);
        assert!(decode_source_root_snapshot(&trailing).is_err());
        let duplicate = encode_source_root_snapshot(&[sources[0].clone(), sources[0].clone()]);
        assert!(decode_source_root_snapshot(&duplicate.unwrap()).is_err());
    }

    #[test]
    fn strips_only_numeric_trailing_versions() {
        assert_eq!(strip_trailing_version_suffix("Modelica 4.1.0"), "Modelica");
        assert_eq!(
            strip_trailing_version_suffix("CMM-a642c381"),
            "CMM-a642c381"
        );
        assert_eq!(
            strip_trailing_version_suffix("Utilities-Core"),
            "Utilities-Core"
        );
    }

    #[test]
    fn writes_deterministic_uri_order_and_reports_parse_failures() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ModelicaStandardLibrary-4.1.0");
        fs::create_dir_all(root.join("Modelica 4.1.0")).expect("create source root");
        fs::write(
            root.join("Modelica 4.1.0/B.mo"),
            "within Modelica; model B end B;",
        )
        .expect("write B");
        fs::write(
            root.join("Modelica 4.1.0/A.mo"),
            "within Modelica; model A end A;",
        )
        .expect("write A");
        fs::write(root.join("Modelica 4.1.0/Bad.mo"), "model").expect("write invalid source");

        let output = temp.path().join("cache/cache.bin.gz");
        let spec = PortableSourceRoot::new("msl", &root).expect("valid spec");
        let report =
            write_portable_source_root_cache(&output, &[spec]).expect("write portable cache");
        assert!(report.wrote_cache);
        assert_eq!(report.definition_count, 2);
        assert_eq!(report.issues.len(), 1);
        assert!(matches!(
            &report.issues[0],
            PortableSourceRootCacheIssue::ParseFailed { uri, .. }
                if uri == "msl/Modelica/Bad.mo"
        ));

        let mut bytes = Vec::new();
        GzDecoder::new(fs::File::open(output).expect("open cache"))
            .read_to_end(&mut bytes)
            .expect("decode gzip");
        let definitions = decode_source_root_snapshot(&bytes).expect("decode snapshot");
        assert_eq!(
            definitions
                .iter()
                .map(ParsedSourceDocument::uri)
                .collect::<Vec<_>>(),
            ["msl/Modelica/A.mo", "msl/Modelica/B.mo"]
        );
    }

    #[test]
    fn file_root_does_not_include_neighboring_models() {
        let temp = tempfile::tempdir().expect("tempdir");
        let library = temp.path().join("Library.mo");
        fs::write(&library, "package Library end Library;").unwrap();
        fs::write(temp.path().join("Main.mo"), "model Main end Main;").unwrap();
        let output = temp.path().join("cache.bin.gz");
        let root = PortableSourceRoot::new("dependency", &library).unwrap();
        let report = write_portable_source_root_cache(&output, &[root]).unwrap();
        assert!(report.issues.is_empty());
        assert_eq!(report.definition_count, 1);
        let mut bytes = Vec::new();
        GzDecoder::new(fs::File::open(output).unwrap())
            .read_to_end(&mut bytes)
            .unwrap();
        let documents = decode_source_root_snapshot(&bytes).unwrap();
        assert_eq!(documents.len(), 1);
        assert_eq!(documents[0].uri(), "dependency/Library.mo");
        assert_eq!(
            bytes,
            encode_source_root_snapshot(&[(
                "dependency/Library.mo".to_string(),
                "package Library end Library;".to_string()
            )])
            .unwrap()
        );
    }

    #[test]
    fn model_cache_keeps_only_the_files_the_model_reads() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("Lib");
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join("package.mo"), "package Lib end Lib;").unwrap();
        fs::write(
            root.join("Gain.mo"),
            "within Lib; block Gain parameter Real k = 2; end Gain;",
        )
        .unwrap();
        fs::write(
            root.join("Unused.mo"),
            "within Lib; model Unused Real y; equation y = 1; end Unused;",
        )
        .unwrap();
        fs::write(
            root.join("Plant.mo"),
            "within Lib; model Plant Lib.Gain g; Real x(start = 1); equation der(x) = -g.k * x; end Plant;",
        )
        .unwrap();
        let spec = PortableSourceRoot::new("lib", &root).unwrap();
        let output = temp.path().join("plant.bin.gz");
        let report =
            write_model_source_root_cache(&output, std::slice::from_ref(&spec), "Lib.Plant", &[])
                .unwrap();
        assert!(report.wrote_cache);
        let mut bytes = Vec::new();
        GzDecoder::new(fs::File::open(&output).unwrap())
            .read_to_end(&mut bytes)
            .unwrap();
        let uris: Vec<_> = decode_source_root_snapshot(&bytes)
            .unwrap()
            .iter()
            .map(|document| document.uri().to_owned())
            .collect();
        assert_eq!(uris, ["lib/Gain.mo", "lib/Plant.mo", "lib/package.mo"]);
        let missing =
            write_model_source_root_cache(&output, &[spec], "Lib.Missing", &[]).unwrap_err();
        assert!(
            format!("{missing:#}").contains("Lib.Missing is not a class"),
            "{missing:#}"
        );
    }

    #[test]
    fn model_cache_leaves_out_the_entries_the_client_supplies() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("Lib");
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join("package.mo"), "package Lib end Lib;").unwrap();
        fs::write(
            root.join("Gain.mo"),
            "within Lib; block Gain parameter Real k = 2; end Gain;",
        )
        .unwrap();
        fs::write(
            root.join("Unused.mo"),
            "within Lib; model Unused Real y; equation y = 1; end Unused;",
        )
        .unwrap();
        let example = temp.path().join("Example.mo");
        fs::write(
            &example,
            "model Example Lib.Gain g; Real x(start = 1); equation der(x) = -g.k * x; end Example;",
        )
        .unwrap();
        let spec = PortableSourceRoot::new("lib", &root).unwrap();
        let output = temp.path().join("example.bin.gz");
        write_model_source_root_cache(
            &output,
            std::slice::from_ref(&spec),
            "Example",
            std::slice::from_ref(&example),
        )
        .unwrap();
        let mut bytes = Vec::new();
        GzDecoder::new(fs::File::open(&output).unwrap())
            .read_to_end(&mut bytes)
            .unwrap();
        let uris: Vec<_> = decode_source_root_snapshot(&bytes)
            .unwrap()
            .iter()
            .map(|document| document.uri().to_owned())
            .collect();
        assert_eq!(uris, ["lib/Gain.mo", "lib/package.mo"]);
        // A model that reads none of the roots still gets its (empty) cache.
        let alone = temp.path().join("Alone.mo");
        fs::write(
            &alone,
            "model Alone Real x(start = 1); equation der(x) = -x; end Alone;",
        )
        .unwrap();
        let empty = temp.path().join("alone.bin.gz");
        let report =
            write_model_source_root_cache(&empty, std::slice::from_ref(&spec), "Alone", &[alone])
                .unwrap();
        assert!(report.wrote_cache && report.definition_count == 0);
        let mut bytes = Vec::new();
        GzDecoder::new(fs::File::open(&empty).unwrap())
            .read_to_end(&mut bytes)
            .unwrap();
        assert!(decode_source_root_snapshot(&bytes).unwrap().is_empty());
        // An entry that doesn't parse is refused by name.
        let broken = temp.path().join("Broken.mo");
        fs::write(&broken, "model").unwrap();
        let refusal =
            write_model_source_root_cache(&output, &[spec], "Example", &[example, broken])
                .unwrap_err();
        assert!(
            format!("{refusal:#}").contains("Broken.mo does not parse"),
            "{refusal:#}"
        );
    }

    #[test]
    fn file_root_refuses_non_modelica_input() {
        let temp = tempfile::tempdir().expect("tempdir");
        let file = temp.path().join("Library.txt");
        fs::write(&file, "package Library end Library;").unwrap();
        let root = PortableSourceRoot::new("dependency", file).unwrap();
        assert!(write_portable_source_root_cache(&temp.path().join("cache.gz"), &[root]).is_err());
    }

    #[test]
    fn empty_result_removes_stale_cache_and_reports_missing_root() {
        let temp = tempfile::tempdir().expect("tempdir");
        let output = temp.path().join("cache.bin.gz");
        fs::write(&output, b"stale").expect("write stale cache");
        let missing = temp.path().join("missing");
        let spec = PortableSourceRoot::new("missing", &missing).expect("valid spec");

        let report = write_portable_source_root_cache(&output, &[spec]).expect("build empty cache");
        assert!(!report.wrote_cache);
        assert_eq!(report.definition_count, 0);
        assert!(!output.exists());
        assert_eq!(
            report.issues,
            [PortableSourceRootCacheIssue::MissingRoot {
                key: "missing".to_string(),
                path: missing,
            }]
        );
    }
}
