//! Generic declarative checksum/packaging build step (contract §4).
//!
//! This product-agnostic build step is driven entirely by `target.toml`:
//! `[[files]]` carry logical identities and checksum edges, `[package]`
//! declares product layout, and `[[assets]]` names target-relative trees to
//! copy verbatim. It renders every file **in dependency order**, hashes the
//! EXACT bytes it is about to write, and threads each producer's SHA-1 into the
//! downstream files' context under the declared `as` key. Product-specific
//! filenames, extensions, and formats live only in the target directory.
//!
//! # The no-placeholder proof (contract §4c), by construction
//!
//! Each `[[files.checksums]] of = P` on file `C` is the directed edge
//! `P -> C` ("P rendered + hashed before C"). [`topo_sort`] refuses a self
//! edge (a file can never embed its own hash) and any cycle, rendering
//! **nothing** in either case (fail-early, no placeholder ever touches disk).
//! On the resulting total order, when file `C` is rendered every `sha1[of]`
//! was inserted right after its producer's bytes were produced — so the value
//! threaded into `C` is always the real SHA-1 of the producer's final bytes.
//! No placeholder is representable: the digest is computed only after the
//! producer bytes exist, and the bytes hashed are the exact bytes written.

#[cfg(all(test, feature = "fmu-packaging"))]
mod tests;

#[cfg(feature = "fmu-packaging")]
mod compiled;
#[cfg(feature = "fmu-packaging")]
pub use compiled::PreparedTargetPackage;

use std::collections::{BTreeMap, HashMap};
#[cfg(feature = "fmu-packaging")]
use std::fs;
#[cfg(feature = "fmu-packaging")]
use std::io::Write as _;
#[cfg(feature = "fmu-packaging")]
use std::path::{Path, PathBuf};

#[cfg(feature = "fmu-packaging")]
use crate::compile_products::{
    Product, discard_products, install_staged_path, record_package_archive, record_package_root,
};
use anyhow::{Context, Result, bail};
#[cfg(feature = "fmu-packaging")]
use rumoca_compile::codegen::targets::{AssetBundle, TargetAssetFile, safe_target_join};
use rumoca_compile::codegen::targets::{ChecksumAlgorithm, RenderedTargetFile, TargetFile};
use serde::Serialize;
use sha1::{Digest, Sha1};
use time::OffsetDateTime;
use time::macros::format_description;
use uuid::Uuid;

/// How the rendered files + assets are finalized on disk (contract §4b).
#[cfg(feature = "fmu-packaging")]
pub struct PackageSpec {
    /// Files that must be present in the staged product.
    pub required_files: Vec<String>,
    /// The zip package form, if the product has one. `None` = directory-only.
    pub zip: Option<ZipPackage>,
}

/// The zip form of a package (contract §4b `Zip { ext }`).
#[cfg(feature = "fmu-packaging")]
pub struct ZipPackage {
    /// Absolute path of the archive declared by the target.
    pub archive_path: PathBuf,
}

#[cfg(feature = "fmu-packaging")]
struct PreparedProduct {
    files: BTreeMap<PathBuf, Vec<u8>>,
    required_files: Vec<PathBuf>,
}

#[cfg(feature = "fmu-packaging")]
struct StagedArchive {
    _directory: tempfile::TempDir,
    file: PathBuf,
}

/// Paths published from one staged package, in directory-then-archive order.
#[cfg(feature = "fmu-packaging")]
#[derive(Debug)]
pub struct PublishedPackage {
    pub(crate) products: Vec<Product>,
}

#[cfg(feature = "fmu-packaging")]
impl PublishedPackage {
    pub fn paths(&self) -> impl Iterator<Item = &Path> {
        self.products.iter().map(|product| product.path.as_path())
    }
}

/// Immutable facts shared by every artifact rendered in one invocation.
///
/// The generic artifact layer owns identity/time minting. Concrete target
/// templates decide which identities they use and how they spell them.
#[derive(Debug, Clone, Serialize)]
pub struct ArtifactSession {
    pub generated_at: String,
    pub generation_tool: String,
    pub identities: BTreeMap<String, String>,
}

impl ArtifactSession {
    pub fn new(files: &[TargetFile]) -> Result<Self> {
        let generated_at = OffsetDateTime::now_utc()
            .format(format_description!(
                "[year]-[month]-[day]T[hour]:[minute]:[second]Z"
            ))
            .context("Format artifact generation timestamp")?;
        let identities = files
            .iter()
            .filter_map(|file| file.id.as_ref())
            .map(|id| (id.clone(), Uuid::new_v4().hyphenated().to_string()))
            .collect();
        Ok(Self {
            generated_at,
            generation_tool: format!("rumoca {}", env!("CARGO_PKG_VERSION")),
            identities,
        })
    }
}

/// Per-file immutable render context: one shared session plus the checksums
/// made available by the declared incoming DAG edges.
#[derive(Debug, Clone, Copy, Serialize)]
pub struct ArtifactRenderContext<'a> {
    /// Routing is fixed by the target manifest, never by serialized artifact data.
    #[serde(skip)]
    pub(crate) structured_reference: bool,
    #[serde(flatten)]
    pub session: &'a ArtifactSession,
    pub checksums: &'a BTreeMap<String, String>,
}

/// Order the target's files so every producer precedes every consumer of its
/// checksum (Kahn over the `of -> this` edges; contract §4b/§4c).
///
/// Returns indices into `files`. A declared cycle — or a file that checksums
/// itself — is a `target.toml` error; the caller renders nothing (the
/// no-placeholder guarantee). Ties are broken by original declaration order so
/// the render order is deterministic. Reference resolution / self-edge /
/// duplicate-id are validated at parse time
/// (`codegen_target::validate_checksum_web`); this re-resolves defensively and
/// is the sole home of cycle detection.
pub fn topo_sort(files: &[TargetFile]) -> Result<Vec<usize>> {
    let mut id_to_index: HashMap<&str, usize> = HashMap::new();
    for (index, file) in files.iter().enumerate() {
        if let Some(id) = &file.id
            && id_to_index.insert(id.as_str(), index).is_some()
        {
            bail!("duplicate [[files]] id '{id}' (ids must be unique per target)");
        }
    }

    // Edge `producer -> consumer`; indegree[consumer] = number of edges in.
    let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); files.len()];
    let mut indegree: Vec<usize> = vec![0; files.len()];
    for (consumer, file) in files.iter().enumerate() {
        for need in &file.checksums {
            let producer = *id_to_index.get(need.of.as_str()).with_context(|| {
                format!(
                    "[[files.checksums]] of = '{}' on file '{}' names no [[files]] id",
                    need.of, file.path
                )
            })?;
            if producer == consumer {
                bail!(
                    "[[files.checksums]] of = '{}' on file '{}' checksums itself; a file \
                     can never embed its own hash",
                    need.of,
                    file.path
                );
            }
            dependents[producer].push(consumer);
            indegree[consumer] += 1;
        }
    }

    // Ready set kept sorted descending so `pop` always yields the smallest
    // ready index — ties broken by original declaration order, deterministically.
    let mut order = Vec::with_capacity(files.len());
    let mut ready: Vec<usize> = (0..files.len()).filter(|&i| indegree[i] == 0).collect();
    ready.sort_unstable_by(|a, b| b.cmp(a));
    while let Some(node) = ready.pop() {
        order.push(node);
        for &consumer in &dependents[node] {
            indegree[consumer] -= 1;
            if indegree[consumer] == 0 {
                ready.push(consumer);
                ready.sort_unstable_by(|a, b| b.cmp(a));
            }
        }
    }

    if order.len() != files.len() {
        bail!(
            "checksum web has a cycle: a file transitively checksums itself, which is \
             impossible to render (no placeholder checksum is ever emitted). Fix the \
             [[files.checksums]] edges in the target.toml."
        );
    }
    Ok(order)
}

/// A target-specific companion can inspect only the prepared entries and
/// compiler-staged archive before publication. It never enters the archive.
#[cfg(feature = "fmu-packaging")]
type EncodeCompanion<'a> =
    dyn FnOnce(&BTreeMap<PathBuf, Vec<u8>>, &mut fs::File) -> Result<Vec<u8>> + 'a;

#[cfg(feature = "fmu-packaging")]
pub(crate) struct Companion<'a> {
    pub(crate) destination: &'a Path,
    pub(crate) encode: Box<EncodeCompanion<'a>>,
}

/// Render every declared file in dependency order, hashing the exact bytes to
/// be written and injecting each producer's SHA-1 into downstream contexts,
/// then finalize the product on disk (contract §4b).
///
/// `render(template, checksums)` renders one template string (a `[[files]]`
/// `path` or its content `template`) against the target's base context plus
/// the injected checksum keys — keeping this step ignorant of how the base
/// context is built. `asset_source(bundle)` resolves one declared tree; it
/// takes the whole bundle, not just its `source`, because a bundle may declare
/// that another target owns its bytes (`shared_from`).
/// Every byte is rendered and hashed before staging. Publication requires
/// vacant destination paths.
#[cfg(feature = "fmu-packaging")]
pub fn render_and_package(
    files: &[TargetFile],
    render: impl Fn(&str, &ArtifactRenderContext<'_>) -> Result<String>,
    assets: &[AssetBundle],
    asset_source: impl Fn(&AssetBundle) -> Result<Vec<TargetAssetFile>>,
    package: &PackageSpec,
    out_dir: &Path,
) -> Result<PublishedPackage> {
    render_and_package_with_companion(files, render, assets, asset_source, package, out_dir, None)
}

#[cfg(feature = "fmu-packaging")]
pub(crate) fn render_and_package_with_companion(
    files: &[TargetFile],
    render: impl Fn(&str, &ArtifactRenderContext<'_>) -> Result<String>,
    assets: &[AssetBundle],
    asset_source: impl Fn(&AssetBundle) -> Result<Vec<TargetAssetFile>>,
    package: &PackageSpec,
    out_dir: &Path,
    companion: Option<Companion<'_>>,
) -> Result<PublishedPackage> {
    let out_dir = resolve_product_root(out_dir)?;
    let required_files = resolve_required_files(&package.required_files)?;
    let rendered = render_web(files, render)?;
    let resolved_assets = assets
        .iter()
        .map(|asset| {
            Ok((
                asset.dest.clone(),
                asset_source(asset)
                    .with_context(|| format!("Resolve target asset source '{}'", asset.source))?,
            ))
        })
        .collect::<Result<Vec<_>>>()?;
    let prepared = prepare_product(rendered, resolved_assets, required_files)?;
    install_with_companion(
        &prepared.files,
        &prepared.required_files,
        package,
        &out_dir,
        companion,
    )
}

#[cfg(feature = "fmu-packaging")]
fn install_prepared_files(
    files: &BTreeMap<PathBuf, Vec<u8>>,
    required_files: &[PathBuf],
    package: &PackageSpec,
    out_dir: &Path,
) -> Result<PublishedPackage> {
    install_with_companion(files, required_files, package, out_dir, None)
}

#[cfg(feature = "fmu-packaging")]
fn install_with_companion(
    files: &BTreeMap<PathBuf, Vec<u8>>,
    required_files: &[PathBuf],
    package: &PackageSpec,
    out_dir: &Path,
    companion: Option<Companion<'_>>,
) -> Result<PublishedPackage> {
    let out_dir = resolve_product_root(out_dir)?;
    let archive_path = package
        .zip
        .as_ref()
        .map(|zip| resolve_archive_path(&zip.archive_path, &out_dir))
        .transpose()?;

    let parent = out_dir
        .parent()
        .expect("validated product root has a parent");
    fs::create_dir_all(parent)
        .with_context(|| format!("Create package parent '{}'", parent.display()))?;
    let staged_root = tempfile::Builder::new()
        .prefix(".rumoca-package-")
        .tempdir_in(parent)
        .with_context(|| format!("Create package staging directory in '{}'", parent.display()))?;
    write_prepared_files(staged_root.path(), files)?;
    validate_staged_product(staged_root.path(), required_files)?;
    let staged_archive = archive_path
        .as_ref()
        .map(|archive_path| stage_archive(staged_root.path(), archive_path))
        .transpose()?;
    let Some(companion) = companion else {
        return install_staged_package(
            &staged_root,
            &out_dir,
            staged_archive.as_ref().zip(archive_path.as_deref()),
        );
    };
    let archive = staged_archive
        .as_ref()
        .context("Companion requires an archive")?;
    let bytes = (companion.encode)(files, &mut fs::File::open(&archive.file)?)?;
    let mut published = install_staged_package(
        &staged_root,
        &out_dir,
        staged_archive.as_ref().zip(archive_path.as_deref()),
    )?;
    match crate::compile_products::publish_file(companion.destination, &bytes) {
        Ok(product) => published.products.push(product),
        Err(error) => {
            discard_products(&published.products)
                .with_context(|| format!("Roll back package after companion failure: {error:#}"))?;
            return Err(error);
        }
    }
    Ok(published)
}

/// Render every declared file in dependency order, hashing the exact bytes
/// and injecting each producer's SHA-1 into downstream contexts, and return
/// the rendered `(path, bytes)` pairs **without touching the filesystem**
/// (contract §4b render half).
///
/// This is the shared core of [`render_and_package`] (which appends the
/// on-disk write + asset copy + zip) and the in-memory `render_target_files`
/// path (which returns the same bytes as `RenderedTargetFile`s), so both drive
/// the identical topological render + checksum web. Nothing is written here, so
/// a render or topo failure leaves the product path untouched.
///
/// # Errors
///
/// Propagates a `target.toml` cycle/dangling-edge error from [`topo_sort`] or
/// any per-file render failure from `render`.
pub fn render_web(
    files: &[TargetFile],
    render: impl Fn(&str, &ArtifactRenderContext<'_>) -> Result<String>,
) -> Result<Vec<(String, Vec<u8>)>> {
    let session = ArtifactSession::new(files)?;
    render_web_with_session(files, render, &session)
}

pub(crate) fn render_web_with_session(
    files: &[TargetFile],
    render: impl Fn(&str, &ArtifactRenderContext<'_>) -> Result<String>,
    session: &ArtifactSession,
) -> Result<Vec<(String, Vec<u8>)>> {
    let order = topo_sort(files)?;

    let mut digests: HashMap<(String, ChecksumAlgorithm), String> = HashMap::new();
    // Render into `order` positions but return present files in declaration order.
    let mut rendered: Vec<Option<(String, Vec<u8>)>> = (0..files.len()).map(|_| None).collect();
    for &index in &order {
        let file = &files[index];
        let mut checksums = BTreeMap::new();
        for need in &file.checksums {
            // Guaranteed present: the producer precedes this file in `order`.
            let digest = digests
                .get(&(need.of.clone(), need.algorithm))
                .with_context(|| {
                    format!(
                        "internal: producer '{}' hash missing while rendering '{}'",
                        need.of, file.path
                    )
                })?;
            checksums.insert(need.as_key.clone(), digest.clone());
        }
        let context = ArtifactRenderContext {
            structured_reference: file.structured_reference,
            session,
            checksums: &checksums,
        };
        let path = render(&file.path, &context)
            .with_context(|| format!("Render target output path '{}'", file.path))?
            .trim()
            .to_string();
        let content = render(&file.template, &context)
            .with_context(|| format!("Render target template '{}'", file.template))?;
        if !file.emits(&content) {
            continue;
        }
        let bytes = content.into_bytes();
        // Hash the exact bytes that will be written; hashing and writing share
        // this one buffer with no intervening reformat.
        if let Some(id) = &file.id {
            for algorithm in files.iter().flat_map(|consumer| {
                consumer
                    .checksums
                    .iter()
                    .filter(|need| need.of == *id)
                    .map(|need| need.algorithm)
            }) {
                digests
                    .entry((id.clone(), algorithm))
                    .or_insert_with(|| checksum_hex(algorithm, &bytes));
            }
        }
        rendered[index] = Some((path, bytes));
    }

    Ok(rendered.into_iter().flatten().collect())
}

/// SHA-1 digest of exact artifact bytes as lowercase hexadecimal.
#[must_use]
pub fn sha1_hex(bytes: &[u8]) -> String {
    format!("{:x}", Sha1::digest(bytes))
}

fn checksum_hex(algorithm: ChecksumAlgorithm, bytes: &[u8]) -> String {
    match algorithm {
        ChecksumAlgorithm::Sha1 => sha1_hex(bytes),
    }
}

/// In-memory twin of [`render_and_package`]'s render half (contract §9 WI-5):
/// drive the declarative checksum web and return the rendered files as
/// `RenderedTargetFile`s (UTF-8 `content`) in `target.toml` declaration order,
/// for the `render_target_files` CI path. Assets/zip are packaging-only and
/// are not included.
///
/// # Errors
///
/// Those of [`render_web`], plus a non-UTF-8 rendered file (templates always
/// emit UTF-8, so this is an internal invariant break).
pub fn render_web_files(
    files: &[TargetFile],
    render: impl Fn(&str, &ArtifactRenderContext<'_>) -> Result<String>,
) -> Result<Vec<RenderedTargetFile>> {
    render_web(files, render)?
        .into_iter()
        .map(|(path, bytes)| {
            Ok(RenderedTargetFile {
                path,
                content: String::from_utf8(bytes)
                    .context("rendered target file is not valid UTF-8")?,
            })
        })
        .collect()
}

#[cfg(feature = "fmu-packaging")]
fn resolve_product_root(root: &Path) -> Result<PathBuf> {
    validate_destination_path(root, "Package root")?;
    std::path::absolute(root).with_context(|| format!("Resolve package root '{}'", root.display()))
}

#[cfg(feature = "fmu-packaging")]
fn resolve_archive_path(archive: &Path, root: &Path) -> Result<PathBuf> {
    validate_destination_path(archive, "Package archive path")?;
    let archive = std::path::absolute(archive)
        .with_context(|| format!("Resolve package archive '{}'", archive.display()))?;
    if archive == root || archive.starts_with(root) || root.starts_with(&archive) {
        bail!(
            "Package archive '{}' must not overlap package root '{}'",
            archive.display(),
            root.display()
        );
    }
    Ok(archive)
}

#[cfg(feature = "fmu-packaging")]
fn validate_destination_path(path: &Path, label: &str) -> Result<()> {
    if path.as_os_str().is_empty() {
        bail!("{label} must not be empty");
    }
    let mut names_child = false;
    for component in path.components() {
        match component {
            std::path::Component::Normal(_) => names_child = true,
            std::path::Component::ParentDir => {
                bail!("{label} '{}' must not contain traversal", path.display());
            }
            std::path::Component::CurDir
            | std::path::Component::RootDir
            | std::path::Component::Prefix(_) => {}
        }
    }
    if !names_child {
        bail!(
            "{label} '{}' must name a child path, not the filesystem or current directory",
            path.display()
        );
    }
    Ok(())
}

#[cfg(feature = "fmu-packaging")]
fn resolve_required_files(required_files: &[String]) -> Result<Vec<PathBuf>> {
    if required_files.is_empty() {
        bail!("[package] required_files must declare at least one product marker");
    }
    required_files
        .iter()
        .map(|required| resolve_relative_path(required, "[package] required file"))
        .collect()
}

#[cfg(feature = "fmu-packaging")]
fn resolve_relative_path(path: impl AsRef<Path>, label: &str) -> Result<PathBuf> {
    let path = path.as_ref();
    let joined = safe_target_join(Path::new("product"), path)
        .with_context(|| format!("Resolve {label} '{}'", path.display()))?;
    let relative = joined
        .strip_prefix("product")
        .expect("safe target join preserves its root");
    let normalized: PathBuf = relative
        .components()
        .filter_map(|component| match component {
            std::path::Component::Normal(segment) => Some(segment),
            std::path::Component::CurDir => None,
            _ => unreachable!("safe target join rejected non-relative components"),
        })
        .collect();
    if normalized.as_os_str().is_empty() {
        bail!("{label} '{}' must name a file or directory", path.display());
    }
    Ok(normalized)
}

#[cfg(feature = "fmu-packaging")]
fn prepare_product(
    rendered: Vec<(String, Vec<u8>)>,
    assets: Vec<(String, Vec<TargetAssetFile>)>,
    required_files: Vec<PathBuf>,
) -> Result<PreparedProduct> {
    let mut files = BTreeMap::new();
    for (path, bytes) in rendered {
        let path = resolve_relative_path(&path, "rendered file path")?;
        insert_prepared_file(&mut files, path, bytes)?;
    }
    for (dest, asset_files) in assets {
        let dest = resolve_relative_path(&dest, "asset destination")?;
        for asset_file in asset_files {
            let relative = resolve_relative_path(&asset_file.relative_path, "asset file path")?;
            insert_prepared_file(&mut files, dest.join(relative), asset_file.bytes)?;
        }
    }
    validate_file_tree(&files)?;
    for required in &required_files {
        if !files.contains_key(required) {
            bail!(
                "[package] required file '{}' is not produced by [[files]] or [[assets]]",
                required.display()
            );
        }
    }
    Ok(PreparedProduct {
        files,
        required_files,
    })
}

#[cfg(feature = "fmu-packaging")]
fn insert_prepared_file(
    files: &mut BTreeMap<PathBuf, Vec<u8>>,
    path: PathBuf,
    bytes: Vec<u8>,
) -> Result<()> {
    if files.insert(path.clone(), bytes).is_some() {
        bail!(
            "Package path '{}' is produced more than once",
            path.display()
        );
    }
    Ok(())
}

#[cfg(feature = "fmu-packaging")]
fn validate_file_tree(files: &BTreeMap<PathBuf, Vec<u8>>) -> Result<()> {
    rumoca_core::artifact_build::validate_artifact_file_paths(&files.keys().cloned().collect())
        .map_err(anyhow::Error::msg)
}

#[cfg(feature = "fmu-packaging")]
fn write_prepared_files(root: &Path, files: &BTreeMap<PathBuf, Vec<u8>>) -> Result<()> {
    for (path, bytes) in files {
        let output_path = root.join(path);
        if let Some(parent) = output_path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("Create directory for '{}'", output_path.display()))?;
        }
        fs::write(&output_path, bytes)
            .with_context(|| format!("Write '{}'", output_path.display()))?;
    }
    Ok(())
}

#[cfg(feature = "fmu-packaging")]
fn validate_staged_product(root: &Path, required_files: &[PathBuf]) -> Result<()> {
    for required in required_files {
        let marker = root.join(required);
        if !marker.is_file() {
            bail!(
                "Staged package is incomplete: required marker '{}' is missing",
                required.display()
            );
        }
    }
    Ok(())
}

#[cfg(feature = "fmu-packaging")]
fn stage_archive(package_root: &Path, final_path: &Path) -> Result<StagedArchive> {
    let parent = final_path
        .parent()
        .expect("validated archive path has a parent");
    fs::create_dir_all(parent)
        .with_context(|| format!("Create archive parent '{}'", parent.display()))?;
    let directory = tempfile::Builder::new()
        .prefix(".rumoca-archive-")
        .tempdir_in(parent)
        .with_context(|| format!("Create archive staging directory in '{}'", parent.display()))?;
    let file = directory.path().join("package.zip");
    write_zip_package(package_root, &file).context("Build staged package archive")?;
    Ok(StagedArchive {
        _directory: directory,
        file,
    })
}

#[cfg(feature = "fmu-packaging")]
fn install_staged_package(
    staged_root: &tempfile::TempDir,
    final_root: &Path,
    archive: Option<(&StagedArchive, &Path)>,
) -> Result<PublishedPackage> {
    let root = record_package_root(staged_root.path(), final_root)?;
    let zip = archive
        .map(|(staged, target)| record_package_archive(&staged.file, target))
        .transpose()?;
    install_staged_path(staged_root.path(), final_root)?;
    if let Some((staged, target)) = archive
        && let Err(error) = install_staged_path(&staged.file, target)
    {
        if let Err(rollback_error) = discard_products(&[root]) {
            return Err(error.context(format!("Package rollback failed: {rollback_error:#}")));
        }
        return Err(error);
    }
    Ok(PublishedPackage {
        products: std::iter::once(root).chain(zip).collect(),
    })
}

/// Write a deterministic flat zip of `package_root` to a new staging file.
#[cfg(feature = "fmu-packaging")]
fn write_zip_package(package_root: &Path, archive_path: &Path) -> Result<()> {
    let mut relative_paths = Vec::new();
    collect_package_files(package_root, package_root, &mut relative_paths)?;
    relative_paths.sort();
    write_zip_entries(package_root, archive_path, &relative_paths)
}

#[cfg(feature = "fmu-packaging")]
fn collect_package_files(root: &Path, dir: &Path, out: &mut Vec<String>) -> Result<()> {
    for entry in
        fs::read_dir(dir).with_context(|| format!("Read package directory '{}'", dir.display()))?
    {
        let entry = entry.with_context(|| format!("Read package entry in '{}'", dir.display()))?;
        let path = entry.path();
        let file_type = entry
            .file_type()
            .with_context(|| format!("Stat package entry '{}'", path.display()))?;
        if file_type.is_symlink() {
            bail!(
                "Package trees may not contain symlinks: '{}'",
                path.display()
            );
        }
        if file_type.is_dir() {
            collect_package_files(root, &path, out)?;
        } else if file_type.is_file() {
            out.push(relative_package_path(root, &path)?);
        }
    }
    Ok(())
}

#[cfg(feature = "fmu-packaging")]
fn relative_package_path(root: &Path, path: &Path) -> Result<String> {
    path.strip_prefix(root)
        .expect("package entry is beneath package root")
        .components()
        .map(|component| {
            component
                .as_os_str()
                .to_str()
                .context("Package paths must be valid UTF-8")
        })
        .collect::<Result<Vec<_>>>()
        .map(|segments| segments.join("/"))
}

#[cfg(feature = "fmu-packaging")]
fn write_zip_entries(
    package_root: &Path,
    archive_path: &Path,
    relative_paths: &[String],
) -> Result<()> {
    let file = fs::File::create(archive_path)
        .with_context(|| format!("Create staged archive '{}'", archive_path.display()))?;
    let mut archive = zip::ZipWriter::new(file);
    let options = zip::write::SimpleFileOptions::default()
        .compression_method(zip::CompressionMethod::Deflated)
        .last_modified_time(zip::DateTime::default())
        .unix_permissions(0o644);
    for relative in relative_paths {
        let source = package_root.join(relative.replace('/', std::path::MAIN_SEPARATOR_STR));
        let bytes = fs::read(&source)
            .with_context(|| format!("Read package file '{}'", source.display()))?;
        archive.start_file(relative, options).with_context(|| {
            format!(
                "Start zip entry '{relative}' in '{}'",
                archive_path.display()
            )
        })?;
        archive.write_all(&bytes).with_context(|| {
            format!(
                "Write zip entry '{relative}' in '{}'",
                archive_path.display()
            )
        })?;
    }
    archive
        .finish()
        .with_context(|| format!("Finish archive '{}'", archive_path.display()))?;
    Ok(())
}
