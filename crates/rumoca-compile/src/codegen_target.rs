mod embedded_schedule;
mod feature_analysis;
mod file_each;
mod product_graph;
mod projection_roles;
#[cfg(test)]
mod tests;

use std::borrow::Cow;
use std::collections::BTreeMap;
use std::path::{Component, Path, PathBuf};

use anyhow::{Context, Result, bail};
use rumoca_ir_dae as dae;
use rumoca_ir_solve::{SolveArithmeticProfile, SolveIntegerDomain, SolveRealFormat};
use rumoca_phase_codegen::templates;
use serde::{Deserialize, Serialize};

pub use embedded_schedule::{EmbeddedCandidate, EmbeddedObjective, EmbeddedSchedule};
use feature_analysis::{
    AdmittedNativeBodies, dae_has_clocks, dae_has_dynamic_derivative_subscripts,
    dae_has_dynamic_ranges, dae_has_events, dae_has_external_functions, dae_has_initialization,
    dae_has_runtime_events, dae_has_unlowered_source_temporal_operators, dae_uses_external_tables,
    dae_uses_random, solve_requires_residual_equations,
};
pub use file_each::{EachOutputPattern, TargetFileEach, bind_template, target_file_bindings};
pub use product_graph::{
    ProductGraph, ProductImplementation, ProductLink, ProductMeasurement, ProductOptimization,
};

#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum TargetTemplateIr {
    Dae,
    Solve,
    Fmi,
    Flat,
    Ast,
    AlgorithmCode,
    /// The checked GALEC package together with its refined Solve block: a
    /// target that prints C does so from Solve IR (#483, DAE → GALEC →
    /// Solve IR → C), while its Algorithm Code artifacts still read the
    /// package.
    AlgorithmBlock,
}

impl TargetTemplateIr {
    /// The compiler stage this view is built from: the Solve family views
    /// (`fmi`, `algorithm-code`, `algorithm-block`) all read Solve.
    pub fn stage(self) -> TargetStage {
        match self {
            Self::Ast => TargetStage::Ast,
            Self::Flat => TargetStage::Flat,
            Self::Dae => TargetStage::Dae,
            Self::Solve | Self::Fmi | Self::AlgorithmCode | Self::AlgorithmBlock => {
                TargetStage::Solve
            }
        }
    }
}

/// A compiler stage a target's templates read, in pipeline order.
#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "kebab-case")]
pub enum TargetStage {
    Ast,
    Flat,
    Dae,
    Solve,
}

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "lowercase")]
enum CallPrecision {
    F32,
    F64,
}

/// Default call inlining requested before an algorithm-block projection.
/// The manifest has no scalarization selector.
#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "kebab-case")]
pub enum TargetInlinePolicy {
    None,
    Annotated,
    CostModel,
    All,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetManifest {
    pub version: u32,
    /// The view the templates receive; it also selects the renderer and the
    /// capability checks.
    pub ir: TargetTemplateIr,
    /// Every stage the templates read: the view's own stage plus any other
    /// context they use (base-modelica's Flat view reads the DAE's per-element
    /// attribute facts). A compile runs to the latest of these, and the render
    /// input carries exactly these.
    pub reads: Vec<TargetStage>,
    /// Used only when the caller selects neither an inline policy nor a preset.
    pub inline_policy: Option<TargetInlinePolicy>,
    /// Fixed schedule for measuring the opt-in bounded contraction candidate.
    pub tile_contractions: Option<bool>,
    /// Alternative to a fixed policy, with a bounded set of measured candidates.
    pub embedded_schedule: Option<EmbeddedSchedule>,
    pub product_graph: Option<ProductGraph>,
    pub name: Option<String>,
    pub description: Option<String>,
    pub execution_mode: Option<String>,
    pub deployment_class: Option<String>,
    pub readiness_level: Option<u8>,
    pub package: Option<TargetPackage>,
    pub integer: Option<TargetIntegerDomain>,
    /// Selects arithmetic inside retained typed calls of an FMI or Solve
    /// target (`fmi_call_precision` is the earlier FMI-only spelling).
    #[serde(alias = "fmi_call_precision")]
    call_precision: Option<CallPrecision>,
    /// Selects the standalone scalar printer for retained checked calls.
    /// Like call_precision this is a renderer choice, not an IR capability.
    fixed_scalar_calls: Option<bool>,
    /// Opts in to fixed Heun substeps bounded by this duration in seconds.
    pub fmi_fixed_step: Option<rumoca_ir_solve::fmi::FixedCoSimulationStep>,
    pub fmi_co_simulation_accuracy: Option<rumoca_ir_solve::fmi::CoSimulationAccuracy>,
    /// Final Solve IR construction profile; templates consume its issued plan.
    pub specialization: Option<rumoca_ir_solve::SolveTargetProfile>,
    /// Enable checked packed literal-call plans in the Binary32 CUDA renderer.
    #[serde(default)]
    pub cuda_packed_calls: bool,
    /// Apply the selected profile's local array budget to CUDA typed call frames.
    #[serde(default)]
    pub cuda_local_arrays: bool,
    /// Launch policy kept outside the Solve construction profile.
    pub cuda_maps: Option<rumoca_phase_codegen::CudaMapLaunch>,
    /// Implementation preferences for requested Solve derivative products.
    pub differentiation: Option<rumoca_phase_codegen::differentiation::Policy>,
    /// The proven folds this host target forks onto threads (`[host_forks]`).
    pub host_forks: Option<rumoca_ir_solve::SolveHostForks>,
    pub fmi_deployment: Option<rumoca_ir_solve::fmi::FmiDeploymentCapabilities>,
    pub completion_message: Option<String>,
    #[serde(alias = "requirements", alias = "requires")]
    pub capabilities: Option<TargetCapabilities>,
    #[serde(default)]
    pub files: Vec<TargetFile>,
    /// Support partials this target contributes to the shared render
    /// environment. A partial renders no product file, so it never has a
    /// `[[files]]` entry; see [`TargetPartial`].
    #[serde(default)]
    pub partials: Vec<TargetPartial>,
    /// Declared target-relative asset trees copied verbatim into the product.
    #[serde(default)]
    pub assets: Vec<AssetBundle>,
}

/// One declared **support partial**: a template that renders no product file
/// and exists only to be `import`ed, `include`d, or `extends`ed by artifact
/// templates.
///
/// This is the first-class alternative to leaving a bundled template
/// undeclared. A partial cannot be a `[[files]]` entry (it produces no
/// artifact), and every bundled `.jinja` file must be one or the other, so
/// "declared but not rendered" is a state the manifest can express exactly
/// once, rather than a hole that render-coverage CI has to carve out.
///
/// # Name resolution
///
/// `name` is the identifier templates spell in `{% import %}`. Shared names
/// form ONE global namespace owned by the built-in target manifests: the
/// render environment is built from
/// `rumoca_phase_codegen::templates::shared_templates()`, whose entries the
/// code-gen crate's `build.rs` generates from these declarations and rejects
/// on collision. An external (directory) target therefore cannot register or
/// override a shared name — a copied target directory whose partial was
/// edited would otherwise silently render against the built-in text — so
/// [`TargetBundle::parse_manifest`] rejects a directory manifest whose
/// declared partials do not match the built-in registry byte for byte.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetPartial {
    /// Target-relative path of the partial's template file.
    pub template: String,
    /// Shared render-environment name templates import it under.
    pub name: String,
}

/// Target-declared product layout. All paths are target templates rendered
/// against the same semantic context as `[[files]]`.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetPackage {
    pub root: String,
    #[serde(default)]
    pub required_files: Vec<String>,
    pub archive: Option<TargetArchive>,
    #[serde(default)]
    pub build_only: Vec<String>,
    #[serde(default)]
    pub inputs: Vec<TargetCompiledInput>,
}

/// A target-declared named input supplied by a separate build adapter.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetCompiledInput {
    pub name: String,
    pub path: String,
    #[serde(default)]
    pub build: BTreeMap<String, String>,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetArchive {
    pub path: String,
    pub format: TargetArchiveFormat,
    pub root: TargetArchiveRoot,
}

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum TargetArchiveFormat {
    Zip,
}

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum TargetArchiveRoot {
    Flat,
}

/// Integer range whose operations a target promises to represent.
#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetIntegerDomain {
    pub minimum: i64,
    pub maximum: i64,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetCapabilities {
    pub continuous_states: Option<bool>,
    pub residual_equations: Option<bool>,
    /// The target directly executes construction-issued exact algebraic
    /// assignment schedules when no residual projection remains.
    pub exact_algebraic_assignments: Option<bool>,
    /// The target executes construction-issued algebraic projection stages
    /// (singleton, affine, torn, and dense block solves) with the shared
    /// Model-Exchange projection kernel, so a staged refresh plan with coupled
    /// blocks renders without residual export.
    pub algebraic_projection: Option<bool>,
    /// The language in which the target prints Solve's typed pure-call
    /// owners per lane (loops, arrays, the issued storage plan), so a
    /// `PureCall` in a refresh row stays a call instead of being inlined to
    /// scalars. Its owners are constructed under
    /// [`TargetManifest::solve_call_arithmetic`].
    pub typed_owners: Option<TypedOwnerLanguage>,
    /// The operation kinds the typed-owner printer prints
    /// (`rumoca_ir_solve::solve_operation_kind`). A call whose owner holds
    /// another kind is refused at its source before anything is printed.
    pub typed_operations: Option<Vec<String>>,
    /// `false` when the typed-owner language cannot recurse (WGSL): an owner
    /// in a recursive group is refused at its source.
    pub typed_recursion: Option<bool>,
    /// The most host-frame cells one lane's typed workspace may hold (the
    /// storage-buffer binding limit over the cell size).
    pub max_lane_workspace_cells: Option<u64>,
    /// The target consumes compact DAE `structured_equations` as the
    /// authoritative body instead of blindly iterating placeholder scalar rows.
    pub structured_equation_families: Option<bool>,
    pub scalar_fallback: Option<bool>,
    pub external_functions: Option<bool>,
    pub external_tables: Option<bool>,
    pub random: Option<bool>,
    pub initialization: Option<bool>,
    /// FMI projection proves ordered parameter-only initialization assignments.
    pub parameter_initialization: Option<bool>,
    pub events: Option<bool>,
    /// Solve target executes a certified single-pass periodic clock partition.
    pub periodic_sample_events: Option<bool>,
    /// A Flat template renders `algorithm` / `initial algorithm` sections.
    /// Declared `false`, a model carrying either is refused instead of being
    /// emitted without them.
    pub algorithms: Option<bool>,
    /// FMI C projection proves assertion predicates are parameter-dependent.
    pub static_assertions: Option<bool>,
    pub runtime_events: Option<bool>,
    pub forward_ad: Option<bool>,
    pub reverse_ad: Option<bool>,
    pub dynamic_control_flow: Option<bool>,
    pub host_callbacks: Option<bool>,
    pub clocks: Option<bool>,
    pub dynamic_ranges: Option<bool>,
    pub dynamic_derivative_subscripts: Option<bool>,
    pub tensor: Option<TensorCapabilities>,
}

/// The printer a lane target's typed owners go through.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TypedOwnerLanguage {
    /// The FMI C typed printers (`fmi-typed-functions.jinja`).
    C,
    /// The WGSL typed printers of `wgsl-ode`.
    Wgsl,
    /// The checked Rust function printer (`rust-typed-owners.jinja`).
    Rust,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TensorCapabilities {
    pub matmul: Option<TensorCapability>,
    pub linsolve: Option<TensorCapability>,
    pub elementwise: Option<TensorCapability>,
    pub stencil: Option<TensorCapability>,
    pub reductions: Option<TensorCapability>,
    pub layout: Option<TensorLayoutCapability>,
    pub supports_dynamic_shapes: Option<bool>,
    pub sparse: Option<bool>,
    pub dtypes: Option<Vec<String>>,
}

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum TensorCapability {
    Native,
    Scalar,
    Unsupported,
}

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum TensorLayoutCapability {
    RowMajor,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TargetFile {
    /// This file presents the structured Algorithm Code reference, independent
    /// of the policy selected for the emitted executable.
    #[serde(default)]
    pub structured_reference: bool,
    pub path: String,
    pub template: String,
    /// Shared render-environment name this artifact template is additionally
    /// published under, so another target's template can `{% extends %}` it
    /// (the target-agnostic GALEC-derived C body, for example). Unlike a
    /// `[[partials]]` entry this template still renders its own product file;
    /// the shared-name namespace and its uniqueness rule are the same one
    /// documented on [`TargetPartial`].
    pub shared_as: Option<String>,
    pub mode: Option<String>,
    /// An empty content render means the optional package entry is absent.
    #[serde(default)]
    pub omit_if_empty: bool,
    /// Stable logical identity of this rendered file within the target
    /// (contract §4a). Only files a checksum edge points at (`of = <id>`)
    /// need one; the identity is keyed off `id`, never the templated `path`,
    /// so it is stable across path interpolation (`{{ model_name }}`).
    pub id: Option<String>,
    /// Checksum edges this file consumes: for each entry, the SHA-1 of the
    /// producer file `of` is exposed to this file's templates under the
    /// context key `as` (contract §4a). The declaration is co-located with
    /// the template that interpolates the key, so under strict-undefined
    /// minijinja a template referencing `{{ <as> }}` without a matching
    /// entry fails loudly at render — declaration and use cannot drift.
    #[serde(default)]
    pub checksums: Vec<ChecksumNeed>,
    /// Render this entry once per item of a template-context collection
    /// instead of once ([`TargetFileEach`]); `ir = "dae"` targets only.
    pub each: Option<TargetFileEach>,
}

impl TargetFile {
    pub fn emits(&self, content: &str) -> bool {
        !self.omit_if_empty || !content.is_empty()
    }
}

/// One consumer-declared checksum edge: "embed the producer `of`'s SHA-1
/// under my context key `as`" (contract §4a). Modeled as the directed edge
/// `of -> this` ("`of` rendered + hashed before this file") by the packaging
/// topo sort; a manifest can never checksum itself (no self edge) so the
/// edge set is a DAG by construction (contract §4c).
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ChecksumNeed {
    /// The producer file's `id` whose exact rendered bytes are hashed.
    pub of: String,
    /// Hash algorithm selected by the target format.
    pub algorithm: ChecksumAlgorithm,
    /// The context key this file's templates read the producer's SHA-1 from.
    /// `as` is a Rust keyword, so the field is renamed for the struct.
    #[serde(rename = "as")]
    pub as_key: String,
}

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq, Hash)]
#[serde(rename_all = "kebab-case")]
pub enum ChecksumAlgorithm {
    Sha1,
}

/// A declared asset tree copied from `source` under the target directory to
/// `dest` under the package root.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct AssetBundle {
    pub source: String,
    pub dest: String,
    /// The built-in target that owns these bytes, when this target borrows a
    /// bundle instead of vendoring its own copy of it.
    ///
    /// The borrower keeps no directory of its own: the files arrive from the
    /// owner under the identical relative paths, so nothing downstream can
    /// tell a borrowed bundle from an owned one. For a built-in target the
    /// codegen build script grafts them in at bundling time and embeds the
    /// bytes once; for a directory target [`TargetBundle::asset_files`] reads
    /// them out of the owner's embedded bundle. Both spellings of the same
    /// target therefore emit the same bytes.
    pub shared_from: Option<String>,
}

#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct BuiltinTargetDescriptor {
    pub id: String,
    pub label: String,
    pub manifest: &'static str,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum TargetFeatureSupport {
    Native,
    Scalar,
    Unsupported,
    Unknown,
}

#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct TargetCompatibilityEntry {
    pub id: String,
    pub label: String,
    pub ir: TargetTemplateIr,
    pub execution_mode: Option<String>,
    pub deployment_class: Option<String>,
    pub readiness_level: Option<u8>,
    pub scalar_programs: TargetFeatureSupport,
    pub matmul: TargetFeatureSupport,
    pub linsolve: TargetFeatureSupport,
    pub elementwise: TargetFeatureSupport,
    pub stencil: TargetFeatureSupport,
    pub reductions: TargetFeatureSupport,
    pub supports_dynamic_shapes: Option<bool>,
    pub sparse: TargetFeatureSupport,
    pub dtypes: Vec<String>,
    pub events: TargetFeatureSupport,
    pub periodic_sample_events: TargetFeatureSupport,
    pub runtime_events: TargetFeatureSupport,
    pub forward_ad: TargetFeatureSupport,
    pub reverse_ad: TargetFeatureSupport,
    pub dynamic_control_flow: TargetFeatureSupport,
    pub host_callbacks: TargetFeatureSupport,
    pub algebraic_projection: TargetFeatureSupport,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct RenderedTargetFile {
    pub path: String,
    pub content: String,
}

pub enum TargetBundle {
    Builtin {
        target: &'static templates::BuiltinTarget,
    },
    Directory {
        dir: PathBuf,
        manifest: String,
    },
}

impl TargetBundle {
    pub fn load(target: &str) -> Result<Self> {
        if let Some(bundle) = Self::builtin(target) {
            return Ok(bundle);
        }

        let dir = PathBuf::from(target);
        let manifest_path = dir.join("target.toml");
        let manifest = std::fs::read_to_string(&manifest_path).with_context(|| {
            format!(
                "Read target manifest for '{}' at {}",
                target,
                manifest_path.display()
            )
        })?;
        Ok(Self::Directory { dir, manifest })
    }

    pub fn builtin(target: &str) -> Option<Self> {
        templates::builtin_target(target).map(|target| Self::Builtin { target })
    }

    pub fn parse_manifest(&self) -> Result<TargetManifest> {
        match self {
            Self::Builtin { target } => parse_target_manifest(target.manifest),
            Self::Directory { dir, manifest } => {
                let manifest = parse_target_manifest(manifest)?;
                // The render environment registers shared names from the
                // built-in registry only, so a directory target's shared
                // declarations must be honorable before anything renders.
                validate_directory_shared_templates(dir, &manifest)?;
                Ok(manifest)
            }
        }
    }

    pub fn label<'a>(&'a self, manifest: &'a TargetManifest) -> &'a str {
        manifest.name.as_deref().unwrap_or(match self {
            Self::Builtin { target } => target.name,
            Self::Directory { dir, .. } => dir.to_str().unwrap_or("custom"),
        })
    }

    /// Read one declared `[[assets]]` bundle's files.
    ///
    /// A bundle that declares `shared_from` names the built-in target that
    /// owns its bytes, and is read from that target either way: a built-in
    /// borrower already carries the owner's files, because the codegen build
    /// script grafts them into its bundle, and a directory target reads them
    /// straight out of the owner's embedded bundle. A target directory copied
    /// out of the tree therefore emits the bytes the built-in it came from
    /// emits. Without that, a borrowing target would work as a built-in and
    /// fail as a directory, which is the shape `--target <dir>` documents.
    pub fn asset_files(&self, bundle: &AssetBundle) -> Result<Vec<TargetAssetFile>> {
        let source = bundle.source.as_str();
        if let Some(owner) = bundle.shared_from.as_deref()
            && !matches!(self, Self::Builtin { .. })
        {
            return borrowed_asset_files(owner, source);
        }
        match self {
            Self::Builtin { target } => target
                .asset_files(source)
                .map(|files| {
                    files
                        .into_iter()
                        .map(|(relative_path, bytes)| TargetAssetFile {
                            relative_path: relative_path.to_owned(),
                            bytes: bytes.to_vec(),
                        })
                        .collect()
                })
                .with_context(|| {
                    format!(
                        "Built-in target '{}' contains no asset source '{source}'",
                        target.name
                    )
                }),
            Self::Directory { dir, .. } => {
                let root = safe_target_join(dir, source)?;
                collect_target_assets(&root)
            }
        }
    }
}

#[derive(Debug, Clone)]
pub struct TargetAssetFile {
    pub relative_path: String,
    pub bytes: Vec<u8>,
}

/// The files a `shared_from` bundle borrows, read from the owning built-in
/// target's embedded bundle.
fn borrowed_asset_files(owner: &str, source: &str) -> Result<Vec<TargetAssetFile>> {
    let target = rumoca_phase_codegen::templates::builtin_target(owner).with_context(|| {
        format!("[[assets]] source '{source}' borrows from unknown target '{owner}'")
    })?;
    let files = target
        .asset_files(source)
        .with_context(|| format!("Target '{owner}' lends no asset source '{source}' to borrow"))?;
    Ok(files
        .into_iter()
        .map(|(relative_path, bytes)| TargetAssetFile {
            relative_path: relative_path.to_owned(),
            bytes: bytes.to_vec(),
        })
        .collect())
}

fn collect_target_assets(root: &Path) -> Result<Vec<TargetAssetFile>> {
    if !root.is_dir() {
        bail!(
            "Target asset source '{}' is not a directory",
            root.display()
        );
    }
    let mut paths = Vec::new();
    collect_target_asset_paths(root, root, &mut paths)?;
    paths.sort_by(|left, right| left.0.cmp(&right.0));
    paths
        .into_iter()
        .map(|(relative_path, path)| {
            Ok(TargetAssetFile {
                relative_path,
                bytes: std::fs::read(&path)
                    .with_context(|| format!("Read target asset '{}'", path.display()))?,
            })
        })
        .collect()
}

fn collect_target_asset_paths(
    root: &Path,
    dir: &Path,
    out: &mut Vec<(String, PathBuf)>,
) -> Result<()> {
    for entry in std::fs::read_dir(dir)
        .with_context(|| format!("Read target asset directory '{}'", dir.display()))?
    {
        let entry =
            entry.with_context(|| format!("Read target asset entry in '{}'", dir.display()))?;
        let file_type = entry
            .file_type()
            .with_context(|| format!("Stat target asset '{}'", entry.path().display()))?;
        if file_type.is_symlink() {
            bail!(
                "Target asset source may not contain symlinks: '{}'",
                entry.path().display()
            );
        }
        if file_type.is_dir() {
            collect_target_asset_paths(root, &entry.path(), out)?;
        } else if file_type.is_file() {
            let relative_path = target_asset_relative_path(root, &entry.path())?;
            out.push((relative_path, entry.path()));
        }
    }
    Ok(())
}

fn target_asset_relative_path(root: &Path, path: &Path) -> Result<String> {
    let relative = path.strip_prefix(root).with_context(|| {
        format!(
            "Target asset '{}' is not beneath source root '{}'",
            path.display(),
            root.display()
        )
    })?;
    let mut parts = Vec::new();
    for component in relative.components() {
        let Component::Normal(part) = component else {
            bail!(
                "Target asset path must contain only normal components: '{}'",
                path.display()
            );
        };
        let part = part
            .to_str()
            .with_context(|| format!("Target asset path must be UTF-8: '{}'", path.display()))?;
        parts.push(part);
    }
    if parts.is_empty() {
        bail!(
            "Target asset path must identify a file beneath source root: '{}'",
            path.display()
        );
    }
    Ok(parts.join("/"))
}

impl TargetTemplateSource for TargetBundle {
    fn template_source<'a>(&'a self, template: &str) -> Result<Cow<'a, str>> {
        match self {
            Self::Builtin { target } => target
                .template_source(template)
                .map(Cow::Borrowed)
                .ok_or_else(|| {
                    anyhow::anyhow!("Built-in target references unknown template '{template}'")
                }),
            Self::Directory { dir, .. } => {
                let path = safe_target_join(dir, template)?;
                std::fs::read_to_string(&path)
                    .map(Cow::Owned)
                    .with_context(|| format!("Read target template {}", path.display()))
            }
        }
    }
}

pub trait TargetTemplateSource {
    fn template_source<'a>(&'a self, template: &str) -> Result<Cow<'a, str>>;
}

impl TargetTemplateSource for BTreeMap<String, String> {
    fn template_source<'a>(&'a self, template: &str) -> Result<Cow<'a, str>> {
        self.get(template)
            .map(|source| Cow::Borrowed(source.as_str()))
            .ok_or_else(|| anyhow::anyhow!("Target template not found: {template}"))
    }
}

pub fn builtin_target_descriptors_for_ir(ir: TargetTemplateIr) -> Vec<BuiltinTargetDescriptor> {
    templates::builtin_targets()
        .iter()
        .filter(|target| target_manifest_ir(target.manifest) == Some(ir))
        .map(|target| BuiltinTargetDescriptor {
            id: target.name.to_string(),
            label: target.name.to_string(),
            manifest: target.manifest,
        })
        .collect()
}

pub fn builtin_target_compatibility_matrix() -> Result<Vec<TargetCompatibilityEntry>> {
    templates::builtin_targets()
        .iter()
        .map(|target| {
            let manifest = parse_target_manifest(target.manifest)
                .with_context(|| format!("Parse built-in target '{}'", target.name))?;
            Ok(target_compatibility_entry(target.name, &manifest))
        })
        .collect()
}

fn target_compatibility_entry(id: &str, manifest: &TargetManifest) -> TargetCompatibilityEntry {
    let capabilities = manifest.capabilities.as_ref();
    let tensor = capabilities.and_then(|capabilities| capabilities.tensor.as_ref());
    let scalar_fallback = capabilities
        .and_then(|capabilities| capabilities.scalar_fallback)
        .unwrap_or(true);
    TargetCompatibilityEntry {
        id: id.to_string(),
        label: manifest.name.clone().unwrap_or_else(|| id.to_string()),
        ir: manifest.ir,
        execution_mode: manifest.execution_mode.clone(),
        deployment_class: manifest.deployment_class.clone(),
        readiness_level: manifest.readiness_level,
        scalar_programs: scalar_program_support(manifest.ir),
        matmul: tensor_feature_support(
            manifest.ir,
            scalar_fallback,
            tensor.and_then(|tensor| tensor.matmul),
        ),
        linsolve: tensor_feature_support(
            manifest.ir,
            scalar_fallback,
            tensor.and_then(|tensor| tensor.linsolve),
        ),
        elementwise: tensor_feature_support(
            manifest.ir,
            scalar_fallback,
            tensor.and_then(|tensor| tensor.elementwise),
        ),
        stencil: tensor_feature_support(
            manifest.ir,
            scalar_fallback,
            tensor.and_then(|tensor| tensor.stencil),
        ),
        reductions: tensor_feature_support(
            manifest.ir,
            scalar_fallback,
            tensor.and_then(|tensor| tensor.reductions),
        ),
        supports_dynamic_shapes: tensor.and_then(|tensor| tensor.supports_dynamic_shapes),
        sparse: feature_support(tensor.and_then(|tensor| tensor.sparse)),
        dtypes: tensor_dtypes(tensor),
        events: feature_support(capabilities.and_then(|capabilities| capabilities.events)),
        periodic_sample_events: feature_support(
            capabilities.and_then(|capabilities| capabilities.periodic_sample_events),
        ),
        runtime_events: feature_support(
            capabilities.and_then(|capabilities| capabilities.runtime_events),
        ),
        forward_ad: feature_support(capabilities.and_then(|capabilities| capabilities.forward_ad)),
        reverse_ad: feature_support(capabilities.and_then(|capabilities| capabilities.reverse_ad)),
        dynamic_control_flow: feature_support(
            capabilities.and_then(|capabilities| capabilities.dynamic_control_flow),
        ),
        host_callbacks: feature_support(
            capabilities.and_then(|capabilities| capabilities.host_callbacks),
        ),
        algebraic_projection: feature_support(
            capabilities.and_then(|capabilities| capabilities.algebraic_projection),
        ),
    }
}

fn tensor_dtypes(tensor: Option<&TensorCapabilities>) -> Vec<String> {
    match tensor.and_then(|tensor| tensor.dtypes.as_ref()) {
        Some(dtypes) => dtypes.clone(),
        None => Vec::new(),
    }
}

fn scalar_program_support(ir: TargetTemplateIr) -> TargetFeatureSupport {
    match ir {
        TargetTemplateIr::Solve => TargetFeatureSupport::Native,
        TargetTemplateIr::Dae
        | TargetTemplateIr::Fmi
        | TargetTemplateIr::Flat
        | TargetTemplateIr::Ast
        | TargetTemplateIr::AlgorithmCode
        | TargetTemplateIr::AlgorithmBlock => TargetFeatureSupport::Unsupported,
    }
}

fn tensor_feature_support(
    ir: TargetTemplateIr,
    scalar_fallback: bool,
    capability: Option<TensorCapability>,
) -> TargetFeatureSupport {
    if !matches!(ir, TargetTemplateIr::Solve | TargetTemplateIr::Fmi) {
        return TargetFeatureSupport::Unsupported;
    }
    match capability {
        Some(TensorCapability::Native) => TargetFeatureSupport::Native,
        Some(TensorCapability::Scalar) if scalar_fallback => TargetFeatureSupport::Scalar,
        Some(TensorCapability::Scalar) => TargetFeatureSupport::Unsupported,
        Some(TensorCapability::Unsupported) => TargetFeatureSupport::Unsupported,
        None => TargetFeatureSupport::Unknown,
    }
}

fn feature_support(value: Option<bool>) -> TargetFeatureSupport {
    match value {
        Some(true) => TargetFeatureSupport::Native,
        Some(false) => TargetFeatureSupport::Unsupported,
        None => TargetFeatureSupport::Unknown,
    }
}

impl TargetManifest {
    /// Whether this standalone Solve printer takes typed scalar call bodies.
    pub fn fixed_scalar_calls(&self) -> bool {
        self.fixed_scalar_calls == Some(true)
    }

    /// The latest stage the templates read: how far a compile has to run.
    pub fn latest_stage(&self) -> TargetStage {
        self.reads.iter().copied().fold(self.ir.stage(), Ord::max)
    }

    /// Whether the templates read `stage`.
    pub fn reads(&self, stage: TargetStage) -> bool {
        self.reads.contains(&stage)
    }

    /// Resolve the arithmetic of retained typed calls before the checked
    /// component or Solve model is constructed.
    pub fn call_arithmetic(&self) -> SolveArithmeticProfile {
        match self.call_precision {
            Some(CallPrecision::F32) => SolveArithmeticProfile::construct(
                SolveRealFormat::Binary32,
                SolveIntegerDomain::FULL,
            ),
            Some(CallPrecision::F64) | None => SolveArithmeticProfile::BINARY64,
        }
    }

    /// Source previews have no schedule selection or linked evidence replay.
    /// Refuse scheduled targets before generating a default projection.
    pub fn ensure_algorithm_source_preview(&self) -> Result<()> {
        if self.product_graph.is_some() {
            bail!("source preview cannot apply [product_graph]. Generate with the rumoca CLI");
        }
        if self.embedded_schedule.is_some() {
            bail!("source preview cannot apply [embedded_schedule]. Generate with the rumoca CLI");
        }
        if self.tile_contractions == Some(true) {
            bail!("source preview cannot apply tile_contractions. Generate with the rumoca CLI");
        }
        if !matches!(self.inline_policy, None | Some(TargetInlinePolicy::None)) {
            bail!("source preview cannot apply inline_policy. Generate with the rumoca CLI");
        }
        Ok(())
    }

    /// The arithmetic profile an `algorithm-block` target refines its GALEC
    /// package under: binary32 Real (the embedded C ABI) and the Integer
    /// domain the manifest declares, which it must.
    pub fn algorithm_block_profile(&self) -> Result<rumoca_ir_solve::SolveArithmeticProfile> {
        self.binary32_profile("algorithm-block-integer-domain")
    }

    /// The language a lane target prints Solve's typed pure-call owners in.
    pub fn typed_owner_language(&self) -> Option<TypedOwnerLanguage> {
        self.capabilities
            .as_ref()
            .and_then(|caps| caps.typed_owners)
    }

    /// The arithmetic a Solve target's typed owners are constructed under: a
    /// typed-owner target whose only tensor dtype is f32 computes in binary32
    /// Real and the Integer domain it declares, which it must; any other
    /// Solve target keeps binary64 and the full Integer domain.
    pub fn solve_call_arithmetic(&self) -> Result<SolveArithmeticProfile> {
        let tensor = self
            .capabilities
            .as_ref()
            .and_then(|caps| caps.tensor.as_ref());
        if self.typed_owner_language().is_some() && tensor_dtypes(tensor) == ["f32"] {
            return self.binary32_profile("typed-owner-integer-domain");
        }
        Ok(SolveArithmeticProfile::BINARY64)
    }

    /// Binary32 Real with the declared `[integer]` domain; `feature` names
    /// the refusal when the manifest declares none.
    fn binary32_profile(&self, feature: &str) -> Result<SolveArithmeticProfile> {
        let target = self.name.as_deref().unwrap_or("custom");
        let integer = self.integer.as_ref().with_context(|| {
            format!(
                "unsupported-feature:{feature}: target '{target}' must declare its [integer] domain"
            )
        })?;
        let domain =
            rumoca_ir_solve::SolveIntegerDomain::construct(integer.minimum, integer.maximum)
                .map_err(|error| anyhow::anyhow!("target '{target}' [integer] domain: {error}"))?;
        Ok(SolveArithmeticProfile::construct(
            rumoca_ir_solve::SolveRealFormat::Binary32,
            domain,
        ))
    }
}

pub fn parse_target_manifest(source: &str) -> Result<TargetManifest> {
    let mut manifest: TargetManifest = toml::from_str(source).context("Parse target.toml")?;
    // Resolve inherited package roles before checking the product graph.
    projection_roles::resolve(&mut manifest, source)?;
    validate_target_manifest(&manifest)?;
    Ok(manifest)
}

pub fn target_manifest_ir(source: &str) -> Option<TargetTemplateIr> {
    parse_target_manifest(source)
        .ok()
        .map(|manifest| manifest.ir)
}

pub fn target_ir_is_dae_renderable(ir: TargetTemplateIr) -> bool {
    matches!(ir, TargetTemplateIr::Dae | TargetTemplateIr::Fmi)
}

pub fn render_dae_target_files(
    source: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    dae: &dae::Dae,
    model_name: &str,
) -> Result<Vec<RenderedTargetFile>> {
    ensure_target_has_rendered_files(manifest)?;
    if !target_ir_is_dae_renderable(manifest.ir) {
        bail!(
            "{:?} IR is not available from DAE-only target render state",
            manifest.ir
        );
    }
    let capabilities = manifest
        .capabilities
        .as_ref()
        .context("DAE target manifest must declare a [capabilities] table")?;
    validate_dae_target_capabilities(dae, manifest, capabilities)?;
    let mut files = Vec::with_capacity(manifest.files.len());
    for file in &manifest.files {
        let template = source.template_source(&file.template)?;
        let bindings =
            target_file_bindings(file, |count| render_dae_target_str(dae, count, model_name))?;
        for binding in bindings {
            let path = render_dae_target_str(dae, &bind_template(&binding, &file.path), model_name)
                .with_context(|| format!("Render target output path '{}'", file.path))?;
            let content =
                render_dae_target_str(dae, &bind_template(&binding, template.as_ref()), model_name)
                    .with_context(|| format!("Render target template '{}'", file.template))?;
            if !file.emits(&content) {
                continue;
            }
            files.push(RenderedTargetFile {
                path: path.trim().to_string(),
                content,
            });
        }
    }
    Ok(files)
}

/// Capability gate for Flat templates that declare a `[capabilities]` table.
///
/// Flat templates render the Flat model directly, so a section the template
/// never reads is silently absent from the output: a `when` chain or an
/// algorithm section would vanish and the emitted model would still compile,
/// simulating different dynamics. A Flat target that declares `events` or
/// `algorithms` unsupported converts that silent loss into a refusal.
pub fn validate_flat_target_capabilities(
    flat: &rumoca_ir_flat::Model,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    if capabilities.events == Some(false) && !flat.when_chains.is_empty() {
        unsupported_feature(
            manifest,
            "events",
            format!("{} when-equation chain(s)", flat.when_chains.len()),
        )?;
    }
    let algorithm_sections = flat.algorithms.len() + flat.initial_algorithms.len();
    if capabilities.algorithms == Some(false) && algorithm_sections != 0 {
        unsupported_feature(
            manifest,
            "algorithms",
            format!("{algorithm_sections} algorithm section(s)"),
        )?;
    }
    Ok(())
}

pub fn validate_dae_target_capabilities(
    dae: &dae::Dae,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    if dae_has_unlowered_source_temporal_operators(dae) {
        bail!(
            "invalid canonical DAE for target '{}': a source temporal or synchronous operator survived the Phase-DAE boundary",
            manifest.name.as_deref().unwrap_or("<unnamed>")
        );
    }
    let (state_count, residual_owner_count, continuous_family_count) = dae.inspect(|view| {
        let state_count = view
            .variables()
            .filter(|(_, variable)| variable.role() == dae::VariableRole::State)
            .count();
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        (
            state_count,
            definitions.remaining_owner_count(),
            view.continuous_family_count(),
        )
    });
    // DAE templates must explicitly consume compact families. Algorithm Code
    // targets own a stronger, target-specific projection proof and re-check
    // every family before lowering; the generic renderer must not reject that
    // canonical input before the projection can inspect it.
    if manifest.ir == TargetTemplateIr::Dae
        && capabilities.structured_equation_families != Some(true)
        && continuous_family_count != 0
    {
        unsupported_feature(
            manifest,
            "structured_equation_families",
            format!("{continuous_family_count} compact equation family owner(s)"),
        )?;
    }
    if capabilities.continuous_states == Some(false) && state_count != 0 {
        unsupported_feature(
            manifest,
            "continuous_states",
            format!("{state_count} state(s)"),
        )?;
    }
    // A Solve/FMI target does not emit DAE owners directly. Its later checked
    // projection distinguishes explicit derivative rows from retained
    // algebraic residuals; rejecting every source equation here would make a
    // plain explicit ODE impossible to export.
    if manifest.ir == TargetTemplateIr::Dae
        && capabilities.residual_equations == Some(false)
        && residual_owner_count != 0
    {
        unsupported_feature(
            manifest,
            "residual_equations",
            format!("{residual_owner_count} equation(s)"),
        )?;
    }
    if capabilities.external_functions == Some(false)
        && dae_has_external_functions(dae, admitted_native_bodies(manifest))
    {
        unsupported_feature(
            manifest,
            "external_functions",
            "external declarations present",
        )?;
    }
    if capabilities.external_tables == Some(false) && dae_uses_external_tables(dae) {
        unsupported_feature(manifest, "external_tables", "table runtime calls present")?;
    }
    if capabilities.random == Some(false) && dae_uses_random(dae) {
        unsupported_feature(manifest, "random", "random runtime calls present")?;
    }
    if capabilities.initialization == Some(false)
        && !supports_parameter_initialization(manifest, capabilities)
        && dae_has_initialization(dae)
    {
        unsupported_feature(manifest, "initialization", "initial equations present")?;
    }
    validate_dae_event_capabilities(dae, manifest, capabilities)?;
    if capabilities.dynamic_ranges == Some(false) && dae_has_dynamic_ranges(dae) {
        unsupported_feature(
            manifest,
            "dynamic_ranges",
            "non-literal range expressions present",
        )?;
    }
    if capabilities.dynamic_derivative_subscripts == Some(false)
        && dae_has_dynamic_derivative_subscripts(dae)
    {
        unsupported_feature(
            manifest,
            "dynamic_derivative_subscripts",
            "derivative references with dynamic subscripts present",
        )?;
    }
    Ok(())
}

fn validate_dae_event_capabilities(
    dae: &dae::Dae,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    if capabilities.events != Some(true)
        && !supports_static_assertions(manifest, capabilities)
        && !defers_periodic_clock_check(manifest, capabilities)
        && dae_has_events(dae)
    {
        unsupported_feature(manifest, "events", "event or condition partitions present")?;
    }
    if capabilities.runtime_events == Some(false) && dae_has_runtime_events(dae) {
        unsupported_feature(
            manifest,
            "runtime_events",
            "delay-history or terminal-event runtime support is required",
        )?;
    }
    if capabilities.clocks != Some(true)
        && !defers_periodic_clock_check(manifest, capabilities)
        && dae_has_clocks(dae)
    {
        unsupported_feature(manifest, "clocks", "clock partition entries present")?;
    }
    Ok(())
}

pub fn validate_solve_target_capabilities(
    solve: &rumoca_ir_solve::SolveProblem,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    validate_solve_target_capabilities_with_calls(solve, None, manifest, capabilities)
}

/// [`validate_solve_target_capabilities`] for a renderer that receives the
/// model's pure-call owners from the same Solve lowering
/// (`SolveTemplateRenderer::new_owned_with_dae_and_calls`): a scalar target
/// then inlines `PureCall` ops, so programs holding them stay renderable.
pub fn validate_solve_target_capabilities_with_calls(
    solve: &rumoca_ir_solve::SolveProblem,
    pure_calls: Option<&rumoca_ir_solve::SolvePureCallTable>,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    solve.validate()?;
    if capabilities.residual_equations != Some(true)
        && solve_requires_residual_equations(
            solve,
            pure_calls,
            capabilities.exact_algebraic_assignments,
            capabilities.algebraic_projection,
        )
    {
        unsupported_feature(
            manifest,
            "residual_equations",
            "checked algebraic refresh retains residual projection stages",
        )?;
    }
    // The Solve presence queries below are owned by `rumoca_ir_solve`
    // (SPEC_0041 §1) and are called qualified so this gate and the checked FMI
    // projection provably read the same facts.
    // A Solve target that renders `solve_blocks.parameter_initialization` /
    // `state_initialization` accepts an initialization made only of ordered
    // assignments into parameter and state slots.
    let parameter_only_initialization = manifest.ir == TargetTemplateIr::Solve
        && capabilities.parameter_initialization == Some(true)
        && rumoca_phase_codegen::explicit_initialization_renderable_with_calls(solve, pure_calls);
    if capabilities.initialization == Some(false)
        && !supports_parameter_initialization(manifest, capabilities)
        && !parameter_only_initialization
        && rumoca_ir_solve::solve_has_initialization(solve)
    {
        unsupported_feature(
            manifest,
            "initialization",
            "initialization residual, projection, or assignment owners present",
        )?;
    }
    let single_clock =
        defers_periodic_clock_check(manifest, capabilities) && supports_periodic_clock(solve);
    if capabilities.events != Some(true)
        && !supports_static_assertions(manifest, capabilities)
        && !single_clock
        && rumoca_ir_solve::solve_has_events(solve)
    {
        unsupported_feature(manifest, "events", "event or discrete partitions present")?;
    }
    if capabilities.runtime_events == Some(false)
        && rumoca_ir_solve::solve_has_runtime_events(solve)
    {
        unsupported_feature(
            manifest,
            "runtime_events",
            "delay-history or terminal-event runtime support is required",
        )?;
    }
    if capabilities.clocks != Some(true)
        && !single_clock
        && rumoca_ir_solve::solve_has_clocks(solve)
    {
        unsupported_feature(manifest, "clocks", "clock partition entries present")?;
    }
    let mut inventory = solve.compute_node_counts();
    inventory.add_assign(solve.initialization.residual().compute_node_counts());
    let uses_linear_solve_component = solve.uses_linear_solve_component()
        || solve
            .initialization
            .residual()
            .uses_linear_solve_component();
    validate_solve_tensor_inventory(
        manifest,
        capabilities,
        inventory,
        uses_linear_solve_component,
    )
}

// The construction-issued partition order is complete for this single clock.
// The WGSL event kernel releases pulse memories and commits ordinary pre(P).
fn supports_periodic_clock(solve: &rumoca_ir_solve::SolveProblem) -> bool {
    solve.events.actions.is_empty()
        && rumoca_phase_codegen::periodic_parameter_clock_admissible(solve)
}

fn defers_periodic_clock_check(
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> bool {
    manifest.ir == TargetTemplateIr::Solve && capabilities.periodic_sample_events == Some(true)
}

fn supports_static_assertions(
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> bool {
    manifest.ir == TargetTemplateIr::Fmi && capabilities.static_assertions == Some(true)
}

fn supports_parameter_initialization(
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> bool {
    manifest.ir == TargetTemplateIr::Fmi && capabilities.parameter_initialization == Some(true)
}

pub fn validate_solve_tensor_inventory(
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
    inventory: rumoca_ir_solve::ComputeNodeCounts,
    uses_linear_solve_component: bool,
) -> Result<()> {
    let scalar_fallback = capabilities.scalar_fallback.unwrap_or(true);
    let tensor = capabilities.tensor.as_ref();

    validate_solve_tensor_feature(
        manifest,
        "tensor.matmul",
        "MatMul",
        inventory.matmul,
        tensor.and_then(|tensor| tensor.matmul),
        scalar_fallback,
    )?;
    validate_solve_tensor_feature(
        manifest,
        "tensor.linsolve",
        "LinSolve",
        inventory
            .linsolve
            .saturating_add(usize::from(uses_linear_solve_component)),
        tensor.and_then(|tensor| tensor.linsolve),
        scalar_fallback,
    )?;
    validate_solve_tensor_feature(
        manifest,
        "tensor.elementwise",
        "Map",
        inventory.map,
        tensor.and_then(|tensor| tensor.elementwise),
        scalar_fallback,
    )?;
    validate_solve_tensor_feature(
        manifest,
        "tensor.stencil",
        "AffineStencil",
        inventory.affine_stencil,
        tensor.and_then(|tensor| tensor.stencil),
        scalar_fallback,
    )
}

fn validate_solve_tensor_feature(
    manifest: &TargetManifest,
    feature: &str,
    display_name: &str,
    count: usize,
    capability: Option<TensorCapability>,
    scalar_fallback: bool,
) -> Result<()> {
    if count == 0 {
        return Ok(());
    }
    match capability {
        Some(TensorCapability::Native) => Ok(()),
        Some(TensorCapability::Scalar) if scalar_fallback => Ok(()),
        Some(TensorCapability::Scalar) => unsupported_tensor_feature(
            manifest,
            feature,
            format!(
                "{display_name} is configured for scalar fallback but scalar fallback is disabled"
            ),
        ),
        Some(TensorCapability::Unsupported) => unsupported_tensor_feature(
            manifest,
            feature,
            format!(
                "{display_name} nodes are present but the target declares {feature} unsupported"
            ),
        ),
        None if scalar_fallback => Ok(()),
        None => unsupported_tensor_feature(
            manifest,
            feature,
            format!(
                "{display_name} nodes are present but the target does not declare native \
                 {display_name} support and scalar fallback is disabled"
            ),
        ),
    }
}

fn unsupported_tensor_feature(
    manifest: &TargetManifest,
    feature: &str,
    detail: impl std::fmt::Display,
) -> Result<()> {
    bail!(
        "unsupported-feature:{feature}: Target '{}' does not support feature '{feature}': {detail}",
        manifest.name.as_deref().unwrap_or("custom")
    )
}

pub fn safe_target_join(root: &Path, relative: impl AsRef<Path>) -> Result<PathBuf> {
    let relative = relative.as_ref();
    if relative.as_os_str().is_empty() {
        bail!("Target manifest path must not be empty");
    }
    if relative.is_absolute() {
        bail!(
            "Target manifest path '{}' must be relative",
            relative.display()
        );
    }
    for component in relative.components() {
        match component {
            Component::Normal(_) | Component::CurDir => {}
            Component::ParentDir | Component::RootDir | Component::Prefix(_) => {
                bail!(
                    "Target manifest path '{}' must not escape the target root",
                    relative.display()
                );
            }
        }
    }
    Ok(root.join(relative))
}

/// A manifest reads its own view's stage, and lists each stage once.
fn validate_reads(manifest: &TargetManifest) -> Result<()> {
    if !manifest.reads(manifest.ir.stage()) {
        bail!(
            "target `reads` must include the stage of its `ir` view ({:?} reads {:?})",
            manifest.ir,
            manifest.ir.stage()
        );
    }
    let mut stages = manifest.reads.clone();
    stages.sort_unstable();
    if stages.windows(2).any(|pair| pair[0] == pair[1]) {
        bail!("target `reads` lists a stage twice: {:?}", manifest.reads);
    }
    Ok(())
}

fn validate_target_manifest(manifest: &TargetManifest) -> Result<()> {
    if manifest.version != 1 {
        bail!(
            "Unsupported target manifest version {}; expected version 1",
            manifest.version
        );
    }
    if manifest.name.as_deref().is_some_and(str::is_empty) {
        bail!("target name must not be empty when present");
    }
    validate_reads(manifest)?;
    embedded_schedule::validate(manifest)?;
    product_graph::validate(manifest)?;
    if manifest.inline_policy.is_some() && manifest.ir != TargetTemplateIr::AlgorithmBlock {
        bail!("inline_policy is only valid for ir = \"algorithm-block\" targets");
    }
    if manifest.description.as_deref().is_some_and(str::is_empty) {
        bail!("target description must not be empty when present");
    }
    if manifest
        .completion_message
        .as_deref()
        .is_some_and(str::is_empty)
    {
        bail!("target completion_message must not be empty when present");
    }
    if manifest
        .readiness_level
        .is_some_and(|readiness_level| readiness_level > 5)
    {
        bail!("target readiness_level must be between 0 and 5");
    }
    if manifest.files.is_empty() {
        bail!("target.toml must contain at least one file entry");
    }
    if matches!(
        manifest.ir,
        TargetTemplateIr::Dae
            | TargetTemplateIr::Fmi
            | TargetTemplateIr::AlgorithmCode
            | TargetTemplateIr::AlgorithmBlock
    ) && manifest.capabilities.is_none()
    {
        bail!(
            "unsupported-feature:target-capabilities-undeclared: DAE-derived target manifest \
             must declare a [capabilities] table"
        );
    }
    if let Some(capabilities) = &manifest.capabilities {
        validate_target_capabilities(manifest, capabilities)?;
    }
    if manifest.fixed_scalar_calls.is_some()
        && (manifest.ir != TargetTemplateIr::Solve
            || !manifest.capabilities.as_ref().is_some_and(|caps| {
                caps.scalar_fallback == Some(true) && caps.typed_owners.is_none()
            }))
    {
        bail!("fixed_scalar_calls requires a standalone Solve target with scalar_fallback = true");
    }
    validate_fmi_options(manifest)?;
    for file in &manifest.files {
        if file.structured_reference
            && (manifest.ir != TargetTemplateIr::AlgorithmBlock || manifest.package.is_none())
        {
            bail!(
                "[[files]] structured_reference requires an algorithm-block package (file '{}')",
                file.path
            );
        }
        if file.each.is_some() && manifest.ir != TargetTemplateIr::Dae {
            bail!(
                "[[files]] `each` (file '{}') is only valid for ir = \"dae\" targets",
                file.path
            );
        }
        if let Some(each) = file.each {
            EachOutputPattern::of(&file.path, each)?;
        }
        if let Some(mode) = file.mode.as_deref() {
            u32::from_str_radix(mode.trim_start_matches("0o"), 8)
                .with_context(|| format!("Parse target file mode '{mode}'"))?;
        }
    }
    validate_checksum_web(&manifest.files)?;
    validate_shared_templates(manifest)?;
    validate_asset_bundles(&manifest.assets)?;
    validate_package(manifest.package.as_ref())?;
    if let Some(integer) = manifest.integer
        && integer.minimum > integer.maximum
    {
        bail!(
            "[integer] minimum ({}) must not exceed maximum ({})",
            integer.minimum,
            integer.maximum
        );
    }
    Ok(())
}

/// Native bodies whose external declarations the target prints itself: the
/// FMI C projection prints fused multiply-add; a device target with the
/// NVIDIA device arithmetic prints both catalogs.
fn admitted_native_bodies(manifest: &TargetManifest) -> AdmittedNativeBodies {
    let nvptx = manifest.specialization.as_ref().is_some_and(|profile| {
        profile.device_arithmetic() == rumoca_ir_solve::SolveDeviceArithmetic::NvptxF32
    });
    let typed_c_fma = manifest.ir == TargetTemplateIr::Solve
        && manifest.typed_owner_language() == Some(TypedOwnerLanguage::C)
        && manifest
            .capabilities
            .as_ref()
            .and_then(|caps| caps.typed_operations.as_ref())
            .is_some_and(|operations| {
                operations
                    .iter()
                    .any(|op| op == "native.fused_multiply_add")
            });
    AdmittedNativeBodies {
        fused_multiply_add: manifest.ir == TargetTemplateIr::Fmi || nvptx || typed_c_fma,
        ptx: nvptx,
    }
}

fn validate_fmi_options(manifest: &TargetManifest) -> Result<()> {
    if manifest.fmi_fixed_step.is_some() && manifest.ir != TargetTemplateIr::Fmi {
        bail!("fmi_fixed_step is only valid for ir = \"fmi\" targets");
    }
    if manifest.fmi_co_simulation_accuracy.is_some() && manifest.ir != TargetTemplateIr::Fmi {
        bail!("fmi_co_simulation_accuracy is only valid for ir = \"fmi\" targets");
    }
    if let Some(precision) = manifest.call_precision {
        if !matches!(manifest.ir, TargetTemplateIr::Fmi | TargetTemplateIr::Solve) {
            bail!("call_precision is only valid for ir = \"fmi\" or ir = \"solve\" targets");
        }
        let dtype = match precision {
            CallPrecision::F32 => "f32",
            CallPrecision::F64 => "f64",
        };
        let tensor = manifest
            .capabilities
            .as_ref()
            .and_then(|caps| caps.tensor.as_ref());
        if !tensor_dtypes(tensor)
            .iter()
            .any(|supported| supported == dtype)
        {
            bail!("call_precision = \"{dtype}\" requires target tensor dtype {dtype}");
        }
    }
    if manifest.specialization.as_ref().is_some_and(|profile| {
        profile.device_arithmetic() == rumoca_ir_solve::SolveDeviceArithmetic::NvptxF32
    }) && (manifest.ir != TargetTemplateIr::Solve
        || !matches!(manifest.call_precision, Some(CallPrecision::F32)))
    {
        // An FMU's C sources are compiled by its importer's C compiler, which
        // has no device instruction sequence.
        bail!(
            "device_arithmetic = \"nvptx-f32\" requires ir = \"solve\" and call_precision = \"f32\""
        );
    }
    if manifest.cuda_packed_calls
        && (manifest.name.as_deref() != Some("cuda-ode")
            || manifest.specialization.as_ref().is_none_or(|profile| {
                profile.device_arithmetic() != rumoca_ir_solve::SolveDeviceArithmetic::NvptxF32
                    && profile.tile_bytes() == 0
            }))
    {
        bail!("cuda_packed_calls requires cuda-ode with nvptx-f32 arithmetic or a tile budget");
    }
    if manifest.cuda_local_arrays
        && (manifest.ir != TargetTemplateIr::Solve
            || manifest.name.as_deref() != Some("cuda-ode")
            || manifest.typed_owner_language() != Some(TypedOwnerLanguage::C)
            || manifest.specialization.is_none())
    {
        bail!(
            "cuda_local_arrays requires the cuda-ode Solve target with C typed owners and [specialization]"
        );
    }
    if let Some(policy) = &manifest.differentiation {
        if manifest.ir != TargetTemplateIr::Solve {
            bail!("[differentiation] requires a Solve target");
        }
        policy.validate()?;
    }
    if let Some(launch) = &manifest.cuda_maps {
        if manifest.ir != TargetTemplateIr::Solve || manifest.name.as_deref() != Some("cuda-ode") {
            bail!("[cuda_maps] requires the cuda-ode Solve target");
        }
        launch.validate()?;
    }
    Ok(())
}

/// Structural checks on a manifest's shared render-environment declarations
/// (`[[partials]]` and `[[files]].shared_as`).
///
/// The two declarations are disjoint by construction: a support partial
/// renders no product file, so declaring the same template both ways is a
/// contradiction rather than a merge. Shared names are global, so a manifest
/// that spells one twice is rejected here before the built-in registry's own
/// cross-target uniqueness check (in the code-gen crate's `build.rs`) can even
/// see it.
fn validate_shared_templates(manifest: &TargetManifest) -> Result<()> {
    let mut shared_names = BTreeMap::<&str, &str>::new();
    for file in &manifest.files {
        let Some(shared_as) = file.shared_as.as_deref() else {
            continue;
        };
        if shared_as.trim().is_empty() {
            bail!(
                "[[files]] entry for template '{}' declares an empty shared_as name",
                file.template
            );
        }
        if let Some(previous) = shared_names.insert(shared_as, &file.template) {
            bail!(
                "shared render-environment name '{shared_as}' is declared twice in one \
                 target, by '{previous}' and '{}'",
                file.template
            );
        }
    }
    for partial in &manifest.partials {
        if partial.template.trim().is_empty() {
            bail!("[[partials]] entry must name a template file");
        }
        if partial.name.trim().is_empty() {
            bail!(
                "[[partials]] entry for template '{}' must declare the shared \
                 render-environment name templates import it under",
                partial.template
            );
        }
        if let Some(file) = manifest
            .files
            .iter()
            .find(|file| file.template == partial.template)
        {
            bail!(
                "template '{}' is declared both as a [[files]] artifact (path '{}') and as \
                 a [[partials]] support partial; a support partial renders no product file, \
                 so the two declarations are mutually exclusive",
                partial.template,
                file.path
            );
        }
        if let Some(previous) = shared_names.insert(&partial.name, &partial.template) {
            bail!(
                "shared render-environment name '{}' is declared twice in one target, by \
                 '{previous}' and '{}'",
                partial.name,
                partial.template
            );
        }
    }
    Ok(())
}

/// Reject a directory target whose shared render-environment declarations
/// cannot be honored.
///
/// The render environment is built once from the built-in registry
/// (`templates::shared_templates()`), so a directory target's own partial file
/// is never registered. Without this check a user who copies a built-in target
/// directory and edits its partial gets output rendered from the built-in
/// text: a silent no-op, and precisely the trap a "first-class" partial
/// concept must not ship with. Both failure modes are named exactly:
///
/// * an unknown shared name would fail later, deep inside a render, as a
///   missing template; and
/// * a known name whose bytes differ would not fail at all.
fn validate_directory_shared_templates(dir: &Path, manifest: &TargetManifest) -> Result<()> {
    let declarations = manifest
        .partials
        .iter()
        .map(|partial| (partial.name.as_str(), partial.template.as_str()))
        .chain(manifest.files.iter().filter_map(|file| {
            file.shared_as
                .as_deref()
                .map(|shared_as| (shared_as, file.template.as_str()))
        }));
    for (name, template) in declarations {
        let Some(shared) = templates::shared_template(name) else {
            bail!(
                "Target directory '{}' declares shared render-environment name '{name}' for \
                 template '{template}', but shared names are registered only from built-in \
                 targets. A directory target cannot add one: render '{template}' from a \
                 [[files]] entry, or use the built-in name a built-in target already \
                 publishes.",
                dir.display()
            );
        };
        let path = safe_target_join(dir, template)?;
        let source = std::fs::read_to_string(&path)
            .with_context(|| format!("Read target template {}", path.display()))?;
        // A non-`.jinja` partial is registered verbatim, inside `{% raw %}`.
        let source = if template.ends_with(".jinja") {
            source
        } else {
            format!("{{% raw %}}{source}{{% endraw %}}")
        };
        if source != shared.source {
            bail!(
                "Target directory '{}' declares shared render-environment name '{name}' for \
                 template '{template}', but that name resolves to the built-in \
                 '{}/{}' and this copy differs from it. Every template importing '{name}' \
                 would render the built-in text, so the local edit would silently do \
                 nothing. Rename the template and render it from a [[files]] entry, or \
                 revert it to the built-in source.",
                dir.display(),
                shared.target,
                shared.path
            );
        }
    }
    Ok(())
}

fn validate_package(package: Option<&TargetPackage>) -> Result<()> {
    let Some(package) = package else {
        return Ok(());
    };
    if package.root.trim().is_empty() {
        bail!("[package] root must not be empty");
    }
    for required in &package.required_files {
        if required.trim().is_empty() {
            bail!("[package] required_files entries must not be empty");
        }
    }
    if let Some(archive) = &package.archive
        && archive.path.trim().is_empty()
    {
        bail!("[package.archive] path must not be empty");
    }
    Ok(())
}

/// Fail-early structural checks on the declared checksum web (contract §4a/
/// §4c), before any rendering: file `id`s are unique, every `[[files.checksums]]`
/// `of` resolves to a declared `id`, no file checksums itself (the no-self-hash
/// invariant that keeps the edge set a DAG), and every `as` key is non-empty and
/// unique per file. Cycle detection is the packaging topo sort's job (it renders
/// nothing on a cycle); this rejects the malformed declarations that can be seen
/// without ordering.
fn validate_checksum_web(files: &[TargetFile]) -> Result<()> {
    let mut ids = std::collections::BTreeSet::new();
    for file in files {
        if let Some(id) = &file.id {
            if id.trim().is_empty() {
                bail!("[[files]] id must not be empty (path '{}')", file.path);
            }
            if !ids.insert(id.as_str()) {
                bail!("duplicate [[files]] id '{id}' (ids must be unique per target)");
            }
        }
    }
    for file in files {
        let mut as_keys = std::collections::BTreeSet::new();
        for need in &file.checksums {
            if need.as_key.trim().is_empty() {
                bail!(
                    "[[files.checksums]] `as` must not be empty (file '{}', of = '{}')",
                    file.path,
                    need.of
                );
            }
            if !as_keys.insert(need.as_key.as_str()) {
                bail!(
                    "[[files.checksums]] `as` = '{}' is declared twice on file '{}'; each `as` \
                     key names one distinct injected checksum, so a duplicate would silently \
                     overwrite one producer's real SHA-1 with another's",
                    need.as_key,
                    file.path
                );
            }
            if !ids.contains(need.of.as_str()) {
                bail!(
                    "[[files.checksums]] of = '{}' on file '{}' names no [[files]] id \
                     (declare `id = \"{}\"` on the producer file)",
                    need.of,
                    file.path,
                    need.of
                );
            }
            if file.id.as_deref() == Some(need.of.as_str()) {
                bail!(
                    "[[files.checksums]] of = '{}' on file '{}' checksums itself; a file \
                     can never embed its own hash (contract §4c no-self-hash invariant)",
                    need.of,
                    file.path
                );
            }
        }
    }
    Ok(())
}

/// Fail-early checks on declared target-relative asset trees.
fn validate_asset_bundles(assets: &[AssetBundle]) -> Result<()> {
    for asset in assets {
        if asset.source.trim().is_empty() {
            bail!("[[assets]] source must not be empty");
        }
        if asset.dest.trim().is_empty() {
            bail!(
                "[[assets]] dest must not be empty (source '{}')",
                asset.source
            );
        }
        if asset
            .shared_from
            .as_deref()
            .is_some_and(|owner| owner.trim().is_empty())
        {
            bail!(
                "[[assets]] shared_from must name the owning target when present (source '{}')",
                asset.source
            );
        }
    }
    Ok(())
}

pub fn ensure_target_has_rendered_files(manifest: &TargetManifest) -> Result<()> {
    if manifest.files.is_empty() {
        bail!(
            "target '{}' is manifest-only and does not define generated files yet",
            manifest.name.as_deref().unwrap_or("custom")
        );
    }
    Ok(())
}

fn validate_target_capabilities(
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    if capabilities.static_assertions.is_some() && manifest.ir != TargetTemplateIr::Fmi {
        bail!("static_assertions capability is only valid for FMI targets");
    }
    if capabilities.parameter_initialization.is_some()
        && !matches!(manifest.ir, TargetTemplateIr::Solve | TargetTemplateIr::Fmi)
    {
        bail!("parameter_initialization capability is only valid for Solve-derived targets");
    }
    if capabilities.algorithms.is_some() && manifest.ir != TargetTemplateIr::Flat {
        bail!("algorithms capability is only valid for ir = \"flat\" targets");
    }
    if capabilities.structured_equation_families.is_some() && manifest.ir != TargetTemplateIr::Dae {
        bail!("structured_equation_families capability is only valid for ir = \"dae\" targets");
    }
    if capabilities.exact_algebraic_assignments.is_some()
        && !matches!(manifest.ir, TargetTemplateIr::Solve | TargetTemplateIr::Fmi)
    {
        bail!("exact_algebraic_assignments capability is only valid for Solve-derived targets");
    }
    if capabilities.algebraic_projection.is_some() && manifest.ir != TargetTemplateIr::Fmi {
        bail!("algebraic_projection capability is only valid for FMI targets");
    }
    if capabilities.typed_owners.is_none()
        && (capabilities.typed_operations.is_some()
            || capabilities.typed_recursion.is_some()
            || capabilities.max_lane_workspace_cells.is_some())
    {
        bail!(
            "typed_operations, typed_recursion and max_lane_workspace_cells describe a typed_owners printer"
        );
    }
    // A printer admits only the kinds it declares, each one Solve names.
    if capabilities.typed_owners.is_some() && capabilities.typed_operations.is_none() {
        bail!("a typed_owners printer must declare typed_operations");
    }
    if let Some(unknown) = capabilities
        .typed_operations
        .iter()
        .flatten()
        .find(|kind| !rumoca_ir_solve::SOLVE_OPERATION_KINDS.contains(&kind.as_str()))
    {
        bail!("typed_operations names '{unknown}', which is not a Solve operation kind");
    }
    if capabilities.tensor.is_some()
        && !matches!(manifest.ir, TargetTemplateIr::Solve | TargetTemplateIr::Fmi)
    {
        bail!("tensor capabilities are only valid for Solve-derived targets");
    }
    if capabilities.scalar_fallback == Some(false) {
        let Some(tensor) = &capabilities.tensor else {
            return Ok(());
        };
        let scalar_tensor_ops = [
            ("tensor.matmul", tensor.matmul),
            ("tensor.linsolve", tensor.linsolve),
            ("tensor.elementwise", tensor.elementwise),
            ("tensor.stencil", tensor.stencil),
            ("tensor.reductions", tensor.reductions),
        ]
        .into_iter()
        .filter_map(|(name, mode)| (mode == Some(TensorCapability::Scalar)).then_some(name))
        .collect::<Vec<_>>();
        if !scalar_tensor_ops.is_empty() {
            bail!(
                "target.toml sets scalar_fallback = false but marks {} as scalar",
                scalar_tensor_ops.join(", ")
            );
        }
    }
    if let Some(tensor) = &capabilities.tensor
        && tensor
            .dtypes
            .as_ref()
            .is_some_and(|dtypes| dtypes.iter().any(|dtype| dtype.trim().is_empty()))
    {
        bail!("target tensor dtypes must not contain empty entries");
    }
    Ok(())
}

fn render_dae_target_str(dae: &dae::Dae, template: &str, model_name: &str) -> Result<String> {
    crate::codegen_api::render_dae_template_with_name(dae, template, model_name)
        .map_err(anyhow::Error::from)
}

fn unsupported_feature(
    manifest: &TargetManifest,
    feature: &str,
    detail: impl std::fmt::Display,
) -> Result<()> {
    bail!(
        "unsupported-feature:{}: Target '{}' does not support feature '{}': {} \
         (its target.toml declares `[capabilities] {}` unsupported)",
        feature,
        manifest.name.as_deref().unwrap_or("custom"),
        feature,
        detail,
        feature
    )
}
