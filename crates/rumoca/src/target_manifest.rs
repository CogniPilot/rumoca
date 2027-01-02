use std::path::Path;
#[cfg(any(feature = "scheduled-sim", feature = "fmu-packaging"))]
use std::path::PathBuf;
#[cfg(all(test, feature = "scheduled-sim"))]
use std::process::Command;

#[cfg(any(feature = "scheduled-sim", feature = "fmu-packaging"))]
use crate::compile_products;
#[cfg(any(feature = "scheduled-sim", feature = "fmu-packaging"))]
use crate::compile_products::OutputRecord;
#[cfg(feature = "scheduled-sim")]
use crate::compile_products::Product;
#[cfg(feature = "fmu-packaging")]
use crate::packaging::PublishedPackage;
use crate::{CompilationResult, TemplateIr, error::CompilerError};
use anyhow::{Context, Result, bail};
use rumoca_compile::codegen::render_flat_template_with_name;
#[cfg(any(feature = "scheduled-sim", feature = "fmu-packaging"))]
use rumoca_compile::codegen::targets::safe_target_join;
use rumoca_compile::codegen::targets::{
    RenderedTargetFile, TargetBundle, TargetFile, TargetInlinePolicy, TargetManifest, TargetStage,
    TargetTemplateIr, TargetTemplateSource, bind_template, ensure_target_has_rendered_files,
    target_file_bindings,
};
#[cfg(feature = "fmu-packaging")]
use rumoca_compile::codegen::targets::{TargetArchiveFormat, TargetArchiveRoot};
use rumoca_compile::compile::FlatModel;
use rumoca_core::PhaseError;
use rumoca_ir_galec::package::{EmissionPolicy, InlinePolicy};
use rumoca_phase_codegen::AlgorithmCodeTemplateRenderer;
use rumoca_phase_galec::{GalecInput, GalecOptions, GalecTargetError};

#[cfg(feature = "fmu-packaging")]
mod efmu_evidence;
mod embedded_schedule;
mod product_graph;

struct TargetModelIdentity<'a> {
    semantic_name: &'a str,
    artifact_stem: String,
}

impl<'a> TargetModelIdentity<'a> {
    fn new(semantic_name: &'a str) -> Self {
        Self {
            semantic_name,
            artifact_stem: semantic_name.replace('.', "_"),
        }
    }
}

/// What a target renders from: the stages its compile ran to.
#[derive(Clone, Copy)]
pub(crate) enum TargetSource<'a> {
    /// A full compile: Flat, the DAE and the lowered stages.
    Compiled(&'a CompilationResult),
    /// A compile that stopped at Flat, for a target that reads nothing later.
    /// Only the CLI's stage-limited dispatch compiles that little.
    #[cfg(feature = "scheduled-sim")]
    Flat(&'a FlatModel),
}

impl<'a> TargetSource<'a> {
    fn flat(self) -> &'a FlatModel {
        match self {
            Self::Compiled(result) => &result.flat,
            #[cfg(feature = "scheduled-sim")]
            Self::Flat(flat) => flat,
        }
    }

    /// The full compile. A Flat-only source asked for a later stage means
    /// dispatch compiled less than the target declares it reads.
    fn compiled(self) -> Result<&'a CompilationResult> {
        match self {
            Self::Compiled(result) => Ok(result),
            #[cfg(feature = "scheduled-sim")]
            Self::Flat(_) => bail!(
                "internal error: a target that reads a stage after Flat was compiled only to Flat"
            ),
        }
    }
}

/// A manifest can shape the executable projection. The existing
/// checked lowering owns legality and the separate structured reference.
fn target_emission_policy(manifest: &TargetManifest) -> EmissionPolicy {
    EmissionPolicy {
        inline: inline_policy(manifest.inline_policy),
        tile_contractions: manifest.tile_contractions.unwrap_or(false),
        ..EmissionPolicy::reviewable()
    }
}

fn inline_policy(policy: Option<TargetInlinePolicy>) -> InlinePolicy {
    match policy {
        None | Some(TargetInlinePolicy::None) => InlinePolicy::None,
        Some(TargetInlinePolicy::Annotated) => InlinePolicy::Annotated,
        Some(TargetInlinePolicy::CostModel) => InlinePolicy::CostModel,
        Some(TargetInlinePolicy::All) => InlinePolicy::All,
    }
}

/// A manifest `--target`, resolved once: the bundle and manifest that both
/// the compile depth and the render are taken from.
#[cfg(feature = "scheduled-sim")]
pub(crate) struct ResolvedTarget {
    bundle: TargetBundle,
    manifest: TargetManifest,
}

#[cfg(feature = "scheduled-sim")]
impl ResolvedTarget {
    pub(crate) fn has_embedded_schedule(&self) -> bool {
        self.manifest.embedded_schedule.is_some() || self.manifest.product_graph.is_some()
    }

    pub(crate) fn default_emission_policy(&self) -> EmissionPolicy {
        target_emission_policy(&self.manifest)
    }

    /// The latest stage the target reads: how far its compile has to run.
    pub(crate) fn latest_stage(&self) -> TargetStage {
        self.manifest.latest_stage()
    }
}

/// Resolve a manifest `--target`; `None` for a raw `.jinja` template, whose
/// IR `--phase` picks (default DAE).
#[cfg(feature = "scheduled-sim")]
pub(crate) fn resolve_target(
    target: &str,
    phase: Option<TemplateIr>,
) -> Result<Option<ResolvedTarget>> {
    if raw_template_target(target) {
        return Ok(None);
    }
    let (bundle, manifest) = resolve_manifest_target(target, phase)?;
    Ok(Some(ResolvedTarget { bundle, manifest }))
}

/// Compile a resolved manifest target from the stages `source` holds.
#[cfg(feature = "scheduled-sim")]
pub(crate) fn compile_resolved_target(
    source: TargetSource<'_>,
    model: &str,
    target: &ResolvedTarget,
    output: Option<PathBuf>,
    emission_policy: EmissionPolicy,
    record: Option<&OutputRecord>,
) -> Result<Vec<Product>> {
    compile_manifest_source(
        source,
        model,
        &target.bundle,
        &target.manifest,
        output,
        emission_policy,
        record,
    )
}

#[cfg(feature = "scheduled-sim")]
pub(crate) fn compile_target(
    result: &CompilationResult,
    model: &str,
    target: &str,
    output: Option<PathBuf>,
    phase: Option<TemplateIr>,
    emission_policy: EmissionPolicy,
    record: Option<&OutputRecord>,
) -> Result<Vec<Product>> {
    if raw_template_target(target) {
        let identity = TargetModelIdentity::new(model);
        // A raw .jinja receives the IR chosen by --phase (default DAE).
        let products = compile_raw_template_target(
            result,
            &identity,
            target,
            output,
            phase.unwrap_or(TemplateIr::Dae),
        )?;
        if let Some(record) = record {
            record.finish(&products)?;
        }
        return Ok(products);
    }
    let (bundle, manifest) = resolve_manifest_target(target, phase)?;
    compile_manifest_target(
        result,
        model,
        &bundle,
        &manifest,
        output,
        emission_policy,
        record,
    )
}

/// Compile one manifest-declared package through the same checked renderer and
/// transactional package writer used by `rumoca compile --target`.
///
/// This entry point deliberately owns packaging only. It keeps standards gates
/// independent of simulation, transport, input-device, and viewer features.
#[cfg(feature = "fmu-packaging")]
pub fn compile_packaged_target(
    result: &CompilationResult,
    model: &str,
    target: &str,
    output: PathBuf,
) -> Result<PublishedPackage> {
    let (bundle, manifest, identity, renderer) = resolve_packaged_context(result, model, target)?;
    let record = OutputRecord::package(&output, target, model)?;
    record.invalidate()?;
    publish_recorded_package(
        result,
        renderer,
        &bundle,
        &manifest,
        &output,
        &identity.artifact_stem,
        &record,
    )
}

/// Prepare immutable rendered metadata/build inputs for a target with separately
/// compiled assets. The returned object retains the exact artifact session and
/// publishes only after the caller supplies all declared asset roles.
#[cfg(feature = "fmu-packaging")]
pub fn prepare_packaged_target(
    result: &CompilationResult,
    model: &str,
    target: &str,
) -> Result<crate::packaging::PreparedTargetPackage> {
    let (bundle, manifest, identity, renderer) = resolve_packaged_context(result, model, target)?;
    prepare_manifest_package(
        result,
        &bundle,
        &manifest,
        &identity.artifact_stem,
        &renderer,
    )
}

#[cfg(feature = "fmu-packaging")]
fn prepare_manifest_package(
    result: &CompilationResult,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    model_identifier: &str,
    renderer: &ManifestRenderer,
) -> Result<crate::packaging::PreparedTargetPackage> {
    validate_manifest_package_policy(manifest)?;
    let artifact = match renderer {
        #[cfg(feature = "fmi")]
        ManifestRenderer::NativeFmi(target) => target.artifact.clone(),
        #[cfg(feature = "fmi")]
        ManifestRenderer::Fmi { artifact, .. } => artifact.clone(),
        ManifestRenderer::AlgorithmCode { artifact, .. } => artifact.clone(),
        _ => crate::packaging::ArtifactSession::new(&manifest.files)?,
    };
    let render = |template: &str, context: &crate::packaging::ArtifactRenderContext<'_>| {
        let source = bundle
            .template_source(template)
            .unwrap_or(std::borrow::Cow::Borrowed(template));
        renderer.render_with_artifact(result, source.as_ref(), model_identifier, context)
    };
    prepare_rendered_package(bundle, manifest, &artifact, render)
}

#[cfg(feature = "fmu-packaging")]
pub(crate) fn prepare_rendered_package(
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    artifact: &crate::packaging::ArtifactSession,
    render: impl Fn(&str, &crate::packaging::ArtifactRenderContext<'_>) -> Result<String>,
) -> Result<crate::packaging::PreparedTargetPackage> {
    let rendered = crate::packaging::render_web_with_session(&manifest.files, &render, artifact)?;
    let checksums = std::collections::BTreeMap::new();
    let context = crate::packaging::ArtifactRenderContext {
        structured_reference: false,
        session: artifact,
        checksums: &checksums,
    };
    let assets = manifest
        .assets
        .iter()
        .map(|asset| Ok((render(&asset.dest, &context)?, bundle.asset_files(asset)?)))
        .collect::<Result<Vec<_>>>()?;
    let product = crate::packaging::PreparedTargetPackage::construct(
        rendered,
        assets,
        manifest.package.as_ref().expect("resolved package"),
        |path| render(path, &context),
        artifact.clone(),
    )?;
    Ok(product)
}

/// Publish the exact sealed adapter result after checking its prepared inventory
/// and declared slot. Generic archive assembly remains structural only.
///
/// Coverage exemption: a `CompiledWasmComponent` is issued only by a
/// wasm32-wasip2 toolchain build, which no workspace test can run (the Template
/// Runtime wasm CI job exercises it); the checked
/// behaviour lives in `sealed_slot` and `PreparedTargetPackage::publish`, which
/// the tests cover.
#[cfg_attr(coverage_nightly, coverage(off))]
#[cfg(feature = "fmu-packaging")]
pub fn publish_wasm_component(
    prepared: crate::packaging::PreparedTargetPackage,
    component: rumoca_exec_wasm::CompiledWasmComponent<crate::packaging::ArtifactSession>,
    output: &Path,
) -> Result<PublishedPackage> {
    let slot = sealed_slot(&prepared, component.binding())?;
    prepared.publish(
        std::collections::BTreeMap::from([(slot, component.into_bytes())]),
        output,
    )
}

/// The declared slot a sealed build result is bound to, only when it was issued
/// from this very prepared inventory.
#[cfg(feature = "fmu-packaging")]
fn sealed_slot(
    prepared: &crate::packaging::PreparedTargetPackage,
    binding: &rumoca_core::artifact_build::ArtifactBuildBinding<crate::packaging::ArtifactSession>,
) -> Result<String> {
    if !prepared.accepts_build(binding) {
        bail!("compiled component belongs to a foreign prepared inventory or slot");
    }
    Ok(binding.slot().to_owned())
}

#[cfg(feature = "fmu-packaging")]
fn resolve_packaged_context<'model>(
    result: &CompilationResult,
    model: &'model str,
    target: &str,
) -> Result<(
    TargetBundle,
    TargetManifest,
    TargetModelIdentity<'model>,
    ManifestRenderer,
)> {
    if raw_template_target(target) {
        bail!("raw template targets do not declare packages");
    }
    let (bundle, manifest) = resolve_manifest_target(target, None)?;
    if manifest.package.is_none() {
        bail!("target '{target}' does not declare a package");
    }
    ensure_target_has_rendered_files(&manifest)?;
    let validated =
        validate_target_bundle_requirements(TargetSource::Compiled(result), &manifest, &bundle)?;
    let identity = TargetModelIdentity::new(model);
    let renderer = resolve_manifest_renderer(
        TargetSource::Compiled(result),
        &manifest,
        &identity,
        target_emission_policy(&manifest),
        validated,
    )?;
    Ok((bundle, manifest, identity, renderer))
}

/// Apply the `--phase`/`-ir`/unknown-target guards and load a built-in or
/// directory target's bundle + manifest.
///
/// Shared by the file-writing [`compile_target`] and the in-memory
/// [`render_target_files`] so the two paths can never disagree on which targets
/// are valid. Only reached for non-raw targets (the caller handles `.jinja`).
fn resolve_manifest_target(
    target: &str,
    phase: Option<TemplateIr>,
) -> Result<(TargetBundle, TargetManifest)> {
    // --phase only picks the IR fed to a raw .jinja template; a built-in /
    // directory target dictates its own IR.
    if phase.is_some() {
        bail!(
            "--phase only applies to a raw .jinja --target (it picks the IR fed to the \
             template); the code-gen target '{target}' dictates its own IR."
        );
    }
    // The old `*-ir` pseudo-targets are now `--emit <stage>-json` / `<stage>-mo`.
    if let Some(stage) = target.strip_suffix("-ir") {
        bail!(
            "`--target {target}` was removed; dump the IR with `--emit {stage}-json` \
             (or `--emit {stage}-mo` for Modelica)."
        );
    }
    // Distinguish an unknown target from a real built-in / directory before the
    // loader emits a cryptic `<target>/target.toml: No such file` error.
    if TargetBundle::builtin(target).is_none() && !Path::new(target).is_dir() {
        bail!(
            "unknown target '{target}'. Run `rumoca targets` to list built-in targets, \
             or pass a directory containing target.toml or a .jinja template."
        );
    }
    let bundle = TargetBundle::load(target)?;
    let manifest = bundle.parse_manifest()?;
    Ok((bundle, manifest))
}

/// Render a code-gen `target` against a compiled model and return the rendered
/// files in memory (path + content) instead of writing them to disk.
///
/// This mirrors `compile_target`'s rendering (capability validation, per-file
/// path/template rendering, the same `--phase` semantics for raw `.jinja`
/// targets) so the structured output is byte-compatible with what the CLI would
/// write — only the destination differs. Packaging steps (e.g. FMU build) are
/// skipped: the caller gets the raw rendered sources.
///
/// Public (re-exported at the crate root) so template-target CI exercises the
/// exact render path the CLI uses — including capability validation and the
/// name-dispatched renderers (`cuda-ode`, `galec`,
/// `embedded-c-galec`, `galec-production`) that the generic DAE-JSON template
/// context cannot reach.
pub fn render_target_files(
    result: &CompilationResult,
    model: &str,
    target: &str,
    phase: Option<TemplateIr>,
) -> Result<Vec<RenderedTargetFile>> {
    let identity = TargetModelIdentity::new(model);
    if raw_template_target(target) {
        let rendered =
            render_raw_template(result, &identity, target, phase.unwrap_or(TemplateIr::Dae))?;
        let file_name = Path::new(target)
            .file_stem()
            .and_then(|stem| stem.to_str())
            .map(str::to_string)
            .unwrap_or(identity.artifact_stem);
        return Ok(vec![RenderedTargetFile {
            path: file_name,
            content: rendered,
        }]);
    }
    let (bundle, manifest) = resolve_manifest_target(target, phase)?;
    ensure_target_has_rendered_files(&manifest)?;
    let validated =
        validate_target_bundle_requirements(TargetSource::Compiled(result), &manifest, &bundle)?;

    // Algorithm Code package targets render their artifact graph through the
    // generic checksum-web build step. In memory that is
    // `packaging::render_web_files` — the same
    // topological render + hash-inject the CLI writes, minus the on-disk
    // packaging — so CI exercises the exact web the container writer will.
    if matches!(
        manifest.ir,
        TargetTemplateIr::AlgorithmCode | TargetTemplateIr::AlgorithmBlock
    ) {
        let renderer = algorithm_code_renderer(
            result,
            identity.semantic_name,
            &manifest,
            target_emission_policy(&manifest),
        )?;
        let render = algorithm_code_web_render(&renderer, &bundle, &identity.artifact_stem);
        return crate::packaging::render_web_files(&manifest.files, render);
    }
    let renderer = resolve_manifest_renderer(
        TargetSource::Compiled(result),
        &manifest,
        &identity,
        EmissionPolicy::reviewable(),
        validated,
    )?;
    render_manifest_files(
        result,
        &renderer,
        &bundle,
        &manifest,
        &identity.artifact_stem,
    )
}

/// The emission policy one target is allowed to run under.
///
/// An eFMI container ships TWO representations of one model: `AlgorithmCode` is
/// the reviewable semantic reference and `ProductionCode` is its optimized C
/// rendering. The reference stays structured whatever the policy, so a
/// container that prints C projects twice (see [`algorithm_code_renderer`]):
/// once structured for the `.alg`, once under the policy for the C.
///
/// A container with no C (`galec`) has nothing a policy could shape, and a
/// request to shape it is refused rather than ignored: silently dropping the
/// flag would hand back an artifact that does not match what was asked for.
///
/// RELOCATION DEBT. The transform still runs in DAE to GALEC lowering, which is
/// why a policy-shaped container needs its second projection. Its end-state
/// home is the GALEC to Solve refinement, which would optimize only the Solve
/// program the C emitter consumes from the one structured package.
fn admitted_emission_policy(
    manifest: &TargetManifest,
    requested: EmissionPolicy,
) -> Result<EmissionPolicy> {
    if manifest.package.is_none()
        || manifest.ir == TargetTemplateIr::AlgorithmBlock
        || requested == EmissionPolicy::reviewable()
    {
        return Ok(requested);
    }
    bail!(
        "target '{}' packages an eFMI container whose only representation is the AlgorithmCode \
         reference, which stays structured; `--inline-policy {}` / `--scalarize-policy {}` shape \
         emitted C, and this target emits none. Use `--target galec-production` for a container \
         with policy-shaped ProductionCode C, or `--target embedded-c-galec` for the C alone.",
        manifest.name.as_deref().unwrap_or("custom"),
        requested.inline.as_str(),
        requested.scalarize.as_str()
    )
}

fn lower_algorithm_code(
    result: &CompilationResult,
    model: &str,
    target: Option<&str>,
    emission_policy: EmissionPolicy,
) -> Result<rumoca_ir_galec::package::AlgorithmCodePackage> {
    rumoca_phase_galec::lower_to_algorithm_code(
        &GalecInput::new(&result.dae, model),
        &GalecOptions {
            emission_policy,
            ..GalecOptions::default()
        },
    )
    .map_err(|diagnostics| galec_projection_error(result, diagnostics, target.unwrap_or("custom")))
}

/// A package chooses its checked projection per file. The private target
/// planner constructs both renderers directly from the same lowering witness.
/// Neither the template nor the public codegen API can substitute a root.
struct AlgorithmTargetRenderer {
    #[cfg(feature = "fmu-packaging")]
    evidence: Option<Box<serde_json::Value>>,
    emitted: rumoca_phase_codegen::AlgorithmCodeTemplateRenderer,
    reference: Option<rumoca_phase_codegen::AlgorithmCodeTemplateRenderer>,
}

impl AlgorithmTargetRenderer {
    fn render_with_name_and_artifact(
        &self,
        template: &str,
        model: &str,
        artifact: &crate::packaging::ArtifactRenderContext<'_>,
    ) -> Result<String, rumoca_phase_codegen::CodegenError> {
        let renderer = match (&self.reference, artifact.structured_reference) {
            (Some(reference), true) => reference,
            _ => &self.emitted,
        };
        renderer.render_with_name_and_artifact(template, model, artifact)
    }
}

/// The renderer of an Algorithm Code target. An `algorithm-block` target
/// prints its C from the package's Solve refinement (#483: DAE → GALEC →
/// Solve IR → C), refined under the target's binary32 profile and declared
/// Integer domain before anything renders, so a refusal ends the command
/// before any output exists.
fn algorithm_code_renderer(
    result: &CompilationResult,
    model: &str,
    manifest: &TargetManifest,
    emission_policy: EmissionPolicy,
) -> Result<AlgorithmTargetRenderer> {
    let (emission_policy, selected_digest) = if let Some(schedule) = &manifest.embedded_schedule {
        anyhow::ensure!(
            emission_policy == EmissionPolicy::reviewable(),
            "an explicit emission policy cannot override [embedded_schedule]"
        );
        let (policy, digest) = embedded_schedule::choose(result, model, manifest, schedule)?;
        (policy, Some(digest))
    } else {
        (emission_policy, None)
    };
    let project = || lower_algorithm_code(result, model, manifest.name.as_deref(), emission_policy);
    if manifest.ir != TargetTemplateIr::AlgorithmBlock {
        let package = project()?;
        return Ok(AlgorithmTargetRenderer {
            #[cfg(feature = "fmu-packaging")]
            evidence: None,
            emitted: AlgorithmCodeTemplateRenderer::new(&package, result.dae.source_map())?,
            reference: None,
        });
    }
    let target = manifest.name.as_deref().unwrap_or("custom");
    let profile = manifest.algorithm_block_profile()?;
    let refine = |package| {
        rumoca_sim::algorithm_block::lower_algorithm_block(package, profile)
            .map_err(|error| solve_refinement_error(result, &error, target))
    };
    let renderer = |package, block| -> Result<AlgorithmCodeTemplateRenderer> {
        Ok(AlgorithmCodeTemplateRenderer::with_solve_block(
            package,
            block,
            result.dae.source_map(),
        )?)
    };
    if manifest.product_graph.is_none()
        && (manifest.package.is_none() || emission_policy == EmissionPolicy::reviewable())
    {
        let package = project()?;
        let block = refine(&package)?;
        embedded_schedule::check_selection(&block, selected_digest)?;
        return Ok(AlgorithmTargetRenderer {
            #[cfg(feature = "fmu-packaging")]
            evidence: efmu_evidence::capture(manifest, &package, &block, &block)?,
            emitted: renderer(&package, &block)?,
            reference: None,
        });
    }
    if !manifest.files.iter().any(|file| file.structured_reference) {
        bail!("a policy-shaped package must declare its structured reference templates");
    }
    // A container's AlgorithmCode is the structured reference whatever shaped
    // its C. The reference must refine too, so a policy admits no container
    // the default would refuse.
    let (pair, production_block, reference_block) = if let Some(request) = &manifest.product_graph {
        anyhow::ensure!(
            emission_policy == EmissionPolicy::reviewable(),
            "an explicit emission policy cannot override [product_graph]"
        );
        let selected = product_graph::choose(result, model, manifest, request)?;
        (
            selected.pair,
            selected.production_block,
            selected.reference_block,
        )
    } else {
        let pair = rumoca_phase_galec::AlgorithmCodeProjections::lower(
            &GalecInput::new(&result.dae, model),
            &GalecOptions {
                emission_policy,
                ..GalecOptions::default()
            },
        )
        .map_err(|errors| galec_projection_error(result, errors, target))?;
        let production = refine(pair.production())?;
        let reference = refine(pair.reference())?;
        (pair, production, reference)
    };
    embedded_schedule::check_selection(&production_block, selected_digest)?;
    let production = pair.production();
    let reference = pair.reference();
    if production.block().name != reference.block().name
        || production.block().interface != reference.block().interface
        || production.block().protected != reference.block().protected
        || production.clock_variable_ordinal() != reference.clock_variable_ordinal()
    {
        bail!("structured and executable projections have different declarations");
    }
    Ok(AlgorithmTargetRenderer {
        #[cfg(feature = "fmu-packaging")]
        evidence: efmu_evidence::capture(
            manifest,
            production,
            &production_block,
            &reference_block,
        )?,
        emitted: renderer(production, &production_block)?,
        reference: Some(renderer(reference, &reference_block)?),
    })
}

fn galec_projection_error(
    result: &CompilationResult,
    diagnostics: Vec<GalecTargetError>,
    target: &str,
) -> anyhow::Error {
    if diagnostics
        .iter()
        .any(|diagnostic| diagnostic.span().is_some())
    {
        return CompilerError::SourceDiagnosticsError {
            summary: format!("GALEC projection rejected target '{target}'"),
            diagnostics: diagnostics.iter().map(PhaseError::to_diagnostic).collect(),
            source_map: Box::new(result.source_map().clone()),
        }
        .into();
    }
    anyhow::anyhow!(
        "GALEC projection rejected target '{target}': {}",
        diagnostics
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join("; ")
    )
}

/// A Solve refinement refusal, raised before any output is written: a source
/// diagnostic when the refused construct has a span (#483), else the plain
/// message.
fn solve_refinement_error(
    result: &CompilationResult,
    error: &rumoca_sim::algorithm_block::AlgorithmBlockLowerError,
    target: &str,
) -> anyhow::Error {
    let summary = format!("Solve refinement refused target '{target}' before any output");
    if error.source_span().is_none() {
        return anyhow::anyhow!("{summary}: {error}");
    }
    CompilerError::SourceDiagnosticsError {
        summary,
        diagnostics: vec![error.to_diagnostic()],
        source_map: Box::new(result.source_map().clone()),
    }
    .into()
}

/// An FMI component refusal: a source diagnostic when the refused construct
/// has a span, else the plain message. Context alone would print only the
/// message and drop the location.
#[cfg(feature = "fmi")]
fn fmi_component_error(
    result: &CompilationResult,
    error: rumoca_sim::SimulationDiagnosticError,
) -> anyhow::Error {
    const SUMMARY: &str = "Construct checked FMI component";
    let Some(span) = error.source_span() else {
        return anyhow::Error::new(error).context(SUMMARY);
    };
    CompilerError::SourceDiagnosticsError {
        summary: SUMMARY.to_string(),
        diagnostics: vec![rumoca_core::Diagnostic::error(
            error.diagnostic_code(),
            error.to_string(),
            rumoca_core::PrimaryLabel::new(span).with_message(error.diagnostic_label()),
        )],
        source_map: Box::new(result.source_map().clone()),
    }
    .into()
}

/// The per-file render closure driving the declarative eFMU build step for a
/// GALEC packaging plan (contract §9 WI-5). It resolves each `[[files]]`
/// template from the bundle (or renders a `path` template inline), asks the
/// plan for the product-agnostic manifest context — into which the plan slots
/// the build-step-injected checksums (keyed by their `as` name) — and renders
/// under a strict-undefined env with the `xml_escape`/`xs_double` filters. The
/// `.alg` reads its established printer-owned text, C templates read the
/// typed semantic C context at top level, and manifest templates read only
/// their validated product context below `ctx`.
fn algorithm_code_web_render<'a>(
    renderer: &'a AlgorithmTargetRenderer,
    bundle: &'a TargetBundle,
    model_identifier: &'a str,
) -> impl Fn(&str, &crate::packaging::ArtifactRenderContext<'_>) -> Result<String> + 'a {
    move |template_or_path, artifact| {
        let source = bundle
            .template_source(template_or_path)
            .unwrap_or(std::borrow::Cow::Borrowed(template_or_path));
        renderer
            .render_with_name_and_artifact(source.as_ref(), model_identifier, artifact)
            .map_err(anyhow::Error::from)
    }
}

/// Render every `[[files]]` entry of a manifest target in memory from one
/// resolved renderer.
///
/// Shared by [`render_target_files`] and manifest-declared package builds, so
/// the bytes the package contains
/// are exactly the bytes this invocation's single renderer produced (module
/// docs on [`ManifestRenderer`]: re-rendering from a second projection would
/// rest checksum validity on cross-run determinism).
fn render_manifest_files(
    result: &CompilationResult,
    renderer: &ManifestRenderer,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    model_identifier: &str,
) -> Result<Vec<RenderedTargetFile>> {
    let mut files = Vec::with_capacity(manifest.files.len());
    for file in &manifest.files {
        let template = bundle.template_source(&file.template)?;
        for binding in manifest_file_bindings(
            TargetSource::Compiled(result),
            renderer,
            file,
            model_identifier,
        )? {
            let path = renderer
                .render(
                    TargetSource::Compiled(result),
                    &bind_template(&binding, &file.path),
                    model_identifier,
                )
                .with_context(|| format!("Render target output path '{}'", file.path))?;
            let content = render_manifest_template(
                TargetSource::Compiled(result),
                renderer,
                &bind_template(&binding, template.as_ref()),
                model_identifier,
            )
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

/// The item bindings one `[[files]]` entry renders with (a single empty one
/// unless the entry declares `each`).
fn manifest_file_bindings(
    source: TargetSource<'_>,
    renderer: &ManifestRenderer,
    file: &TargetFile,
    model_identifier: &str,
) -> Result<Vec<String>> {
    target_file_bindings(file, |count| {
        renderer.render(source, count, model_identifier)
    })
}

pub(crate) fn raw_template_target(target: &str) -> bool {
    Path::new(target)
        .extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| extension == "jinja")
}

/// Read and render a raw `.jinja` template against the chosen IR. Shared by the
/// file-writing and in-memory raw-template paths.
fn render_raw_template(
    result: &CompilationResult,
    identity: &TargetModelIdentity<'_>,
    target: &str,
    ir: TemplateIr,
) -> Result<String> {
    let template =
        std::fs::read_to_string(target).with_context(|| format!("Read template: {target}"))?;
    result
        .render_template_str_with_name_and_ir(&template, &identity.artifact_stem, ir)
        .with_context(|| format!("Render raw template: {target}"))
}

#[cfg(feature = "scheduled-sim")]
fn compile_raw_template_target(
    result: &CompilationResult,
    identity: &TargetModelIdentity<'_>,
    target: &str,
    output: Option<PathBuf>,
    ir: TemplateIr,
) -> Result<Vec<Product>> {
    let rendered = render_raw_template(result, identity, target, ir)?;
    let Some(output_path) = output else {
        print!("{rendered}");
        return Ok(Vec::new());
    };
    if let Some(parent) = output_path
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
    {
        std::fs::create_dir_all(parent)?;
    }
    let product = compile_products::publish_file(&output_path, rendered.as_bytes())?;
    eprintln!("Rendered raw template to: {}", output_path.display());
    Ok(vec![product])
}

fn template_ir_to_cli(value: TargetTemplateIr) -> TemplateIr {
    match value {
        TargetTemplateIr::Dae => TemplateIr::Dae,
        TargetTemplateIr::Solve => TemplateIr::Solve,
        TargetTemplateIr::Fmi => {
            unreachable!("checked FMI components use their dedicated renderer")
        }
        TargetTemplateIr::Flat => TemplateIr::Flat,
        TargetTemplateIr::Ast => TemplateIr::Ast,
        TargetTemplateIr::AlgorithmCode | TargetTemplateIr::AlgorithmBlock => {
            unreachable!("Algorithm Code targets use their checked phase-owned renderer")
        }
    }
}

#[cfg(feature = "scheduled-sim")]
fn compile_manifest_target(
    result: &CompilationResult,
    model: &str,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    output: Option<PathBuf>,
    emission_policy: EmissionPolicy,
    record: Option<&OutputRecord>,
) -> Result<Vec<Product>> {
    compile_manifest_source(
        TargetSource::Compiled(result),
        model,
        bundle,
        manifest,
        output,
        emission_policy,
        record,
    )
}

#[cfg(feature = "scheduled-sim")]
fn compile_manifest_source(
    source: TargetSource<'_>,
    model: &str,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    output: Option<PathBuf>,
    emission_policy: EmissionPolicy,
    record: Option<&OutputRecord>,
) -> Result<Vec<Product>> {
    ensure_target_has_rendered_files(manifest)?;
    let validated = validate_target_bundle_requirements(source, manifest, bundle)?;

    let identity = TargetModelIdentity::new(model);

    // Resolved before any filesystem effect: a renderer-level rejection
    // (e.g. the GALEC projection) must not leave an output directory behind.
    let renderer =
        resolve_manifest_renderer(source, manifest, &identity, emission_policy, validated)?;
    let out_dir =
        output.unwrap_or_else(|| default_target_output_dir(manifest, &identity.artifact_stem));
    let completion = render_target_completion_message(manifest, &out_dir, &identity.artifact_stem)?;

    eprintln!(
        "Compiling target '{}' for {}",
        bundle.label(manifest),
        identity.artifact_stem
    );
    if let Some(description) = &manifest.description {
        eprintln!("  {description}");
    }

    let products = if manifest.package.is_some() {
        #[cfg(feature = "fmu-packaging")]
        {
            publish_recorded_package(
                source.compiled()?,
                renderer,
                bundle,
                manifest,
                &out_dir,
                &identity.artifact_stem,
                record.context("Missing compiler package product record")?,
            )?
            .products
        }
        #[cfg(not(feature = "fmu-packaging"))]
        bail!(
            "target '{}' requires the fmu-packaging feature",
            bundle.label(manifest)
        );
    } else {
        let publish = |destination: &Path| {
            write_manifest_files(
                source,
                &renderer,
                bundle,
                manifest,
                destination,
                &identity.artifact_stem,
            )
        };
        let products = match record {
            Some(record) => record.publish_target(&out_dir, publish)?,
            None => publish(&out_dir)?,
        };
        for product in &products {
            eprintln!(
                "  wrote {}",
                compile_products::display_product_path(&product.path)
            );
        }
        products
    };
    eprintln!("\n{completion}");
    Ok(products)
}

#[cfg(feature = "fmu-packaging")]
fn publish_recorded_package(
    result: &CompilationResult,
    renderer: ManifestRenderer,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    out_dir: &Path,
    model_identifier: &str,
    record: &OutputRecord,
) -> Result<PublishedPackage> {
    let products = record.publish_target(out_dir, |destination| {
        compile_manifest_package(
            result,
            renderer,
            bundle,
            manifest,
            destination,
            model_identifier,
        )
        .map(|package| package.products)
    })?;
    Ok(PublishedPackage { products })
}

#[cfg(feature = "fmu-packaging")]
fn compile_manifest_package(
    result: &CompilationResult,
    renderer: ManifestRenderer,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    out_dir: &Path,
    model_identifier: &str,
) -> Result<PublishedPackage> {
    validate_manifest_package_policy(manifest)?;
    let declared = manifest
        .package
        .as_ref()
        .context("internal: packaged target has no [package] declaration")?;
    if !declared.inputs.is_empty() {
        #[cfg(all(not(target_arch = "wasm32"), feature = "component-build"))]
        {
            let prepared =
                prepare_manifest_package(result, bundle, manifest, model_identifier, &renderer)?;
            let (root, package) = prepared.destination(out_dir)?;
            require_package_destination_absent(out_dir, &root, &package)?;
            if let ManifestRenderer::NativeFmi(target) = renderer {
                return target.publish(prepared, out_dir);
            }
            return crate::component_delivery::deliver(prepared, out_dir);
        }
        #[cfg(not(all(not(target_arch = "wasm32"), feature = "component-build")))]
        bail!(
            "target requires component-build, or explicit prepare_packaged_target and sealed publication"
        );
    }
    let package_root = renderer
        .render(
            TargetSource::Compiled(result),
            &declared.root,
            model_identifier,
        )
        .context("Render [package] root")?;
    let package_root = safe_target_join(out_dir, package_root.trim())?;
    let archive_path = declared
        .archive
        .as_ref()
        .map(|archive| {
            let rendered = renderer
                .render(
                    TargetSource::Compiled(result),
                    &archive.path,
                    model_identifier,
                )
                .context("Render [package.archive] path")?;
            safe_target_join(out_dir, rendered.trim())
        })
        .transpose()?;
    let package = crate::packaging::PackageSpec {
        required_files: declared.required_files.clone(),
        zip: archive_path.map(|archive_path| crate::packaging::ZipPackage { archive_path }),
    };
    require_package_destination_absent(out_dir, &package_root, &package)?;
    let pending =
        efmu_evidence::Pending::new(&renderer, bundle, result, &package, out_dir, &package_root)?;
    let render = |template_or_path: &str,
                  artifact: &crate::packaging::ArtifactRenderContext<'_>| {
        let source = bundle
            .template_source(template_or_path)
            .unwrap_or(std::borrow::Cow::Borrowed(template_or_path));
        if let Some(pending) = &pending {
            pending.observe(template_or_path, source.as_ref())?;
        }
        renderer.render_with_artifact(result, source.as_ref(), model_identifier, artifact)
    };
    crate::packaging::render_and_package_with_companion(
        &manifest.files,
        render,
        &manifest.assets,
        |asset| bundle.asset_files(asset),
        &package,
        &package_root,
        pending.as_ref().map(efmu_evidence::Pending::companion),
    )
}

#[cfg(feature = "fmu-packaging")]
fn require_package_destination_absent(
    output: &Path,
    root: &Path,
    package: &crate::packaging::PackageSpec,
) -> Result<()> {
    compile_products::require_target_destination_absent(output, root)
        .context("Delete it or choose a different `--output` directory.")?;
    if let Some(zip) = &package.zip {
        compile_products::require_target_destination_absent(output, &zip.archive_path)?;
    }
    Ok(())
}

#[cfg(feature = "fmu-packaging")]
fn validate_manifest_package_policy(manifest: &TargetManifest) -> Result<()> {
    let declared = manifest
        .package
        .as_ref()
        .context("target has no package declaration")?;
    for file in &manifest.files {
        if file.each.is_some() {
            bail!(
                "[package] targets do not support per-item `each` files (file '{}')",
                file.path
            );
        }
        if file.mode.is_some() {
            bail!(
                "[package] targets do not support per-file `mode` (file '{}'): \
                 the package writer owns the on-disk layout",
                file.path
            );
        }
    }
    if declared.archive.as_ref().is_some_and(|archive| {
        archive.format != TargetArchiveFormat::Zip || archive.root != TargetArchiveRoot::Flat
    }) {
        bail!("Only flat zip archives are currently supported");
    }
    Ok(())
}

/// Write every `[[files]]` entry of a manifest target under `out_dir` (the
/// non-packaged and FMU paths; the eFMU path packages the declarative build
/// step's renders instead).
#[cfg(feature = "scheduled-sim")]
fn write_manifest_files(
    source: TargetSource<'_>,
    renderer: &ManifestRenderer,
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    out_dir: &Path,
    model_identifier: &str,
) -> Result<Vec<Product>> {
    // Render every file before writing any, so a template that refuses
    // leaves no partial artifact behind (#483).
    let mut rendered = Vec::with_capacity(manifest.files.len());
    for file in &manifest.files {
        for binding in manifest_file_bindings(source, renderer, file, model_identifier)? {
            let entry = render_manifest_file(
                source,
                renderer,
                bundle,
                file,
                &binding,
                out_dir,
                model_identifier,
            )?;
            if file.emits(&entry.2) {
                rendered.push(entry);
            }
        }
    }
    ensure_distinct_output_paths(rendered.iter().map(|(_, path, _)| path))?;
    for (_, path, _) in &rendered {
        compile_products::require_target_destination_absent(out_dir, path)?;
    }
    std::fs::create_dir_all(out_dir)?;
    let mut products = Vec::with_capacity(rendered.len());
    for (file, output_path, content) in rendered {
        let publish = (|| {
            if let Some(parent) = output_path.parent() {
                std::fs::create_dir_all(parent)?;
            }
            products.push(compile_products::publish_file(
                &output_path,
                content.as_bytes(),
            )?);
            apply_manifest_file_mode(&output_path, file.mode.as_deref())
        })();
        if let Err(error) = publish {
            compile_products::discard_products(&products)?;
            return Err(error);
        }
    }
    Ok(products)
}

/// Two rendered files with one output path would overwrite each other (two
/// `each` items whose names render alike), so they are refused.
#[cfg(feature = "scheduled-sim")]
fn ensure_distinct_output_paths<'a>(paths: impl Iterator<Item = &'a PathBuf>) -> Result<()> {
    let mut paths: Vec<_> = paths.collect();
    paths.sort();
    match paths.windows(2).find(|pair| pair[0] == pair[1]) {
        Some(pair) => bail!("two target files render to '{}'", pair[0].display()),
        None => Ok(()),
    }
}

#[cfg(feature = "scheduled-sim")]
fn default_target_output_dir(manifest: &TargetManifest, model_identifier: &str) -> PathBuf {
    let _ = manifest;
    PathBuf::from(model_identifier)
}

#[cfg(feature = "scheduled-sim")]
/// One manifest file rendered in memory: its entry, output path and content.
fn render_manifest_file<'f>(
    source: TargetSource<'_>,
    renderer: &ManifestRenderer,
    bundle: &TargetBundle,
    file: &'f TargetFile,
    binding: &str,
    out_dir: &Path,
    model_identifier: &str,
) -> Result<(&'f TargetFile, PathBuf, String)> {
    let rendered_rel_path = renderer
        .render(
            source,
            &bind_template(binding, &file.path),
            model_identifier,
        )
        .with_context(|| format!("Render target output path '{}'", file.path))?;
    let output_path = safe_target_join(out_dir, rendered_rel_path.trim())?;
    let template = bundle.template_source(&file.template)?;
    let rendered = render_manifest_template(
        source,
        renderer,
        &bind_template(binding, template.as_ref()),
        model_identifier,
    )
    .with_context(|| format!("Render target template '{}'", file.template))?;
    Ok((file, output_path, rendered))
}

/// Per-invocation renderer for a manifest target's file templates.
///
/// Resolved exactly once per target invocation, before the per-file loop,
/// so every rendered artifact of one compile comes from the same underlying
/// computation. Packaged and unpackaged targets share this renderer; package
/// assembly is a later generic artifact operation.
enum ManifestRenderer {
    /// Generic path: the IR-keyed JSON template context.
    Ir(TemplateIr),
    /// The Flat view, with the DAE-derived facts in its context exactly when
    /// the target declares it reads the DAE.
    Flat { with_dae: bool },
    /// The checked Solve renderer retained by the target's capability gate.
    Solve(rumoca_phase_codegen::SolveTemplateRenderer),
    /// One checked tensor-native FMI component plus its lazy Solve program.
    #[cfg(feature = "fmi")]
    Fmi {
        renderer: rumoca_phase_codegen::SolveTemplateRenderer,
        artifact: crate::packaging::ArtifactSession,
    },
    #[cfg(feature = "fmi")]
    NativeFmi(Box<native::NativeTarget>),
    /// A checked Algorithm Code package plus immutable artifact facts.
    AlgorithmCode {
        renderer: AlgorithmTargetRenderer,
        artifact: crate::packaging::ArtifactSession,
    },
}

/// Resolve the renderer for one non-eFMU target invocation (module docs on
/// [`ManifestRenderer`]): the name-dispatched special cases first, the
/// generic IR-keyed context otherwise. The GALEC C projection runs here —
/// once — so a rejection surfaces before any file or directory is created.
/// (The `galec`/`galec-production` eFMU targets are dispatched separately via
/// [`build_galec_plan`], before this is reached.) An FMI renderer consumes the
/// component `validated` carries rather than lowering the model again.
fn resolve_manifest_renderer(
    source: TargetSource<'_>,
    manifest: &TargetManifest,
    identity: &TargetModelIdentity<'_>,
    emission_policy: EmissionPolicy,
    validated: ValidatedTarget,
) -> Result<ManifestRenderer> {
    if manifest.ir == TargetTemplateIr::Flat {
        return Ok(ManifestRenderer::Flat {
            with_dae: manifest.reads(TargetStage::Dae),
        });
    }
    let result = source.compiled()?;
    if manifest.ir == TargetTemplateIr::Solve {
        let renderer = validated
            .solve_renderer
            .context("Solve target renderer requires the package its capability gate checked")?;
        return Ok(ManifestRenderer::Solve(renderer));
    }
    if matches!(
        manifest.ir,
        TargetTemplateIr::AlgorithmCode | TargetTemplateIr::AlgorithmBlock
    ) {
        let renderer = algorithm_code_renderer(
            result,
            identity.semantic_name,
            manifest,
            admitted_emission_policy(manifest, emission_policy)?,
        )?;
        let artifact = crate::packaging::ArtifactSession::new(&manifest.files)?;
        return Ok(ManifestRenderer::AlgorithmCode { renderer, artifact });
    }
    if manifest.ir == TargetTemplateIr::Fmi {
        #[cfg(not(feature = "fmi"))]
        bail!("FMI targets require the `fmi` feature");
        #[cfg(feature = "fmi")]
        {
            let Some(component) = validated.fmi_component else {
                bail!("FMI target renderer requires the component its capability gate checked");
            };
            if native::declared(manifest) {
                return native::NativeTarget::resolve(component, result, manifest)
                    .map(Box::new)
                    .map(ManifestRenderer::NativeFmi);
            }
            // Deployment coverage and C execution admission retain the same
            // correlated kernel before any template receives its inventory.
            let deployment = component
                .into_codegen_view()
                .try_deployment(manifest.fmi_deployment.clone().unwrap_or_default())
                .context("Admit checked FMI deployment capabilities")?;
            let c_profile = deployment
                .try_c()
                .context("Project checked FMI component for a storage-backed target")?
                .with_target_profile(manifest.specialization.as_ref())
                .with_host_forks(manifest.host_forks)
                .with_fixed_co_simulation_step(manifest.fmi_fixed_step)
                .with_co_simulation_accuracy(
                    manifest.fmi_co_simulation_accuracy.unwrap_or_default(),
                );
            let c_profile = if manifest
                .files
                .iter()
                .any(|file| file.path == rumoca_core::simulation_terminal::TERMINALS_FILE)
            {
                c_profile.with_terminal_declarations(&result.flat.terminal_declarations)?
            } else {
                c_profile
            };
            let renderer =
                rumoca_phase_codegen::SolveTemplateRenderer::new_owned_with_fmi(c_profile)?;
            let artifact = crate::packaging::ArtifactSession::new(&manifest.files)?;
            return Ok(ManifestRenderer::Fmi { renderer, artifact });
        }
    }
    Ok(ManifestRenderer::Ir(template_ir_to_cli(manifest.ir)))
}

fn render_manifest_template(
    source: TargetSource<'_>,
    renderer: &ManifestRenderer,
    template: &str,
    model_identifier: &str,
) -> Result<String> {
    renderer.render(source, template, model_identifier)
}

impl ManifestRenderer {
    /// Render one template string (a `[[files]]` path or content template)
    /// against this invocation's resolved context.
    fn render(
        &self,
        source: TargetSource<'_>,
        template: &str,
        model_identifier: &str,
    ) -> Result<String> {
        let checksums = std::collections::BTreeMap::new();
        match self {
            Self::Ir(ir) => source
                .compiled()?
                .render_template_str_with_name_and_ir(template, model_identifier, *ir)
                .map_err(Into::into),
            Self::Flat { with_dae: true } => source
                .compiled()?
                .render_template_str_with_name_and_ir(template, model_identifier, TemplateIr::Flat)
                .map_err(Into::into),
            Self::Flat { with_dae: false } => {
                render_flat_template_with_name(source.flat(), template, model_identifier)
                    .map_err(Into::into)
            }
            Self::Solve(renderer) => renderer
                .render_with_name(template, model_identifier)
                .map_err(Into::into),
            #[cfg(feature = "fmi")]
            Self::NativeFmi(target) => target
                .renderer
                .render_with_name_and_artifact(template, model_identifier, &target.artifact)
                .map_err(Into::into),
            #[cfg(feature = "fmi")]
            Self::Fmi { renderer, artifact } => renderer
                .render_with_name_and_artifact(template, model_identifier, artifact)
                .map_err(Into::into),
            Self::AlgorithmCode { renderer, artifact } => {
                let context = crate::packaging::ArtifactRenderContext {
                    structured_reference: false,
                    session: artifact,
                    checksums: &checksums,
                };
                renderer
                    .render_with_name_and_artifact(template, model_identifier, &context)
                    .map_err(anyhow::Error::from)
            }
        }
    }

    /// Render one template string against a packaging artifact session.
    ///
    /// Only the declarative packaging path renders with an artifact context;
    /// the feature gate follows packaging ownership and does not pull in the
    /// scheduled simulator or any transport surface.
    #[cfg(feature = "fmu-packaging")]
    fn render_with_artifact(
        &self,
        result: &CompilationResult,
        template: &str,
        model_identifier: &str,
        artifact: &crate::packaging::ArtifactRenderContext<'_>,
    ) -> Result<String> {
        match self {
            #[cfg(feature = "fmi")]
            Self::NativeFmi(target) => target
                .renderer
                .render_with_name_and_artifact(template, model_identifier, artifact)
                .map_err(Into::into),
            #[cfg(feature = "fmi")]
            Self::Fmi { renderer, .. } => renderer
                .render_with_name_and_artifact(template, model_identifier, artifact)
                .map_err(Into::into),
            Self::AlgorithmCode { renderer, .. } => renderer
                .render_with_name_and_artifact(template, model_identifier, artifact)
                .map_err(anyhow::Error::from),
            // A view with no artifact facts renders as it does without one.
            Self::Ir(_) | Self::Flat { .. } | Self::Solve(_) => {
                self.render(TargetSource::Compiled(result), template, model_identifier)
            }
        }
    }
}

#[cfg(feature = "scheduled-sim")]
fn apply_manifest_file_mode(path: &Path, mode: Option<&str>) -> Result<()> {
    let Some(mode) = mode else {
        return Ok(());
    };

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;

        let mode = u32::from_str_radix(mode.trim_start_matches("0o"), 8)
            .with_context(|| format!("Parse file mode '{mode}' for {}", path.display()))?;
        std::fs::set_permissions(path, std::fs::Permissions::from_mode(mode))?;
    }
    #[cfg(not(unix))]
    {
        let _ = path;
        let _ = mode;
    }
    Ok(())
}

#[cfg(feature = "scheduled-sim")]
fn render_target_completion_message(
    manifest: &TargetManifest,
    out_dir: &Path,
    model_identifier: &str,
) -> Result<String> {
    if let Some(message) = &manifest.completion_message {
        let mut env = minijinja::Environment::new();
        env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
        env.add_template("completion_message", message)
            .context("Parse target completion_message")?;
        let template = env
            .get_template("completion_message")
            .context("Load target completion_message")?;
        template
            .render(minijinja::context! {
                out_dir => out_dir.display().to_string(),
                model_name => model_identifier,
                target_name => manifest.name.as_deref().unwrap_or("custom"),
            })
            .context("Render target completion_message")
    } else {
        Ok(format!("Target sources compiled to: {}", out_dir.display()))
    }
}

mod capability_gate;
mod lane_validation;
#[cfg(feature = "fmi")]
mod native;

#[cfg(all(test, feature = "scheduled-sim"))]
use capability_gate::validate_target_requirements;
use capability_gate::{ValidatedTarget, validate_target_bundle_requirements};
#[cfg(feature = "scheduled-sim")]
pub(crate) use capability_gate::{validate_builtin_dump, validate_builtin_flat_dump};

#[cfg(all(test, feature = "fmu-packaging"))]
mod prepared_package_tests;

#[cfg(all(test, feature = "fmu-packaging"))]
mod deployment_admission_tests {
    use super::*;

    fn published_string() -> crate::CompilationResult {
        let source = r#"model PublishedString parameter String label = "sensor"; output Real y; equation y = 1; end PublishedString;"#;
        crate::Compiler::new()
            .model("PublishedString")
            .compile_str(source, "PublishedString.mo")
            .unwrap()
    }

    #[test]
    fn fmi_ls_wasm_kernel_publishes_string_access() {
        let prepared =
            prepare_packaged_target(&published_string(), "PublishedString", "fmi-ls-wasm-kernel")
                .expect("the WIT deployment admits String access");
        let request = prepared.build_request("component").unwrap();
        let file = |path: &str| {
            String::from_utf8(request.files()[Path::new(path)].clone()).expect("UTF-8 build input")
        };
        assert!(file("modelDescription.xml").contains("<String name=\"label\""));
        let adapter = file("src/lib.rs");
        assert!(adapter.contains("_fmi3GetString\""));
        assert!(adapter.contains("_fmi3SetString\""));
    }

    #[test]
    fn fmi_ls_wasm_refuses_unimplemented_string_access() {
        let error = prepare_packaged_target(&published_string(), "PublishedString", "fmi-ls-wasm")
            .err()
            .expect("the fixed runtime cannot expose String getters");
        assert!(
            format!("{error:#}").contains("unsupported-feature:fmi-variable-access-string"),
            "{error:#}"
        );
    }
}

#[cfg(all(test, feature = "scheduled-sim"))]
mod tests;

#[cfg(test)]
mod cuda_map_stage_tests;
