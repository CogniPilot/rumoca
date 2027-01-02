//! Browser code generation: renders built-in and workspace targets.
//!
//! Use `render_target_for_source` or `render_target_with_workspace_sources`
//! to keep the checked result tied to the source and preserve Flat data.
//! This also avoids encoding DAE values as JavaScript numbers. Only
//! experimental targets accept structural DAE JSON through `render_target`.
//! An empty manifest selects a built-in bundle, including its templates.

#[cfg(test)]
mod source_preview_tests;

use std::borrow::Cow;
use std::collections::BTreeMap;

use anyhow::{Context, bail};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

use rumoca_compile::codegen::targets::TargetStage;
use rumoca_compile::codegen::targets::{
    RenderedTargetFile, TargetBundle, TargetManifest, TargetTemplateIr, TargetTemplateSource,
    builtin_target_descriptors_for_ir, ensure_target_has_rendered_files, parse_target_manifest,
    render_dae_target_files, safe_target_join, validate_dae_target_capabilities,
    validate_flat_target_capabilities,
};
use rumoca_compile::codegen::{
    AlgorithmCodeTemplateRenderer, render_flat_template_with_dae, render_flat_template_with_name,
};
use rumoca_compile::compile::{Dae, FlatModel};

#[cfg(target_arch = "wasm32")]
use crate::source_root_api::load_workspace_sources_in_session;
use crate::{WasmError, compile_requested_model, qualify_input_model_name, set_input_document};
#[cfg(target_arch = "wasm32")]
use crate::{WasmRenderedTarget, serialize_js_value, with_singleton_session};

/// Solve lowering ships with the simulation runtime; light builds without it
/// cannot render Solve targets.
const SOLVE_TARGETS_AVAILABLE: bool = cfg!(any(
    feature = "sim-wasm",
    feature = "sim-bdf",
    feature = "sim-rk45",
    feature = "native-assignments"
));

enum TargetTemplates {
    Builtin(TargetBundle),
    Custom(BTreeMap<String, String>),
}

impl TargetTemplateSource for TargetTemplates {
    fn template_source<'a>(&'a self, template: &str) -> anyhow::Result<Cow<'a, str>> {
        match self {
            Self::Builtin(bundle) => bundle.template_source(template),
            Self::Custom(templates) => templates.template_source(template),
        }
    }
}

fn browser_renderable_ir(ir: TargetTemplateIr) -> bool {
    match ir {
        TargetTemplateIr::Dae
        | TargetTemplateIr::AlgorithmCode
        | TargetTemplateIr::AlgorithmBlock
        | TargetTemplateIr::Flat => true,
        TargetTemplateIr::Solve => SOLVE_TARGETS_AVAILABLE,
        TargetTemplateIr::Fmi | TargetTemplateIr::Ast => false,
    }
}

/// Packaged targets and runtime asset bundles need the CLI's filesystem
/// writer. Algorithm Code targets are exempt: the browser previews their
/// source files only (see `render_algorithm_code_source_files`).
fn needs_cli_packaging(manifest: &TargetManifest) -> bool {
    !matches!(
        manifest.ir,
        TargetTemplateIr::AlgorithmCode | TargetTemplateIr::AlgorithmBlock
    ) && (manifest.package.is_some() || !manifest.assets.is_empty())
}

fn browser_renderable_manifest(manifest: &TargetManifest) -> bool {
    browser_renderable_ir(manifest.ir) && !needs_cli_packaging(manifest)
}

fn browser_builtin_target_descriptors()
-> Vec<rumoca_compile::codegen::targets::BuiltinTargetDescriptor> {
    [
        TargetTemplateIr::Dae,
        TargetTemplateIr::Flat,
        TargetTemplateIr::Solve,
        TargetTemplateIr::AlgorithmCode,
        TargetTemplateIr::AlgorithmBlock,
    ]
    .into_iter()
    .flat_map(builtin_target_descriptors_for_ir)
    .filter(|descriptor| {
        parse_target_manifest(descriptor.manifest)
            .is_ok_and(|manifest| browser_renderable_manifest(&manifest))
    })
    .collect()
}

/// Get the built-in codegen targets this WASM build can render.
#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
pub fn get_builtin_targets() -> Result<JsValue, WasmError> {
    serialize_js_value(
        &browser_builtin_target_descriptors(),
        "Serialize built-in target descriptors",
    )
}

fn resolve_target(
    target: &str,
    manifest_source: &str,
    templates_json: &str,
) -> anyhow::Result<(TargetTemplates, TargetManifest)> {
    if manifest_source.trim().is_empty() {
        let bundle = TargetBundle::builtin(target)
            .with_context(|| format!("Unknown built-in target '{target}'"))?;
        let manifest = bundle.parse_manifest()?;
        return Ok((TargetTemplates::Builtin(bundle), manifest));
    }
    let templates: BTreeMap<String, String> =
        serde_json::from_str(templates_json).context("Invalid target template map")?;
    let manifest = parse_target_manifest(manifest_source)?;
    Ok((TargetTemplates::Custom(templates), manifest))
}

fn target_label<'a>(target: &'a str, manifest: &'a TargetManifest) -> &'a str {
    manifest.name.as_deref().unwrap_or(target)
}

#[cfg(test)]
pub(crate) fn render_target_files(
    target: &str,
    manifest_source: &str,
    templates_json: &str,
    dae: &Dae,
    flat: Option<&FlatModel>,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    let resolved = resolve_target(target, manifest_source, templates_json)?;
    render_resolved_target_files(target, &resolved, Some(dae), flat, model_name)
}

/// Render a resolved target from the stages it was compiled through: `dae`
/// is absent when the target reads no stage after Flat (#1007).
fn render_resolved_target_files(
    target: &str,
    (templates, manifest): &(TargetTemplates, TargetManifest),
    dae: Option<&Dae>,
    flat: Option<&FlatModel>,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    let label = target_label(target, manifest);
    let read_dae = || dae.with_context(|| format!("target '{label}' reads the DAE"));
    if needs_cli_packaging(manifest) {
        bail!(
            "target '{label}' packages an archive or runtime assets, which the browser cannot \
             write; generate it with the rumoca CLI"
        );
    }
    match manifest.ir {
        TargetTemplateIr::Dae => {
            render_dae_target_files(templates, manifest, read_dae()?, model_name)
        }
        TargetTemplateIr::AlgorithmCode | TargetTemplateIr::AlgorithmBlock => {
            render_algorithm_code_source_files(templates, manifest, read_dae()?, model_name)
        }
        TargetTemplateIr::Solve => {
            render_solve_target_files(templates, manifest, read_dae()?, model_name)
        }
        TargetTemplateIr::Flat => {
            let flat = flat.with_context(|| {
                format!(
                    "flat target '{label}' renders from model source; call \
                     render_target_for_source or render_target_with_workspace_sources"
                )
            })?;
            render_flat_target_files(templates, manifest, flat, dae, model_name)
        }
        ir @ (TargetTemplateIr::Fmi | TargetTemplateIr::Ast) => bail!(
            "{ir:?} target '{label}' is not available in the browser; generate it with the \
             rumoca CLI"
        ),
    }
}

/// Render every `[[files]]` entry (output path and content) through `render`.
fn render_manifest_files(
    templates: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    render: impl Fn(&str) -> anyhow::Result<String>,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    ensure_target_has_rendered_files(manifest)?;
    manifest
        .files
        .iter()
        .map(|file| {
            let path = render(&file.path)
                .with_context(|| format!("Render target output path '{}'", file.path))?;
            let template = templates.template_source(&file.template)?;
            let content = render(template.as_ref())
                .with_context(|| format!("Render target template '{}'", file.template))?;
            Ok(RenderedTargetFile {
                path: path.trim().to_owned(),
                content,
            })
        })
        .collect()
}

/// Mirrors the CLI's Solve path: the checked DAE and the lowered Solve
/// problem both pass the target's capability table before anything renders.
#[cfg(any(
    feature = "sim-wasm",
    feature = "sim-bdf",
    feature = "sim-rk45",
    feature = "native-assignments"
))]
fn render_solve_target_files(
    templates: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    dae: &Dae,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    use rumoca_compile::codegen::SolveTemplateRenderer;
    use rumoca_compile::codegen::targets::validate_solve_target_capabilities_with_calls;

    let capabilities = manifest
        .capabilities
        .as_ref()
        .context("Solve target manifest must declare a [capabilities] table")?;
    validate_dae_target_capabilities(dae, manifest, capabilities)?;
    // As in the CLI, the pure-call owners lowered with the problem let the
    // scalar targets inline `PureCall` ops; the gate reads the same pair.
    let package = rumoca_sim::lower_solve_package(dae).context("Lower checked DAE to Solve IR")?;
    validate_solve_target_capabilities_with_calls(
        &package.problem,
        Some(&package.pure_calls),
        manifest,
        capabilities,
    )?;
    let artifacts = package
        .executable_artifacts()
        .context("Lower checked Solve artifacts")?;
    // The DAE and the facts derived from it only when the target reads it; the
    // artifacts always, whatever the target is called.
    let renderer = if manifest.fixed_scalar_calls() {
        SolveTemplateRenderer::new_owned_with_fixed_scalar_calls(
            package.problem,
            artifacts,
            package.pure_calls,
            manifest.reads(TargetStage::Dae).then_some(dae),
        )?
    } else if manifest.reads(TargetStage::Dae) {
        SolveTemplateRenderer::new_owned_with_dae_and_calls(
            package.problem,
            artifacts,
            package.pure_calls,
            dae,
        )?
    } else {
        SolveTemplateRenderer::new_owned_with_calls(
            package.problem,
            artifacts,
            package.pure_calls,
            "",
        )?
    };
    if capabilities.scalar_fallback == Some(true) && !manifest.fixed_scalar_calls() {
        renderer.require_scalar_derivative_programs()?;
    }
    render_manifest_files(templates, manifest, |template| {
        Ok(renderer.render_with_name(template, model_name)?)
    })
}

#[cfg(not(any(
    feature = "sim-wasm",
    feature = "sim-bdf",
    feature = "sim-rk45",
    feature = "native-assignments"
)))]
fn render_solve_target_files(
    _templates: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    _dae: &Dae,
    _model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    bail!(
        "Solve target '{}' needs a WASM build with the simulation runtime (full-web)",
        manifest.name.as_deref().unwrap_or("<unnamed>")
    )
}

fn render_flat_target_files(
    templates: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    flat: &FlatModel,
    dae: Option<&Dae>,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    if let Some(capabilities) = manifest.capabilities.as_ref() {
        validate_flat_target_capabilities(flat, manifest, capabilities)?;
    }
    // The DAE-derived facts exactly when the target reads the DAE.
    let dae = if manifest.reads(TargetStage::Dae) {
        Some(dae.context("a Flat target that reads the DAE needs the DAE compile")?)
    } else {
        None
    };
    render_manifest_files(templates, manifest, |template| {
        Ok(match dae {
            Some(dae) => render_flat_template_with_dae(flat, dae, template, model_name)?,
            None => render_flat_template_with_name(flat, template, model_name)?,
        })
    })
}

fn render_algorithm_code_source_files(
    templates: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    dae: &Dae,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    manifest.ensure_algorithm_source_preview()?;
    let capabilities = manifest
        .capabilities
        .as_ref()
        .context("Algorithm Code target manifest must declare a [capabilities] table")?;
    validate_dae_target_capabilities(dae, manifest, capabilities)?;
    ensure_target_has_rendered_files(manifest)?;
    let model_id = model_name.replace('.', "_");
    let package = rumoca_phase_galec::lower_to_algorithm_code(
        &rumoca_phase_galec::GalecInput::new(dae, &model_id),
        &rumoca_phase_galec::GalecOptions::default(),
    )
    .map_err(|diagnostics| {
        anyhow::anyhow!(
            "GALEC projection failed: {}",
            diagnostics
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join("; ")
        )
    })?;
    // An `algorithm-block` target prints its C from the Solve refinement
    // (#483); refining first means a refusal precedes every file.
    let renderer = if manifest.ir == TargetTemplateIr::AlgorithmBlock {
        let block = rumoca_tool_lsp::refine_algorithm_package(
            &package,
            manifest.algorithm_block_profile()?,
        )
        .map_err(|error| anyhow::anyhow!("Solve refinement refused the target: {error}"))?;
        AlgorithmCodeTemplateRenderer::from_refinement(&block, dae.source_map())?
    } else {
        AlgorithmCodeTemplateRenderer::new(&package, dae.source_map())?
    };
    let mut files = Vec::new();
    for file in &manifest.files {
        let path = renderer.render_with_name(&file.path, &model_id)?;
        let path = path.trim();
        safe_target_join(std::path::Path::new("."), path)?;
        let extension = std::path::Path::new(path)
            .extension()
            .and_then(|value| value.to_str());
        if !matches!(extension, Some("alg" | "h" | "c")) {
            continue;
        }
        let template = templates.template_source(&file.template)?;
        let content = renderer.render_with_name(template.as_ref(), &model_id)?;
        files.push(RenderedTargetFile {
            path: path.trim().to_owned(),
            content,
        });
    }
    if files.is_empty() {
        bail!("Algorithm Code source preview contains no source files (.alg, .h or .c)");
    }
    Ok(files)
}

#[cfg(target_arch = "wasm32")]
fn rendered_target_js_value(
    files: anyhow::Result<Vec<RenderedTargetFile>>,
) -> Result<JsValue, WasmError> {
    let files = files.map_err(|e| WasmError::new(format!("Target render failed: {e:#}")))?;
    serde_wasm_bindgen::to_value(&WasmRenderedTarget { ok: true, files })
        .map_err(|e| WasmError::new(format!("Serialize target output: {e}")))
}

/// Render an experimental target from structurally checked DAE JSON. Wire data
/// does not attest that the DAE was produced from the selected source. Stable
/// targets require `render_target_for_source` or an owned compiled model.
#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
pub fn render_target(
    dae_json: &str,
    model_name: &str,
    target: &str,
    manifest_source: &str,
    templates_json: &str,
) -> Result<JsValue, WasmError> {
    let resolved = resolve_target(target, manifest_source, templates_json)
        .map_err(|error| WasmError::new(error.to_string()))?;
    let manifest = &resolved.1;
    if manifest.readiness_level.unwrap_or(0) > 0
        || matches!(
            manifest.ir,
            TargetTemplateIr::AlgorithmCode
                | TargetTemplateIr::AlgorithmBlock
                | TargetTemplateIr::Fmi
        )
    {
        return Err(WasmError::new(
            "SOURCE_EVIDENCE_REQUIRED: target requires source-linked compile output; use render_target_for_source or WasmCompiledModel",
        ));
    }
    let dae = serde_json::from_str::<Dae>(dae_json)
        .map_err(|e| WasmError::new(format!("Invalid DAE JSON: {e}")))?;
    rendered_target_js_value(render_resolved_target_files(
        target,
        &resolved,
        Some(&dae),
        None,
        model_name,
    ))
}

pub(crate) fn render_target_in_session(
    session: &mut rumoca_compile::Session,
    source: &str,
    model_name: &str,
    target: &str,
    manifest_source: &str,
    templates_json: &str,
) -> Result<Vec<RenderedTargetFile>, WasmError> {
    set_input_document(session, source)?;
    let requested_model = qualify_input_model_name(session, model_name);
    let render_failed = |e: anyhow::Error| WasmError::new(format!("Target render failed: {e:#}"));
    // As in the CLI (#1007): resolve the target first and compile only as far
    // as the latest stage it reads, so a Flat-only target is not stopped by a
    // DAE refusal it never reads.
    let resolved =
        resolve_target(target, manifest_source, templates_json).map_err(render_failed)?;
    if resolved.1.latest_stage() == TargetStage::Flat {
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery(&requested_model)
            .map_err(|error| WasmError::new(format!("Compilation error: {error}")))?;
        return render_resolved_target_files(target, &resolved, None, Some(&flat), model_name)
            .map_err(render_failed);
    }
    let result = compile_requested_model(session, &requested_model)?;
    render_resolved_target_files(
        target,
        &resolved,
        Some(&result.dae),
        Some(&result.flat),
        model_name,
    )
    .map_err(render_failed)
}

/// Compile `model_name` from `source` and render a target from the result.
#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
pub fn render_target_for_source(
    source: &str,
    model_name: &str,
    target: &str,
    manifest_source: &str,
    templates_json: &str,
) -> Result<JsValue, WasmError> {
    let files = with_singleton_session(|session| {
        render_target_in_session(
            session,
            source,
            model_name,
            target,
            manifest_source,
            templates_json,
        )
    })?;
    rendered_target_js_value(Ok(files))
}

/// Like [`render_target_for_source`], resolving against the given workspace
/// sources (the same map `compile_with_workspace_sources` takes).
#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
pub fn render_target_with_workspace_sources(
    source: &str,
    model_name: &str,
    workspace_sources_json: &str,
    target: &str,
    manifest_source: &str,
    templates_json: &str,
) -> Result<JsValue, WasmError> {
    let files = with_singleton_session(|session| {
        load_workspace_sources_in_session(session, workspace_sources_json)?;
        render_target_in_session(
            session,
            source,
            model_name,
            target,
            manifest_source,
            templates_json,
        )
    })?;
    rendered_target_js_value(Ok(files))
}

#[cfg(test)]
mod tests {
    use super::*;

    const DECAY: &str = "model Decay\n  Real x(start = 1);\n  parameter Real k = 0.5;\nequation\n  der(x) = -k * x;\nend Decay;\n";

    fn render(target: &str) -> anyhow::Result<Vec<RenderedTargetFile>> {
        let mut session = rumoca_compile::Session::default();
        render_target_in_session(&mut session, DECAY, "Decay", target, "", "{}")
            .map_err(|e| anyhow::anyhow!("{e:?}"))
    }

    /// Render a custom one-file target of view `ir` that declares it reads
    /// `reads`, whose template body is `template`. It is named like a
    /// built-in on purpose: the name never selects the context.
    fn render_custom(
        ir: &str,
        reads: &[&str],
        template: &str,
    ) -> anyhow::Result<Vec<RenderedTargetFile>> {
        let capabilities = if ir == "solve" {
            "[capabilities]\ncontinuous_states = true\nresidual_equations = true\n"
        } else {
            ""
        };
        let manifest = format!(
            "version = 1\nir = \"{ir}\"\nreads = {reads:?}\nname = \"wgsl-ode\"\n\
             {capabilities}\n[[files]]\npath = \"out.txt\"\ntemplate = \"out.txt.jinja\"\n"
        );
        let templates = serde_json::json!({ "out.txt.jinja": template }).to_string();
        let mut session = rumoca_compile::Session::default();
        render_target_in_session(&mut session, DECAY, "Decay", "", &manifest, &templates)
            .map_err(|e| anyhow::anyhow!("{e:?}"))
    }

    /// As in the CLI (#1007): a Flat target gets the DAE-derived facts only
    /// when it declares it reads the DAE, and a template that reads them
    /// without declaring it is refused, not printed with empty values.
    /// A target that reads only Flat compiles only to Flat (#1007), as in the
    /// CLI: flat-modelica renders a model whose DAE is refused, and
    /// base-modelica, which also reads the DAE, keeps the DAE refusal.
    #[test]
    fn a_flat_only_target_is_not_stopped_by_a_dae_refusal_it_does_not_read() {
        let source =
            "model M\n  Real x(start = 1, fixed = true);\nequation\n  der(x*x) = 1;\nend M;\n";
        let render = |target: &str| {
            let mut session = rumoca_compile::Session::default();
            render_target_in_session(&mut session, source, "M", target, "", "{}")
        };
        let files = render("flat-modelica").expect("flat-modelica reads only Flat");
        assert!(
            files
                .iter()
                .any(|file| file.path == "M_flat.mo" && file.content.contains("der((x * x)) = 1;")),
            "{files:?}"
        );
        let refused = render("base-modelica").expect_err("base-modelica reads the refused DAE");
        assert!(
            format!("{refused:?}").contains("der(...) must have exactly one resolved"),
            "{refused:?}"
        );
    }

    #[test]
    fn a_flat_target_reads_the_dae_only_when_it_declares_it() {
        let template = "{{ flat_each_attributes | length }}";
        let refused = render_custom("flat", &["flat"], template)
            .expect_err("an undeclared DAE read is refused");
        assert!(format!("{refused:#}").contains("undefined"), "{refused:#}");
        assert!(render_custom("flat", &["flat", "dae"], template).is_ok());
    }

    #[test]
    fn browser_target_list_covers_solve_and_flat_but_not_packaged_targets() {
        let ids: Vec<String> = browser_builtin_target_descriptors()
            .into_iter()
            .map(|descriptor| descriptor.id)
            .collect();
        for expected in ["dae-modelica", "base-modelica", "galec"] {
            assert!(
                ids.iter().any(|id| id == expected),
                "missing {expected}: {ids:?}"
            );
        }
        assert_eq!(
            ids.iter().any(|id| id == "c-ode"),
            SOLVE_TARGETS_AVAILABLE,
            "{ids:?}"
        );
        for excluded in ["mlir", "fmi2", "fmi3"] {
            assert!(
                !ids.iter().any(|id| id == excluded),
                "{excluded} listed: {ids:?}"
            );
        }
    }

    #[test]
    fn source_render_produces_flat_target_files() {
        let files = render("base-modelica").expect("base-modelica renders");
        assert!(
            files.iter().any(|file| file.content.contains("Decay")),
            "{files:?}"
        );
    }

    #[cfg(any(
        feature = "sim-wasm",
        feature = "sim-bdf",
        feature = "sim-rk45",
        feature = "native-assignments"
    ))]
    #[test]
    fn source_render_produces_solve_target_files() {
        for target in ["c-ode", "jax-ode", "casadi-ode", "rust-ode"] {
            let files = render(target).unwrap_or_else(|e| panic!("{target}: {e:#}"));
            assert!(!files.is_empty(), "{target} rendered no files");
            assert!(
                files
                    .iter()
                    .all(|file| !file.path.is_empty() && !file.content.is_empty()),
                "{target}: {files:?}"
            );
        }
    }

    /// #483: an `algorithm-block` target refines before it renders, so
    /// its C is the Solve-printed unit (only that unit carries the fault
    /// macro, and its templates cannot render without a refinement).
    #[test]
    fn embedded_c_galec_prints_its_c_from_the_solve_refinement() {
        let mut session = rumoca_compile::Session::default();
        let files = render_target_in_session(
            &mut session,
            include_str!("../../../examples/models/GalecCounter.mo"),
            "GalecCounter",
            "embedded-c-galec",
            "",
            "{}",
        )
        .unwrap_or_else(|e| panic!("embedded-c-galec renders: {e:?}"));
        let source = files
            .iter()
            .find(|file| file.path == "GalecCounter.c")
            .unwrap_or_else(|| panic!("no model unit: {files:?}"));
        assert!(
            source.content.contains(&galec_fault_macro()),
            "{}",
            source.content
        );
    }

    #[test]
    fn dae_json_render_explains_flat_targets_need_source() {
        let mut session = rumoca_compile::Session::default();
        session.update_document("input.mo", DECAY);
        let model = qualify_input_model_name(&session, "Decay");
        let result = compile_requested_model(&mut session, &model).expect("compiles");
        let error = render_target_files("base-modelica", "", "{}", &result.dae, None, "Decay")
            .expect_err("flat target needs the flat model");
        assert!(
            error.to_string().contains("renders from model source"),
            "{error:#}"
        );
    }

    /// The C fault macro's name. It is spelled in parts because the source
    /// scan for `RUMOCA_*` environment variables treats a quoted whole name
    /// as one.
    fn galec_fault_macro() -> String {
        ["RUMOCA", "GALEC_FAULT"].join("_")
    }

    #[cfg(any(
        feature = "sim-wasm",
        feature = "sim-bdf",
        feature = "sim-rk45",
        feature = "native-assignments"
    ))]
    #[test]
    fn a_solve_target_reads_the_dae_only_when_it_declares_it() {
        for template in [
            "{{ dae.variables | length }}",
            "{{ solve_variables | length }}",
            "{{ solve_parameter_defaults | length }}",
        ] {
            let refused = render_custom("solve", &["solve"], template)
                .expect_err("an undeclared DAE read is refused");
            assert!(format!("{refused:#}").contains("undefined"), "{refused:#}");
            assert!(render_custom("solve", &["dae", "solve"], template).is_ok());
        }
        // The artifacts are present without the DAE: the one state of Decay
        // has one full-Jacobian row, which default artifacts lack.
        let files = render_custom(
            "solve",
            &["solve"],
            "{{ solve_full_jacobian_rows | length }}",
        )
        .expect("a Solve-only target renders");
        assert_eq!(files[0].content, "1");
    }
}
