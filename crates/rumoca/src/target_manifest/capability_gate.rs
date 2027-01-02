//! The capability gate a target runs before it renders: the target's declared
//! `[capabilities]` table is checked against the IR its template consumes, so
//! a model the template cannot express is refused by name instead of rendered
//! with parts missing.

use anyhow::{Context, Result};
use rumoca_compile::codegen::targets::TargetBundle;
use rumoca_compile::codegen::targets::TargetStage;
#[cfg(feature = "fmi")]
use rumoca_compile::codegen::targets::validate_solve_target_capabilities;
use rumoca_compile::codegen::targets::{
    TargetCapabilities, TargetManifest, TargetTemplateIr, validate_dae_target_capabilities,
    validate_flat_target_capabilities, validate_solve_target_capabilities_with_calls,
};

#[cfg(feature = "fmi")]
use super::fmi_component_error;
use super::lane_validation;
use crate::CompilationResult;

/// The capability proof for one target invocation.
///
/// An FMI target is proven on the checked component its renderer consumes:
/// the Solve problem that passes the capability gate is the one that is
/// rendered, and the model is lowered once per invocation.
#[derive(Debug, Default)]
pub(super) struct ValidatedTarget {
    pub(super) solve_renderer: Option<rumoca_phase_codegen::SolveTemplateRenderer>,
    #[cfg(feature = "fmi")]
    pub(super) fmi_component: Option<rumoca_ir_solve::fmi::FmiComponent>,
}

pub(super) fn validate_target_bundle_requirements(
    source: super::TargetSource<'_>,
    manifest: &TargetManifest,
    bundle: &TargetBundle,
) -> Result<ValidatedTarget> {
    let builtin_name = match bundle {
        TargetBundle::Builtin { target } => Some(target.name),
        TargetBundle::Directory { .. } => None,
    };
    #[cfg(feature = "fmi")]
    if super::native::declared(manifest) && builtin_name.is_none() {
        anyhow::bail!("direct Wasm publication requires the original built-in metadata");
    }
    validate_requirements(source, manifest, builtin_name)
}

#[cfg(feature = "scheduled-sim")]
pub(super) fn validate_target_requirements(
    result: &CompilationResult,
    manifest: &TargetManifest,
) -> Result<ValidatedTarget> {
    validate_requirements(super::TargetSource::Compiled(result), manifest, None)
}

fn validate_requirements(
    source: super::TargetSource<'_>,
    manifest: &TargetManifest,
    builtin_name: Option<&str>,
) -> Result<ValidatedTarget> {
    let mut validated = ValidatedTarget::default();
    // Every view after Flat needs the full compile; the Flat view checks the
    // Flat model it renders.
    let compiled = source.compiled();
    match manifest.ir {
        TargetTemplateIr::Dae
        | TargetTemplateIr::AlgorithmCode
        | TargetTemplateIr::AlgorithmBlock => {
            let result = compiled?;
            let capabilities = declared_capabilities(manifest)?;
            validate_dae_target_capabilities(&result.dae, manifest, capabilities)?;
        }
        TargetTemplateIr::Solve | TargetTemplateIr::Fmi => {
            let result = compiled?;
            let capabilities = declared_capabilities(manifest)?;
            // Solve remains a projection of checked DAE semantics. Inspect the
            // source artifact as well so a partial kernel cannot erase tables,
            // randomness, events, or another target capability obligation.
            validate_dae_target_capabilities(&result.dae, manifest, capabilities)?;
            #[cfg(feature = "fmi")]
            if manifest.ir == TargetTemplateIr::Fmi {
                // Only a target that declares the DAE mode has it lowered.
                let dae_mode = manifest
                    .fmi_deployment
                    .as_ref()
                    .is_some_and(|deployment| deployment.dae_mode);
                let component = if super::native::declared(manifest) {
                    rumoca_sim::lower_fmi_export_component(&result.dae)
                } else if dae_mode {
                    rumoca_sim::lower_fmi_ls_dae_export_component(
                        &result.dae,
                        manifest.call_arithmetic(),
                    )
                } else {
                    rumoca_sim::lower_fmi_c_export_component_with_call_arithmetic(
                        &result.dae,
                        manifest.call_arithmetic(),
                    )
                }
                .map_err(|error| fmi_component_error(result, error))?;
                validate_solve_target_capabilities(component.problem(), manifest, capabilities)?;
                validated.fmi_component = Some(component);
                return Ok(validated);
            }
            let initializes_lanes = lane_validation::initializes_lanes(manifest);
            let casadi = manifest.ir == TargetTemplateIr::Solve
                && manifest.name.as_deref() == Some("casadi-ode");
            let call_arithmetic = manifest.call_arithmetic();
            // Only the lane kernels print typed calls in the selected call
            // arithmetic; another Solve export would silently drop it.
            if !initializes_lanes
                && call_arithmetic != rumoca_ir_solve::SolveArithmeticProfile::BINARY64
            {
                anyhow::bail!(
                    "unsupported-feature:call_precision: this Solve target renders typed calls in Binary64 only"
                );
            }
            if casadi && manifest.fixed_scalar_calls() {
                anyhow::bail!("fixed_scalar_calls requires the standalone scalar printer");
            }
            if initializes_lanes || casadi {
                validated.solve_renderer = Some(validate_lowered_solve_export(
                    result,
                    manifest,
                    capabilities,
                    builtin_name,
                    initializes_lanes,
                    casadi,
                )?);
                return Ok(validated);
            }
            validated.solve_renderer =
                validate_standard_solve_export(result, manifest, capabilities, builtin_name)?;
        }
        // A Flat template that declares a `[capabilities]` table is held to
        // it: `events` / `algorithms` declared unsupported refuse a model whose
        // `when` chains or algorithm sections the template would otherwise
        // drop silently. Undeclared Flat templates keep no obligation; the
        // render context still proves its own structured-family contract
        // (`rumoca::codegen::EC007`). The AST is source structure with no
        // lowering claim a capability column could describe.
        TargetTemplateIr::Flat => validate_flat_requirements(source.flat(), manifest)?,
        TargetTemplateIr::Ast => {}
    }
    Ok(validated)
}

/// A lane-initializing or CasADi Solve target is proven on the complete Solve
/// model, lowered here once; the renderer built from that model is the one
/// the target renders.
fn validate_lowered_solve_export(
    result: &CompilationResult,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
    builtin_name: Option<&str>,
    initializes_lanes: bool,
    casadi: bool,
) -> Result<rumoca_phase_codegen::SolveTemplateRenderer> {
    let options = rumoca_sim::SimOptions::default();
    // An f32-only typed-owner target issues rows and calls in its
    // binary32 profile (its `call_precision` can only be f32);
    // otherwise rows stay Binary64 and typed calls take the selected
    // `call_precision`.
    let lanes = manifest.solve_call_arithmetic()?;
    let lowered = if casadi {
        rumoca_sim::lower_correlated_for_host_export(&result.dae, &options)
    } else if lanes == rumoca_ir_solve::SolveArithmeticProfile::BINARY64 {
        rumoca_sim::lower_correlated_for_simulation_with_call_arithmetic(
            &result.dae,
            &options,
            manifest.call_arithmetic(),
        )
    } else {
        rumoca_sim::lower_correlated_for_lanes(&result.dae, &options, lanes)
    }
    .map_err(|error| anyhow::anyhow!(error.to_string()))
    .context("Lower complete Solve model for target capability validation")?;
    let model = lowered.model();
    let default_profile = rumoca_ir_solve::SolveTargetProfile::current_dense_host();
    let selected = manifest.specialization.as_ref();
    let target = selected.unwrap_or(&default_profile);
    let calls = rumoca_phase_codegen::CudaLaneCalls {
        differentiation: manifest.differentiation.as_ref(),
        packed: selected.filter(|_| manifest.cuda_packed_calls),
        maps: manifest
            .cuda_maps
            .as_ref()
            .filter(|launch| {
                launch.min_points != 0 || launch.pair.is_some() || launch.inline_copy_bytes != 0
            })
            .map(|launch| (target, launch)),
        local_arrays: selected.filter(|_| manifest.cuda_local_arrays),
    };
    let affine = if initializes_lanes {
        lane_validation::validate(result, model, manifest, capabilities, calls)?;
        false
    } else {
        validate_casadi_model(
            model,
            manifest,
            capabilities,
            builtin_name == Some("casadi-ode"),
        )?
    };
    let renderer = if manifest.reads(TargetStage::Dae) {
        crate::compiler::solve_model::build_solve_model_template_renderer(
            std::sync::Arc::new(model.clone()),
            Some(lowered.prepared_dae()),
            initializes_lanes,
            target,
            calls,
        )?
    } else {
        crate::compiler::solve_model::build_solve_model_template_renderer(
            std::sync::Arc::new(lowered.into_model()),
            None,
            initializes_lanes,
            target,
            calls,
        )?
    }
    .with_source_map(result.dae.source_map());
    if casadi && capabilities.scalar_fallback == Some(true) {
        require_scalar_derivatives(&renderer)?;
    }
    if casadi {
        renderer.admit_casadi_host(affine)?;
    }
    Ok(if affine {
        renderer.with_casadi_affine_refresh()?
    } else {
        renderer
    })
}

/// A row with no scalar derivative program is refused as the template error
/// it is, so the refusal keeps its source span.
fn require_scalar_derivatives(
    renderer: &rumoca_phase_codegen::SolveTemplateRenderer,
) -> Result<(), crate::CompilerError> {
    renderer
        .require_scalar_derivative_programs()
        .map_err(crate::CompilerError::TemplateError)
}

fn validate_standard_solve_export(
    result: &CompilationResult,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
    builtin_name: Option<&str>,
) -> Result<Option<rumoca_phase_codegen::SolveTemplateRenderer>> {
    let solve = rumoca_sim::lower_solve_package(&result.dae)
        .context("Lower Solve IR for target capability validation")?;
    let refreshes = has_host_c_refresh(&solve.problem, &solve.pure_calls);
    if builtin_name == Some("c-ode")
        && (refreshes || !solve.problem.initialization.residual().is_empty())
    {
        return validate_host_c_projection(result, manifest, capabilities, HostTarget::C).map(Some);
    }
    if builtin_name == Some("rust-ode") && refreshes {
        return validate_host_c_projection(result, manifest, capabilities, HostTarget::Rust)
            .map(Some);
    }
    validate_solve_target_capabilities_with_calls(
        &solve.problem,
        Some(&solve.pure_calls),
        manifest,
        capabilities,
    )?;
    if manifest.ir != TargetTemplateIr::Solve {
        return Ok(None);
    }
    rumoca_sim::report_solve_lowering_warnings(&solve.warnings);
    let artifacts = solve
        .executable_artifacts()
        .context("Prepare Solve artifacts")?;
    if manifest.fixed_scalar_calls() {
        return rumoca_phase_codegen::SolveTemplateRenderer::new_owned_with_fixed_scalar_calls(
            solve.problem,
            artifacts,
            solve.pure_calls,
            manifest
                .reads(TargetStage::Dae)
                .then_some(result.dae.as_ref()),
        )
        .map(Some)
        .map_err(|error| crate::CompilerError::TemplateError(error).into());
    }
    let renderer = crate::compiler::solve_renderer_from_lowered_package(
        solve.problem,
        artifacts,
        solve.pure_calls,
        manifest
            .reads(TargetStage::Dae)
            .then_some(result.dae.as_ref()),
    )?;
    if capabilities.scalar_fallback == Some(true) {
        require_scalar_derivatives(&renderer)?;
    }
    Ok(Some(renderer))
}

/// Select the checked numeric refresh only for the built-in CasADi target.
fn validate_casadi_model(
    model: &rumoca_ir_solve::SolveModel,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
    allow_affine: bool,
) -> Result<bool> {
    let problem = &model.problem;
    if !problem.continuous.manifold_projection_plan.is_empty()
        || problem
            .continuous
            .reduced_chart_set
            .charts
            .iter()
            .any(|chart| chart.plan.is_some())
    {
        anyhow::bail!(
            "unsupported-feature:residual_equations: CasADi requires an explicit RHS on a single chart without a state manifold"
        );
    }
    let affine = allow_affine
        && !problem.continuous.algebraic_projection_plan.is_empty()
        && !rumoca_phase_codegen::explicit_algebraic_assignment_complete_with_calls(
            problem,
            Some(&model.pure_calls),
        )
        && rumoca_phase_codegen::me_refresh_admissible(problem);
    let mut capabilities = capabilities.clone();
    if affine {
        if !problem.initialization.update_targets().is_empty() {
            anyhow::bail!(
                "unsupported-feature:casadi_affine_derivative: runtime binding updates are not supported by the numeric refresh"
            );
        }
        // admit_casadi_host admits only affine or exact-singleton blocks,
        // before any file is written.
        capabilities.residual_equations = Some(true);
    }
    if !problem.initialization.residual().is_empty() {
        // The complete renderer constructs the checked projection view.
        // admit_casadi_host refuses projection shapes its callbacks cannot execute.
        capabilities.initialization = Some(true);
    }
    validate_solve_target_capabilities_with_calls(
        problem,
        Some(&model.pure_calls),
        manifest,
        &capabilities,
    )?;
    Ok(affine)
}

fn has_host_c_refresh(
    problem: &rumoca_ir_solve::SolveProblem,
    calls: &rumoca_ir_solve::SolvePureCallTable,
) -> bool {
    !problem.continuous.algebraic_projection_plan.is_empty()
        && !rumoca_phase_codegen::explicit_algebraic_assignment_complete_with_calls(
            problem,
            Some(calls),
        )
}

/// The built-in explicit-RHS host target a shared projection is printed
/// for: each admits the view with its own gate before any file is written.
#[derive(Clone, Copy, PartialEq, Eq)]
enum HostTarget {
    /// `c-ode`: the shared refresh kernel and the initialization projection.
    C,
    /// `rust-ode`: the assignment steps of the shared refresh, with typed
    /// pure-call owners; no initialization projection.
    Rust,
}

fn validate_host_c_projection(
    result: &CompilationResult,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
    target: HostTarget,
) -> Result<rumoca_phase_codegen::SolveTemplateRenderer> {
    let lowered = rumoca_sim::lower_correlated_for_host_export(&result.dae, &Default::default())
        .map_err(|error| anyhow::anyhow!(error.to_string()))
        .context("Lower checked C ODE projection")?;
    let model = lowered.model();
    let problem = &model.problem;
    let mut capabilities = capabilities.clone();
    let initializes = !problem.initialization.residual().is_empty();
    let refreshes = has_host_c_refresh(problem, &model.pure_calls);
    if !initializes && !refreshes {
        anyhow::bail!(
            "unsupported-feature:projection-kernel: complete lowering did not retain the required C ODE projection"
        );
    }
    // The Rust target prints no initialization projection, so its own
    // capability refuses a model that has one.
    if initializes && target == HostTarget::C {
        capabilities.initialization = Some(true);
    }
    if refreshes && rumoca_phase_codegen::me_refresh_admissible(problem) {
        // Admitted only with the scope the target's gate checks below
        // (admit_c_ode_host, admit_rust_ode_host), before any file is written.
        capabilities.residual_equations = Some(true);
    }
    validate_solve_target_capabilities_with_calls(
        problem,
        Some(&model.pure_calls),
        manifest,
        &capabilities,
    )?;
    let renderer = rumoca_phase_codegen::SolveTemplateRenderer::new_owned_model_with_me_projection(
        std::sync::Arc::new(model.clone()),
        manifest
            .reads(TargetStage::Dae)
            .then(|| lowered.prepared_dae()),
        manifest.host_forks.as_ref(),
    )?;
    require_scalar_derivatives(&renderer)?;
    match target {
        HostTarget::C => renderer.admit_c_ode_host()?,
        HostTarget::Rust => renderer.admit_rust_ode_host()?,
    }
    Ok(renderer)
}

/// The capability gate of a Flat template, shared by a target render and the
/// `--emit flat-mo` dump, which renders the built-in flat-modelica template:
/// a section the template does not print must refuse, not vanish.
fn validate_flat_requirements(
    flat: &rumoca_compile::compile::FlatModel,
    manifest: &TargetManifest,
) -> Result<()> {
    if let Some(capabilities) = manifest.capabilities.as_ref() {
        validate_flat_target_capabilities(flat, manifest, capabilities)?;
    }
    Ok(())
}

/// The manifest of the built-in target `target`, whose template a dump renders.
/// The dumps are the CLI's, so these helpers exist only where the CLI does.
#[cfg(feature = "scheduled-sim")]
fn builtin_manifest(target: &str) -> Result<TargetManifest> {
    TargetBundle::builtin(target)
        .ok_or_else(|| anyhow::anyhow!("missing built-in {target} target"))?
        .parse_manifest()
}

/// The capability gate of the built-in target `target` for a compiled model
/// dumped through its template (`--emit flat-mo`, `--emit dae-mo`): the
/// same check the target runs, so a dump refuses what its template does not
/// print instead of printing a model with those sections missing.
#[cfg(feature = "scheduled-sim")]
pub(crate) fn validate_builtin_dump(result: &CompilationResult, target: &str) -> Result<()> {
    validate_target_requirements(result, &builtin_manifest(target)?).map(|_| ())
}

/// The capability gate of the built-in target `target` for a Flat model
/// dumped through its template before the DAE exists.
#[cfg(feature = "scheduled-sim")]
pub(crate) fn validate_builtin_flat_dump(
    flat: &rumoca_compile::compile::FlatModel,
    target: &str,
) -> Result<()> {
    validate_flat_requirements(flat, &builtin_manifest(target)?)
}

/// The `[capabilities]` table a DAE-derived target must declare before it may
/// render.
///
/// An absent table is a refusal, not a waiver. The entire DAE/Solve
/// admissibility proof runs through this table: the compact-family gate, the
/// residual-algebraic gate, the Phase-DAE temporal-operator invariant, and
/// `SolveProblem::validate` itself. Reading "undeclared" as "unconstrained"
/// therefore lets a target that states nothing render a model it cannot
/// express and publish the bytes as if they had been checked.
///
/// `parse_target_manifest` refuses an undeclared `dae`, `fmi`, or
/// `algorithm-code` manifest outright, and the DAE-only and LSP Solve render
/// paths demand the table of their own callers, so this is the guard at the
/// point of use rather than a second rule: it is what makes the refusal
/// structural here instead of inherited from whoever produced the manifest.
///
/// The fault is in the target manifest, not in the model, so this diagnostic
/// carries no source span: no span over the compiled Modelica points at the
/// thing that has to change.
fn declared_capabilities(manifest: &TargetManifest) -> Result<&TargetCapabilities> {
    manifest.capabilities.as_ref().ok_or_else(|| {
        anyhow::anyhow!(
            "unsupported-feature:target-capabilities-undeclared: target '{}' consumes {:?} IR \
             but declares no [capabilities] table, so nothing states which models it can \
             render; add a [capabilities] table to target.toml declaring every column this \
             target implements",
            manifest.name.as_deref().unwrap_or("custom"),
            manifest.ir,
        )
    })
}
