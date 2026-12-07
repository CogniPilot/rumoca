//! The capability gate a target runs before it renders: the target's declared
//! `[capabilities]` table is checked against the IR its template consumes, so
//! a model the template cannot express is refused by name instead of rendered
//! with parts missing.

use anyhow::{Context, Result};
#[cfg(feature = "scheduled-sim")]
use rumoca_compile::codegen::targets::TargetBundle;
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
    #[cfg(feature = "fmi")]
    pub(super) fmi_component: Option<rumoca_ir_solve::fmi::FmiComponent>,
}

pub(super) fn validate_target_requirements(
    result: &CompilationResult,
    manifest: &TargetManifest,
) -> Result<ValidatedTarget> {
    let validated = ValidatedTarget::default();
    #[cfg(feature = "fmi")]
    let mut validated = validated;
    match manifest.ir {
        TargetTemplateIr::Dae
        | TargetTemplateIr::AlgorithmCode
        | TargetTemplateIr::AlgorithmBlock => {
            let capabilities = declared_capabilities(manifest)?;
            validate_dae_target_capabilities(&result.dae, manifest, capabilities)?;
        }
        TargetTemplateIr::Solve | TargetTemplateIr::Fmi => {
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
                let lower = if dae_mode {
                    rumoca_sim::lower_fmi_ls_dae_export_component
                } else {
                    rumoca_sim::lower_fmi_c_export_component_with_call_arithmetic
                };
                let component = lower(&result.dae, manifest.fmi_call_arithmetic())
                    .map_err(|error| fmi_component_error(result, error))?;
                validate_solve_target_capabilities(component.problem(), manifest, capabilities)?;
                validated.fmi_component = Some(component);
                return Ok(validated);
            }
            if lane_validation::initializes_lanes(manifest) {
                lane_validation::validate(result, manifest, capabilities)?;
                return Ok(validated);
            }
            // The renderer inlines pure calls from the owners lowered with
            // the problem (`build_solve_template_renderer`), so the gate reads
            // the same pair.
            let solve = rumoca_sim::lower_solve_package(&result.dae)
                .context("Lower Solve IR for target capability validation")?;
            validate_solve_target_capabilities_with_calls(
                &solve.problem,
                Some(&solve.pure_calls),
                manifest,
                capabilities,
            )?;
            if manifest.ir == TargetTemplateIr::Solve && capabilities.scalar_fallback == Some(true)
            {
                result.require_scalar_target_projection()?;
            }
        }
        // A Flat template that declares a `[capabilities]` table is held to
        // it: `events` / `algorithms` declared unsupported refuse a model whose
        // `when` chains or algorithm sections the template would otherwise
        // drop silently. Undeclared Flat templates keep no obligation; the
        // render context still proves its own structured-family contract
        // (`rumoca::codegen::EC007`). The AST is source structure with no
        // lowering claim a capability column could describe.
        TargetTemplateIr::Flat => validate_flat_requirements(&result.flat, manifest)?,
        TargetTemplateIr::Ast => {}
    }
    Ok(validated)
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
