//! Capability gate of a lane target (`cuda-ode`, `wgsl-ode`): one model
//! instance per thread, with the typed owners printed in the target's own
//! language (`[capabilities] typed_owners`).

use anyhow::Result;
use rumoca_compile::codegen::targets::{
    TargetCapabilities, TargetManifest, TargetTemplateIr, TypedOwnerLanguage,
    validate_solve_target_capabilities_with_calls,
};

use crate::{CompilationResult, CompilerError};

/// A Solve target that prints typed owners per lane initializes its own lanes.
pub(super) fn initializes_lanes(manifest: &TargetManifest) -> bool {
    manifest.ir == TargetTemplateIr::Solve && manifest.typed_owner_language().is_some()
}

/// A lane target renders the per-scalar refresh owners of the scalar
/// simulation profile. Validate the model the shared renderer receives.
pub(super) fn validate(
    result: &CompilationResult,
    model: &rumoca_ir_solve::SolveModel,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
    calls: rumoca_phase_codegen::CudaLaneCalls<'_>,
) -> Result<()> {
    // The lane kernels run a staged refresh made of exact-assignment stages
    // themselves (`solve_blocks.lanes.refresh`) and one that retains
    // projection stages with the shared ME projection kernel, built per lane
    // (SPEC_0044 ME-PROJ-001), so neither needs residual export. That kernel
    // also projects the lane's states onto a retained state manifold.
    let problem = &model.problem;
    // A lane kernel prints each function body itself, so a function holding
    // an operation its printer has no form for is refused at its own source
    // before anything is printed.
    let target = manifest.name.as_deref().unwrap_or("custom");
    let capabilities_ref = manifest.capabilities.as_ref();
    let printed = capabilities_ref.and_then(|caps| caps.typed_operations.as_deref());
    // A printer prints only the kinds it declares (manifest validation
    // requires the list; none, without one).
    let unprintable = model
        .pure_calls
        .first_unprinted_operation(printed.unwrap_or_default());
    let refuse = |feature: String, message: String, span| -> anyhow::Error {
        CompilerError::SourceDiagnosticsError {
            summary: format!("Target '{target}' refused the model before any output"),
            diagnostics: vec![rumoca_core::Diagnostic::error(
                // The code every lane refusal carries (`CodegenError::DaePreparationFailed`).
                "EC006",
                format!("unsupported-feature:{feature}: Target '{target}' {message}"),
                rumoca_core::PrimaryLabel::new(span).with_message("this call"),
            )],
            source_map: Box::new(result.source_map().clone()),
        }
        .into()
    };
    if let Some((name, span)) = unprintable {
        return Err(refuse(
            format!("lane.op.{name}"),
            format!(
                "cannot execute this call: the function's body holds a {name} operation, \
                 which only the typed evaluator carries out"
            ),
            span,
        ));
    }
    if capabilities_ref.and_then(|caps| caps.typed_recursion) == Some(false)
        && let Some(span) = model.pure_calls.first_recursive_owner()
    {
        return Err(refuse(
            "lane.recursion".to_string(),
            "cannot execute this call: its functions recurse".to_string(),
            span,
        ));
    }
    if let Some(limit) = capabilities_ref.and_then(|caps| caps.max_lane_workspace_cells)
        && let Some(owner) = model.pure_calls.owners().first()
    {
        let cells = calls
            .workspace(&model.pure_calls)
            .map(|workspace| workspace.cells as u64);
        if cells.is_none_or(|cells| cells > limit) {
            let size = cells.map_or_else(|| "unbounded".to_string(), |cells| cells.to_string());
            return Err(refuse(
                "lane.workspace".to_string(),
                format!(
                    "cannot execute these calls: one lane's typed workspace needs {size} cells, \
                     over its limit of {limit}"
                ),
                owner.provenance(),
            ));
        }
    }
    // A device-arithmetic operation runs only under the arithmetic the target
    // selects for it (SPEC_0048 TRP-043); the lane printer has a form for each.
    let device = manifest.specialization.as_ref().map_or(
        rumoca_ir_solve::SolveDeviceArithmetic::Portable,
        |profile| profile.device_arithmetic(),
    );
    if let Some(span) = model.pure_calls.first_unadmitted_ptx_arithmetic(device) {
        return Err(CompilerError::SourceDiagnosticsError {
            summary: "Target 'cuda-ode' refused the model before any output".to_string(),
            diagnostics: vec![rumoca_core::Diagnostic::error(
                "EC006",
                "unsupported-feature:ptx-arithmetic: select Binary32 calls and nvptx-f32 device arithmetic"
                    .to_string(),
                rumoca_core::PrimaryLabel::new(span).with_message("this operation"),
            )],
            source_map: Box::new(result.source_map().clone()),
        }
        .into());
    }
    // A lane refreshes on the primary chart alone: no lane kernel switches
    // among the executable alternate charts of a reduced chart set (SPEC_0040
    // STRUCT-T07), so such a model is refused rather than integrated on one.
    if problem
        .continuous
        .reduced_chart_set
        .charts
        .iter()
        .any(|chart| chart.plan.is_some())
    {
        anyhow::bail!(
            "unsupported-feature:reduced_charts: a lane cannot switch among the alternate charts of a reduced chart set"
        );
    }
    let mut capabilities = capabilities.clone();
    // A staged refresh of exact assignments runs in the lane itself; one that
    // retains projection stages needs the shared ME projection kernel, which
    // only the C typed printers build.
    if capabilities.exact_algebraic_assignments == Some(true)
        && (rumoca_phase_codegen::lane_refresh_admissible(problem)
            || (manifest.typed_owner_language() == Some(TypedOwnerLanguage::C)
                && rumoca_phase_codegen::me_refresh_admissible_with_state_manifold(problem)))
    {
        capabilities.residual_equations = Some(true);
    }
    validate_solve_target_capabilities_with_calls(
        problem,
        Some(&model.pure_calls),
        manifest,
        &capabilities,
    )?;
    Ok(())
}
